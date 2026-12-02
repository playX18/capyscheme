use super::*;
use std::sync::OnceLock;

type StaticClosureMap<'gc> = HashMap<Address, Gc<'gc, Closure<'gc>>>;
type RootedProcedureRegistry = crate::Rootable!(ProcedureRegistry<'_>);

#[derive(Clone, Copy)]
struct CachedNativeSite<'gc> {
    /// Value for free slot 0.
    proc: Value<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    /// A cache hit requires identical metadata.
    meta: Value<'gc>,
}

pub struct ProcedureRegistry<'gc> {
    registered: Monitor<HashMap<Address, Gc<'gc, NativeProc>>>,
    static_closures: Monitor<StaticClosureMap<'gc>>,
    native_sites: Monitor<HashMap<Address, CachedNativeSite<'gc>>>,
    /// Lock-free slots for `%call/cc` / `%call/1cc`, which capture on hot paths. No metadata
    /// identity check: each kind's metadata global is initialized once.
    reified_cc_site: OnceLock<CachedNativeSite<'gc>>,
    reified_1cc_site: OnceLock<CachedNativeSite<'gc>>,
}

/// Both take `(ctx, sfp)`; the kind only selects the `CodeBlock` flag that the driver
/// and `is_continuation` read.
pub enum NativeClosureKind<'gc> {
    Procedure(NativeFn<'gc>),
    /// Entered through `subr_ret`.
    Continuation(NativeFn<'gc>),
}

impl<'gc> NativeClosureKind<'gc> {
    fn addr(&self) -> Address {
        match self {
            Self::Procedure(f) => Address::from_ptr(*f as *const ()),
            Self::Continuation(f) => Address::from_ptr(*f as *const ()),
        }
    }

    fn is_continuation(&self) -> bool {
        matches!(self, Self::Continuation(_))
    }
}

/// Free slot `0` always holds the `NativeProc` wrapper; extra free variables follow.
pub struct NativeClosureBuilder<'a, 'gc> {
    registry: &'a ProcedureRegistry<'gc>,
    kind: NativeClosureKind<'gc>,
    free_vars: Vec<Value<'gc>>,
    meta: Value<'gc>,
    cached_static: bool,
}

impl<'a, 'gc> NativeClosureBuilder<'a, 'gc> {
    pub fn free_vars(mut self, free_vars: impl IntoIterator<Item = Value<'gc>>) -> Self {
        self.free_vars.extend(free_vars);
        self
    }

    pub fn metadata(mut self, meta: Value<'gc>) -> Self {
        self.meta = meta;
        self
    }

    /// One closure per native function address.
    pub fn cached_static(mut self) -> Self {
        self.cached_static = true;
        self
    }

    pub fn build(self, ctx: MutationContext<'gc>) -> Gc<'gc, Closure<'gc>> {
        self.registry.build_native_closure(ctx, self)
    }
}

impl<'gc> ProcedureRegistry<'gc> {
    fn builder<'a>(&'a self, kind: NativeClosureKind<'gc>) -> NativeClosureBuilder<'a, 'gc> {
        NativeClosureBuilder {
            registry: self,
            kind,
            free_vars: Vec::new(),
            meta: Value::null(),
            cached_static: false,
        }
    }

    pub fn procedure(&self, f: NativeFn<'gc>) -> NativeClosureBuilder<'_, 'gc> {
        self.builder(NativeClosureKind::Procedure(f))
    }

    pub fn continuation(&self, f: NativeFn<'gc>) -> NativeClosureBuilder<'_, 'gc> {
        self.builder(NativeClosureKind::Continuation(f))
    }

    pub fn register_continuation(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
    ) -> Gc<'gc, NativeProc> {
        let mut registered = self.registered.lock();

        let addr = Address::from_ptr(f as *const ());
        if let Some(&registered) = registered.get(&addr) {
            return registered;
        }

        let proc = NativeProc::new(ctx, addr, true);
        registered.insert(addr, proc);

        proc
    }

    pub fn register_procedure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
    ) -> Gc<'gc, NativeProc> {
        let mut registered = self.registered.lock();
        let addr = Address::from_ptr(f as *const ());
        if let Some(&registered) = registered.get(&addr) {
            return registered;
        }

        let proc = NativeProc::new(ctx, addr, false);
        registered.insert(addr, proc);

        proc
    }

    pub fn register_static_closure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        meta: Value<'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        self.procedure(f).metadata(meta).cached_static().build(ctx)
    }

    pub fn register_static_cont_closure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        meta: Value<'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        self.continuation(f)
            .metadata(meta)
            .cached_static()
            .build(ctx)
    }

    pub fn make_closure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        free_vars: impl IntoIterator<Item = Value<'gc>>,
        meta: Value<'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        self.procedure(f)
            .free_vars(free_vars)
            .metadata(meta)
            .build(ctx)
    }

    pub fn make_cont_closure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        free_vars: impl IntoIterator<Item = Value<'gc>>,
        meta: Value<'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        self.continuation(f)
            .free_vars(free_vars)
            .metadata(meta)
            .build(ctx)
    }

    /// Cached by function address and guarded by metadata identity; a different metadata
    /// value falls back to [`ProcedureRegistry::make_closure`].
    pub fn make_cached_closure(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        captured: [Value<'gc>; 3],
        meta: Value<'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        let kind = NativeClosureKind::Procedure(f);
        let addr = kind.addr();
        let cached = {
            let sites = self.native_sites.lock();
            sites.get(&addr).filter(|site| site.meta == meta).copied()
        };
        if let Some(site) = cached {
            let free = [site.proc, captured[0], captured[1], captured[2]];
            return Closure::new_native(ctx, site.code_block, &free, kind.is_continuation());
        }
        // Miss: build through the shared slow path, then memoize (first writer wins).
        let closure = self.make_closure(ctx, f, captured, meta);
        let mut sites = self.native_sites.lock();
        sites.entry(addr).or_insert_with(|| CachedNativeSite {
            proc: closure[0].get(),
            code_block: closure.code_block,
            meta,
        });
        closure
    }

    /// Lock-free variant of [`Self::make_cached_closure`] for the reified continuations.
    /// `meta` is only evaluated on the first capture.
    pub fn make_reified_closure<F>(
        &self,
        ctx: MutationContext<'gc>,
        f: NativeFn<'gc>,
        captured: [Value<'gc>; 3],
        oneshot: bool,
        meta: F,
    ) -> Gc<'gc, Closure<'gc>>
    where
        F: FnOnce() -> Value<'gc>,
    {
        let slot = if oneshot {
            &self.reified_1cc_site
        } else {
            &self.reified_cc_site
        };
        if let Some(site) = slot.get() {
            // Same `Procedure` kind as the cached hit path, so not a continuation closure.
            let free = [site.proc, captured[0], captured[1], captured[2]];
            return Closure::new_native(ctx, site.code_block, &free, false);
        }
        let meta = meta();
        let closure = self.make_closure(ctx, f, captured, meta);
        let _ = slot.set(CachedNativeSite {
            proc: closure[0].get(),
            code_block: closure.code_block,
            meta,
        });
        closure
    }

    fn build_native_closure(
        &self,
        ctx: MutationContext<'gc>,
        builder: NativeClosureBuilder<'_, 'gc>,
    ) -> Gc<'gc, Closure<'gc>> {
        let addr = builder.kind.addr();
        let is_cont = builder.kind.is_continuation();

        if builder.cached_static {
            if !builder.free_vars.is_empty() {
                panic!("static native closures cannot capture extra free variables");
            }
            let mut closures = self.static_closures.lock();
            if let Some(&closure) = closures.get(&addr) {
                return closure;
            }
            let proc = self.register_native_proc(ctx, builder.kind).into();
            let code_block =
                CodeBlock::new_native(ctx, CodeArity::variadic(0), is_cont, builder.meta);
            let closure = Closure::new_native(ctx, code_block, &[proc], is_cont);
            closures.insert(addr, closure);
            crate::runtime::profile::maps::note_native_closure(
                Value::from(closure).bits(),
                native_closure_name(ctx, builder.meta),
            );
            return closure;
        }

        if builder.meta != Value::new(false) && !builder.meta.is_alist() {
            panic!("native closures require alist metadata");
        }

        let proc = self.register_native_proc(ctx, builder.kind).into();
        let mut fv = Vec::with_capacity(1);
        fv.push(proc);
        fv.extend(builder.free_vars);

        let code_block = CodeBlock::new_native(ctx, CodeArity::variadic(0), is_cont, builder.meta);
        Closure::new_native(ctx, code_block, &fv, is_cont)
    }

    fn register_native_proc(
        &self,
        ctx: MutationContext<'gc>,
        kind: NativeClosureKind<'gc>,
    ) -> Gc<'gc, NativeProc> {
        match kind {
            NativeClosureKind::Procedure(f) => self.register_procedure(ctx, f),
            NativeClosureKind::Continuation(f) => self.register_continuation(ctx, f),
        }
    }
}

// SAFETY: every map entry is traced; the Monitor lock gives exclusive access.
unsafe impl<'gc> Trace for ProcedureRegistry<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        for proc in self.registered.get_mut().values_mut() {
            visitor.trace(proc);
        }

        for clos in self.static_closures.get_mut().values_mut() {
            visitor.trace(clos);
        }

        for site in self.native_sites.get_mut().values_mut() {
            visitor.trace(&mut site.proc);
            visitor.trace(&mut site.code_block);
            visitor.trace(&mut site.meta);
        }

        for slot in [&mut self.reified_cc_site, &mut self.reified_1cc_site] {
            if let Some(site) = slot.get_mut() {
                visitor.trace(&mut site.proc);
                visitor.trace(&mut site.code_block);
                visitor.trace(&mut site.meta);
            }
        }
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

fn native_closure_name<'gc>(ctx: MutationContext<'gc>, meta: Value<'gc>) -> String {
    if meta.is_pair()
        && let Some(pair) = meta.assq(ctx.intern("name"))
    {
        let value = pair.cdr();
        if value.is::<Symbol>() {
            return value.downcast::<Symbol>().as_str().into_owned();
        }
        if value.is::<Str>() {
            return value.downcast::<Str>().to_string();
        }
    }
    String::from("native")
}

#[unsafe(export_name = "CAPY_PROCEDURES")]
pub static PROCEDURES: LazyLock<Global<RootedProcedureRegistry>> = LazyLock::new(|| {
    Global::new(ProcedureRegistry {
        registered: Monitor::new(HashMap::new()),
        static_closures: Monitor::new(HashMap::new()),
        native_sites: Monitor::new(HashMap::new()),
        reified_cc_site: OnceLock::new(),
        reified_1cc_site: OnceLock::new(),
    })
});
