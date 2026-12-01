use super::*;

/// A registry of library instances, keyed by library name.
///
/// A namespace owns one, so libraries imported in different registries are
/// instantiated separately. The process has a single root registry, see
/// [`root_registry`]; the Rust runtime only ever looks things up in that one.
#[repr(C)]
pub struct LibraryRegistry<'gc> {
    /// The registry's name, for display.
    name: Lock<Value<'gc>>,
    instances: Gc<'gc, HashTable<'gc>>,
    /// Placeholder instances for keys that are referenced before their linklet
    /// is instantiated.
    pending: Gc<'gc, HashTable<'gc>>,
    /// Eq-hash table mapping [`Variable`] to `(key . sym)`, recording the library
    /// instance and symbol each registered variable was exported under.
    origins: Gc<'gc, HashTable<'gc>>,
    /// Maps library key to environment, owned by environments.scm.
    envs: Gc<'gc, HashTable<'gc>>,
    /// Maps library key to `(meta . instance)` for libraries that have no environment yet,
    /// owned by environments.scm.
    lazy_envs: Gc<'gc, HashTable<'gc>>,
    /// The in-progress/done load state, owned by library-manager.scm.
    /// `#f` if the registry is sealed (an unknown library is an error), otherwise a
    /// procedure that loads the library of a key.
    resolver: Lock<Value<'gc>>,
}

fn registry_header_word() -> u64 {
    class_header_word(
        ClassId::new(builtin_class_ids::REGISTRY).expect("builtin class id is nonzero"),
    )
}

unsafe impl<'gc> Trace for LibraryRegistry<'gc> {
    // SAFETY: All GC-reachable fields are traced via `visitor`, the caller
    // guarantees the visitor outlives this call.
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        unsafe {
            self.name.trace(visitor);
            self.instances.trace(visitor);
            self.pending.trace(visitor);
            self.origins.trace(visitor);
            self.envs.trace(visitor);
            self.lazy_envs.trace(visitor);
            self.resolver.trace(visitor);
        }
    }

    // SAFETY: The registry holds no weak references, so there is nothing to process.
    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

unsafe impl<'gc> ClassTagged for LibraryRegistry<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::REGISTRY];
    const TYPE_NAME: &'static str = "library-registry";
}

type RootedRegistry = crate::Rootable!(Gc<'_, LibraryRegistry<'_>>);

/// The process-wide root registry. Stored as a [`Global`](crate::heap::Global) root so the
/// collector keeps it and everything reachable from it alive. Set once by
/// [`init_linklets`].
static ROOT_REGISTRY: OnceLock<crate::heap::Global<RootedRegistry>> = OnceLock::new();

/// The root registry: the one the Rust runtime and the main namespace use.
pub fn root_registry<'gc>(ctx: MutationContext<'gc>) -> Gc<'gc, LibraryRegistry<'gc>> {
    *ROOT_REGISTRY
        .get()
        .expect("linklet registry is initialized at runtime startup")
        .fetch(ctx)
}

/// Whether `key` names a boot library, `(boot ...)`.
fn is_boot_key(key: Value<'_>) -> bool {
    key.is_pair()
        && key.car().is::<Symbol>()
        && key.car().downcast::<Symbol>().to_string() == "boot"
}

impl<'gc> LibraryRegistry<'gc> {
    /// The name of every variable cell bound in an instance of this
    /// registry, as `name in (library)`, keyed by the cell's bits. Logs use
    /// it to name the cells they print. It walks every binding, so it is for
    /// diagnostics only.
    pub(crate) fn variable_names(&self) -> std::collections::HashMap<u64, String> {
        let mut names = std::collections::HashMap::new();
        for table in [self.instances, self.pending] {
            for (_, item) in table.iter() {
                if !item.is::<LibraryInstance>() {
                    continue;
                }
                let inst = item.downcast::<LibraryInstance>();
                let library = inst.name.get();
                for (sym, var) in inst.vars.iter() {
                    names
                        .entry(var.bits())
                        .or_insert_with(|| format!("{sym} in {library}"));
                }
            }
        }
        names
    }

    /// Allocates an empty registry. With a `parent`, it starts out with `(#%capy)` and every
    /// `(boot ...)` instance of the parent registered. These are immutable core instances
    /// that every registry shares. `resolver` is `#f` for a sealed registry.
    pub fn new(
        ctx: MutationContext<'gc>,
        name: Value<'gc>,
        parent: Option<Gc<'gc, LibraryRegistry<'gc>>>,
        resolver: Value<'gc>,
    ) -> Gc<'gc, Self> {
        let reg = ctx.allocate_with(
            Self {
                name: Lock::new(name),
                instances: HashTable::new(ctx, HashTableType::Equal, 0, 0.75),
                pending: HashTable::new(ctx, HashTableType::Equal, 0, 0.75),
                origins: HashTable::new(ctx, HashTableType::Eq, 0, 0.75),
                envs: HashTable::new(ctx, HashTableType::Equal, 0, 0.75),
                lazy_envs: HashTable::new(ctx, HashTableType::Equal, 0, 0.75),
                resolver: Lock::new(resolver),
            },
            registry_header_word(),
        );

        if let Some(parent) = parent {
            let capy = ctx.globals().capy_instance();
            registry_register_new(ctx, reg, capy.name(), capy);
            for key in parent.instances.keys().collect::<Vec<_>>() {
                if is_boot_key(key)
                    && let Some(inst) = registry_lookup(ctx, parent, key)
                {
                    registry_register_new(ctx, reg, key, inst);
                }
            }
        }
        reg
    }

    /// The registry's name.
    pub fn name(&self) -> Value<'gc> {
        self.name.get()
    }

    /// Eq-hash table mapping library key to environment.
    pub fn envs(&self) -> Gc<'gc, HashTable<'gc>> {
        self.envs
    }

    /// Table mapping library key to `(meta . instance)` for libraries without an environment yet.
    pub fn lazy_envs(&self) -> Gc<'gc, HashTable<'gc>> {
        self.lazy_envs
    }

    /// The library resolver, `#f` when the registry is sealed.
    pub fn resolver(&self) -> Value<'gc> {
        self.resolver.get()
    }
}

/// The `(key . sym)` a registered variable was exported under, if any.
pub fn variable_origin<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    var: Value<'gc>,
) -> Option<Value<'gc>> {
    reg.origins.get(ctx, var)
}

/// Finds the library instance registered under `key`.
pub fn registry_lookup<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
) -> Option<Gc<'gc, LibraryInstance<'gc>>> {
    reg.instances.get(ctx, key).map(|inst| inst.downcast())
}

/// The registered library instance for `key`, or else the pending placeholder
/// for it, created on first use. The placeholder is empty and its variables are
/// created on demand by [`LibraryInstance::ensure_variable`]. The linklet for `key` takes
/// the placeholder over when it is instantiated.
pub fn registry_ensure_placeholder<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
) -> Gc<'gc, LibraryInstance<'gc>> {
    if let Some(inst) = registry_lookup(ctx, reg, key) {
        return inst;
    }
    if let Some(inst) = reg.pending.get(ctx, key) {
        return inst.downcast();
    }
    let inst = LibraryInstance::new(ctx, key, false);
    reg.pending.put(ctx, key, inst);
    inst
}

/// Removes and returns the pending placeholder for `key`, if there is one.
pub fn registry_take_pending<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
) -> Option<Gc<'gc, LibraryInstance<'gc>>> {
    let inst = reg.pending.get(ctx, key)?;
    reg.pending.remove(ctx, key);
    Some(inst.downcast())
}

/// Whether `inst` is the pending placeholder of its key, not a registered instance.
///
/// The comparison is by identity: another instance with the same name is not the placeholder.
pub fn registry_is_pending<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    inst: Gc<'gc, LibraryInstance<'gc>>,
) -> bool {
    reg.pending
        .get(ctx, inst.name())
        .is_some_and(|pending| Gc::ptr_eq(pending.downcast::<LibraryInstance>(), inst))
}

/// Why [`registry_register`] refused an instance.
pub enum RegisterError {
    /// Another instance is registered under the key already.
    Registered,
    /// A different instance is the pending placeholder of the key: importers hold its variables,
    /// so replacing it would orphan them.
    OtherPlaceholder,
}

/// Registers `inst` as the library instance for `key`.
///
/// A key has one instance, so it is an error when another instance is registered under it
/// already. Registering the same instance again records the variables it gained since, which
/// is what a reload of the library does after running its new body in the instance. The one
/// thing `inst` may replace is its own pending placeholder.
///
/// Every variable of `inst` is also recorded with its origin, see [`variable_origin`].
/// Each variable is recorded once, and its first registration wins.
pub fn registry_register<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
    inst: Gc<'gc, LibraryInstance<'gc>>,
) -> Result<(), RegisterError> {
    if let Some(current) = reg.instances.get(ctx, key)
        && !Gc::ptr_eq(current.downcast::<LibraryInstance>(), inst)
    {
        return Err(RegisterError::Registered);
    }
    if let Some(pending) = reg.pending.get(ctx, key) {
        if !Gc::ptr_eq(pending.downcast::<LibraryInstance>(), inst) {
            return Err(RegisterError::OtherPlaceholder);
        }
        reg.pending.remove(ctx, key);
    }
    reg.instances.put(ctx, key, inst);

    for sym in inst.vars.keys().collect::<Vec<_>>() {
        let Some(var) = inst.vars.get(ctx, sym) else {
            continue;
        };
        if reg.origins.get(ctx, var).is_none() {
            reg.origins.put(ctx, var, Value::cons(ctx, key, sym));
        }
    }
    Ok(())
}

/// [`registry_register`] for a registration that cannot clash: the registry is new, or the key
/// was checked.
pub fn registry_register_new<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
    inst: Gc<'gc, LibraryInstance<'gc>>,
) {
    if registry_register(ctx, reg, key, inst).is_err() {
        panic!("library instance registered twice: {key}");
    }
}

/// The bound variable of the native primitive `sym` in the `(#%capy)` instance. A name that is
/// declared there but not defined yet (a boot file defines it later) is not found.
pub fn capy_variable<'gc>(
    ctx: MutationContext<'gc>,
    sym: Value<'gc>,
) -> Option<Gc<'gc, Variable<'gc>>> {
    ctx.globals()
        .capy_instance()
        .variable(ctx, sym)
        .filter(|var| var.is_bound())
}

/// Parses a space-separated library name such as `"capy syntax"` into the list of
/// symbols `(capy syntax)`.
pub fn library_name<'gc>(ctx: MutationContext<'gc>, name: &str) -> Value<'gc> {
    let mut result = Value::null();
    for part in name.split(' ').rev() {
        result = Value::cons(ctx, Symbol::from_str(ctx, part).into(), result);
    }
    result
}

/// Removes the registry entry for `key`, if present.
pub fn registry_remove<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    key: Value<'gc>,
) {
    reg.instances.remove(ctx, key);
}

/// The keys of every registered library instance, as a list.
pub fn registry_keys<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
) -> Value<'gc> {
    let keys = reg.instances.keys().collect::<Vec<_>>();
    Value::list_from_slice(ctx, keys)
}

/// Builds the slot vector for running `linklet` against the given imports and
/// target. Each import group `i` is resolved in `import_instances[i]`, then
/// every export symbol is ensured in `target`. Placeholders are the pending
/// instances of `reg`.
///
/// The result holds one [`Variable`] per slot, in the order the linklet body
/// expects. On failure the error is returned as a value: the imported symbol
/// that has no variable, or the linklet's name when `import_instances` does not
/// line up with the import groups. Callers should check the arity first.
pub fn instantiate_linklet<'gc>(
    ctx: MutationContext<'gc>,
    reg: Gc<'gc, LibraryRegistry<'gc>>,
    linklet: Gc<'gc, Linklet<'gc>>,
    import_instances: &[Gc<'gc, LibraryInstance<'gc>>],
    target: Gc<'gc, LibraryInstance<'gc>>,
) -> Result<Vec<Value<'gc>>, Value<'gc>> {
    let mut slots = Vec::new();

    let mut groups = linklet.imports;
    let mut index = 0;
    while groups.is_pair() {
        let Some(inst) = import_instances.get(index) else {
            return Err(linklet.name);
        };

        // A placeholder creates the variables its importers ask for. The linklet
        // that defines them fills them in later.
        let placeholder = registry_is_pending(ctx, reg, *inst);
        let mut syms = groups.car().cdr();
        while syms.is_pair() {
            let sym = syms.car();
            let found = if placeholder {
                Some(inst.ensure_variable(ctx, sym))
            } else {
                inst.variable(ctx, sym)
            };
            let Some(var) = found else {
                return Err(sym);
            };
            slots.push(Value::new(var));
            syms = syms.cdr();
        }

        index += 1;
        groups = groups.cdr();
    }

    if index != import_instances.len() {
        return Err(linklet.name);
    }

    let mut exports = linklet.exports;
    while exports.is_pair() {
        let var = target.ensure_variable(ctx, exports.car());
        slots.push(Value::new(var));
        exports = exports.cdr();
    }

    Ok(slots)
}

/// The Scheme value of an effect, see `primitive-effect`.
fn effect_value<'gc>(ctx: MutationContext<'gc>, effect: PrimitiveEffect) -> Value<'gc> {
    match effect {
        PrimitiveEffect::Pure => Symbol::from_str(ctx, "pure").into(),
        PrimitiveEffect::Fresh => Symbol::from_str(ctx, "fresh").into(),
        PrimitiveEffect::ExpanderState => Symbol::from_str(ctx, "expander-state").into(),
        PrimitiveEffect::Mutates(index) => Value::cons(
            ctx,
            Symbol::from_str(ctx, "mutates").into(),
            Value::new(index as i32),
        ),
    }
}

/// The names of the `(#%capy)` variables that were bound when the runtime started: the native
/// procedures, before any boot code assigned a variable.
static NATIVE_PRIMITIVES: OnceLock<Vec<String>> = OnceLock::new();

/// Registers the `(#%capy)` library instance in the root registry, the one the native
/// primitives are defined in.
///
/// Call after all native primitives are installed.
pub fn install_capy_primitive_instance<'gc>(ctx: MutationContext<'gc>) {
    let inst = ctx.globals().capy_instance();
    // Boot files assign some of these variables (`(define (null? x) ...)`), so remember which
    // ones the runtime itself bound, see `native-primitive-names`.
    NATIVE_PRIMITIVES.get_or_init(|| {
        let mut names = inst
            .vars
            .keys()
            .filter(|sym| inst.variable(ctx, *sym).is_some_and(|var| var.is_bound()))
            .map(|sym| sym.to_string())
            .collect::<Vec<_>>();
        names.sort();
        names
    });
    registry_register_new(ctx, root_registry(ctx), inst.name(), inst);
}

/// Creates the root library registry. Called once from
/// [`crate::runtime::init`].
pub fn init_linklets<'gc>(mc: MutationContext<'gc>) {
    let root = LibraryRegistry::new(mc, Value::new(false), None, Value::new(false));
    let _ = ROOT_REGISTRY.set(crate::heap::Global::new(root));
    linklet_ops::register(mc);
}

/// Converts a Scheme list of instances into a vector, reporting the first
/// element that is not an instance.
fn instance_list<'gc>(list: Value<'gc>) -> Result<Vec<Gc<'gc, LibraryInstance<'gc>>>, Value<'gc>> {
    let mut out = Vec::new();
    let mut ls = list;
    while ls.is_pair() {
        let item = ls.car();
        if !item.is::<LibraryInstance>() {
            return Err(item);
        }
        out.push(item.downcast());
        ls = ls.cdr();
    }
    Ok(out)
}

/// Number of `(key sym ...)` import groups in `imports`.
fn import_group_count(imports: Value<'_>) -> usize {
    let mut count = 0;
    let mut ls = imports;
    while ls.is_pair() {
        count += 1;
        ls = ls.cdr();
    }
    count
}

use crate::prelude::*;

#[scheme(path=capy)]
pub mod linklet_ops {
    #[scheme(name = "make-linklet-instance")]
    pub fn make_linklet_instance(
        name: Value<'gc>,
        mutable: Option<Value<'gc>>,
    ) -> Gc<'gc, LibraryInstance<'gc>> {
        let mutable = mutable.is_none_or(|v| v.as_bool());
        LibraryInstance::new(ctx, name, mutable)
    }

    /// An instance that shares the eq table `vars`
    #[scheme(name = "make-linklet-instance/vars")]
    pub fn make_linklet_instance_over_vars(
        name: Value<'gc>,
        vars: Gc<'gc, HashTable<'gc>>,
        mutable: Option<Value<'gc>>,
    ) -> Gc<'gc, LibraryInstance<'gc>> {
        let mutable = mutable.is_none_or(|v| v.as_bool());
        LibraryInstance::over_vars(ctx, name, vars, mutable)
    }

    #[scheme(name = "instance?")]
    pub fn instance_p(value: Value<'gc>) -> bool {
        value.is::<LibraryInstance>()
    }

    #[scheme(name = "instance-mutable?")]
    pub fn instance_mutable(inst: Gc<'gc, LibraryInstance<'gc>>) -> bool {
        inst.is_mutable()
    }

    #[scheme(name = "instance-name")]
    pub fn instance_name(inst: Gc<'gc, LibraryInstance<'gc>>) -> Value<'gc> {
        inst.name()
    }

    #[scheme(name = "instance-variable")]
    pub fn instance_variable(inst: Gc<'gc, LibraryInstance<'gc>>, sym: Value<'gc>) -> Value<'gc> {
        inst.variable(ctx, sym)
            .map(Value::new)
            .unwrap_or(Value::new(false))
    }

    /// Whether `name` is a primitive the compiler can lower. The expander's
    /// name table also lists native procedures (`string-set!`, the wide
    /// bytevector accessors, `make-syntax-transformer`), and emitting a
    /// primitive call for one of those panics with "undefined primitive".
    #[scheme(name = "compiler-primitive?")]
    pub fn compiler_primitive_p(name: Value<'gc>) -> bool {
        name.try_as::<Symbol>().is_some_and(|sym| {
            crate::runtime::prims::def::Primitive::from_name(sym.as_str().as_ref()).is_some()
        })
    }

    #[scheme(name = "instance-ensure-variable!")]
    pub fn instance_ensure_variable(
        inst: Gc<'gc, LibraryInstance<'gc>>,
        sym: Value<'gc>,
    ) -> Gc<'gc, Variable<'gc>> {
        inst.ensure_variable(ctx, sym)
    }

    #[scheme(name = "instance-ref")]
    pub fn instance_ref(
        inst: Gc<'gc, LibraryInstance<'gc>>,
        sym: Value<'gc>,
        default: Option<Value<'gc>>,
    ) -> Value<'gc> {
        match inst.get(ctx, sym) {
            Some(value) => value,
            None => match default {
                Some(default) => default,
                None => call.raise_error("instance-ref", "unbound variable", &[sym]),
            },
        }
    }

    #[scheme(name = "instance-set!")]
    pub fn instance_set(
        inst: Gc<'gc, LibraryInstance<'gc>>,
        sym: Value<'gc>,
        value: Value<'gc>,
    ) -> Value<'gc> {
        inst.set(ctx, sym, value);
        Value::undefined()
    }

    #[scheme(name = "instance-symbols")]
    pub fn instance_symbols(inst: Gc<'gc, LibraryInstance<'gc>>) -> Value<'gc> {
        let syms = inst.vars.keys().collect::<Vec<_>>();
        Value::list_from_slice(ctx, syms)
    }

    #[scheme(name = "make-linklet")]
    pub fn make_linklet(
        name: Value<'gc>,
        imports: Value<'gc>,
        exports: Value<'gc>,
        body: Value<'gc>,
        meta: Value<'gc>,
    ) -> Gc<'gc, Linklet<'gc>> {
        Linklet::new(ctx, name, imports, exports, body, meta)
    }

    #[scheme(name = "make-linklet-directory")]
    pub fn make_linklet_directory(linklets: &'gc [Value<'gc>]) -> Gc<'gc, LinkletDirectory<'gc>> {
        LinkletDirectory::new(ctx, linklets)
    }

    #[scheme(name = "linklet-directory?")]
    pub fn linklet_directory_p(value: Value<'gc>) -> bool {
        value.is::<LinkletDirectory>()
    }

    #[scheme(name = "linklet-directory->list")]
    pub fn linklet_directory_to_list(directory: Gc<'gc, LinkletDirectory<'gc>>) -> Value<'gc> {
        Value::list_from_slice(ctx, directory.linklets.as_slice())
    }

    #[scheme(name = "linklet?")]
    pub fn linklet_p(value: Value<'gc>) -> bool {
        value.is::<Linklet>()
    }

    #[scheme(name = "linklet-name")]
    pub fn linklet_name(linklet: Gc<'gc, Linklet<'gc>>) -> Value<'gc> {
        linklet.name
    }

    #[scheme(name = "linklet-imports")]
    pub fn linklet_imports(linklet: Gc<'gc, Linklet<'gc>>) -> Value<'gc> {
        linklet.imports
    }

    #[scheme(name = "linklet-exports")]
    pub fn linklet_exports(linklet: Gc<'gc, Linklet<'gc>>) -> Value<'gc> {
        linklet.exports
    }

    #[scheme(name = "linklet-body")]
    pub fn linklet_body(linklet: Gc<'gc, Linklet<'gc>>) -> Value<'gc> {
        linklet.body
    }

    #[scheme(name = "linklet-meta")]
    pub fn linklet_meta(linklet: Gc<'gc, Linklet<'gc>>) -> Value<'gc> {
        linklet.meta
    }

    /// Computes the slot variables for `linklet`, as a list. `import-instances`
    /// is a list with one instance per import group, `target` receives the exports.
    /// `reg` is the registry whose pending placeholders may appear among the imports.
    #[scheme(name = "linklet-slots")]
    pub fn linklet_slots(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        linklet: Gc<'gc, Linklet<'gc>>,
        import_instances: Value<'gc>,
        target: Gc<'gc, LibraryInstance<'gc>>,
    ) -> Value<'gc> {
        let instances = match instance_list(import_instances) {
            Ok(instances) => instances,
            Err(bad) => {
                return call.wrong_argument_violation(
                    "linklet-slots",
                    "expected a list of instances",
                    Some(bad),
                    Some(3),
                    4,
                    &[reg.into(), linklet.into(), import_instances, target.into()],
                );
            }
        };

        let groups = import_group_count(linklet.imports);
        if groups != instances.len() {
            return call.raise_error(
                "linklet-slots",
                "import instance count does not match linklet imports",
                &[linklet.name],
            );
        }

        match instantiate_linklet(ctx, reg, linklet, &instances, target) {
            Ok(slots) => Value::list_from_slice(ctx, slots),
            Err(sym) => call.raise_error("linklet-slots", "unbound import", &[sym]),
        }
    }

    /// A new library registry. With a `parent` registry it starts out with `(#%capy)`
    /// and the parent's `(boot ...)` instances. `resolver` is `#f` for a sealed registry,
    /// otherwise a procedure taking a library key that loads the library.
    #[scheme(name = "make-library-registry")]
    pub fn make_library_registry(
        name: Value<'gc>,
        parent: Value<'gc>,
        resolver: Value<'gc>,
    ) -> Value<'gc> {
        let parent = if parent.is_bool() && !parent.as_bool() {
            None
        } else if parent.is::<LibraryRegistry>() {
            Some(parent.downcast::<LibraryRegistry>())
        } else {
            return call.wrong_argument_violation(
                "make-library-registry",
                "expected a library registry or #f",
                Some(parent),
                Some(1),
                3,
                &[name, parent, resolver],
            );
        };
        Value::new(LibraryRegistry::new(ctx, name, parent, resolver))
    }

    #[scheme(name = "library-registry?")]
    pub fn library_registry_p(value: Value<'gc>) -> bool {
        value.is::<LibraryRegistry>()
    }

    /// The process-wide root registry.
    #[scheme(name = "root-library-registry")]
    pub fn root_library_registry() -> Gc<'gc, LibraryRegistry<'gc>> {
        root_registry(ctx)
    }

    #[scheme(name = "registry-name")]
    pub fn registry_name(reg: Gc<'gc, LibraryRegistry<'gc>>) -> Value<'gc> {
        reg.name()
    }

    /// The table mapping library key to environment, owned by environments.scm.
    #[scheme(name = "registry-envs")]
    pub fn registry_envs(reg: Gc<'gc, LibraryRegistry<'gc>>) -> Gc<'gc, HashTable<'gc>> {
        reg.envs()
    }

    /// The table mapping library key to `(meta . instance)` of libraries without an environment.
    #[scheme(name = "registry-lazy-envs")]
    pub fn registry_lazy_envs(reg: Gc<'gc, LibraryRegistry<'gc>>) -> Gc<'gc, HashTable<'gc>> {
        reg.lazy_envs()
    }

    /// The registry's resolver: `#f` when sealed, otherwise a procedure of a library key.
    #[scheme(name = "registry-resolver")]
    pub fn registry_resolver(reg: Gc<'gc, LibraryRegistry<'gc>>) -> Value<'gc> {
        reg.resolver()
    }

    #[scheme(name = "set-registry-resolver!")]
    pub fn set_registry_resolver(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        resolver: Value<'gc>,
    ) -> Value<'gc> {
        barrier::field!(Gc::write(ctx, reg), LibraryRegistry, resolver)
            .unlock()
            .set(resolver);
        Value::undefined()
    }

    #[scheme(name = "library-instance")]
    pub fn library_instance(reg: Gc<'gc, LibraryRegistry<'gc>>, key: Value<'gc>) -> Value<'gc> {
        registry_lookup(ctx, reg, key)
            .map(Value::new)
            .unwrap_or(Value::new(false))
    }

    /// The registered instance for `key`, or its pending placeholder.
    #[scheme(name = "library-instance-or-placeholder")]
    pub fn library_instance_or_placeholder(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        key: Value<'gc>,
    ) -> Gc<'gc, LibraryInstance<'gc>> {
        registry_ensure_placeholder(ctx, reg, key)
    }

    /// Removes the pending placeholder for `key` and returns it, or `#f`.
    #[scheme(name = "take-placeholder-instance!")]
    pub fn take_placeholder_instance(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        key: Value<'gc>,
    ) -> Value<'gc> {
        registry_take_pending(ctx, reg, key)
            .map(Value::new)
            .unwrap_or(Value::new(false))
    }

    #[scheme(name = "register-library-instance!")]
    pub fn scheme_register_library_instance(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        key: Value<'gc>,
        inst: Gc<'gc, LibraryInstance<'gc>>,
    ) -> Value<'gc> {
        match registry_register(ctx, reg, key, inst) {
            Ok(()) => Value::undefined(),
            Err(RegisterError::Registered) => call.raise_error(
                "register-library-instance!",
                "library already registered",
                &[key],
            ),
            Err(RegisterError::OtherPlaceholder) => call.raise_error(
                "register-library-instance!",
                "another instance is the placeholder of the library",
                &[key],
            ),
        }
    }

    #[scheme(name = "unregister-library-instance!")]
    pub fn scheme_unregister_library_instance(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        key: Value<'gc>,
    ) -> Value<'gc> {
        registry_remove(ctx, reg, key);
        Value::undefined()
    }

    /// The `(key . sym)` a variable was registered under, or `#f`.
    #[scheme(name = "variable-origin")]
    pub fn variable_origin_scheme(
        reg: Gc<'gc, LibraryRegistry<'gc>>,
        var: Value<'gc>,
    ) -> Value<'gc> {
        super::variable_origin(ctx, reg, var).unwrap_or(Value::new(false))
    }

    #[scheme(name = "registered-library-keys")]
    pub fn registered_library_keys(reg: Gc<'gc, LibraryRegistry<'gc>>) -> Value<'gc> {
        registry_keys(ctx, reg)
    }

    /// `(primitive-effect name)`: what the shaker of the static linker may assume about the
    /// primitive `name`, see [`PrimitiveEffect`]: `pure`, `fresh`, `(mutates . index)` or
    /// `expander-state`. `#f` when nothing is known about it.
    #[scheme(name = "primitive-effect")]
    pub fn primitive_effect_of(name: Value<'gc>) -> Value<'gc> {
        match name
            .try_as::<Symbol>()
            .and_then(|sym| super::primitive_effect(sym.as_str().as_ref()))
        {
            Some(effect) => effect_value(ctx, effect),
            None => Value::new(false),
        }
    }

    /// `(primitive-effects)`: every primitive with a known effect, as `(name . effect)`.
    #[scheme(name = "primitive-effects")]
    pub fn primitive_effects_list() -> Value<'gc> {
        let entries = super::primitive_effects()
            .map(|(name, effect)| {
                Value::cons(
                    ctx,
                    Symbol::from_str(ctx, name).into(),
                    effect_value(ctx, effect),
                )
            })
            .collect::<Vec<Value<'gc>>>();
        Value::list_from_slice(ctx, entries)
    }

    /// The names of the `(#%capy)` variables that hold a native procedure from the start.
    #[scheme(name = "native-primitive-names")]
    pub fn native_primitive_names() -> Value<'gc> {
        let names = NATIVE_PRIMITIVES.get().map(Vec::as_slice).unwrap_or(&[]);
        let syms = names
            .iter()
            .map(|name| Symbol::from_str(ctx, name).into())
            .collect::<Vec<Value<'gc>>>();
        Value::list_from_slice(ctx, syms)
    }
}
