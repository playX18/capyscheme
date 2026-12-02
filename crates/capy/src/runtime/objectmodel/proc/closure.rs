use super::*;
use crate::heap::Space;

#[repr(C)]
pub struct Closure<'gc> {
    pub code: Address,
    pub code_block: Gc<'gc, CodeBlock<'gc>>,

    pub meta: Lock<Value<'gc>>,
    pub nfree: usize,
    pub free: [Lock<Value<'gc>>; 0],
}

fn closure_header_word(is_cont: bool) -> u64 {
    let class_id = builtin_id(builtin_class_ids::CLOSURE);

    if is_cont {
        class_header_word_with_private_variant_flag(class_id)
    } else {
        class_header_word(class_id)
    }
}

impl<'gc> Index<usize> for Closure<'gc> {
    type Output = Lock<Value<'gc>>;

    fn index(&self, index: usize) -> &Self::Output {
        debug_assert!(
            index < self.nfree,
            "index out of bounds: index={index}, len={nfree}",
            nfree = self.nfree
        );
        // SAFETY: `free` is a flexible array of `nfree` elements and `index < nfree`
        // (debug-asserted above).
        unsafe { self.free.as_ptr().add(index).as_ref_unchecked() }
    }
}

// SAFETY: only in-bounds slots are exposed; callers handle the write barrier.
unsafe impl<'gc> IndexWrite<usize> for Closure<'gc> {}

extern "C" fn trace_closure(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `obj` is a `Closure` with exactly `nfree` trailing elements.
    unsafe {
        let closure = obj.to_address().as_mut_ref::<Closure>();
        visitor.trace(&mut closure.code_block);
        visitor.trace(&mut closure.meta);
        for i in 0..closure.nfree {
            visitor.trace(
                closure
                    .free
                    .as_mut_ptr()
                    .add(i)
                    .as_mut()
                    .expect("pointer in allocated entry range"),
            );
        }
    }
}

extern "C" fn process_weak(_obj: GcObject, _weak_processor: &mut crate::heap::WeakProcessor) {}

extern "C" fn compute_closure_size(obj: GcObject) -> usize {
    // SAFETY: `obj` is a `Closure` allocated with a closure class header.
    unsafe {
        let closure = obj.to_address().as_ref::<Closure>();
        size_of::<Value>() * closure.nfree
    }
}

pub static CLOSURE_HOOKS: AllocationHooks = AllocationHooks {
    alignment: align_of::<Closure>(),
    compute_alignment: None,
    instance_size: size_of::<Closure>(),
    compute_size: Some(compute_closure_size),
    trace: trace_closure,
    weak_proc: process_weak,
    type_name: "procedure",
};

pub type ClosureRef<'gc> = Gc<'gc, Closure<'gc>>;

impl<'gc> Closure<'gc> {
    /// Used by codegen.
    pub const DATA_OFFSET: isize = std::mem::offset_of!(Closure, free) as isize;

    /// Machine entry for a new closure: `interpreter_enter_cp` (bytecode) or `subr_call`
    /// (natives) once the template interpreter is loaded, else the bytecode entry.
    pub fn closure_entry(code_block: Gc<'gc, CodeBlock<'gc>>) -> Address {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        if code_block.is_native() {
            if let Some(addr) = crate::runtime::codegen::template_image::subr_call_if_loaded() {
                return Address::from_ptr(addr);
            }
        } else if let Some(addr) =
            crate::runtime::codegen::template_image::interpreter_enter_if_loaded()
        {
            return Address::from_ptr(addr);
        }
        code_block.entrypoint
    }

    pub fn new(
        ctx: MutationContext<'gc>,
        code_block: Gc<'gc, CodeBlock<'gc>>,
        nfree: usize,
        is_cont: bool,
    ) -> Gc<'gc, Self> {
        Self::new_inner(ctx, code_block, nfree, None, is_cont)
    }

    pub fn new_with_free_vars(
        ctx: MutationContext<'gc>,
        code_block: Gc<'gc, CodeBlock<'gc>>,
        free: &[Value<'gc>],
        is_cont: bool,
    ) -> Gc<'gc, Self> {
        Self::new_inner(ctx, code_block, free.len(), Some(free), is_cont)
    }

    pub fn new_native(
        ctx: MutationContext<'gc>,
        code_block: Gc<'gc, CodeBlock<'gc>>,
        free: &[Value<'gc>],
        is_cont: bool,
    ) -> Gc<'gc, Self> {
        Self::new_with_free_vars(ctx, code_block, free, is_cont)
    }

    fn new_inner(
        ctx: MutationContext<'gc>,
        code_block: Gc<'gc, CodeBlock<'gc>>,
        nfree: usize,
        free: Option<&[Value<'gc>]>,
        is_cont: bool,
    ) -> Gc<'gc, Self> {
        let meta = code_block.metadata.get();

        let size = size_of::<Self>() + size_of::<Value>() * nfree;
        // SAFETY: raw allocation of `Closure` plus its trailing `free` array; all fields are
        // initialized before the Gc handle is returned.
        unsafe {
            let ptr = ctx.allocate_raw(
                size,
                align_of::<Self>(),
                closure_header_word(is_cont),
                Space::Default,
            );
            let this = ptr.to_address().as_mut_ref::<Self>();
            this.code = Self::closure_entry(code_block);
            this.code_block = code_block;

            this.meta = Lock::new(meta);
            this.nfree = nfree;
            for i in 0..nfree {
                let value = free.map_or(Value::undefined(), |free| free[i]);
                this.free.as_mut_ptr().add(i).write(Lock::new(value));
            }
            Gc::from_gc_object(ptr)
        }
    }

    pub fn documentation(&self, ctx: MutationContext<'gc>) -> Option<Value<'gc>> {
        let meta = self.meta.get();
        if !meta.is_pair() {
            return None;
        }
        let doc = meta.assq(Symbol::from_str(ctx, "documentation").into());
        doc.map(|d| d.cdr())
    }

    pub fn source(&self, ctx: MutationContext<'gc>) -> Option<(Value<'gc>, u32, u32)> {
        let meta = self.meta.get();
        if !meta.is_pair() {
            return None;
        }

        let src = meta.assq(Symbol::from_str(ctx, "source").into())?;
        let src = src.cdr();

        if src.is::<Vector>() && src.downcast::<Vector>().len() >= 3 {
            let vec = src.downcast::<Vector>();
            let file = vec[0].get();
            let line = vec[1].get();
            let column = vec[2].get();

            if file.is::<Str>() && line.is_int32() && column.is_int32() {
                return Some((file, line.as_int32() as u32, column.as_int32() as u32));
            }
        } else if src.is_pair() {
            let file = src.assq(Symbol::from_str(ctx, "file").into())?;
            let line = src.assq(Symbol::from_str(ctx, "line").into())?;
            let column = src.assq(Symbol::from_str(ctx, "column").into())?;

            let file = file.cdr();
            let line = line.cdr();
            let column = column.cdr();

            if file.is::<Str>() && line.is_int32() && column.is_int32() {
                return Some((file, line.as_int32() as u32, column.as_int32() as u32));
            }
        }

        None
    }

    pub fn name(&self, ctx: MutationContext<'gc>) -> Option<Value<'gc>> {
        let meta = self.meta.get();
        if !meta.is_pair() {
            return None;
        }
        let name = meta.assq(Symbol::from_str(ctx, "name").into());
        name.map(|n| n.cdr())
    }
}

unsafe impl<'gc> ClassTagged for Closure<'gc> {
    const CLASS_IDS: &'static [u32] = &[crate::heap::object::builtin_class_ids::CLOSURE];

    const TYPE_NAME: &'static str = "procedure";
}

impl<'gc> Closure<'gc> {
    pub fn is_continuation(&self) -> bool {
        heap_header(self).private_variant_flag()
    }

    pub fn is_reified_continuation(&self, _ctx: MutationContext<'gc>) -> bool {
        crate::runtime::vm::control::is_reified_continuation_closure(self)
    }

    /// Winders and marks of a reified continuation, marks boxed as [`ContinuationMarks`].
    pub fn reified_continuation_attachments(
        &self,
        ctx: MutationContext<'gc>,
    ) -> Option<(Value<'gc>, Value<'gc>)> {
        if !self.is_reified_continuation(ctx) {
            return None;
        }
        let winders = self[2].get();
        let raw_marks = self[3].get();
        let cmarks = crate::runtime::vm::control::box_continuation_marks(ctx, raw_marks);
        Some((winders, cmarks))
    }

    pub fn is_foreign(&self) -> bool {
        self.code_block.kind == CodeBlockKind::NativeProc
    }

    pub(crate) fn free_get(clo: Gc<'gc, Self>, index: usize) -> Value<'gc> {
        clo[index].get()
    }

    /// Unchecked store: setting a free variable is not a safepoint and takes no barrier.
    pub(crate) fn free_set(clo: Gc<'gc, Self>, index: usize, value: Value<'gc>) {
        // SAFETY: `clo[index]` is the in-range slot (debug-checked by `Index`).
        unsafe { clo[index].as_ptr().write(value) }
    }

    pub(crate) fn from_value(value: Value<'gc>) -> Gc<'gc, Self> {
        value.downcast::<Self>()
    }

    /// # Safety
    ///
    /// `value` is a closure, or its already-forwarded old copy (fields intact until the pause ends).
    pub(crate) unsafe fn from_value_unchecked(value: Value<'gc>) -> Gc<'gc, Self> {
        unsafe { value.downcast_unchecked::<Self>() }
    }

    pub(crate) fn code_block(clo: Gc<'gc, Self>) -> Gc<'gc, CodeBlock<'gc>> {
        clo.code_block
    }
}
