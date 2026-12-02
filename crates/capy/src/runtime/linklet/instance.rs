use super::*;

/// A single instance of a [Linklet].
#[repr(C)]
pub struct LibraryInstance<'gc> {
    /// The instance's name as a list of symbols, or `#f` if unnamed.
    pub name: Lock<Value<'gc>>,
    /// Eq-hash table of symbol -> [`Variable`] bindings.
    pub vars: Gc<'gc, HashTable<'gc>>,
    /// Whether variables may be added after the instance is created.
    pub mutable: Cell<bool>,
}

fn instance_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::INSTANCE)
}

unsafe impl<'gc> Trace for LibraryInstance<'gc> {
    // SAFETY: every GC-reachable field is traced.
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        unsafe {
            self.name.trace(visitor);
            self.vars.trace(visitor);
        }
    }

    // SAFETY: Instances hold no weak references, so there is nothing to process.
    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

unsafe impl<'gc> ClassTagged for LibraryInstance<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::INSTANCE];
    const TYPE_NAME: &'static str = "instance";
}

impl<'gc> LibraryInstance<'gc> {
    pub fn new(ctx: MutationContext<'gc>, name: Value<'gc>, mutable: bool) -> Gc<'gc, Self> {
        ctx.allocate_with(
            Self {
                name: Lock::new(name),
                vars: HashTable::new(ctx, HashTableType::Eq, 0, 0.75),
                mutable: Cell::new(mutable),
            },
            instance_header_word(),
        )
    }

    pub fn name(&self) -> Value<'gc> {
        self.name.get()
    }

    pub fn is_mutable(&self) -> bool {
        self.mutable.get()
    }

    pub fn over_vars(
        ctx: MutationContext<'gc>,
        name: Value<'gc>,
        vars: Gc<'gc, HashTable<'gc>>,
        mutable: bool,
    ) -> Gc<'gc, Self> {
        ctx.allocate_with(
            Self {
                name: Lock::new(name),
                vars,
                mutable: Cell::new(mutable),
            },
            instance_header_word(),
        )
    }

    /// Returns the variable bound to `sym` in this instance, if it has one.
    pub fn variable(
        &self,
        ctx: MutationContext<'gc>,
        sym: Value<'gc>,
    ) -> Option<Gc<'gc, Variable<'gc>>> {
        self.vars.get(ctx, sym).map(|var| var.downcast())
    }

    /// The variable for `sym`, created unbound if missing.
    pub fn ensure_variable(
        &self,
        ctx: MutationContext<'gc>,
        sym: Value<'gc>,
    ) -> Gc<'gc, Variable<'gc>> {
        if let Some(var) = self.variable(ctx, sym) {
            return var;
        }

        let var = Variable::new(ctx, Value::undefined());
        self.vars.put(ctx, sym, var);
        var
    }

    /// The value of `sym`, or `None` if it has no variable or is unbound.
    pub fn get(&self, ctx: MutationContext<'gc>, sym: Value<'gc>) -> Option<Value<'gc>> {
        self.variable(ctx, sym)
            .filter(|var| var.is_bound())
            .map(|var| var.get())
    }

    pub fn set(&self, ctx: MutationContext<'gc>, sym: Value<'gc>, value: Value<'gc>) {
        let var = self.ensure_variable(ctx, sym);
        var.set(ctx, value);
    }

    pub fn define(
        &self,
        ctx: MutationContext<'gc>,
        sym: Value<'gc>,
        value: Value<'gc>,
    ) -> Gc<'gc, Variable<'gc>> {
        let var = self.ensure_variable(ctx, sym);
        var.set(ctx, value);
        var
    }

    pub fn define_rs(
        &self,
        ctx: MutationContext<'gc>,
        name: impl AsRef<str>,
        value: impl IntoValue<'gc>,
    ) -> Gc<'gc, Variable<'gc>> {
        let sym = Symbol::from_str(ctx, name.as_ref());
        let value = value.into_value(ctx);
        self.define(ctx, sym.into(), value)
    }
}
