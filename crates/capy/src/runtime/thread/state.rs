use super::*;

pub struct SchemeState<'gc> {
    pub(crate) dynamic_state: DynamicState<'gc>,
    pub(crate) engine: Engine,
    /// Nest depth of Scheme activations via [`crate::runtime::sni`] or `call_scheme` (`#[scheme]`
    /// leaves do not count). While nested, GC may run at compiled yieldpoints, so outer native
    /// locals must be rooted in local frames.
    pub(crate) nest_level: AtomicUsize,
    pub(crate) thread_object: Gc<'gc, ThreadObject<'gc>>,
    pub(crate) accumulator: Cell<Value<'gc>>,
    pub(crate) current_marks: Cell<Value<'gc>>,
    pub(crate) winders: Cell<Value<'gc>>,
    /// Active `setjmp` buffer for exiting CPSed code back to Rust, null when not in Scheme entry.
    pub(crate) exit_jmp: Cell<*mut crate::runtime::vm::setjmp::JmpBuf>,
    pub(crate) exit_code: Cell<ReturnCode>,
    pub(crate) exit_value: Cell<Value<'gc>>,
    /// `(condition . frames)` of the last condition an instruction raised; calling the
    /// handler replaces those frames.
    pub(crate) raised: Cell<Value<'gc>>,
    pub(crate) stats: ThreadStats,
    /// Precise relocatable roots for Values held across `call_in_native`.
    pub(crate) root_stack: crate::runtime::root::RootStack<'gc>,
}

// SAFETY: all traced fields are owned by this mutator thread during stop-the-world.
// The Scheme stack lives in `ThreadContext`, traced separately.
unsafe impl Trace for SchemeState<'_> {
    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}

    unsafe fn trace(&mut self, visitor: &mut crate::heap::collection::Visitor) {
        visitor.trace(&mut self.dynamic_state);

        visitor.trace(&mut self.root_stack);
        visitor.trace(&mut self.thread_object);
        trace_root_guarded(
            "SchemeState.accumulator",
            self.accumulator.get_mut(),
            visitor,
        );
        trace_root_guarded(
            "SchemeState.current_marks",
            self.current_marks.get_mut(),
            visitor,
        );
        trace_root_guarded("SchemeState.winders", self.winders.get_mut(), visitor);
        trace_root_guarded("SchemeState.exit_value", self.exit_value.get_mut(), visitor);
        trace_root_guarded("SchemeState.raised", self.raised.get_mut(), visitor);
    }
}

impl<'gc> SchemeState<'gc> {
    pub fn new(mc: Mutation<'gc>, thread_object: Gc<'gc, ThreadObject<'gc>>) -> Self {
        Self::with_dynamic_state(thread_object, DynamicState::new(MutationContext::from(mc)))
    }

    /// The caller restores the spawner's dynamic state into the pooled one.
    pub(crate) fn with_dynamic_state(
        thread_object: Gc<'gc, ThreadObject<'gc>>,
        dynamic_state: DynamicState<'gc>,
    ) -> Self {
        #[allow(unused_mut)]
        let mut engine = Engine::from_flags_or_default();
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        if engine == Engine::Template {
            // Load the image before any closure is created, since closures carry its
            // `interpreter_enter` as machine entry. Falls back to the Rust interpreter.
            if crate::runtime::codegen::template_image::ensure_loaded().is_none() {
                engine = Engine::Rust;
            }
        }
        Self {
            dynamic_state,
            engine,
            nest_level: AtomicUsize::new(0),
            thread_object,
            accumulator: Cell::new(Value::new(false)),
            current_marks: Cell::new(Value::null()),
            winders: Cell::new(Value::null()),
            exit_jmp: Cell::new(std::ptr::null_mut()),
            exit_code: Cell::new(ReturnCode::ReturnOk),
            exit_value: Cell::new(Value::undefined()),
            raised: Cell::new(Value::new(false)),
            stats: ThreadStats::new(),
            root_stack: crate::runtime::root::RootStack::new(),
        }
    }

    pub fn current_marks(&self) -> Value<'gc> {
        self.current_marks.get()
    }

    /// # Safety
    /// Arbitrary marks may violate invariants the runtime expects, for example in exception handlers.
    pub unsafe fn set_current_marks(&self, marks: Value<'gc>) {
        self.current_marks.set(marks);
    }
}
