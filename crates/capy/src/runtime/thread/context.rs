use super::*;

/// Machine-level thread context. Lives in the [`VirtualThread`](crate::heap::sync::thread::VirtualThread)
/// header so the `TC` register reaches every field at a constant offset, see [`sabi`](crate::runtime::sabi).
#[repr(C)]
pub struct ThreadContext<'gc> {
    pub(crate) stack: StackState<'gc>,
    /// Overflow limit, null forces the slow path. Atomic because other threads null it
    /// to request a yieldpoint; every other field is owner-only.
    pub(crate) esp: AtomicPtr<Value<'gc>>,
    pub(crate) real_esp: Cell<Slot<'gc>>,
    pub(crate) ac: Cell<u64>,
    pub(crate) rv: Cell<Value<'gc>>,
    pub(crate) cp: Cell<Value<'gc>>,
    pub(crate) ip: Cell<Ip>,
    pub(crate) exit_value: Cell<Value<'gc>>,
    /// Stub table for code that calls stubs instead of patching, null until the generated image is installed.
    pub(crate) stubs: *const (),
    /// The [`LAZY_EPOCH`](crate::runtime::codegen::opt::deopt::lazy::LAZY_EPOCH) this stack
    /// was last patched at. A stack behind it is patched before it runs again.
    pub(crate) lazy_epoch: Cell<u64>,
}

impl<'gc> ThreadContext<'gc> {
    pub(crate) fn new() -> Self {
        Self {
            stack: StackState::new(),
            esp: AtomicPtr::new(std::ptr::null_mut()),
            real_esp: Cell::new(std::ptr::null_mut()),
            ac: Cell::new(0),
            rv: Cell::new(Value::undefined()),
            cp: Cell::new(Value::undefined()),
            ip: Cell::new(std::ptr::null()),
            exit_value: Cell::new(Value::undefined()),
            stubs: std::ptr::null(),
            lazy_epoch: Cell::new(0),
        }
    }
}

// SAFETY: ThreadContext holds GC roots (the Scheme stack, rv/cp/exit_value).
// All traced fields are exclusively owned by this mutator thread during GC stop-the-world.
unsafe impl Trace for ThreadContext<'_> {
    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}

    unsafe fn trace(&mut self, visitor: &mut crate::heap::collection::Visitor) {
        // SAFETY: the mutator is stopped, so frames below the top are parked at return
        // points and the top one at a safepoint (compiled: at a poll with `sp = fp + 1`, see `Deferred::Poll`).
        unsafe {
            crate::runtime::interp::stack::trace_stack(&mut self.stack, visitor);
        }
        // Optimized code publishes the machine `RV` register here, not always a value:
        // never hand the collector a raw word, clear it instead.
        trace_root_guarded("ThreadContext.rv", self.rv.get_mut(), visitor);
        trace_root_guarded("ThreadContext.cp", self.cp.get_mut(), visitor);
        trace_root_guarded(
            "ThreadContext.exit_value",
            self.exit_value.get_mut(),
            visitor,
        );
    }
}
