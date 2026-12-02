use super::*;
use crate::runtime::interp::stack::Slot;

pub enum Return<'gc> {
    Continue(Value<'gc>),
    Err(Value<'gc>),
}

pub type NativeFn<'gc> = extern "C" fn(ctx: MutationContext<'gc>, sfp: Slot<'gc>) -> ReturnCode;

#[repr(C)]
pub struct NativeProc {
    pub proc: Address,
}

fn native_proc_header_word(is_k: bool) -> u64 {
    let class_id = if is_k {
        builtin_class_ids::NATIVE_CONTINUATION
    } else {
        builtin_class_ids::NATIVE_PROCEDURE
    };

    builtin_header_word(class_id)
}

impl NativeProc {
    pub fn new<'gc>(ctx: MutationContext<'gc>, proc: Address, is_k: bool) -> Gc<'gc, Self> {
        ctx.allocate_with(NativeProc { proc }, native_proc_header_word(is_k))
    }
}

unsafe impl ClassTagged for NativeProc {
    const CLASS_IDS: &'static [u32] = &[
        crate::heap::object::builtin_class_ids::NATIVE_PROCEDURE,
        crate::heap::object::builtin_class_ids::NATIVE_CONTINUATION,
    ];
    const TYPE_NAME: &'static str = "native-procedure";
}

unsafe impl Trace for NativeProc {
    unsafe fn trace(&mut self, _vis: &mut Visitor) {}

    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(usize)]
pub enum ReturnCode {
    ReturnOk = 0,
    ReturnErr = 1,
    /// Non-continuable raise from a thunk; the trampoline re-enters the exception handler.
    Raise = 2,
    Continue = 3,
    ResumeTemplate = 4,
    /// One value, written in place at `sfp[2]`: return it to the caller.
    ReturnOne = 5,
    /// The native rewrote its frame into a call: `fp[1]` is the closure, its `ThreadContext::ac`
    /// arguments are in `fp[2..]`, and `ThreadContext::stack.fp` names the frame (the stack may move).
    EnterBody = 6,
}

#[repr(C)]
pub struct NativeReturn<'gc> {
    pub code: ReturnCode,
    pub value: Value<'gc>,
}
