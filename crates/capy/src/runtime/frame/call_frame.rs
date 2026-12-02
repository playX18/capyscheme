use core::mem::{align_of, size_of};
use std::ops::{Index, IndexMut};

use crate::bytecode::def::Register;
use crate::heap::Gc;
use crate::runtime::MutationContext;
use crate::runtime::interp::stack::{Ip, Slot};
use crate::runtime::objectmodel::{Closure, CodeBlock, Value, Vector};
use crate::runtime::sabi::Ra;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CallFrameSlot {
    ReturnAddress = 0,
    Callee = 1,
    FirstArgument = 2,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(transparent)]
pub struct CallFrame<'gc>(Slot<'gc>);

impl<'gc> Index<Register> for CallFrame<'gc> {
    type Output = Value<'gc>;

    fn index(&self, index: Register) -> &Self::Output {
        unsafe { &*self.register(index) }
    }
}

impl<'gc> IndexMut<Register> for CallFrame<'gc> {
    fn index_mut(&mut self, index: Register) -> &mut Self::Output {
        unsafe { &mut *self.register(index) }
    }
}

const _: () = {
    assert!(size_of::<CallFrame<'_>>() == size_of::<Slot<'_>>());
    assert!(align_of::<CallFrame<'_>>() == align_of::<Slot<'_>>());
};

impl<'gc> CallFrame<'gc> {
    #[inline(always)]
    pub fn create(slot: Slot<'gc>) -> Self {
        Self(slot)
    }

    #[inline(always)]
    pub fn slot(self) -> Slot<'gc> {
        self.0
    }

    #[inline(always)]
    pub fn add(self, slots: usize) -> Self {
        Self(self.0.wrapping_add(slots))
    }

    #[inline(always)]
    pub fn sub(self, slots: usize) -> Self {
        Self(self.0.wrapping_sub(slots))
    }

    /// The return address in slot 0.
    /// # Safety
    /// `self` is a live frame, whose slot 0 holds a return address.
    #[inline(always)]
    pub unsafe fn return_address(self) -> Ra {
        unsafe { (*self.0).bits() as usize as Ra }
    }

    /// # Safety
    /// `self` is a writable frame, and `ra` a marker from [`crate::runtime::interp::markers`].
    #[inline(always)]
    pub unsafe fn set_return_address(self, ra: Ra) {
        unsafe { *self.0 = Value::from_raw(ra as usize as u64) }
    }

    /// The caller's bytecode return point, in its reserved `r[base-1]` slot (`fp[-1]`).
    /// # Safety
    /// `self` is live and slot 0 is `INTERP_RETURN` or a JIT return address, not a stub marker.
    #[inline(always)]
    pub unsafe fn resume_ip(self) -> Ip {
        unsafe { (*self.0.sub(1)).bits() as usize as Ip }
    }

    /// # Safety
    /// `self` is writable, slot 0 is (or will be) `INTERP_RETURN`, `ip` starts a return point.
    #[inline(always)]
    pub unsafe fn set_resume_ip(self, ip: Ip) {
        unsafe { *self.0.sub(1) = Value::from_raw(ip as usize as u64) }
    }

    /// # Safety
    /// `self` is a live frame.
    #[inline(always)]
    pub unsafe fn callee(self) -> Value<'gc> {
        unsafe { *self.0.add(CallFrameSlot::Callee as usize) }
    }

    /// # Safety
    /// `self` is a writable frame.
    #[inline(always)]
    pub unsafe fn set_callee(self, callee: Value<'gc>) {
        unsafe { *self.0.add(CallFrameSlot::Callee as usize) = callee }
    }

    /// # Safety
    /// `self` is a live frame entered with more than `index` arguments.
    #[inline(always)]
    pub unsafe fn argument(self, index: usize) -> Value<'gc> {
        unsafe { *self.0.add(CallFrameSlot::FirstArgument as usize + index) }
    }

    /// # Safety
    /// `self` is a writable frame with a slot `2 + index`.
    #[inline(always)]
    pub unsafe fn set_argument(self, index: usize, value: Value<'gc>) {
        unsafe { *self.0.add(CallFrameSlot::FirstArgument as usize + index) = value }
    }

    /// Raw pointer to the arguments' first slot: arguments for a call,
    /// values for a return.
    #[inline(always)]
    pub fn arguments_ptr(self) -> *mut Value<'gc> {
        self.0.wrapping_add(CallFrameSlot::FirstArgument as usize)
    }

    #[inline(always)]
    pub fn register(self, index: Register) -> *mut Value<'gc> {
        self.0.wrapping_add(index.0 as usize)
    }

    /// # Safety
    /// `self` is a live frame whose slot 1 holds a live closure.
    #[inline(always)]
    pub unsafe fn code_block(self) -> Gc<'gc, CodeBlock<'gc>> {
        unsafe { Closure::code_block(Closure::from_value(self.callee())) }
    }

    /// Publishes `fp` and `sp` for the collector before calling out of the interpreter.
    /// # Safety
    /// `self` is the running frame.
    #[inline(always)]
    pub unsafe fn park(self, ctx: MutationContext<'gc>) {
        let stack = &ctx.tc().stack;
        stack.fp.set(self.slot());
        stack.sp.set(self.arguments_ptr());
    }

    /// # Safety
    /// `self` is a live frame holding `count` values from slot 2 on.
    #[inline(always)]
    pub unsafe fn exit_value(self, ctx: MutationContext<'gc>, count: usize) -> Value<'gc> {
        unsafe {
            match count {
                0 => Value::undefined(),
                1 => self.argument(0),
                _ => {
                    Vector::from_slice(ctx, std::slice::from_raw_parts(self.arguments_ptr(), count))
                        .into()
                }
            }
        }
    }
}
