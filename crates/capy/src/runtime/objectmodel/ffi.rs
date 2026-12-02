//! Heap objects for the foreign-function interface: wrapped pointers and
//! prepared libffi call interfaces.

use super::*;
use crate::heap::mmtk::util::Address;
use crate::heap::object::builtin_class_ids;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;

/// A wrapped C pointer: guards against accidental UB without forbidding unsafe use.
/// For GC-managed memory, `owner` keeps that object alive with the pointer;
/// otherwise it is `#f`.
#[repr(C)]
pub struct Pointer<'gc> {
    pub(crate) value: Address,
    pub(crate) owner: Value<'gc>,
}

// SAFETY: `Send` lets pointers be queued for finalization. The queue only stores the
// `ObjectReference`; only the collector, tracing `owner`, touches it from another thread.
unsafe impl Send for Pointer<'_> {}

pub fn pointer_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::POINTER)
}

unsafe impl<'gc> Trace for Pointer<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        visitor.trace(&mut self.owner);
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

impl<'gc> Pointer<'gc> {
    pub fn new(value: *mut std::ffi::c_void) -> Self {
        Self::with_owner(value, Value::new(false))
    }

    pub fn with_owner(value: *mut std::ffi::c_void, owner: Value<'gc>) -> Self {
        Self {
            value: Address::from_ptr(value as *mut u8),
            owner,
        }
    }

    pub fn value(&self) -> *mut std::ffi::c_void {
        self.value.to_mut_ptr()
    }
}

unsafe impl<'gc> ClassTagged for Pointer<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::POINTER];
    const TYPE_NAME: &'static str = "pointer";
}

pub struct Cif<'gc> {
    pub(crate) cif: libffi::middle::Cif,
    pub(crate) nargs: u32,
    pub(crate) variadic: bool,
    /// Whether the call can block (`epoll`, `poll`, `read`, ...). A blocking call yields
    /// to native first and uses the slower calling convention.
    pub(crate) blocking: bool,
    pub(crate) args: Value<'gc>,
    pub(crate) return_type: Value<'gc>,
}

unsafe impl<'gc> ClassTagged for Cif<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CIF];
    const TYPE_NAME: &'static str = "cif";
}

unsafe impl<'gc> Trace for Cif<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        visitor.trace(&mut self.args);
        visitor.trace(&mut self.return_type);
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}
