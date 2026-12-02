//! Heap objects for the I/O layer.

use super::*;
use crate::heap::object::builtin_class_ids;
use crate::heap::{Visitor, WeakProcessor};
use std::sync::Arc;

#[repr(C)]
pub struct Poller {
    pub(crate) inner: Arc<polling::Poller>,
}

unsafe impl ClassTagged for Poller {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::POLLER];
    const TYPE_NAME: &'static str = "poller";
}

unsafe impl Trace for Poller {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        let _ = visitor;
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut WeakProcessor) {
        let _ = weak_processor;
    }
}
