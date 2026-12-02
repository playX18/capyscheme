//! Heap objects for continuation marks.

use super::*;
use crate::heap::object::builtin_class_ids;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;

#[repr(C)]
#[derive(Trace)]
pub struct ContinuationMarks<'gc> {
    pub cmarks: Value<'gc>,
}

pub(crate) fn continuation_marks_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::CONTINUATION_MARKS)
}

unsafe impl<'gc> ClassTagged for ContinuationMarks<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CONTINUATION_MARKS];

    const TYPE_NAME: &'static str = "continuation-marks";
}
