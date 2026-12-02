//! Mutable Scheme boxes.

use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use crate::{
    heap::{Gc, Trace, cell::Lock, object::builtin_class_ids},
    runtime::MutationContext,
};

use super::{ClassTagged, Value};

#[derive(Trace)]
#[collect(no_drop)]
/// A single-slot mutable container.
pub struct Boxed<'gc> {
    pub val: Lock<Value<'gc>>,
}

impl<'gc> Boxed<'gc> {
    /// Allocates a box containing `val`.
    pub fn new(ctx: MutationContext<'gc>, val: Value<'gc>) -> Gc<'gc, Self> {
        ctx.allocate_with(
            Self {
                val: Lock::new(val),
            },
            builtin_header_word(builtin_class_ids::BOX),
        )
    }

    pub fn get(&self) -> Value<'gc> {
        self.val.get()
    }
}

// SAFETY: `Boxed` is only allocated with the `BOX` class header.
unsafe impl<'gc> ClassTagged for Boxed<'gc> {
    const CLASS_IDS: &'static [u32] = &[crate::heap::object::builtin_class_ids::BOX];
    const TYPE_NAME: &'static str = "box";
}
