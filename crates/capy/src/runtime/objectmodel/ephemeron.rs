use crate::heap::object::builtin_class_ids;
use crate::heap::{Visitor, WeakProcessor};
use crate::prelude::*;
#[repr(C)]
pub struct Ephemeron<'gc> {
    pub(crate) key: Value<'gc>,
    pub(crate) value: Value<'gc>,
}

unsafe impl<'gc> Trace for Ephemeron<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        visitor.register_for_weak_processing();
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut WeakProcessor) {
        unsafe {
            if self.key.is_cell() {
                let obj = self.key.as_cell_raw();
                let new_ptr = weak_processor.is_live_object(obj);

                if new_ptr.is_null() {
                    self.key = Value::new(false);
                    self.value = Value::new(false);
                } else {
                    self.key = Value {
                        desc: EncodedValueDescriptor {
                            ptr: new_ptr.to_address().to_mut_ptr(),
                        },
                        pd: Default::default(),
                    };
                    weak_processor.visitor().trace(&mut self.value);
                }
            } else {
                weak_processor.visitor().trace(&mut self.value);
            }
        }
    }
}

unsafe impl<'gc> ClassTagged for Ephemeron<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::EPHEMERON];
    const TYPE_NAME: &'static str = "#<ephemeron>";
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::Scheme;
    use crate::runtime::objectmodel::class::builtin::{builtin_header_word, builtin_id};

    #[test]
    fn ephemeron_allocates_with_class_only_header() {
        Scheme::new_uninit().enter(|ctx| {
            let ephemeron = ctx.allocate_with(
                Ephemeron {
                    key: Value::null(),
                    value: Value::undefined(),
                },
                builtin_header_word(builtin_class_ids::EPHEMERON),
            );

            assert_eq!(
                ephemeron.as_gc_object().header().class_id(),
                builtin_id(builtin_class_ids::EPHEMERON)
            );
        });
    }
}
