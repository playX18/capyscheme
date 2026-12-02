use std::marker::PhantomData;

use crate::heap::{Mutation, Trace};

use super::{EncodedValueDescriptor, Value};

#[derive(Copy, Clone)]
/// Processed as a weak reference by the GC.
pub struct WeakValue<'gc> {
    desc: EncodedValueDescriptor,
    pd: PhantomData<&'gc ()>,
}

impl<'gc> From<Value<'gc>> for WeakValue<'gc> {
    fn from(value: Value<'gc>) -> Self {
        Self {
            desc: value.desc,
            pd: PhantomData,
        }
    }
}

impl<'gc> WeakValue<'gc> {
    pub fn from_value(value: Value<'gc>) -> Self {
        Self {
            desc: value.desc,
            pd: PhantomData,
        }
    }

    pub fn as_value(self) -> Value<'gc> {
        Value {
            desc: self.desc,
            pd: PhantomData,
        }
    }

    pub fn is_broken(&self) -> bool {
        self.as_value().raw_i64() == Value::bwp().raw_i64()
    }

    /// For values escaping to the mutator: applies the weak load barrier. Internal probes
    /// must use [`as_value`](Self::as_value), or the barrier retains every dead entry.
    pub fn get(&self, mc: impl Into<Mutation<'gc>>) -> Value<'gc> {
        let mc = mc.into();
        if !self.as_value().is_cell() {
            return self.as_value();
        }

        unsafe {
            mc.raw_weak_reference_load(self.as_value().desc.ptr());
        }
        self.as_value()
    }
}

// SAFETY: tracing only registers for weak processing; `process_weak_refs` checks
// liveness and replaces dead references with BWP.
unsafe impl<'gc> Trace for WeakValue<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::collection::Visitor) {
        visitor.register_for_weak_processing();
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        unsafe {
            let value = self.as_value();

            if value.is_cell() {
                let ptr = weak_processor.is_live_object(value.desc.ptr());
                if ptr.is_null() {
                    self.desc = Value::bwp().desc;
                } else {
                    self.desc.ptr = ptr.to_address().to_mut_ptr();
                }
            } else {
                self.desc = Value::bwp().desc;
            }
        }
    }
}

impl<'gc> Eq for WeakValue<'gc> {}

impl<'gc> PartialEq for WeakValue<'gc> {
    fn eq(&self, other: &Self) -> bool {
        self.as_value() == other.as_value()
    }
}

impl<'gc> PartialEq<Value<'gc>> for WeakValue<'gc> {
    fn eq(&self, other: &Value<'gc>) -> bool {
        self.as_value() == *other
    }
}
