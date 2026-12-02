//! Shared closure environment records (`EnvRecord`).

use crate::heap::Space;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use std::ops::Index;

use crate::IndexWrite;
use crate::heap::object::{AllocationHooks, GcObject, builtin_class_ids};
use crate::heap::{Gc, cell::Lock, collection::Visitor};
use crate::runtime::MutationContext;
use crate::runtime::objectmodel::{ClassTagged, Value};

#[repr(C)]
pub struct EnvRecord<'gc> {
    pub length: usize,
    pub slots: [Lock<Value<'gc>>; 0],
}

extern "C" fn trace_env_record(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: the GC passes an `EnvRecord` with `length` trailing slots.
    unsafe {
        let record = obj.to_address().as_mut_ref::<EnvRecord>();
        for i in 0..record.length {
            visitor.trace(
                record
                    .slots
                    .as_mut_ptr()
                    .add(i)
                    .as_mut()
                    .expect("pointer in allocated entry range"),
            );
        }
    }
}

extern "C" fn process_weak(_obj: GcObject, _weak_processor: &mut crate::heap::WeakProcessor) {}

extern "C" fn compute_env_record_size(obj: GcObject) -> usize {
    // SAFETY: `obj` is a valid `EnvRecord` allocated by the GC with an
    // env-record class header.
    unsafe {
        let record = obj.to_address().as_ref::<EnvRecord>();
        size_of::<Value>() * record.length
    }
}

pub static ENV_RECORD_HOOKS: AllocationHooks = AllocationHooks {
    alignment: align_of::<EnvRecord>(),
    compute_alignment: None,
    instance_size: size_of::<EnvRecord>(),
    compute_size: Some(compute_env_record_size),
    trace: trace_env_record,
    weak_proc: process_weak,
    type_name: "env-record",
};

impl<'gc> EnvRecord<'gc> {
    /// Offset of the slot array from the start of the struct. Used for codegen.
    pub const DATA_OFFSET: isize = std::mem::offset_of!(EnvRecord, slots) as isize;

    /// Allocate an env record of `length` slots, each undefined.
    pub fn new_undefined(ctx: MutationContext<'gc>, length: usize) -> Gc<'gc, Self> {
        let slots: smallvec::SmallVec<[Value<'gc>; 16]> =
            smallvec::smallvec![Value::undefined(); length];
        Self::new(ctx, &slots)
    }

    /// `length` is written first, so the GC never traces with an uninitialized length.
    pub fn new(ctx: MutationContext<'gc>, slots: &[Value<'gc>]) -> Gc<'gc, Self> {
        let length = slots.len();
        let size = size_of::<Self>() + std::mem::size_of_val(slots);
        // SAFETY: raw GC allocation of the record and trailing slots; all initialized before return.
        unsafe {
            let ptr = ctx.allocate_raw(
                size,
                align_of::<Self>(),
                builtin_header_word(builtin_class_ids::ENV_RECORD),
                Space::Default,
            );
            let this = ptr.to_address().as_mut_ref::<Self>();
            this.length = length;
            for (i, &slot) in slots.iter().enumerate() {
                this.slots.as_mut_ptr().add(i).write(Lock::new(slot));
            }
            Gc::from_gc_object(ptr)
        }
    }

    /// The env record behind an env-record value, debug-checked.
    pub(crate) fn from_value(env: Value<'gc>) -> Gc<'gc, Self> {
        env.downcast::<Self>()
    }

    /// Slot `index` of `record`, for interpreter slot traffic.
    pub(crate) fn slot_get(record: Gc<'gc, Self>, index: usize) -> Value<'gc> {
        record[index].get()
    }

    pub(crate) fn slot_set(record: Gc<'gc, Self>, index: usize, value: Value<'gc>) {
        // SAFETY: `record[index]` is bounds debug-checked; `as_ptr` only re-exposes the slot.
        // for the store.
        unsafe { record[index].as_ptr().write(value) }
    }
}

impl<'gc> Index<usize> for EnvRecord<'gc> {
    type Output = Lock<Value<'gc>>;

    fn index(&self, index: usize) -> &Self::Output {
        debug_assert!(
            index < self.length,
            "index out of bounds: index={index}, len={length}",
            length = self.length
        );
        // SAFETY: `slots` is a flexible array member allocated with `length`
        // elements, the debug_assert above ensures `index < length`.
        unsafe { self.slots.as_ptr().add(index).as_ref_unchecked() }
    }
}

// SAFETY: EnvRecord's Index impl already validates bounds. IndexWrite just
// permits mutable access to the same in-bounds slots. The GC write barrier is
// handled at the call site.
unsafe impl<'gc> IndexWrite<usize> for EnvRecord<'gc> {}

// SAFETY: EnvRecord stores its class ID in the heap header selected at
// construction time.
unsafe impl<'gc> ClassTagged for EnvRecord<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::ENV_RECORD];

    const TYPE_NAME: &'static str = "env-record";
}
