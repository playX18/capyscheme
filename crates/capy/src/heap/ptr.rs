use crate::heap::{
    Weak,
    barrier::{Unlock, Write},
    mutator::Mutation,
    object::GcObject,
    traits::Trace,
};
use mmtk::{
    util::{Address, ObjectReference},
    vm::slot::Slot,
};
use std::{
    borrow::Borrow,
    cell::Cell,
    fmt,
    hash::Hash,
    marker::PhantomData,
    mem::MaybeUninit,
    num::NonZeroU32,
    ops::{Deref, Index},
    ptr::NonNull,
};

pub(crate) type Invariant<'a> = PhantomData<Cell<&'a ()>>;

#[repr(transparent)]
#[derive()]
pub struct Gc<'gc, T: 'gc> {
    ptr: NonNull<T>,
    pd: Invariant<'gc>,
}

// SAFETY: a `Gc` is a pointer into the collected heap, which is shared by every mutator thread.
// The pointee decides whether sharing is sound, hence the `T: Send` / `T: Sync` bounds, and the
// collector (not the pointer) controls its lifetime.
unsafe impl<'gc, T: Send> Send for Gc<'gc, T> {}
unsafe impl<'gc, T: Sync> Sync for Gc<'gc, T> {}

impl<'gc, T> Copy for Gc<'gc, T> {}
impl<'gc, T> Clone for Gc<'gc, T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'gc, T: PartialEq> PartialEq for Gc<'gc, T> {
    fn eq(&self, other: &Self) -> bool {
        **self == **other
    }
}

impl<'gc, T: Eq> Eq for Gc<'gc, T> {}

impl<'gc, T: PartialOrd> PartialOrd for Gc<'gc, T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        (**self).partial_cmp(&**other)
    }
}

impl<'gc, T: Ord> Ord for Gc<'gc, T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        (**self).cmp(&**other)
    }
}

impl<'gc, T> Deref for Gc<'gc, T> {
    type Target = T;
    fn deref(&self) -> &Self::Target {
        unsafe { self.ptr.as_ref() }
    }
}

impl<'gc, T: Hash> Hash for Gc<'gc, T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        (**self).hash(state);
    }
}

impl<'gc, T: fmt::Debug> fmt::Debug for Gc<'gc, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        (**self).fmt(f)
    }
}

impl<'gc, T: fmt::Display> fmt::Display for Gc<'gc, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        (**self).fmt(f)
    }
}

impl<'gc, T> fmt::Pointer for Gc<'gc, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        <NonNull<T> as fmt::Pointer>::fmt(&self.ptr, f)
    }
}

impl<'gc, T: fmt::LowerHex> fmt::LowerHex for Gc<'gc, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        (**self).fmt(f)
    }
}

impl<'gc, T: fmt::UpperHex> fmt::UpperHex for Gc<'gc, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        (**self).fmt(f)
    }
}

impl<'gc, T> Gc<'gc, T> {
    /// # Safety
    /// `ptr` must be valid and from the GC heap.
    /// Panics if `ptr` is null.
    pub unsafe fn from_ptr(ptr: *const T) -> Self {
        Self {
            ptr: NonNull::new(ptr as _).expect("invariant holds"),
            pd: PhantomData,
        }
    }

    /// Creates a `Gc` from a `GcObject`.
    /// # Safety
    /// `obj` must be non-null and point to a valid `T` in the GC heap.
    pub unsafe fn from_gc_object(obj: GcObject) -> Self {
        Self {
            ptr: unsafe { NonNull::new(obj.to_address().to_mut_ptr()).unwrap_unchecked() },
            pd: PhantomData,
        }
    }

    pub fn as_gc_object(self) -> GcObject {
        GcObject::from(self.to_object_reference())
    }

    pub fn as_ptr(self) -> *const T {
        self.ptr.as_ptr()
    }

    pub fn ptr_eq(this: Self, other: Self) -> bool {
        this.as_ptr() == other.as_ptr()
    }

    /// Address-based hashcode that stays the same when the GC moves the object.
    pub fn ptr_hash(this: Self) -> u64 {
        this.as_gc_object().hashcode()
    }

    pub fn to_object_reference(self) -> ObjectReference {
        unsafe { ObjectReference::from_raw_address_unchecked(Address::from_ptr(self.ptr.as_ptr())) }
    }

    /// # Safety
    /// `object_reference` must point to a valid `T` in the GC heap.
    pub unsafe fn from_object_reference(object_reference: ObjectReference) -> Self {
        unsafe {
            Self {
                ptr: NonNull::new_unchecked(object_reference.to_raw_address().as_mut_ref()),
                pd: PhantomData,
            }
        }
    }

    /// Downgrade strong `Gc` pointer into `Weak` pointer. `Weak` pointers
    /// are cleared by GC if no more references exist to the object.
    pub fn downgrade(this: Self) -> Weak<'gc, T> {
        Weak {
            ptr: Some(this.ptr),
            pd: PhantomData,
        }
    }

    /// Triggers a write barrier and returns a [`Write`] permitting mutation. The barrier must
    /// precede the write: ConcurrentImmix's SATB barrier snapshots the current fields, so a
    /// late one loses the overwritten value and a reachable object can be freed.
    pub fn write(mc: impl Into<Mutation<'gc>>, this: Self) -> &'gc Write<T> {
        let mc = mc.into();
        unsafe {
            mc.raw_object_reference_write(
                this.as_gc_object(),
                ObjectSlot::from_address(Address::ZERO),
                GcObject::NULL,
            );
            Write::assume(this.as_gc_ref())
        }
    }

    pub fn compress(mc: impl Into<Mutation<'gc>>, this: Self) -> NarrowGc<'gc, T> {
        let mc = mc.into();
        let thread = mc.thread();
        let addr = (this.to_object_reference().to_raw_address() - thread.heap_base().as_usize())
            >> thread.heap_shift() as usize;
        unsafe { NarrowGc::from_compressed_ptr(addr as u32) }
    }

    pub fn as_gc_ref(self) -> &'gc T {
        unsafe { self.ptr.as_ref() }
    }
}

impl<'gc, T: Unlock + 'gc> Gc<'gc, T> {
    pub fn unlock(self, mc: impl Into<Mutation<'gc>>) -> &'gc T::Unlocked {
        Gc::write(mc, self);
        unsafe { self.ptr.as_ref().unlock_unchecked() }
    }
}

impl<'gc, U, T> AsRef<U> for Gc<'gc, T>
where
    T: AsRef<U>,
{
    fn as_ref(&self) -> &U {
        (**self).as_ref()
    }
}

impl<'gc, T: Trace> Gc<'gc, MaybeUninit<T>> {
    /// # Safety
    /// Same requirements as [`MaybeUninit::assume_init`].
    pub unsafe fn assume_init(self) -> Gc<'gc, T> {
        Gc {
            ptr: self.ptr.cast(),
            pd: PhantomData,
        }
    }

    pub fn as_mut_ptr(self) -> *mut T {
        self.ptr.as_ptr() as *mut T
    }
}

pub struct NarrowGc<'gc, T> {
    inv: PhantomData<&'gc T>,
    ptr: NonZeroU32,
}

impl<'gc, T> NarrowGc<'gc, T> {
    pub const fn as_compressed_ptr(self) -> u32 {
        self.ptr.get()
    }

    /// # Safety
    /// `ptr` must be a non-zero compressed pointer for the active heap configuration that
    /// decompresses to a valid `T`.
    pub unsafe fn from_compressed_ptr(ptr: u32) -> Self {
        Self {
            inv: PhantomData,
            ptr: NonZeroU32::new(ptr).expect("compressed pointer must be non-zero"),
        }
    }

    #[inline(always)]
    pub fn decompress(self, mc: impl Into<Mutation<'gc>>) -> Gc<'gc, T> {
        let mc = mc.into();
        unsafe {
            let thread = mc.thread();

            let addr = thread.heap_base() + ((self.ptr.get() as usize) << thread.heap_shift());

            Gc::from_object_reference(ObjectReference::from_raw_address_unchecked(addr))
        }
    }

    #[inline(always)]
    pub fn write(mc: impl Into<Mutation<'gc>>, this: Self) -> &'gc Write<T> {
        let mc = mc.into();
        let gc = this.decompress(mc);
        Gc::write(mc, gc)
    }
}

impl<'gc, T, C: Borrow<Mutation<'gc>>> Index<C> for NarrowGc<'gc, T> {
    type Output = T;
    #[inline(always)]
    fn index(&self, index: C) -> &Self::Output {
        let mc = index.borrow();
        unsafe {
            let thread = mc.thread();
            let addr = thread.heap_base() + ((self.ptr.get() as usize) << thread.heap_shift());

            addr.as_ref()
        }
    }
}

impl<'gc, T> std::fmt::Pointer for NarrowGc<'gc, T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "0x{:x}", self.ptr.get())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(transparent)]
pub struct ObjectSlot {
    pub addr: Address,
}

impl<'gc, T> From<&mut Gc<'gc, T>> for ObjectSlot {
    fn from(gc: &mut Gc<'gc, T>) -> Self {
        Self::from_address(Address::from_ref(gc))
    }
}

impl<'gc, T> From<&mut NarrowGc<'gc, T>> for ObjectSlot {
    fn from(narrow_gc: &mut NarrowGc<'gc, T>) -> Self {
        Self::from_address(unsafe {
            Address::from_usize(narrow_gc as *mut NarrowGc<_> as usize | 1)
        })
    }
}

impl ObjectSlot {
    pub const fn from_address(addr: Address) -> Self {
        Self { addr }
    }

    pub const LOG_BYTES_IN_SLOT: usize = 3;
    pub const BYTES_IN_SLOT: usize = 1 << Self::LOG_BYTES_IN_SLOT;

    pub const MASK: usize = 1usize << (usize::BITS - 1);

    pub const fn is_compressed(&self) -> bool {
        self.addr.as_usize() & 1 == 1
    }

    pub const fn untagged_address(&self) -> Address {
        unsafe { Address::from_usize(self.addr.as_usize() & !1usize) }
    }

    pub fn store_null(&self) {
        unsafe { self.addr.store(0usize) }
    }
}

impl Slot for ObjectSlot {
    fn load(&self) -> Option<ObjectReference> {
        let bits: usize = unsafe { self.addr.load() };
        // A slot is read twice: by the tracer that saw a cell in it and then here. A concurrent
        // marker runs beside the mutator, which may store a fixnum, a boolean or another
        // immediate in between. The SATB barrier has recorded the pointer it overwrote, so
        // the slot is simply skipped.
        if bits as u64 & crate::runtime::objectmodel::Value::NOT_CELL_MASK as u64 != 0 {
            return None;
        }
        let object = ObjectReference::from_raw_address(unsafe { Address::from_usize(bits) });
        if crate::heap::migrate::rewriting()
            && let Some(new) = object.and_then(crate::heap::migrate::replacement)
        {
            // The collector writes a slot back only when its object moves.
            self.store(new);
            return Some(new);
        }
        if let Some(obj) = object
            && crate::heap::collection::CHECK_EDGES
            && !mmtk::memory_manager::is_in_mmtk_spaces(obj)
        {
            // A stale or raw word in a slot the collector was told holds a reference.
            crate::heap::logging::ensure_max_level(log::LevelFilter::Error);
            log::error!(
                target: "capy::gc",
                "edge at {:#x} holds {:#x}, outside MMTk spaces",
                self.addr.as_usize(),
                obj.to_raw_address().as_usize(),
            );
        }
        object
    }

    fn store(&self, object: ObjectReference) {
        unsafe { self.addr.store(object.to_raw_address().as_usize()) }
    }
}

#[cfg(test)]
mod tests {
    use super::ObjectSlot;
    use crate::runtime::objectmodel::Value;
    use mmtk::util::Address;
    use mmtk::vm::slot::Slot;

    fn load(word: u64) -> Option<usize> {
        let mut cell = word;
        let slot = ObjectSlot::from_address(Address::from_mut_ptr(&mut cell));
        slot.load().map(|object| object.to_raw_address().as_usize())
    }

    /// A concurrent marker can find an immediate in a slot that held a pointer when the
    /// object's tracer looked at it. The slot then holds no reference.
    #[test]
    fn a_slot_holding_an_immediate_holds_no_reference() {
        for value in [
            Value::VALUE_FALSE,
            Value::VALUE_TRUE,
            Value::VALUE_NULL,
            Value::VALUE_UNDEFINED,
            Value::VALUE_UNSPECIFIED,
            Value::VALUE_EMPTY,
            Value::from_i32(68815).raw_i64(),
            Value::from_i32(-1).raw_i64(),
            Value::from_f64(1.5).raw_i64(),
            Value::from_char('x').raw_i64(),
        ] {
            assert_eq!(load(value as u64), None, "{value:#x}");
        }
    }

    #[test]
    fn a_slot_holding_a_pointer_holds_it() {
        assert_eq!(load(0x2001_8e7c_728), Some(0x2001_8e7c_728));
    }
}
