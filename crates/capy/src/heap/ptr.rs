//! Garbage Collected pointers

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
    /// Create `Gc` pointer from raw pointer.
    ///
    /// # Safety
    ///
    /// `ptr` must be valid, and coming from the GC heap.
    ///
    /// # Panics
    ///
    /// Panics if `ptr` is null.
    pub unsafe fn from_ptr(ptr: *const T) -> Self {
        Self {
            ptr: NonNull::new(ptr as _).expect("invariant holds"),
            pd: PhantomData,
        }
    }

    /// Create `Gc` pointer from `GcObject`.
    ///
    /// # Safety
    ///
    /// `obj` must point to a valid `T` in the GC heap.
    ///
    /// # Panics
    ///
    /// Panics if `obj` is null.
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

    /// Check that `this` and `other` are the same object. This compares the raw
    /// pointers.
    pub fn ptr_eq(this: Self, other: Self) -> bool {
        this.as_ptr() == other.as_ptr()
    }

    /// Compute address based hashcode for GC object. This function is guaranteed
    /// to return the same hash even if object was moved by the GC.
    ///
    /// ## Note
    ///
    /// This function is implemented by shifting address of object right by [`LOG_BYTES_IN_ADDRESS`] bytes
    /// and then setting object hash status to `HASHED`. If object is moved by GC another word is allocated
    /// at the beginning of the object to store original hashcode.
    ///
    /// - [`LOG_BYTES_IN_ADDRESS`](mmtk::util::constants::LOG_BYTES_IN_ADDRESS).
    ///
    pub fn ptr_hash(this: Self) -> u64 {
        this.as_gc_object().hashcode()
    }

    pub fn to_object_reference(self) -> ObjectReference {
        unsafe { ObjectReference::from_raw_address_unchecked(Address::from_ptr(self.ptr.as_ptr())) }
    }

    /// Create `Gc` pointer from `ObjectReference`.
    ///
    /// # Safety
    ///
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

    /// Triggers a write barrier on this `Gc` and returns a [`Write`] that permits mutation.
    ///
    ///
    /// Call it before the write, which the returned [`Write`] enforces. The
    /// object-remembering barrier of the generational plans works either way,
    /// but the SATB barrier of ConcurrentImmix snapshots the object's current
    /// fields, so a barrier after the write loses the overwritten value and
    /// the collector can free an object that is still reachable.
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
    /// Assume that `self` is initialized and return `Gc` pointer to the initialized object.
    ///
    /// # Safety
    ///
    /// Same safety requirements as for [`MaybeUninit::assume_init`].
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

    /// Construct a compressed GC pointer from its raw representation.
    ///
    /// # Safety
    ///
    /// `ptr` must be a non-zero compressed pointer produced for the active heap
    /// configuration and must decompress to a valid object of type `T`.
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
        let object: Option<ObjectReference> = unsafe { self.addr.load() };
        if crate::heap::migrate::rewriting()
            && let Some(new) = object.and_then(crate::heap::migrate::replacement)
        {
            // Stored here because the collector writes a slot back only when
            // the object it names moves.
            self.store(new);
            return Some(new);
        }
        if let Some(obj) = object
            && crate::heap::collection::CHECK_EDGES
            && !mmtk::memory_manager::is_in_mmtk_spaces(obj)
        {
            // A GC edge that is not a heap object. It is a stale or raw word in a
            // slot the collector was told holds a reference.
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
