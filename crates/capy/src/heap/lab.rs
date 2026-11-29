//! Local allocation buffers: what a thread borrows from its worker's allocator so that it can
//! allocate without calling it. A bump plan lends one window, the LAB. A free-list plan lends
//! one [`FreeListWindow`] per small size class.

use mmtk::AllocationSemantics;
use mmtk::util::alloc::FreeListAllocator;
use mmtk::util::metadata::side_metadata::SideMetadataSpec;
use mmtk::util::{Address, conversions::raw_align_up};
use mmtk::vm::ObjectModel;

use crate::heap::mm::MemoryManager;
use crate::heap::sync::thread::{AllocFastPath, VirtualThread};
use crate::utils::align_allocation_no_fill;

/// Size classes with a window: all those up to [`MAX_WINDOW_CELL_BYTES`].
pub const FREE_LIST_WINDOWS: usize = 13;

/// The largest free-list cell a thread borrows. Generated code zeroes a cell word by word.
pub const MAX_WINDOW_CELL_BYTES: usize = 128;

/// One size class of MMTk's `FreeListAllocator`, held by a thread: the free cells
/// `[cursor, limit)`, and the chain of intervals to use after them, all in one block.
#[repr(C)]
#[derive(Clone, Copy)]
pub struct FreeListWindow {
    pub(crate) cursor: Address,
    pub(crate) limit: Address,
    pub(crate) next: Address,
    /// Where the mark bits start, if an object allocated here must be marked.
    pub(crate) mark_bits: Address,
}

impl FreeListWindow {
    pub(crate) const EMPTY: Self = Self {
        cursor: Address::ZERO,
        limit: Address::ZERO,
        next: Address::ZERO,
        mark_bits: Address::ZERO,
    };

    fn has_cells(&self) -> bool {
        self.cursor < self.limit || !self.next.is_zero()
    }
}

impl MemoryManager {
    /// The side table of mark bits of the free-list space, one bit per region.
    pub(crate) fn mark_bit_spec() -> &'static SideMetadataSpec {
        const SPEC: &SideMetadataSpec =
            <MemoryManager as mmtk::vm::VMBinding>::VMObjectModel::LOCAL_MARK_BIT_SPEC
                .as_spec()
                .extract_side_spec();
        const _: () = assert!(SPEC.log_num_of_bits == 0);
        SPEC
    }
}

impl VirtualThread {
    pub(crate) fn holds_free_cells(&self) -> bool {
        self.free_lists.iter().any(FreeListWindow::has_cells)
    }

    /// Whether the thread holds anything that has to go back to an allocator.
    pub(crate) fn holds_allocation_window(&self) -> bool {
        !self.ap.is_zero() || self.holds_free_cells()
    }

    pub(crate) fn lab_allocate(&mut self, size: usize, alignment: usize, offset: usize) -> Address {
        let size = raw_align_up(size, alignment);
        let result = align_allocation_no_fill(self.ap, alignment, offset);
        if result + size > self.eap {
            return Address::ZERO;
        }

        self.ap = result.add(size);
        result
    }

    pub(crate) fn lab_rebind(&mut self, cursor: Address, limit: Address) {
        self.ap = cursor;
        self.eap = limit;
    }

    /// Hands the window out, leaving it empty.
    pub(crate) fn lab_take(&mut self) -> (Address, Address) {
        let cursor = self.ap;
        let limit = self.eap;

        self.lab_reset();

        (cursor, limit)
    }

    pub(crate) fn lab_reset(&mut self) {
        self.ap = Address::ZERO;
        self.eap = Address::ZERO;
    }
}

impl crate::heap::sync::thread::NativeCtx {
    /// Run `f` on the default-space bump window of this worker's allocator.
    /// `None` when the default space is not bump-allocated (no LAB then).
    ///
    /// # Safety
    ///
    /// The worker's mutator must be bound and not used concurrently. Callers are
    /// the worker itself, or the collector while the world is stopped.
    unsafe fn with_default_window<R>(
        &self,
        f: impl FnOnce(&mut mmtk::util::alloc::BumpPointer) -> R,
    ) -> Option<R> {
        use mmtk::util::alloc::{AllocatorSelector, BumpAllocator, ImmixAllocator};
        let selector = mmtk::memory_manager::get_allocator_mapping(
            &crate::heap::GarbageCollector::get().mmtk,
            AllocationSemantics::Default,
        );
        // SAFETY: see the function contract; MMTk exclusivity holds per worker.
        unsafe {
            let mutator = self.mutator_unchecked();
            match selector {
                AllocatorSelector::Immix(_) => Some(f(&mut mutator
                    .allocator_impl_mut::<ImmixAllocator<crate::heap::mm::MemoryManager>>(selector)
                    .bump_pointer)),
                AllocatorSelector::BumpPointer(_) => Some(f(&mut mutator
                    .allocator_impl_mut::<BumpAllocator<crate::heap::mm::MemoryManager>>(selector)
                    .bump_pointer)),
                _ => None,
            }
        }
    }

    /// Run `f` on the default-space free-list allocator of this worker. `None` when the
    /// default space does not use free lists.
    ///
    /// # Safety
    ///
    /// As for [`with_default_window`](Self::with_default_window).
    unsafe fn with_free_lists<R>(
        &self,
        f: impl FnOnce(&mut FreeListAllocator<MemoryManager>) -> R,
    ) -> Option<R> {
        if self.alloc_fastpath() != AllocFastPath::FreeList {
            return None;
        }
        let selector = mmtk::memory_manager::get_allocator_mapping(
            &crate::heap::GarbageCollector::get().mmtk,
            AllocationSemantics::Default,
        );
        // SAFETY: see the function docs
        unsafe {
            Some(f(self
                .mutator_unchecked()
                .allocator_impl_mut::<FreeListAllocator<MemoryManager>>(
                    selector,
                )))
        }
    }

    /// Give `g`'s window of size class `bin` back to this worker's allocator.
    ///
    /// # Safety
    ///
    /// The caller owns `g` and this worker's mutator: it is the worker running `g` in the
    /// mutating state, or the collector while the world is stopped.
    pub(crate) unsafe fn return_free_list(&self, g: &mut VirtualThread, bin: usize) {
        let window = std::mem::replace(&mut g.free_lists[bin], FreeListWindow::EMPTY);
        if !window.has_cells() {
            return;
        }
        // SAFETY: forwarded from the caller's contract.
        unsafe {
            self.with_free_lists(|allocator| {
                let held = FreeListWindow {
                    cursor: allocator.cursors[bin],
                    limit: allocator.limits[bin],
                    next: allocator.nexts[bin],
                    mark_bits: Address::ZERO,
                };
                // An allocator that has cells of its own keeps them. The next sweep finds
                // the ones dropped here again.
                if !held.has_cells() {
                    allocator.cursors[bin] = window.cursor;
                    allocator.limits[bin] = window.limit;
                    allocator.nexts[bin] = window.next;
                }
            });
        }
    }

    /// Lend the allocator's cells of size class `bin` to `g`.
    ///
    /// # Safety
    ///
    /// The caller must be the worker running `g`, in the mutating state.
    pub(crate) unsafe fn borrow_free_list(&self, g: &mut VirtualThread, bin: usize) {
        if g.free_lists[bin].has_cells() {
            return;
        }
        // While the collector marks, MMTk has already marked the blocks it takes these cells
        // from. The mark bit of each new object is left to the code that allocates it.
        let mark_bits = if self.allocates_marked() {
            MemoryManager::mark_bit_spec().get_starting_address()
        } else {
            Address::ZERO
        };
        // SAFETY: forwarded from caller
        unsafe {
            self.with_free_lists(|allocator| {
                g.free_lists[bin] = FreeListWindow {
                    cursor: std::mem::replace(&mut allocator.cursors[bin], Address::ZERO),
                    limit: std::mem::replace(&mut allocator.limits[bin], Address::ZERO),
                    next: std::mem::replace(&mut allocator.nexts[bin], Address::ZERO),
                    mark_bits,
                };
            });
        }
    }

    /// Whether new default-space objects must be marked.
    fn allocates_marked(&self) -> bool {
        // SAFETY: set at registration to a byte of the MMTk instance, which only changes
        // while the world is stopped.
        !self.allocate_as_live.is_zero() && unsafe { self.allocate_as_live.load::<u8>() != 0 }
    }

    /// Give every window of `g` back.
    ///
    /// # Safety
    ///
    /// As for [`return_free_list`](Self::return_free_list).
    pub(crate) unsafe fn return_free_lists(&self, g: &mut VirtualThread) {
        if !g.holds_free_cells() {
            return;
        }
        for bin in 0..FREE_LIST_WINDOWS {
            // SAFETY: forwarded from the caller's contract.
            unsafe { self.return_free_list(g, bin) };
        }
    }

    pub(crate) fn donate_lab(&self, g: &mut VirtualThread) {
        if !g.ap.is_zero() {
            return;
        }
        let (cursor, limit) = self.lab_spare.replace((Address::ZERO, Address::ZERO));
        if !cursor.is_zero() {
            g.lab_rebind(cursor, limit);
        }
    }

    /// Give `g`'s windows back to this worker's allocator before `g` switches
    /// out, so a thread that is not running never holds one.
    ///
    /// # Safety
    ///
    /// The caller must be in the mutating state on this worker, and `g` must
    /// be the thread running on it.
    pub(crate) unsafe fn flush_lab(&self, g: &mut VirtualThread) {
        debug_assert!(
            matches!(
                crate::heap::sync::thread::current_thread().get_exec_status(),
                crate::heap::sync::thread::ThreadState::Mutating
                    | crate::heap::sync::thread::ThreadState::MutatingToBlock
            ),
            "LAB window moved outside the mutating state"
        );
        // SAFETY: forwarded from the caller's contract.
        unsafe { self.return_free_lists(g) };
        let (cursor, limit) = g.lab_take();
        if cursor.is_zero() {
            return;
        }
        // SAFETY: forwarded from the caller's contract.
        unsafe {
            self.with_default_window(|bump| bump.reset(cursor, limit));
        }
    }

    /// Whether [`flush_lab`](Self::flush_lab) would touch the allocator.
    pub(crate) fn spare_lab_held(&self) -> bool {
        !self.lab_spare.get().0.is_zero()
    }

    /// Hand the spare window to the allocator. Called by the collector with the
    /// world stopped.
    ///
    /// # Safety
    ///
    /// Only the collector may call this, while this worker is blocked.
    pub(crate) unsafe fn return_spare_lab(&self) {
        let (cursor, limit) = self.lab_spare.replace((Address::ZERO, Address::ZERO));
        if cursor.is_zero() {
            return;
        }

        unsafe {
            self.with_default_window(|bump| bump.reset(cursor, limit));
        }
    }
}
