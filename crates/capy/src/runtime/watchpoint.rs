//! A `WatchpointSet` holds the dependents of one assumption (clear, watched or invalidated
//! for good). To guard one: add a [`Dependent`] variant (`same`, `is_dead`, `clear`). Fillers
//! read the set, look up, [`WatchpointSet::add`], publish, recheck `is_invalid`; writers mutate,
//! then [`WatchpointSet::fire`] (renew the set if it may hold again) and call [`grace`] last,
//! holding no unrooted `Gc`: readers may still use entries loaded before the clear.

use std::cell::Cell;
use std::sync::atomic::{AtomicU8, Ordering};

use crate::heap::alloc::{Array, ArrayRef};
use crate::heap::cell::{FILL_RETRIES, Lock};
use crate::heap::weak::Weak;
use crate::heap::{Gc, Trace};
use crate::runtime::MutationContext;
use crate::runtime::codegen::jit::compile::invalidate_optimized;
use crate::runtime::codegen::recorder::Invalidation;
use crate::runtime::interp::slow::clear_slot_site;
use crate::runtime::objectmodel::class::GenericDescriptor;
use crate::runtime::objectmodel::{CodeBlock, CodeBuffer, CodeImage, Value};

/// Total dependents cleared by fires so far, for tests and `CAPY_IC_LOG`.
pub static DEPENDENTS_CLEARED: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

const CLEAR: u8 = 0;
const WATCHED: u8 = 1;
const INVALIDATED: u8 = 2;

/// Which slot operation a [`Dependent::BytecodeSite`] caches.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Trace)]
#[collect(require_static)]
pub enum SiteOp {
    GetSlot,
    PutSlot,
}

#[derive(Clone, Copy, Trace)]
#[collect(no_drop)]
pub enum Dependent<'gc> {
    /// The inline cache in metadata entry `metadata_id` of `buffer`.
    BytecodeSite {
        buffer: Weak<'gc, CodeBuffer<'gc>>,
        metadata_id: u32,
        op: SiteOp,
    },
    /// The slot-access cache of a generic (`GenericDescriptor::slot_cache`).
    GenericSlotCache(Weak<'gc, GenericDescriptor<'gc>>),
    /// Machine code assigned to CodeBlock, currently only for Tier 2 JIT.
    ///
    /// On fire, invalidates the machine code image.
    Code {
        block: Weak<'gc, CodeBlock<'gc>>,
        image: Weak<'gc, CodeImage<'gc>>,
    },
}

impl<'gc> Dependent<'gc> {
    pub fn site(buffer: Gc<'gc, CodeBuffer<'gc>>, metadata_id: u32, op: SiteOp) -> Self {
        Self::BytecodeSite {
            buffer: Gc::downgrade(buffer),
            metadata_id,
            op,
        }
    }

    pub fn generic_slot_cache(generic: Gc<'gc, GenericDescriptor<'gc>>) -> Self {
        Self::GenericSlotCache(Gc::downgrade(generic))
    }

    pub fn code(block: Gc<'gc, CodeBlock<'gc>>, image: Gc<'gc, CodeImage<'gc>>) -> Self {
        Self::Code {
            block: Gc::downgrade(block),
            image: Gc::downgrade(image),
        }
    }

    fn same(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Self::BytecodeSite {
                    buffer: a,
                    metadata_id: ia,
                    op: oa,
                },
                Self::BytecodeSite {
                    buffer: b,
                    metadata_id: ib,
                    op: ob,
                },
            ) => a.ptr == b.ptr && ia == ib && oa == ob,
            (Self::GenericSlotCache(a), Self::GenericSlotCache(b)) => a.ptr == b.ptr,
            (
                Self::Code {
                    block: ba,
                    image: ia,
                },
                Self::Code {
                    block: bb,
                    image: ib,
                },
            ) => ba.ptr == bb.ptr && ia.ptr == ib.ptr,
            _ => false,
        }
    }

    /// Keep what this dependent names alive through the running collection, for a copy
    /// going into a new object.
    fn carried(self, ctx: MutationContext<'gc>) -> Self {
        match self {
            Self::BytecodeSite { buffer, .. } => {
                let _ = buffer.upgrade(ctx);
            }
            Self::GenericSlotCache(generic) => {
                let _ = generic.upgrade(ctx);
            }
            Self::Code { block, image } => {
                let _ = block.upgrade(ctx);
                let _ = image.upgrade(ctx);
            }
        }
        self
    }

    fn is_dead(&self) -> bool {
        match self {
            Self::BytecodeSite { buffer, .. } => buffer.is_broken(),
            Self::GenericSlotCache(generic) => generic.is_broken(),
            Self::Code { block, image } => block.is_broken() || image.is_broken(),
        }
    }

    /// Empties the named cache. True if it broke an optimized unit's assumption for the
    /// first time, whose live frames must then be evicted.
    fn clear(&self, ctx: MutationContext<'gc>) -> bool {
        match self {
            Self::BytecodeSite {
                buffer,
                metadata_id,
                op,
            } => {
                if let Some(buffer) = buffer.upgrade(ctx) {
                    clear_slot_site(buffer, *metadata_id, *op);
                }
                false
            }
            Self::GenericSlotCache(generic) => {
                if let Some(generic) = generic.upgrade(ctx) {
                    GenericDescriptor::clear_slot_cache(ctx, generic);
                }
                false
            }
            Self::Code { block, image } => {
                if let (Some(block), Some(image)) = (block.upgrade(ctx), image.upgrade(ctx)) {
                    if invalidate_optimized(ctx, block, image, Invalidation::Assumption).is_some() {
                        block
                            .watch_invalidations
                            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    }
                    crate::runtime::codegen::opt::deopt::lazy::break_assumption(image)
                } else {
                    false
                }
            }
        }
    }
}

thread_local! {
    /// This thread fired a set and has not yet waited out the grace period.
    static GRACE_OWED: Cell<bool> = const { Cell::new(false) };
}

/// Wait until every thread has left cache hits begun before the fires so far (no-op if
/// this thread fired nothing). Call last in an invalidating operation.
pub fn grace<'gc>(ctx: MutationContext<'gc>, result: Value<'gc>) -> Value<'gc> {
    if !GRACE_OWED.with(|owed| owed.replace(false)) {
        return result;
    }
    let scope = crate::runtime::root::RootScope::new(ctx);
    let rooted = scope.root(result);
    crate::heap::sync::handshake::grace_period();
    rooted.get()
}

#[derive(Trace)]
#[collect(no_drop)]
#[repr(C)]
pub struct WatchpointSet<'gc> {
    state: Lock<u8>,
    dependents: Lock<ArrayRef<'gc, Dependent<'gc>>>,
}

impl<'gc> WatchpointSet<'gc> {
    pub fn new(ctx: MutationContext<'gc>) -> Gc<'gc, Self> {
        ctx.allocate(Self {
            state: Lock::new(CLEAR),
            dependents: Lock::new(Array::new(ctx, 0, |_, _| {
                unreachable!("zero-length dependent arrays are never initialized")
            })),
        })
    }

    #[inline]
    fn state_atomic(&self) -> &AtomicU8 {
        // SAFETY: `Lock<u8>` is `repr(transparent)` over `Cell<u8>`, laid out as `u8`, and
        // the state is only accessed through this view.
        unsafe { &*(self.state.as_ptr() as *const AtomicU8) }
    }

    /// Whether the assumption has been broken. Acquire, pairing with the
    /// Release of [`Self::fire`].
    #[inline]
    pub fn is_invalid(&self) -> bool {
        self.state_atomic().load(Ordering::Acquire) == INVALIDATED
    }

    /// Counts registered dependents, dead uncompacted ones included.
    pub fn dependent_count(&self) -> usize {
        self.dependents.get().len()
    }

    /// Registers `dependent`. `false` if the set is, or becomes meanwhile, invalidated;
    /// the caller then drops its fill, or clears it if published.
    pub fn add(this: Gc<'gc, Self>, ctx: MutationContext<'gc>, dependent: Dependent<'gc>) -> bool {
        for _ in 0..=FILL_RETRIES {
            if this.is_invalid() {
                return false;
            }
            let current = this.dependents.get();
            // A thrashing polymorphic site that refills registers once.
            if current.iter().any(|d| d.same(&dependent)) {
                return !this.is_invalid();
            }
            // Compact when more than half are dead, so long-lived sets drop tombstones.
            let dead = current.iter().filter(|d| d.is_dead()).count();
            let keep: Vec<Dependent<'gc>> = current
                .iter()
                .copied()
                .filter(|d| dead * 2 <= current.len() || !d.is_dead())
                .map(|d| d.carried(ctx))
                .collect();
            let appended = Array::new(ctx, keep.len() + 1, |_, index| {
                if index < keep.len() {
                    keep[index]
                } else {
                    dependent
                }
            });
            let owner = Gc::write(ctx, this);
            let _ = owner;
            if this
                .dependents
                .compare_exchange(current, appended, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                // `fire` reads dependents after setting the state, so a set invalidated before this
                // check may have missed us.
                let _ = this.state_atomic().compare_exchange(
                    CLEAR,
                    WATCHED,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                );
                return !this.is_invalid();
            }
        }
        false
    }

    /// Invalidates the set for good and clears every dependent; returns the count.
    /// The caller runs [`grace`] (once covers any number of fires).
    pub fn fire(this: Gc<'gc, Self>, ctx: MutationContext<'gc>) -> usize {
        GRACE_OWED.with(|owed| owed.set(true));
        // State is set before dependents are read: an earlier `add` is in the list, a later
        // check sees the invalidation.
        this.state_atomic().swap(INVALIDATED, Ordering::AcqRel);
        let dependents = this.dependents.get();
        let mut cleared = 0;
        let mut evict = false;
        for dependent in dependents.iter() {
            if !dependent.is_dead() {
                evict |= dependent.clear(ctx);
                cleared += 1;
            }
        }
        // Frames in invalidated units leave lazily: return addresses are patched now (this
        // thread) or at the next yieldpoint (others).
        if evict {
            crate::runtime::codegen::opt::deopt::lazy::evict();
        }

        let ic_cleared = dependents
            .iter()
            .filter(|dependent| {
                !dependent.is_dead() && !matches!(dependent, Dependent::Code { .. })
            })
            .count();
        DEPENDENTS_CLEARED.fetch_add(ic_cleared as u64, Ordering::Relaxed);
        cleared
    }
}
