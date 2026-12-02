//! Record type descriptors and record constructor descriptors.

use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use std::cell::Cell;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::heap::object::builtin_class_ids;
use crate::heap::{Gc, Trace, barrier, cell::Lock};
use crate::runtime::root::RootScope;
use crate::runtime::watchpoint::WatchpointSet;

use crate::runtime::{
    MutationContext,
    objectmodel::{ClassTagged, Tuple, Value},
};

/// Each `make-record-type-descriptor` call creates a distinct type.
pub const RTD_GENERATIVE: u32 = 1;
/// `record?` is false for instances.
pub const RTD_OPAQUE: u32 = 2;
pub const RTD_SEALED: u32 = 4;

#[repr(C)]
pub struct Rtd<'gc> {
    /// Ancestor tuple `#f ... grandparent parent self`; the last slot is patched in after
    /// allocation.
    pub ancestry: Gc<'gc, Tuple<'gc>>,
    pub name: Value<'gc>,
    /// `(mutable? . name)` pairs of the fields this type declares.
    pub fields: Value<'gc>,
    /// Includes inherited fields.
    pub field_count: u32,
    /// `RTD_*` bits.
    pub flags: Cell<u32>,
    /// Nongenerative uid symbol, or `#f` when generative.
    pub uid: Value<'gc>,
    /// `#f` for the default printer.
    pub printer: Lock<Value<'gc>>,
    /// Created by the first optimized code relying on the record layout; a migration fires it.
    watch: Lock<Option<Gc<'gc, WatchpointSet<'gc>>>>,
    /// Optimized code compiled before migration was enabled relied on the layout unwatched,
    /// so this type keeps its records.
    unwatched_speculation: AtomicBool,
}

unsafe impl<'gc> Trace for Rtd<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        unsafe {
            self.ancestry.trace(visitor);
            self.name.trace(visitor);
            self.fields.trace(visitor);
            self.uid.trace(visitor);
            self.printer.trace(visitor);
            self.watch.trace(visitor);
        }
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

unsafe impl<'gc> ClassTagged for Rtd<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::RTD];
    const TYPE_NAME: &'static str = "record-type-descriptor";
}

impl<'gc> Rtd<'gc> {
    /// `uid` is `#f` for a generative type; `fields_list` and `own_field_count` cover only
    /// the fields this type declares. Opacity is inherited from `parent`.
    #[allow(clippy::too_many_arguments)]
    pub fn new(
        ctx: MutationContext<'gc>,
        name: Value<'gc>,
        parent: Option<Gc<'gc, Rtd<'gc>>>,
        uid: Value<'gc>,
        sealed: bool,
        opaque: bool,
        fields_list: Value<'gc>,
        own_field_count: u32,
    ) -> Gc<'gc, Self> {
        let parent_ancestry_len = parent.map_or(0, |p| p.ancestry.len());
        let depth = parent_ancestry_len; // index of self in the new ancestry
        let ancestry = Tuple::new(ctx, depth + 1, Value::new(false));
        if let Some(parent) = parent {
            let parent_slice = parent.ancestry.as_slice();
            let tuple = Gc::write(ctx, ancestry);
            for (i, value) in parent_slice.iter().enumerate() {
                tuple[i].unlock().set(*value);
            }
        }

        let (inherited_opaque, inherited_fields) = match parent {
            Some(p) => (p.is_opaque(), p.field_count),
            None => (false, 0),
        };

        let mut flags = 0;
        if uid == Value::new(false) {
            flags |= RTD_GENERATIVE;
        }
        if sealed {
            flags |= RTD_SEALED;
        }
        if opaque || inherited_opaque {
            flags |= RTD_OPAQUE;
        }

        let rtd = ctx.allocate_with(
            Self {
                ancestry,
                name,
                fields: fields_list,
                field_count: inherited_fields + own_field_count,
                flags: Cell::new(flags),
                uid,
                printer: Lock::new(Value::new(false)),
                watch: Lock::new(None),
                unwatched_speculation: AtomicBool::new(false),
            },
            builtin_header_word(builtin_class_ids::RTD),
        );

        // Patch self into the last slot now that the descriptor exists.
        let tuple = Gc::write(ctx, ancestry);
        tuple[depth].unlock().set(rtd.into());
        rtd
    }

    pub(crate) fn watch_set(
        this: Gc<'gc, Self>,
        ctx: MutationContext<'gc>,
    ) -> Gc<'gc, WatchpointSet<'gc>> {
        if let Some(set) = this.watch.get() {
            return set;
        }
        let scope = RootScope::new(ctx);
        let this = scope.root(this.into());
        let fresh = WatchpointSet::new(ctx);
        // The allocation may have moved the descriptor.
        let this = this.get().downcast::<Rtd<'gc>>();
        Gc::write(ctx, this);
        match this
            .watch
            .compare_exchange(None, Some(fresh), Ordering::AcqRel, Ordering::Acquire)
        {
            Ok(_) => fresh,
            Err(current) => current.expect("a failed exchange from None names a set"),
        }
    }

    /// Invalidates dependent optimized code.
    pub(crate) fn fire_watch(this: Gc<'gc, Self>, ctx: MutationContext<'gc>) {
        WatchpointSet::fire(Self::watch_set(this, ctx), ctx);
    }

    pub(crate) fn renew_watch(this: Gc<'gc, Self>, ctx: MutationContext<'gc>) {
        if !this.watch.get().is_some_and(|set| set.is_invalid()) {
            return;
        }
        let scope = RootScope::new(ctx);
        let this = scope.root(this.into());
        let fresh = WatchpointSet::new(ctx);
        let this = this.get().downcast::<Rtd<'gc>>();
        barrier::field!(Gc::write(ctx, this), Rtd, watch)
            .unlock()
            .set(Some(fresh));
    }

    pub(crate) fn mark_unwatched_speculation(&self) {
        self.unwatched_speculation.store(true, Ordering::Relaxed);
    }

    pub(crate) fn has_unwatched_speculation(&self) -> bool {
        self.unwatched_speculation.load(Ordering::Relaxed)
    }

    /// A root type has depth 0.
    pub fn depth(&self) -> usize {
        self.ancestry.len() - 1
    }

    pub fn parent(&self) -> Option<Gc<'gc, Rtd<'gc>>> {
        let depth = self.depth();
        if depth == 0 {
            return None;
        }
        let parent = self.ancestry[depth - 1].get();
        Some(parent.downcast::<Rtd<'gc>>())
    }

    pub fn is_subtype_of(&self, other: Gc<'gc, Rtd<'gc>>) -> bool {
        let depth = other.depth();
        if depth >= self.ancestry.len() {
            return false;
        }
        self.ancestry[depth].get() == Value::from(other)
    }

    pub fn is_generative(&self) -> bool {
        self.flags.get() & RTD_GENERATIVE != 0
    }

    pub fn is_opaque(&self) -> bool {
        self.flags.get() & RTD_OPAQUE != 0
    }

    pub fn is_sealed(&self) -> bool {
        self.flags.get() & RTD_SEALED != 0
    }

    /// Whether a redeclaration with the same nongenerative uid may reuse this descriptor;
    /// `false` makes the caller raise the mismatch violation.
    pub fn nongenerative_compatible(
        &self,
        parent: Option<Gc<'gc, Rtd<'gc>>>,
        fields_list: Value<'gc>,
        sealed: bool,
        opaque: bool,
    ) -> bool {
        // Chez also compares flags and layout (record.ss). Opacity is inherited, so compare
        // with what `Rtd::new` would compute.
        let same_parent = match (self.parent(), parent) {
            (None, None) => true,
            (Some(a), Some(b)) => Gc::ptr_eq(a, b),
            _ => false,
        };
        let effective_opaque = opaque || parent.is_some_and(|p| p.is_opaque());

        same_parent
            && self.is_sealed() == sealed
            && self.is_opaque() == effective_opaque
            && self.fields.equal_default(fields_list)
    }
}

#[repr(C)]
pub struct Rcd<'gc> {
    pub rtd: Gc<'gc, Rtd<'gc>>,
    /// Parent constructor descriptor, or `#f`.
    pub prcd: Value<'gc>,
    /// Procedure, or `#f`.
    pub protocol: Value<'gc>,
}

unsafe impl<'gc> Trace for Rcd<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        unsafe {
            self.rtd.trace(visitor);
            self.prcd.trace(visitor);
            self.protocol.trace(visitor);
        }
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

unsafe impl<'gc> ClassTagged for Rcd<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::RCD];
    const TYPE_NAME: &'static str = "record-constructor-descriptor";
}

impl<'gc> Rcd<'gc> {
    /// `prcd` and `protocol` may be `#f`.
    pub fn new(
        ctx: MutationContext<'gc>,
        rtd: Gc<'gc, Rtd<'gc>>,
        prcd: Value<'gc>,
        protocol: Value<'gc>,
    ) -> Gc<'gc, Self> {
        ctx.allocate_with(
            Self {
                rtd,
                prcd,
                protocol,
            },
            builtin_header_word(builtin_class_ids::RCD),
        )
    }
}
