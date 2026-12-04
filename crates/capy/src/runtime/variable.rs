//! A [`Variable`] is the cell behind every linklet slot and top-level name.
//! Unbound cells hold `Value::undefined()`.

use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use std::sync::atomic::{AtomicU32, Ordering::Relaxed};

use crate::heap::object::builtin_class_ids;
use crate::heap::{Gc, Trace, barrier, cell::Lock};

use crate::runtime::{
    MutationContext,
    objectmodel::{ClassTagged, IntoValue, Symbol, Value},
    watchpoint::WatchpointSet,
};

/// Writes after which Tier 2 stops folding a variable
pub const HOT_WRITE_THRESHOLD: u32 = 1024;

/// Writes each fire of a variable's set counts as.
pub const FIRE_WRITE_WEIGHT: u32 = HOT_WRITE_THRESHOLD / 4;

#[derive(Trace)]
#[collect(no_drop)]
#[repr(C)]
pub struct Variable<'gc> {
    pub value: Lock<Value<'gc>>,
    /// Tier 2 folds globals and installs a watchpoint here; a write fires it and
    /// invalidates the code.
    pub watch: Lock<Option<Gc<'gc, WatchpointSet<'gc>>>>,
    #[collect(require_static)]
    writes: AtomicU32,
}

pub const WATCH_OFFSET: i32 = 8;

impl<'gc> Variable<'gc> {
    pub fn new(ctx: MutationContext<'gc>, value: Value<'gc>) -> Gc<'gc, Self> {
        ctx.allocate_with(
            Self {
                value: Lock::new(value),
                watch: Lock::new(None),
                writes: AtomicU32::new(0),
            },
            builtin_header_word(builtin_class_ids::VARIABLE),
        )
    }

    /// Written too often for folding to pay off, so Tier 2 keeps live loads.
    pub fn is_hot(&self) -> bool {
        self.writes.load(Relaxed) >= HOT_WRITE_THRESHOLD
    }

    /// For a variable seen changing under an optimizing build: folding it can only refuse the install.
    pub fn mark_hot(&self) {
        self.writes.store(HOT_WRITE_THRESHOLD, Relaxed);
    }

    /// Forgets the writes counted, so Tier 2 may fold the cell again. A
    /// reload wrote it, which does not make it a variable the program mutates.
    pub fn reset_heat(&self) {
        self.writes.store(0, Relaxed);
    }

    pub fn is_bound(&self) -> bool {
        self.value.get() != Value::undefined()
    }

    /// A watched variable fires its set, invalidating code that folded the old value.
    pub fn set(self: Gc<'gc, Self>, ctx: MutationContext<'gc>, value: Value<'gc>) {
        let old = self.value.get();
        barrier::field!(Gc::write(ctx, self), Variable, value)
            .unlock()
            .set(value);
        if old != value {
            let n = self.writes.load(Relaxed);
            if n < HOT_WRITE_THRESHOLD {
                self.writes.store(n + 1, Relaxed);
            }
            self.fire_watch(ctx);
        }
    }

    pub fn fire_watch(self: Gc<'gc, Self>, ctx: MutationContext<'gc>) {
        if let Some(set) = self.watch.get() {
            // The slot empties, so stores take the unwatched fast paths again
            // until another unit folds the variable. The value goes before the
            // slot: an install registers, then fences (`AcqRel`) before
            // rereading the value.
            std::sync::atomic::fence(std::sync::atomic::Ordering::Release);
            barrier::field!(Gc::write(ctx, self), Variable, watch)
                .unlock()
                .set(None);
            let n = self.writes.load(Relaxed);
            self.writes.store(
                n.saturating_add(FIRE_WRITE_WEIGHT).min(HOT_WRITE_THRESHOLD),
                Relaxed,
            );
            WatchpointSet::fire(set, ctx);
        }
    }

    pub fn watch_set(
        self: Gc<'gc, Self>,
        ctx: MutationContext<'gc>,
    ) -> Gc<'gc, WatchpointSet<'gc>> {
        if let Some(set) = self.watch.get() {
            return set;
        }
        let fresh = WatchpointSet::new(ctx);
        let owner = Gc::write(ctx, self);
        let _ = owner;
        match self.watch.compare_exchange(
            None,
            Some(fresh),
            std::sync::atomic::Ordering::AcqRel,
            std::sync::atomic::Ordering::Acquire,
        ) {
            Ok(_) => fresh,
            Err(current) => current.expect("a failed exchange from None names a set"),
        }
    }

    pub fn get(&self) -> Value<'gc> {
        self.value.get()
    }
}

unsafe impl<'gc> ClassTagged for Variable<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::VARIABLE];
    const TYPE_NAME: &'static str = "variable";
}

/// Defines the primitive `name` to `value` in the `(#%capy)` instance and returns the
/// variable cell.
pub fn define<'gc>(
    ctx: MutationContext<'gc>,
    name: &str,
    value: impl IntoValue<'gc>,
) -> Gc<'gc, Variable<'gc>> {
    let value = value.into_value(ctx);
    let sym = Symbol::from_str(ctx, name);
    ctx.globals().capy_instance().define(ctx, sym.into(), value)
}

use crate::prelude::*;

#[scheme(path=capy)]
pub mod variable_ops {

    #[scheme(name = "variable-ref")]
    pub fn variable_ref(var: Gc<'gc, Variable<'gc>>) -> Value<'gc> {
        var.get()
    }

    #[scheme(name = "variable-set!")]
    pub fn variable_set(var: Gc<'gc, Variable<'gc>>, value: Value<'gc>) -> Value<'gc> {
        var.set(ctx, value);
        Value::undefined()
    }

    #[scheme(name = "make-variable")]
    pub fn make_variable(value: Option<Value<'gc>>) -> Gc<'gc, Variable<'gc>> {
        let value = value.unwrap_or(Value::undefined());

        Variable::new(ctx, value)
    }

    #[scheme(name = "variable-bound?")]
    pub fn variable_bound(var: Gc<'gc, Variable<'gc>>) -> bool {
        var.is_bound()
    }

    #[scheme(name = "%variable-reset-heat!")]
    pub fn variable_reset_heat(var: Gc<'gc, Variable<'gc>>) -> Value<'gc> {
        var.reset_heat();
        Value::undefined()
    }

    #[scheme(name = "%retire-code!")]
    pub fn retire_code(value: Value<'gc>, replacement: Value<'gc>) -> Value<'gc> {
        crate::runtime::codegen::reload::retire_code(value, replacement);
        Value::undefined()
    }

    /// The number of megamorphic call sites of a procedure.
    #[scheme(name = "%megamorphic-site-count")]
    pub fn megamorphic_site_count(value: Value<'gc>) -> usize {
        crate::runtime::codegen::reload::megamorphic_sites(value)
    }

    /// Ends a reload. What the compiler learnt before it is out of date.
    #[scheme(name = "%reload-advance-epoch!")]
    pub fn reload_advance_epoch() -> Value<'gc> {
        crate::runtime::codegen::reload::advance();
        Value::undefined()
    }
}
