//! Moving records to a redefined type.
//!
//! A reload that changes the fields of a record type replaces its live records,
//! in four steps:
//!
//! 1. [`census`](migrate_ops::record_migration_census) fires the watchpoints of
//!    the old descriptors, so that no optimized code goes on trusting their
//!    layout, and finds their records
//! 2. [`allocate`](migrate_ops::record_migration_allocate) makes a replacement
//!    of the new type for each, with the same identity hash
//! 3. [`set`](migrate_ops::record_migration_set) gives values to the fields the
//!    old type did not have
//! 4. [`commit`](migrate_ops::record_migration_commit) copies the fields both
//!    types have and makes every reference to a record one to its replacement,
//!    in one pause, so that no write is lost

use std::sync::atomic::{AtomicBool, Ordering};

use crate::heap::Gc;
use crate::heap::migrate::{self, FieldCopy};
use crate::runtime::MutationContext;
use crate::runtime::objectmodel::{HashTable, Tuple, Value, Vector};
use crate::runtime::record::Rtd;
use crate::runtime::root::RootScope;

static ENABLED: AtomicBool = AtomicBool::new(false);

/// Whether record types may be migrated in this process, which optimized code
/// compiled from now on has to allow for.
pub(crate) fn enabled() -> bool {
    ENABLED.load(Ordering::Relaxed)
}

/// The record that `value` is, with its type. A tuple of ancestors starts with a
/// descriptor too and is not one.
fn record<'gc>(value: Value<'gc>) -> Option<(Gc<'gc, Tuple<'gc>>, Gc<'gc, Rtd<'gc>>)> {
    if !value.is::<Tuple>() {
        return None;
    }
    let tuple = value.downcast::<Tuple>();
    let slots = tuple.as_slice();
    let first = *slots.first()?;
    if !first.is::<Rtd>() {
        return None;
    }
    let rtd = first.downcast::<Rtd>();
    if slots.len() != rtd.field_count as usize + 1 {
        return None;
    }
    let last = slots[slots.len() - 1];
    if last.is::<Rtd>() && Value::from(last.downcast::<Rtd>().ancestry) == value {
        return None;
    }
    Some((tuple, rtd))
}

fn fields<'gc>(rtd: Gc<'gc, Rtd<'gc>>) -> Vec<(Value<'gc>, Value<'gc>)> {
    let mut all = Vec::with_capacity(rtd.field_count as usize);
    for level in rtd.ancestry.as_slice() {
        let level = level.downcast::<Rtd>();
        let mut own = level.fields;
        while own.is_pair() {
            all.push((level.name, own.car().cdr()));
            own = own.cdr();
        }
    }
    all
}

fn source_slot(
    old: &[(Value<'_>, Value<'_>)],
    new: &[(Value<'_>, Value<'_>)],
    to: usize,
) -> Option<usize> {
    let (level, name) = new[to - 1];
    old.iter()
        .position(|&(l, n)| l == level && n == name)
        .or_else(|| old.iter().position(|&(_, n)| n == name))
        .map(|index| index + 1)
}

fn copies<'gc>(old: Gc<'gc, Rtd<'gc>>, new: Gc<'gc, Rtd<'gc>>) -> Vec<FieldCopy> {
    let (old, new) = (fields(old), fields(new));
    (1..=new.len())
        .filter_map(|to| source_slot(&old, &new, to).map(|from| FieldCopy { from, to }))
        .collect()
}

fn descriptors<'gc>(value: Value<'gc>) -> Option<Vec<Gc<'gc, Rtd<'gc>>>> {
    if !value.is::<Vector>() {
        return None;
    }
    value
        .downcast::<Vector>()
        .as_slice()
        .iter()
        .map(|&value| value.is::<Rtd>().then(|| value.downcast::<Rtd>()))
        .collect()
}

fn rooted(value: Value<'_>) -> Value<'static> {
    Value::from_raw(value.bits())
}

fn for_each_descriptor<'gc>(
    ctx: MutationContext<'gc>,
    rtds: Value<'gc>,
    f: impl Fn(Gc<'gc, Rtd<'gc>>, MutationContext<'gc>),
) -> Value<'gc> {
    let count = descriptors(rtds).map_or(0, |all| all.len());
    let scope = RootScope::new(ctx);
    let rtds = scope.root(rtds);
    for index in 0..count {
        // read again each time, because the previous call may have moved it
        if let Some(rtd) = descriptors(rtds.get()).and_then(|all| all.get(index).copied()) {
            f(rtd, ctx);
        }
    }
    rtds.get()
}

fn renew<'gc>(ctx: MutationContext<'gc>, rtds: Value<'gc>) {
    for_each_descriptor(ctx, rtds, Rtd::renew_watch);
}

use crate::prelude::*;

#[scheme(path=capy)]
pub mod migrate_ops {
    /// Prepares optimized code for record migration from now on.
    #[scheme(name = "%record-migration-enable!")]
    pub fn record_migration_enable() -> Value<'gc> {
        super::ENABLED.store(true, Ordering::Relaxed);
        Value::undefined()
    }

    /// Whether the records of `rtd` can be migrated: optimized code that was
    /// compiled before migration was enabled never relied on their layout.
    #[scheme(name = "%record-migratable?")]
    pub fn record_migratable(rtd: Value<'gc>) -> bool {
        rtd.is::<Rtd>() && !rtd.downcast::<Rtd>().has_unwatched_speculation()
    }

    /// Makes `rtd` the type that the nongenerative uid `uid` names, or frees the
    /// uid when `rtd` is `#f`, so that it can be declared with another layout.
    #[scheme(name = "%record-type-set-uid-owner!")]
    pub fn record_type_set_uid_owner(uid: Value<'gc>, rtd: Value<'gc>) -> Value<'gc> {
        let table = ctx
            .globals()
            .nongenerative_rtds
            .get()
            .downcast::<HashTable>();
        if rtd.is::<Rtd>() {
            table.put(ctx, uid, rtd);
        } else {
            table.remove(ctx, uid);
        }
        Value::undefined()
    }

    /// The live records of exactly the types in the vector `rtds`, as a vector,
    /// or `#f` when the heap could not be searched.
    ///
    /// Optimized code that relies on one of the types is invalidated first, and
    /// none that does can be installed until the migration is committed or
    /// aborted.
    #[scheme(name = "%record-migration-census")]
    pub fn record_migration_census(rtds: Value<'gc>) -> Value<'gc> {
        if descriptors(rtds).is_none() {
            return Value::new(false);
        }
        let rtds = super::for_each_descriptor(ctx, rtds, Rtd::fire_watch);
        let rtds = crate::runtime::watchpoint::grace(ctx, rtds);
        let Some(old) = descriptors(rtds) else {
            return Value::new(false);
        };
        let targets = old.iter().map(|&rtd| rooted(rtd.into())).collect();
        // Nothing unrooted is used past this point, because the call collects.
        if !migrate::census(targets) {
            return Value::new(false);
        }
        let count = (0..migrate::found_count())
            .filter(|&index| migrate::found(index).and_then(record).is_some())
            .count();
        let result = Vector::new::<false>(ctx, count, Value::new(false));
        // The allocation may have moved what was found, so read it again.
        let records = (0..migrate::found_count())
            .filter_map(|index| migrate::found(index))
            .filter(|&value| record(value).is_some());
        for (index, value) in records.enumerate() {
            let slots = Gc::write(ctx, result);
            slots[index].unlock().set(Value::from_raw(value.bits()));
        }
        migrate::release_found();
        result.into()
    }

    /// A replacement of type `rtd` for the record `old`: the same identity hash,
    /// the values of the fields both types have, `#f` in the others.
    #[scheme(name = "%record-migration-allocate")]
    pub fn record_migration_allocate(old: Value<'gc>, rtd: Value<'gc>) -> Value<'gc> {
        if record(old).is_none() || !rtd.is::<Rtd>() {
            return Value::new(false);
        }
        let scope = RootScope::new(ctx);
        let old = scope.root(old);
        let rtd = scope.root(rtd);
        let hashcode = Gc::ptr_hash(old.get().downcast::<Tuple>());
        let length = rtd.get().downcast::<Rtd>().field_count as usize + 1;
        let new = Tuple::with_hashcode(ctx, length, Value::new(false), hashcode);
        let new_rtd = rtd.get().downcast::<Rtd>();
        let Some((source, old_rtd)) = record(old.get()) else {
            return Value::new(false);
        };
        let slots = Gc::write(ctx, new);
        slots[0].unlock().set(new_rtd.into());
        for copy in copies(old_rtd, new_rtd) {
            slots[copy.to].unlock().set(source.as_slice()[copy.from]);
        }
        new.into()
    }

    /// Stores `value` in the field `name` of the replacement `new` of the record
    /// `old`. Returns `#f` when there is no such field, or the field is one `old`
    /// has, whose value the commit takes from `old`.
    #[scheme(name = "%record-migration-set!")]
    pub fn record_migration_set(
        old: Value<'gc>,
        new: Value<'gc>,
        name: Value<'gc>,
        value: Value<'gc>,
    ) -> bool {
        let (Some((_, old_rtd)), Some((target, new_rtd))) = (record(old), record(new)) else {
            return false;
        };
        let (old_fields, new_fields) = (fields(old_rtd), fields(new_rtd));
        // the last field of that name is the one the type itself declares
        let Some(index) = new_fields.iter().rposition(|&(_, n)| n == name) else {
            return false;
        };
        if source_slot(&old_fields, &new_fields, index + 1).is_some() {
            return false;
        }
        Gc::write(ctx, target)[index + 1].unlock().set(value);
        true
    }

    /// Replaces each record of the vector `old` by the one at the same index of
    /// `new`, and lets optimized code rely on the types in `rtds` again. Returns
    /// `#f` and changes nothing when that could not be done.
    #[scheme(name = "%record-migration-commit")]
    pub fn record_migration_commit(old: Value<'gc>, new: Value<'gc>, rtds: Value<'gc>) -> bool {
        if !old.is::<Vector>() || !new.is::<Vector>() || descriptors(rtds).is_none() {
            return false;
        }
        let (old, new) = (old.downcast::<Vector>(), new.downcast::<Vector>());
        if old.len() != new.len() {
            return false;
        }
        let mut sources = Vec::with_capacity(old.len());
        let mut targets = Vec::with_capacity(old.len());
        let mut plans = Vec::with_capacity(old.len());
        for (&source, &target) in old.as_slice().iter().zip(new.as_slice()) {
            let (Some((_, from)), Some((_, to))) = (record(source), record(target)) else {
                return false;
            };
            if source == target {
                return false;
            }
            plans.push(copies(from, to));
            sources.push(rooted(source));
            targets.push(rooted(target));
        }
        let scope = RootScope::new(ctx);
        let rtds = scope.root(rtds);
        // Nothing unrooted is used past this point, because the call collects.
        let done = sources.is_empty() || migrate::rewrite(sources, targets, plans);
        renew(ctx, rtds.get());
        done
    }

    /// Gives up a migration after its census, with the records as they are.
    #[scheme(name = "%record-migration-abort!")]
    pub fn record_migration_abort(rtds: Value<'gc>) -> Value<'gc> {
        renew(ctx, rtds);
        Value::undefined()
    }
}
