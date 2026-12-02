//! Moving the live records of a redefined type, in four steps: census (fire watchpoints,
//! find records), allocate (replacements with the same identity hash), set (fields new
//! to the type), and commit (copy shared fields and redirect every reference in one
//! pause, so no write is lost). See [`migrate_ops`].

use std::sync::atomic::{AtomicBool, Ordering};

use crate::heap::Gc;
use crate::heap::migrate::{self, FieldCopy};
use crate::runtime::MutationContext;
use crate::runtime::objectmodel::{HashTable, Tuple, Value, Vector};
use crate::runtime::record::Rtd;
use crate::runtime::root::RootScope;

static ENABLED: AtomicBool = AtomicBool::new(false);

/// If true, newly compiled optimized code must allow for record migration.
pub(crate) fn enabled() -> bool {
    ENABLED.load(Ordering::Relaxed)
}

/// A tuple of ancestors also starts with a descriptor but is not a record.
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
        // Reread each time: the previous call may have moved it.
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
    /// Makes optimized code compiled from now on allow for record migration.
    #[scheme(name = "%record-migration-enable!")]
    pub fn record_migration_enable() -> Value<'gc> {
        super::ENABLED.store(true, Ordering::Relaxed);
        Value::undefined()
    }

    /// `#f` if optimized code compiled before migration was enabled relied on the layout.
    #[scheme(name = "%record-migratable?")]
    pub fn record_migratable(rtd: Value<'gc>) -> bool {
        rtd.is::<Rtd>() && !rtd.downcast::<Rtd>().has_unwatched_speculation()
    }

    /// Makes `rtd` the owner of `uid`, or frees the uid when `rtd` is `#f`.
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

    /// Live records of exactly the types in `rtds`, or `#f` if the heap cannot be searched.
    /// Dependent optimized code is invalidated and none can install until commit or abort.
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
        // The call collects: nothing unrooted may be used past this point.
        if !migrate::census(targets) {
            return Value::new(false);
        }
        let count = (0..migrate::found_count())
            .filter(|&index| migrate::found(index).and_then(record).is_some())
            .count();
        let result = Vector::new::<false>(ctx, count, Value::new(false));
        // The allocation may have moved them, so read again.
        let records = (0..migrate::found_count())
            .filter_map(migrate::found)
            .filter(|&value| record(value).is_some());
        for (index, value) in records.enumerate() {
            let slots = Gc::write(ctx, result);
            slots[index].unlock().set(Value::from_raw(value.bits()));
        }
        migrate::release_found();
        result.into()
    }

    /// A replacement of type `rtd` for `old`: same identity hash and shared fields, `#f` elsewhere.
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

    /// Sets field `name` of the replacement `new`. `#f` if there is no such field or `old`
    /// has it (the commit copies it).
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
        // The last field of that name is the type's own.
        let Some(index) = new_fields.iter().rposition(|&(_, n)| n == name) else {
            return false;
        };
        if source_slot(&old_fields, &new_fields, index + 1).is_some() {
            return false;
        }
        Gc::write(ctx, target)[index + 1].unlock().set(value);
        true
    }

    /// Replaces each record in `old` by `new`'s at the same index and re-enables reliance
    /// on `rtds`. `#f`, changing nothing, on failure.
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
        // The call collects: nothing unrooted may be used past this point.
        let done = sources.is_empty() || migrate::rewrite(sources, targets, plans);
        renew(ctx, rtds.get());
        done
    }

    /// Abandons a migration after its census.
    #[scheme(name = "%record-migration-abort!")]
    pub fn record_migration_abort(rtds: Value<'gc>) -> Value<'gc> {
        renew(ctx, rtds);
        Value::undefined()
    }
}
