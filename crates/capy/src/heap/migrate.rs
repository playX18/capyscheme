//! Replacing live objects during a full-heap pause.
//!
//! Redefining a record type replaces every record of the old type. The heap is
//! asked to do two things, each in a stop-the-world pause that traces the whole
//! heap:
//!
//! - a census ([`census`]): report every live tuple whose first slot holds one
//!   of a set of descriptors
//! - a rewrite ([`rewrite`]): make every reference to an old object a reference
//!   to its replacement, after copying the fields they share

use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicPtr, AtomicU8, Ordering};

use mmtk::util::ObjectReference;
use mmtk::vm::{RootsWorkFactory, SlotVisitor};
use parking_lot::Mutex;

use crate::heap::ObjectSlot;
use crate::heap::collection::{Visitor, VisitorKind};
use crate::heap::object::{GcObject, builtin_class_ids};
use crate::heap::scanning::RootSlotVisitor;
use crate::heap::sync::thread::Thread;
use crate::heap::traits::Trace;
use crate::runtime::objectmodel::{Tuple, Value};

const IDLE: u8 = 0;
const CENSUS: u8 = 1;
const REWRITE: u8 = 2;

/// What the pause in progress does. Changed only while the world is stopped.
static PHASE: AtomicU8 = AtomicU8::new(IDLE);
/// Old object address to replacement address, during a rewrite pause.
static REPLACEMENTS: AtomicPtr<HashMap<usize, usize>> = AtomicPtr::new(std::ptr::null_mut());
/// The descriptors a census looks for, by address, during a census pause.
static TARGETS: AtomicPtr<HashSet<u64>> = AtomicPtr::new(std::ptr::null_mut());
/// The tuples the census pause found so far.
static FOUND: Mutex<Vec<usize>> = Mutex::new(Vec::new());
static STATE: Mutex<State> = Mutex::new(State::new());
/// Held by the one thread that has a request in flight.
static REQUESTER: Mutex<()> = Mutex::new(());

/// How many collections a request waits for a full-heap pause.
const ATTEMPTS: usize = 16;

/// A field to copy from an old object to its replacement.
#[derive(Clone, Copy)]
pub(crate) struct FieldCopy {
    /// The slot of the old tuple.
    pub from: usize,
    /// The slot of the new tuple.
    pub to: usize,
}

struct State {
    request: u8,
    served: bool,
    /// The descriptors of a census, or the old objects of a rewrite.
    old: Vec<Value<'static>>,
    /// The replacements of a rewrite, parallel to `old`.
    new: Vec<Value<'static>>,
    /// The fields to copy, parallel to `old`.
    copies: Vec<Vec<FieldCopy>>,
    /// What the census found.
    found: Vec<Value<'static>>,
}

// SAFETY: the values are roots the collector scans and updates. The requesting
// thread and the collector take turns, under the lock.
unsafe impl Send for State {}

impl State {
    const fn new() -> Self {
        Self {
            request: IDLE,
            served: false,
            old: Vec::new(),
            new: Vec::new(),
            copies: Vec::new(),
            found: Vec::new(),
        }
    }
}

/// Finds every live tuple whose first slot holds one of `descriptors`.
pub(crate) fn census(descriptors: Vec<Value<'static>>) -> bool {
    let Some(_requester) = REQUESTER.try_lock() else {
        return false;
    };
    {
        let mut state = STATE.lock();
        *state = State::new();
        state.old = descriptors;
        state.request = CENSUS;
    }
    run()
}

/// The `index`th tuple of the last census, `None` past the end.
pub(crate) fn found(index: usize) -> Option<Value<'static>> {
    STATE.lock().found.get(index).copied()
}

/// How many tuples the last census found.
pub(crate) fn found_count() -> usize {
    STATE.lock().found.len()
}

/// Drops the roots of the last census.
pub(crate) fn release_found() {
    STATE.lock().found = Vec::new();
}

/// Replaces `old[i]` by `new[i]` everywhere, after copying `copies[i]` from one
/// to the other. Returns `false`, changing nothing, when no full-heap pause
/// could be had.
pub(crate) fn rewrite(
    old: Vec<Value<'static>>,
    new: Vec<Value<'static>>,
    copies: Vec<Vec<FieldCopy>>,
) -> bool {
    assert!(old.len() == new.len() && old.len() == copies.len());
    let Some(_requester) = REQUESTER.try_lock() else {
        return false;
    };
    {
        let mut state = STATE.lock();
        *state = State::new();
        state.old = old;
        state.new = new;
        state.copies = copies;
        state.request = REWRITE;
    }
    run()
}

/// Collects until a pause has served the pending request.
fn run() -> bool {
    for _ in 0..ATTEMPTS {
        Thread::enter_native();
        crate::heap::mutator::user_collect_full_heap();
        Thread::leave_native();
        if STATE.lock().served {
            break;
        }
    }
    let mut state = STATE.lock();
    let served = state.served;
    state.request = IDLE;
    state.old = Vec::new();
    state.new = Vec::new();
    state.copies = Vec::new();
    served
}

/// Whether the pause that is starting traces the whole heap.
fn pause_traces_everything() -> bool {
    let plan = crate::heap::GarbageCollector::get().mmtk.get_plan();
    if let Some(concurrent) = plan.concurrent() {
        return concurrent.current_pause() == Some(mmtk::plan::Pause::Full);
    }
    !plan
        .generational()
        .is_some_and(|plan| plan.is_current_gc_nursery())
}

/// Called with every mutator stopped, before any root is scanned.
pub(crate) fn world_stopped() {
    let state = STATE.lock();
    if state.request == IDLE || state.served || !pause_traces_everything() {
        return;
    }
    match state.request {
        CENSUS => {
            let targets: HashSet<u64> = state.old.iter().map(|value| value.bits()).collect();
            TARGETS.store(Box::into_raw(Box::new(targets)), Ordering::Release);
            FOUND.lock().clear();
        }
        REWRITE => {
            let mut replacements = HashMap::with_capacity(state.old.len());
            for ((old, new), copies) in state.old.iter().zip(&state.new).zip(&state.copies) {
                // SAFETY: the world is stopped, the caller of `rewrite` checked
                // that both are tuples and that every index is in bounds, and a
                // full-heap pause traces the new tuple's slots afterwards, so
                // the copies need no barrier.
                unsafe {
                    let source = old.bits() as usize as *const u64;
                    let target = new.bits() as usize as *mut u64;
                    for copy in copies {
                        // Slot `i` follows the length word.
                        target
                            .add(1 + copy.to)
                            .write(source.add(1 + copy.from).read());
                    }
                }
                replacements.insert(old.bits() as usize, new.bits() as usize);
            }
            REPLACEMENTS.store(Box::into_raw(Box::new(replacements)), Ordering::Release);
        }
        _ => unreachable!("an idle request returned above"),
    }
    PHASE.store(state.request, Ordering::SeqCst);
}

/// Called with every mutator stopped, after tracing.
pub(crate) fn world_resuming() {
    let phase = PHASE.swap(IDLE, Ordering::SeqCst);
    if phase == IDLE {
        return;
    }
    let mut state = STATE.lock();
    if phase == CENSUS {
        let targets = TARGETS.swap(std::ptr::null_mut(), Ordering::AcqRel);
        // SAFETY: stored by `world_stopped`, and tracing is over.
        drop(unsafe { Box::from_raw(targets) });
        let mut found = std::mem::take(&mut *FOUND.lock());
        found.sort_unstable();
        found.dedup();
        state.found = found
            .into_iter()
            .map(|address| Value::from_raw(address as u64))
            .collect();
    } else {
        let replacements = REPLACEMENTS.swap(std::ptr::null_mut(), Ordering::AcqRel);
        // SAFETY: stored by `world_stopped`, and tracing is over.
        drop(unsafe { Box::from_raw(replacements) });
    }
    state.served = true;
}

/// Reports the objects of the request in flight as roots.
pub(crate) fn scan_roots(factory: &mut impl RootsWorkFactory<ObjectSlot>) {
    let mut state = STATE.lock();
    let State {
        old, new, found, ..
    } = &mut *state;
    if old.is_empty() && new.is_empty() && found.is_empty() {
        return;
    }
    let mut slots = RootSlotVisitor::new();
    {
        // SAFETY: called from root scanning.
        let mut visitor = unsafe {
            Visitor::new(
                VisitorKind::Slot(&mut slots as &mut dyn SlotVisitor<_>),
                None,
            )
        };
        for value in old.iter_mut().chain(new.iter_mut()).chain(found.iter_mut()) {
            // SAFETY: the vectors do not change while the world is stopped.
            unsafe { value.trace(&mut visitor) };
        }
    }
    factory.create_process_roots_work(slots.set.into_iter().collect());
}

/// Whether the pause in progress replaces objects.
#[inline(always)]
pub(crate) fn rewriting() -> bool {
    PHASE.load(Ordering::Relaxed) == REWRITE
}

/// The replacement of `object`, when the pause in progress replaces it.
pub(crate) fn replacement(object: ObjectReference) -> Option<ObjectReference> {
    if !rewriting() {
        return None;
    }
    let replacements = REPLACEMENTS.load(Ordering::Acquire);
    // SAFETY: the map lives from `world_stopped` to `world_resuming`, and the
    // phase says the pause is between them.
    let replacements = unsafe { replacements.as_ref() }?;
    let new = *replacements.get(&object.to_raw_address().as_usize())?;
    ObjectReference::from_raw_address(unsafe { mmtk::util::Address::from_usize(new) })
}

/// Records `object` when a census is looking for it. Called for every object the
/// collector scans, before its slots are updated.
#[inline]
pub(crate) fn scanned(object: GcObject) {
    if PHASE.load(Ordering::Relaxed) != CENSUS {
        return;
    }
    census_visit(object);
}

#[inline(never)]
fn census_visit(object: GcObject) {
    if object.class_id().bits() != builtin_class_ids::TUPLE {
        return;
    }
    // SAFETY: the targets live as long as the census phase.
    let Some(targets) = (unsafe { TARGETS.load(Ordering::Acquire).as_ref() }) else {
        return;
    };
    // SAFETY: the class says this is a tuple.
    let tuple = unsafe { object.to_address().as_ref::<Tuple<'static>>() };
    if tuple.len() > 0 && targets.contains(&tuple.as_slice()[0].bits()) {
        FOUND.lock().push(object.to_address().as_usize());
    }
}
