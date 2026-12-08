use crate::heap::collection::{Visitor, VisitorKind};
use crate::heap::{Gc, mm::MemoryManager, object::GcObject, traits::Trace};
use crate::heap::{Mutation, ObjectSlot};
use mmtk::plan::Pause;
use mmtk::{
    MMTK, memory_manager,
    scheduler::{GCWork, GCWorker, WorkBucketStage},
    util::{Address, ObjectReference},
    vm::{ObjectTracer, ObjectTracerContext, SlotVisitor, slot::Slot},
};
use parking_lot::Mutex;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicUsize, Ordering};
use std::{collections::HashMap, fmt, marker::PhantomData, ptr::NonNull};

pub struct Ephemeron<'gc, K, V: Trace> {
    key: Weak<'gc, K>,
    value: Option<V>,
}

impl<'gc, K, V: Trace> Ephemeron<'gc, K, V> {
    pub fn new(key: impl Into<Weak<'gc, K>>, value: V) -> Self {
        Self {
            key: key.into(),
            value: Some(value),
        }
    }

    pub fn broken() -> Self {
        Self {
            key: Weak::new(),
            value: None,
        }
    }

    pub fn is_broken(&self) -> bool {
        self.key.is_broken()
    }

    pub fn key(&self) -> Weak<'gc, K> {
        self.key
    }

    pub fn value(&self) -> Option<&V> {
        self.value.as_ref()
    }
}

unsafe impl<'gc, K, V: Trace> Trace for Ephemeron<'gc, K, V> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        visitor.register_for_weak_processing();
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut WeakProcessor) {
        unsafe { self.key.process_weak_refs(weak_processor) };

        if self.key.is_broken() {
            self.value = None;
        }

        let Some(value) = self.value.as_mut() else {
            return;
        };
        let mut vis = weak_processor.visitor();

        // SAFETY: Tracing the value here is safe. If the GC has not traced the
        // value or its internals yet, it traces them after this function returns.
        unsafe {
            value.trace(&mut vis);
        }
    }
}

impl<'gc, K: fmt::Debug, V: fmt::Debug + Trace> fmt::Debug for Ephemeron<'gc, K, V> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Ephemeron").finish()
    }
}

pub struct Weak<'gc, T: ?Sized> {
    pub(crate) ptr: Option<NonNull<T>>,
    pub(crate) pd: PhantomData<&'gc mut T>,
}

impl<'gc> fmt::Debug for Weak<'gc, dyn Trace> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Weak").field("ptr", &self.ptr).finish()
    }
}

impl<'gc, T: ?Sized> Copy for Weak<'gc, T> {}
impl<'gc, T: ?Sized> Clone for Weak<'gc, T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'gc, T> Weak<'gc, T> {
    pub const fn new() -> Self {
        Self {
            ptr: None,
            pd: PhantomData,
        }
    }

    pub fn upgrade(self, mc: impl Into<Mutation<'gc>>) -> Option<Gc<'gc, T>> {
        let mc = mc.into();
        self.ptr.map(|ptr| unsafe {
            // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
            mc.thread().mutator_unchecked().barrier.load_weak_reference(
                ObjectReference::from_raw_address_unchecked(Address::from_ptr(ptr.as_ptr())),
            );
            Gc::from_ptr(ptr.as_ptr())
        })
    }

    /// Upgrades without barriers.
    /// # Safety
    /// May be undefined behavior during a concurrent GC.
    pub unsafe fn upgrade_unchecked(self) -> Option<Gc<'gc, T>> {
        self.ptr.map(|ptr| unsafe { Gc::from_ptr(ptr.as_ptr()) })
    }

    pub fn is_broken(self) -> bool {
        self.ptr.is_none()
    }
}

impl<'gc, T> Default for Weak<'gc, T> {
    fn default() -> Self {
        Self::new()
    }
}

pub struct WeakProcessor<'a> {
    pub(crate) tracer: &'a mut dyn ObjectTracer,
    /// Set when processing marked an object that was not reachable before, so
    /// the caller must run another round to trace through it.
    pub(crate) has_any: bool,
}

/// Whether `object` is live for weak processing and finalization.
///
/// A nursery collection of a generational plan only traces the nursery (and
/// large objects allocated since the last collection): every other object is
/// left unvisited and unmarked, so `is_reachable` calls a live mature or
/// non-moving object dead. Such an object is live by definition of a nursery
/// collection, and it is not moved by it. The same holds for every object
/// outside the collection set of a Regional partial collection.
pub(crate) fn is_reachable_in_this_gc(object: ObjectReference) -> bool {
    if object.is_reachable() {
        return true;
    }
    if regional_partial_collection() && !mmtk::plan::regional_cards::in_collection_set(object) {
        return true;
    }
    crate::heap::GarbageCollector::get()
        .mmtk
        .get_plan()
        .generational()
        .is_some_and(|plan| plan.is_current_gc_nursery() && !plan.is_object_in_nursery(object))
}

fn regional_partial_collection() -> bool {
    crate::heap::mutator::regional_plan()
        && crate::heap::GarbageCollector::get()
            .mmtk
            .get_plan()
            .concurrent()
            .is_some_and(|plan| plan.current_pause() == Some(Pause::Nursery))
}

fn partial_collection_during_mark() -> bool {
    crate::heap::GarbageCollector::get()
        .mmtk
        .get_plan()
        .concurrent()
        .is_some_and(|plan| {
            plan.concurrent_work_in_progress() && plan.current_pause() == Some(Pause::Nursery)
        })
}

impl<'a> WeakProcessor<'a> {
    /// Breaks the weak pointer, or keeps it and updates it if the target moved.
    pub fn process_weak<T: Sized>(&mut self, weak: &mut Weak<'_, T>) {
        let Some(object_reference) = weak
            .ptr
            .map(|p| p.as_ptr() as *const u8)
            .map(Address::from_ptr)
            .and_then(ObjectReference::from_raw_address)
        else {
            weak.ptr = None;
            return;
        };

        let object_reference =
            crate::heap::migrate::replacement(object_reference).unwrap_or(object_reference);

        if is_reachable_in_this_gc(object_reference) {
            let new_object_reference = object_reference
                .get_forwarded_object()
                .unwrap_or(object_reference);

            weak.ptr = NonNull::new(new_object_reference.to_raw_address().to_mut_ptr());
        } else {
            weak.ptr = None;
        }
    }

    pub fn process<T: Trace>(&mut self, value: &mut T) {
        unsafe {
            value.process_weak_refs(self);
        }
    }

    /// Returns the new reference if moved, the old one if live, `GcObject::NULL` if dead.
    /// # Safety
    /// `object` must be a valid GC object.
    #[must_use]
    pub unsafe fn is_live_object(&self, object: GcObject) -> GcObject {
        let Some(object_reference) = object.to_object_reference() else {
            return GcObject::NULL;
        };

        let object_reference =
            crate::heap::migrate::replacement(object_reference).unwrap_or(object_reference);

        if is_reachable_in_this_gc(object_reference) {
            let new = object_reference
                .get_forwarded_object()
                .unwrap_or(object_reference);

            GcObject::from(new)
        } else {
            GcObject::NULL
        }
    }

    pub fn visitor<'b>(&'b mut self) -> Visitor<'b> {
        unsafe {
            Visitor::new(
                VisitorKind::Slot(self as &mut dyn SlotVisitor<ObjectSlot>),
                None,
            )
        }
    }
}

impl<'a> SlotVisitor<ObjectSlot> for WeakProcessor<'a> {
    fn visit_slot(&mut self, slot: ObjectSlot) {
        let Some(obj) = slot.load() else {
            return;
        };

        // Only newly marked objects count as work: re-visiting an already
        // reachable one must not keep weak processing from converging.
        if !is_reachable_in_this_gc(obj) {
            self.has_any = true;
        }

        let new = self.tracer.trace_object(obj);
        slot.store(new);
    }
}

pub(crate) enum WeakRun {
    Done { dirty: bool },
    Scheduled,
}

pub enum WeakCallback {
    Object(ObjectReference),
    Closure(Box<dyn FnOnce(&mut WeakProcessor) + Send + Sync>),
}

static TOKEN: AtomicU32 = AtomicU32::new(0);

#[derive(Copy, Clone, PartialEq, Eq, Debug, Hash)]
pub struct WeakCallbackToken(u32);

type WeakCallbackMap = HashMap<WeakCallbackToken, Box<dyn Fn(&mut WeakProcessor) + Send + Sync>>;

const HOLDER_SHARDS: usize = 64;
/// Below this many holders, scheduling packets costs more than it saves.
const PARALLEL_HOLDER_THRESHOLD: usize = 4096;
const HOLDER_CHUNK: usize = 2048;

fn holder_shard() -> usize {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    thread_local! {
        static SHARD: usize = NEXT.fetch_add(1, Ordering::Relaxed) % HOLDER_SHARDS;
    }
    SHARD.with(|s| *s)
}

struct HolderRound {
    dirty: AtomicBool,
    retain: Option<bool>,
    retained: Mutex<Vec<ObjectReference>>,
}

struct WeakHolderChunk<C: ObjectTracerContext<MemoryManager>> {
    objects: Vec<ObjectReference>,
    tracer_context: C,
    round: Arc<HolderRound>,
}

impl<C: ObjectTracerContext<MemoryManager>> GCWork<MemoryManager> for WeakHolderChunk<C> {
    fn do_work(
        &mut self,
        worker: &mut GCWorker<MemoryManager>,
        _mmtk: &'static MMTK<MemoryManager>,
    ) {
        let round = &self.round;
        let objects = &self.objects;
        let mut retained = Vec::new();
        let dirty = self.tracer_context.with_tracer(worker, |tracer| {
            let mut weak_processor = WeakProcessor {
                tracer,
                has_any: false,
            };
            process_holders(objects, round.retain, &mut retained, &mut weak_processor);
            weak_processor.has_any
        });
        if dirty {
            round.dirty.store(true, Ordering::Relaxed);
        }
        if !retained.is_empty() {
            round.retained.lock().extend(retained);
        }
    }
}

/// `retain` is `None` outside Regional plans; otherwise whether to remember the survivors.
fn process_holders(
    objects: &[ObjectReference],
    retain: Option<bool>,
    retained: &mut Vec<ObjectReference>,
    weak_processor: &mut WeakProcessor,
) {
    let Some(retain) = retain else {
        for &obj in objects {
            GcObject::from(obj).process_weak_refs(weak_processor);
        }
        return;
    };
    // The set may hold objects registered in earlier pauses of a global mark.
    // Since then they may have died, or this collection may have moved them.
    for &obj in objects {
        if !is_reachable_in_this_gc(obj) {
            continue;
        }
        let obj = obj.get_forwarded_object().unwrap_or(obj);
        GcObject::from(obj).process_weak_refs(weak_processor);
        if retain {
            retained.push(obj);
        }
    }
}

pub(crate) struct WeakProcessingState {
    weak_callbacks: Mutex<WeakCallbackMap>,
    /// Sharded per thread so tracing workers do not contend on one lock.
    holders: Vec<Mutex<Vec<ObjectReference>>>,
    roots_with_weak_refs: Mutex<Vec<*mut dyn Trace>>,
    /// Objects with weak references that a Regional partial collection processed while a
    /// global mark was running. The end of the mark has to process them too.
    retained_for_mark: Mutex<Vec<ObjectReference>>,
    /// Holder packets are in flight; the next round collects their result.
    round: Mutex<Option<Arc<HolderRound>>>,
}

impl WeakProcessingState {
    pub(crate) fn new() -> Self {
        Self {
            weak_callbacks: Mutex::new(HashMap::new()),
            holders: (0..HOLDER_SHARDS).map(|_| Mutex::new(Vec::new())).collect(),
            roots_with_weak_refs: Mutex::new(Vec::new()),
            retained_for_mark: Mutex::new(Vec::new()),
            round: Mutex::new(None),
        }
    }

    pub fn add_object_with_weak_ref(&self, obj: ObjectReference) {
        self.holders[holder_shard()].lock().push(obj);
    }

    pub(crate) fn clear_roots(&self) {
        self.roots_with_weak_refs.lock().clear();
    }

    /// At the end of a Regional pause, bring the retained objects back for the next one.
    pub(crate) fn restore_retained(&self) {
        let retained = std::mem::take(&mut *self.retained_for_mark.lock());
        self.holders[holder_shard()].lock().extend(retained);
    }

    pub fn add_root_with_weak_ref(&self, obj: *mut dyn Trace) {
        self.roots_with_weak_refs.lock().push(obj);
    }

    fn take_holders(&self) -> Vec<ObjectReference> {
        let mut all = Vec::new();
        for shard in &self.holders {
            let mut shard = shard.lock();
            if all.is_empty() {
                std::mem::swap(&mut all, &mut *shard);
            } else {
                all.append(&mut shard);
            }
            if shard.capacity() > 1 << 14 {
                *shard = Vec::new();
            }
        }
        all
    }

    /// Returns whether anything was marked, and whether holder packets were scheduled. When
    /// they were, the caller must do nothing else this round and run again once they drain:
    /// finalizers and constraints have to see everything the holders mark.
    pub fn run(
        &self,
        worker: &mut GCWorker<MemoryManager>,
        tracer_context: &mut impl ObjectTracerContext<MemoryManager>,
    ) -> WeakRun {
        let mut packets_dirty = false;
        if let Some(round) = self.round.lock().take() {
            packets_dirty = round.dirty.load(Ordering::Relaxed);
            let retained = std::mem::take(&mut *round.retained.lock());
            self.retained_for_mark.lock().extend(retained);
        }

        let mut holders = self.take_holders();
        if holders.is_empty()
            && self.roots_with_weak_refs.lock().is_empty()
            && self.weak_callbacks.lock().is_empty()
        {
            return WeakRun::Done {
                dirty: packets_dirty,
            };
        }

        let regional = crate::heap::mutator::regional_plan();
        let retain = regional.then(partial_collection_during_mark);
        let concurrent = crate::heap::GarbageCollector::get()
            .mmtk
            .get_plan()
            .concurrent()
            .is_some();
        if regional || concurrent {
            // A concurrent or Regional collection may scan an object more than once.
            holders.sort_unstable_by_key(|o| o.to_raw_address());
            holders.dedup();
        }
        super::gcprof::note_weak_holders(holders.iter().map(|o| GcObject::from(*o)));

        if holders.len() >= PARALLEL_HOLDER_THRESHOLD {
            let round = Arc::new(HolderRound {
                dirty: AtomicBool::new(false),
                retain,
                retained: Mutex::new(Vec::new()),
            });
            let workers = std::thread::available_parallelism().map_or(1, |n| n.get());
            let chunk = holders.len().div_ceil(workers * 4).max(HOLDER_CHUNK);
            let packets = holders
                .chunks(chunk)
                .map(|objects| {
                    Box::new(WeakHolderChunk {
                        objects: objects.to_vec(),
                        tracer_context: tracer_context.clone(),
                        round: Arc::clone(&round),
                    }) as Box<dyn GCWork<MemoryManager>>
                })
                .collect();
            *self.round.lock() = Some(round);
            memory_manager::add_work_packets(
                &crate::heap::GarbageCollector::get().mmtk,
                WorkBucketStage::VMRefClosure,
                packets,
            );
            return WeakRun::Scheduled;
        }

        let dirty = tracer_context.with_tracer(worker, |tracer| {
            let mut weak_processor = WeakProcessor {
                tracer,
                has_any: false,
            };

            let objects_timer = super::gcprof::time(super::gcprof::Phase::WeakObjects);
            let mut retained = Vec::new();
            process_holders(&holders, retain, &mut retained, &mut weak_processor);
            self.retained_for_mark.lock().extend(retained);
            drop(objects_timer);

            let _roots_timer = super::gcprof::time(super::gcprof::Phase::WeakRoots);
            let mut roots = self.roots_with_weak_refs.lock();

            for root in roots.drain(..) {
                let obj = unsafe { &mut *root };
                unsafe {
                    obj.process_weak_refs(&mut weak_processor);
                }
            }

            for callback in self.weak_callbacks.lock().iter() {
                (callback.1)(&mut weak_processor);
            }

            weak_processor.has_any
        });
        WeakRun::Done {
            dirty: dirty || packets_dirty,
        }
    }

    pub fn add_weak_callback<F>(&self, callback: F) -> WeakCallbackToken
    where
        F: Fn(&mut WeakProcessor) + Send + Sync + 'static,
    {
        let mut callbacks = self.weak_callbacks.lock();
        let token = WeakCallbackToken(TOKEN.fetch_add(1, std::sync::atomic::Ordering::SeqCst));
        callbacks.insert(token, Box::new(callback));
        token
    }

    pub fn remove_weak_callback(&self, token: WeakCallbackToken) {
        self.weak_callbacks.lock().remove(&token);
    }
}
