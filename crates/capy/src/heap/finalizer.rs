use std::{
    collections::{HashMap, VecDeque, hash_map::Entry},
    hash::Hash,
    sync::Arc,
};

use mmtk::{
    scheduler::GCWorker,
    util::ObjectReference,
    vm::{ObjectTracer, ObjectTracerContext, RootsWorkFactory},
};

use crate::heap::{Gc, ObjectSlot, Trace, mm::MemoryManager, sync::monitor::Monitor};

pub trait FinalizationNotify: 'static {
    fn notify_in_processing(&self);
    fn schedule(&self);
}

/// Finalizer queue for objects that are ready to be finalized.
///
/// # Safety
///
/// Types implementing this queue must not violate rooting rules. When `object` comes into the queue,
/// ensure that it is reachable by GC.
pub unsafe trait FinalizerQueue: 'static {
    /// Mark object finalizer as ready to run.
    fn mark_ready_to_run(&self, object: ObjectReference);

    /// Schedule execution of finalizers.
    fn schedule(&self);

    /// Append the address of every slot holding an object this queue has
    /// resurrected and not yet handed out. The collector treats them as
    /// roots (and updates them if the object moves), so a resurrected object
    /// stays alive until the queue releases it. The slots must stay at a
    /// stable address for the duration of the collection.
    fn ready_slots(&self, _slots: &mut Vec<ObjectSlot>) {}
}

/// A queue of objects that own something outside the heap and give it back
/// when they die, without being resurrected.
///
/// A [`FinalizerQueue`] gets its object back alive, so the collector has to
/// mark everything the object refers to, inside the pause, and keep it for
/// as long as the queue holds the object. A reclaim queue is told that the
/// object is dead instead. Nothing is marked, the object's memory goes back
/// to the collector at the end of this collection, and every weak reference
/// to it is cleared by this collection like a weak reference to any other
/// dead object.
///
/// # Safety
///
/// [`reclaim`](Self::reclaim) runs on a collector thread inside the pause.
/// It may read the non-reference fields of the dead object and must not
/// read through its references (their targets may be dead or moved), keep
/// the object's address, or take a lock a stopped mutator can hold.
pub unsafe trait ReclaimQueue: 'static {
    /// `object` is unreachable and this collection frees it. Called once,
    /// after all marking of this collection, resurrection by finalizer
    /// queues included.
    ///
    /// # Safety
    ///
    /// Only the collector calls this, with an object registered on this
    /// queue that it found unreachable.
    unsafe fn reclaim(&self, object: ObjectReference);
}

struct Key(Arc<dyn FinalizerQueue>);

impl Hash for Key {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.0).hash(state);
    }
}

impl PartialEq for Key {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for Key {}

struct State {
    candidates: VecDeque<(ObjectReference, usize)>,
    finalizers_queue_index: HashMap<Key, usize>,
    free_indexes: Vec<usize>,
    queues: Vec<Option<Arc<dyn FinalizerQueue>>>,
    notifiers: Vec<Arc<dyn FinalizationNotify>>,
    reclaim_candidates: Vec<(ObjectReference, usize)>,
    reclaim_queues: Vec<Arc<dyn ReclaimQueue>>,
}

impl State {
    fn new() -> Self {
        Self {
            candidates: VecDeque::new(),
            finalizers_queue_index: HashMap::new(),
            free_indexes: Vec::new(),
            queues: Vec::new(),
            notifiers: Vec::new(),
            reclaim_candidates: Vec::new(),
            reclaim_queues: Vec::new(),
        }
    }

    fn get_finalizer_queue_index(&mut self, queue: Arc<dyn FinalizerQueue>) -> usize {
        match self.finalizers_queue_index.entry(Key(queue.clone())) {
            Entry::Vacant(entry) => {
                let index = self.free_indexes.pop().unwrap_or_else(|| {
                    self.queues.push(None);
                    self.queues.len() - 1
                });

                self.queues[index] = Some(queue);
                entry.insert(index);
                index
            }

            Entry::Occupied(entry) => *entry.get(),
        }
    }
}

pub struct Finalizers(Monitor<State>);

impl Finalizers {
    pub(crate) fn new() -> Self {
        Self(Monitor::new(State::new()))
    }

    pub fn add_notifier(&self, notifier: Arc<dyn FinalizationNotify>) {
        let mut state = self.0.lock();
        state.notifiers.push(notifier);
    }

    pub fn register_queue<FQ>(&self, queue: Arc<FQ>) -> usize
    where
        FQ: FinalizerQueue,
    {
        self.0.lock().get_finalizer_queue_index(queue)
    }

    /// Register object as a finalization candidate. Object will be associated
    /// with the given finalizer queue. Queue is triggered once GC is completed
    /// and there are objects to finalize.
    ///
    /// Returns the index of the finalizer queue.
    ///
    /// Note that `object` might be registered multiple times, FinalizerQueue implementation
    /// is responsible for handling this.
    pub fn register_finalizer<'gc, T, FQ>(&self, queue: &Arc<FQ>, object: Gc<'gc, T>) -> usize
    where
        T: Trace + Send,
        FQ: FinalizerQueue,
    {
        let mut state = self.0.lock();
        let index = state.get_finalizer_queue_index(queue.clone());
        state
            .candidates
            .push_back((object.to_object_reference(), index));
        index
    }

    /// Register `object` on `queue`. The queue is told when the collector
    /// finds the object dead, and the object is not resurrected.
    pub fn register_reclaim<'gc, T, RQ>(&self, queue: &Arc<RQ>, object: Gc<'gc, T>)
    where
        T: Trace + Send,
        RQ: ReclaimQueue,
    {
        let mut state = self.0.lock();
        let position = state
            .reclaim_queues
            .iter()
            .position(|known| std::ptr::addr_eq(Arc::as_ptr(known), Arc::as_ptr(queue)));
        let index = position.unwrap_or_else(|| {
            state.reclaim_queues.push(queue.clone());
            state.reclaim_queues.len() - 1
        });
        state
            .reclaim_candidates
            .push((object.to_object_reference(), index));
    }

    /// Hand every dead reclaim candidate to its queue.
    pub(crate) fn process_reclaims(&self) {
        let mut state = self.0.lock();
        let state = &mut *state;
        let queues = &state.reclaim_queues;
        state.reclaim_candidates.retain_mut(|(object, queue)| {
            if crate::heap::weak::is_reachable_in_this_gc(*object) {
                *object = object.get_forwarded_object().unwrap_or(*object);
                return true;
            }
            // SAFETY: registered on this queue, and unreachable.
            unsafe { queues[*queue].reclaim(*object) };
            false
        });
    }

    /// Get finalizer queue at a specified index.
    ///
    /// # Panics
    ///
    /// Panics if queue at `index` does not exist.
    pub fn finalizer_queue(&self, index: usize) -> Arc<dyn FinalizerQueue> {
        self.0
            .lock()
            .queues
            .get(index)
            .and_then(|q| q.as_ref())
            .expect("infallible allocation callback")
            .clone()
    }

    pub(crate) fn process(
        &self,
        worker: &mut GCWorker<MemoryManager>,
        tracer_context: &mut impl ObjectTracerContext<MemoryManager>,
    ) -> bool {
        let mut state = self.0.lock();
        let mut had_some = false;

        for notifier in state.notifiers.iter() {
            notifier.notify_in_processing();
        }

        if !state.candidates.is_empty() {
            tracer_context.with_tracer(worker, |tracer| {
                let mut new_candidates = VecDeque::new();

                while let Some((object, queue_index)) = state.candidates.pop_front() {
                    let object = crate::heap::migrate::replacement(object).unwrap_or(object);
                    // A reachable object stays a candidate.
                    if object.is_reachable() {
                        new_candidates.push_back((
                            object.get_forwarded_object().unwrap_or(object),
                            queue_index,
                        ));
                        continue;
                    }
                    had_some = true;
                    // Resurrect the unreachable object and mark it ready to run.
                    let newobject = tracer.trace_object(object);
                    state.queues[queue_index]
                        .as_mut()
                        .expect("infallible allocation callback")
                        .mark_ready_to_run(newobject);
                }

                state.candidates = new_candidates;
            });
        }

        had_some
    }

    /// Report the resurrected-but-undelivered objects of every queue as
    /// roots.
    pub(crate) fn scan_ready(&self, factory: &mut impl RootsWorkFactory<ObjectSlot>) {
        let state = self.0.lock();
        let mut slots = Vec::new();
        for queue in state.queues.iter().flatten() {
            queue.ready_slots(&mut slots);
        }
        if !slots.is_empty() {
            factory.create_process_roots_work(slots);
        }
    }

    pub(crate) fn schedule(&self) {
        let state = self.0.lock();

        for queue in state.queues.iter().flatten() {
            queue.schedule();
        }

        for notifier in state.notifiers.iter() {
            notifier.schedule();
        }
    }
}

/// Define a finalizer queue type for set of objects with the same type.
#[macro_export]
macro_rules! make_finalizer_queue {
    ($gc: lifetime => $name: ident : $t: ty {
        fn schedule(&self)
            $b: block

    }) => {
        pub struct $name {
            finalizers: ::std::sync::Mutex<::std::collections::VecDeque<$crate::object::GcObject>>,
        }

        impl $name {
            pub fn new() -> ::std::sync::Arc<Self> {
                ::std::sync::Arc::new(Self {
                    finalizers: ::std::sync::Mutex::new(::std::collections::VecDeque::new()),
                })
            }

            pub fn pop_front<$gc>(
                &self,
                mc: &$crate::heap::Mutation<$gc>,
            ) -> Option<$crate::ptr::Gc<$gc, $t>> {
                let mut finalizers = self.finalizers.lock().expect("lock should not be poisoned");
                if let Some(object) = finalizers.pop_front() {
                    Some(unsafe { $crate::ptr::Gc::from_gc_object(object) })
                } else {
                    None
                }
            }

            pub fn pop_back<$gc>(
                &self,
                mc: &$crate::heap::Mutation<$gc>,
            ) -> Option<$crate::ptr::Gc<$gc, $t>> {
                let mut finalizers = self.finalizers.lock().expect("lock should not be poisoned");
                if let Some(object) = finalizers.pop_back() {
                    Some(unsafe { $crate::ptr::Gc::from_gc_object(object) })
                } else {
                    None
                }
            }

            pub fn len(&self) -> usize {
                self.finalizers.lock().expect("lock should not be poisoned").len()
            }

            pub fn is_empty(&self) -> bool {
                self.finalizers.lock().expect("lock should not be poisoned").is_empty()
            }
        }

        unsafe impl $crate::finalizer::FinalizerQueue for $name {
            fn mark_ready_to_run(&self, object: $crate::mmtk::util::ObjectReference) {
                let mut finalizers = self.finalizers.lock().expect("lock should not be poisoned");
                finalizers.push_back($crate::object::GcObject::from(object));
            }

            fn schedule(&self) {
                $b
            }
        }
    };

    ($gc: lifetime => $name: ident : $t: ty) => {
        make_finalizer_queue!($gc => $name : $t {
            fn schedule(&self) {}
        });
    };

    ($name: ident : $t: ty) => {
        make_finalizer_queue!($name: $t {
            fn schedule(&self) {}
        });
    };


}
