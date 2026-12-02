use super::*;
use crate::heap::cell::Lock;
use crate::heap::object::builtin_class_ids;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicBool, AtomicPtr, AtomicU64, AtomicUsize};

pub struct Condition {
    pub(crate) _unused: u64,
}

unsafe impl Trace for Condition {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        let _ = visitor;
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

pub struct Mutex {
    pub(crate) reentrant: bool,
    pub(crate) state: parking_lot::Mutex<MutexState>,
}

#[derive(Default)]
pub(crate) struct MutexState {
    /// Owner token, `0` when unowned.
    pub(crate) owner: u64,
    pub(crate) count: usize,
    /// The owner died holding the lock; reported once to the next acquirer (SRFI-18).
    pub(crate) abandoned: bool,
}

unsafe impl Trace for Mutex {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        let _ = visitor;
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

unsafe impl ClassTagged for Mutex {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::MUTEX];

    const TYPE_NAME: &'static str = "mutex";
}

unsafe impl ClassTagged for Condition {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CONDITION];

    const TYPE_NAME: &'static str = "condition";
}

#[repr(C)]
pub struct ThreadObject<'gc> {
    pub(crate) entrypoint: Lock<Option<Value<'gc>>>,
    /// Allocated by the first `enqueue_interrupt`, to avoid a malloc on every spawn.
    pub(crate) pending_interrupts: AtomicPtr<PendingInterruptQueue>,
    /// Native thread to interrupt when this is not a virtual thread; zero when unused.
    pub(crate) runtime_thread: AtomicUsize,
    /// Virtual thread to interrupt; zero when unbound (ids start at 1).
    pub(crate) virtual_thread: AtomicU64,
    pub(crate) interrupt_level: AtomicUsize,
    /// Set when the thread has finished; joiners wait on it.
    pub(crate) done: parking_lot::Mutex<bool>,
    /// Escape continuation of the body; a kill invokes it so `dynamic-wind` after-thunks run.
    pub(crate) unwind_k: Lock<Option<Value<'gc>>>,
    /// Set by `thread-terminate!`.
    pub(crate) killed: AtomicBool,
    /// Set at spawn so a kill can reach a thread that has not bound itself yet.
    pub(crate) kill_target: AtomicU64,
    /// Held mutexes by address, rooted here; force-released and abandoned if the thread finishes.
    pub(crate) held: parking_lot::Mutex<Vec<(usize, Value<'static>)>>,
    /// Join queue key: a counter with the top bit set, so it survives object moves and
    /// cannot equal a mutex or condition address.
    pub(crate) join_key: usize,
}

pub(crate) static NEXT_JOIN_KEY: AtomicUsize = AtomicUsize::new(0);

pub(crate) struct PendingInterruptQueue {
    pub(crate) queue: parking_lot::Mutex<VecDeque<Value<'static>>>,
}

unsafe impl<'gc> Trace for ThreadObject<'gc> {
    unsafe fn trace(&mut self, visitor: &mut crate::heap::Visitor) {
        unsafe {
            self.entrypoint.trace(visitor);
            self.unwind_k.trace(visitor);
            for (_, value) in self.held.get_mut().iter_mut() {
                visitor.trace(value);
            }
            if let Some(queue) = self.pending_interrupts.get_mut().as_mut() {
                for value in queue.queue.get_mut().iter_mut() {
                    visitor.trace(value);
                }
            }
        }
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        unsafe {
            self.entrypoint.process_weak_refs(weak_processor);
            self.unwind_k.process_weak_refs(weak_processor);
            if let Some(queue) = self.pending_interrupts.get_mut().as_mut() {
                for value in queue.queue.get_mut().iter_mut() {
                    value.process_weak_refs(weak_processor);
                }
            }
        }
    }
}

unsafe impl<'gc> ClassTagged for ThreadObject<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::THREAD];

    const TYPE_NAME: &'static str = "thread";
}
