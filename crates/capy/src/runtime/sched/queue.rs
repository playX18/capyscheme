//! Run queues: a local queue per worker, a global injector, and stealing. Queues have
//! [`NLEVELS`] levels, served most urgent first; levels move as threads run (see
//! `next_level`) and sysmon periodically resets queued ones to base to prevent starvation.
//! A worker pops its front (hot wakeups and spawns are pushed there); yields and
//! preemptions go to the back, where thieves also take. One worker means plain FIFO.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, OnceLock};
use std::time::Duration;

use parking_lot::{Condvar, Mutex};

use super::scheduler::{NLEVELS, NO_AFFINITY, Task};
use crate::heap::sync::thread::{Thread, VirtualThread};
use crate::runtime::fluids::DynamicState;
use crate::runtime::interp::stack::StackPool;

/// Bounds the latency of a lost notify.
const IDLE_RECHECK: Duration = Duration::from_millis(10);

/// Dispatches between global-queue checks (from Go).
const GLOBAL_CHECK_INTERVAL: u64 = 61;

/// Dispatches between picks of the least urgent local level, so demoted threads run.
const STARVATION_INTERVAL: u64 = 16;

/// Spins before sleeping on the condvar.
const IDLE_SPINS: usize = 1024;

/// Dead thread headers kept per worker before spilling to the global list.
const GFREE_LOCAL_MAX: usize = 64;

/// Headers taken from the global list when the local one is empty.
const GFREE_REFILL: usize = 32;

/// Pooled per worker for the next spawns.
pub(crate) const DYNAMIC_POOL_MAX: usize = 64;

/// Valid until the next collection.
pub(crate) struct PooledDynamic(pub(crate) DynamicState<'static>);

// SAFETY: reached only through the `dynamic_pool` mutex, no thread-affine data, and a
// collection clears the pools.
unsafe impl Send for PooledDynamic {}

pub(crate) struct FreeG(pub(crate) Box<VirtualThread>);

// SAFETY: a parked header belongs to a dead thread on a locked free list, so nothing
// else references it.
unsafe impl Send for FreeG {}

fn gfree_spill_count(len: usize) -> usize {
    // From Go: above the high watermark, move half to the global list.
    if len > GFREE_LOCAL_MAX { len / 2 } else { 0 }
}

/// A FIFO per level, level `0` served first.
pub(crate) struct LevelQueue<T> {
    levels: [VecDeque<T>; NLEVELS as usize],
    len: usize,
    /// Bit `i`: level `i` is non-empty.
    mask: u8,
}

impl<T> LevelQueue<T> {
    pub(crate) fn new() -> Self {
        Self {
            levels: std::array::from_fn(|_| VecDeque::new()),
            len: 0,
            mask: 0,
        }
    }

    pub(crate) fn len(&self) -> usize {
        self.len
    }

    pub(crate) fn mask(&self) -> u8 {
        self.mask
    }

    /// `front` is the hot end.
    pub(crate) fn push(&mut self, item: T, level: u8, front: bool) {
        let level = usize::from(level).min(NLEVELS as usize - 1);
        let items = &mut self.levels[level];
        if front {
            items.push_front(item);
        } else {
            items.push_back(item);
        }
        self.len += 1;
        self.mask |= 1u8 << level;
    }

    /// `level` must be non-empty.
    fn pop_at(&mut self, level: usize, back: bool) -> Option<T> {
        let items = &mut self.levels[level];
        let item = if back {
            items.pop_back()
        } else {
            items.pop_front()
        }?;
        self.len -= 1;
        if items.is_empty() {
            self.mask &= !(1u8 << level);
        }
        Some(item)
    }

    pub(crate) fn pop_best(&mut self) -> Option<T> {
        if self.mask == 0 {
            return None;
        }
        self.pop_at(self.mask.trailing_zeros() as usize, false)
    }

    pub(crate) fn pop_worst(&mut self) -> Option<T> {
        if self.mask == 0 {
            return None;
        }
        self.pop_at((u8::BITS - 1 - self.mask.leading_zeros()) as usize, false)
    }

    /// Takes up to half of the most urgent level from its back; refused items keep their order.
    pub(crate) fn steal_half(&mut self, takeable: impl Fn(&T) -> bool) -> Vec<T> {
        if self.mask == 0 {
            return Vec::new();
        }
        let level = self.mask.trailing_zeros() as usize;
        let want = self.levels[level].len().div_ceil(2);
        let mut taken = Vec::with_capacity(want);
        let mut kept = Vec::new();
        while taken.len() < want {
            let Some(item) = self.pop_at(level, true) else {
                break;
            };
            if takeable(&item) {
                taken.push(item);
            } else {
                kept.push(item);
            }
        }
        for item in kept.into_iter().rev() {
            self.levels[level].push_back(item);
            self.len += 1;
            self.mask |= 1u8 << level;
        }
        taken
    }

    /// Keeps relative order, level by level.
    pub(crate) fn rebucket(&mut self, mut level_of: impl FnMut(&T) -> u8) {
        let mut all = Vec::with_capacity(self.len);
        for items in &mut self.levels {
            all.extend(items.drain(..));
        }
        self.mask = 0;
        for item in all {
            let level = level_of(&item).min(NLEVELS - 1) as usize;
            self.levels[level].push_back(item);
            self.mask |= 1u8 << level;
        }
    }

    /// Most urgent first.
    pub(crate) fn for_each(&self, mut f: impl FnMut(&T)) {
        for items in &self.levels {
            for item in items {
                f(item);
            }
        }
    }
}

/// Lock-free view of a [`LevelQueue`].
pub(crate) struct Summary {
    len: AtomicUsize,
    mask: AtomicU8,
}

impl Summary {
    fn new() -> Self {
        Self {
            len: AtomicUsize::new(0),
            mask: AtomicU8::new(0),
        }
    }

    /// Readers take these values as hints.
    fn publish<T>(&self, queue: &LevelQueue<T>) {
        self.len.store(queue.len(), Ordering::Relaxed);
        self.mask.store(queue.mask(), Ordering::Relaxed);
    }

    fn len(&self) -> usize {
        self.len.load(Ordering::Relaxed)
    }

    fn mask(&self) -> u8 {
        self.mask.load(Ordering::Relaxed)
    }
}

fn level_of(task: &Task) -> u8 {
    task.level.load(Ordering::Relaxed).min(NLEVELS - 1)
}

/// Returns the base level.
fn reset_to_base(task: &Task) -> u8 {
    let base = task.base.load(Ordering::Relaxed);
    task.level.store(base, Ordering::Relaxed);
    base
}

pub(crate) struct WorkerSlot {
    /// Dead thread headers.
    gfree: Mutex<Vec<FreeG>>,
    local: Mutex<LevelQueue<Arc<Task>>>,
    /// Lets thieves skip empty queues and pick a level without locking.
    local_sum: Summary,
    /// `NLEVELS` while no thread runs.
    pub(crate) running_level: AtomicU8,
    /// Set once the worker has bound itself.
    pub(crate) thread: OnceLock<&'static Thread>,
    pub(crate) running_loop: AtomicBool,
    /// `0` when idle.
    pub(crate) slice_id: AtomicU64,
    /// Of threads that finished here.
    pub(crate) stack_pool: StackPool,
    /// Of threads that finished here.
    pub(crate) dynamic_pool: Mutex<Vec<PooledDynamic>>,
}

pub(crate) struct Shared {
    /// Overflow of the per-worker lists.
    gfree_global: Mutex<Vec<FreeG>>,
    global: Mutex<LevelQueue<Arc<Task>>>,
    global_sum: Summary,
    pub(crate) slots: Vec<WorkerSlot>,
    /// Sysmon preempts only when nonzero.
    queued: AtomicUsize,
    idle: AtomicUsize,
    /// Spinning in `acquire`.
    searching: AtomicUsize,
    sleep: Mutex<()>,
    sleep_cv: Condvar,
    pub(crate) stack_bytes: usize,
    pub(crate) quantum: Duration,
    /// One worker: every push goes to the back and nothing is stolen.
    pub(crate) fifo: bool,
    pub(crate) stop: AtomicBool,
    /// Workers inside their loop, including a calling-thread worker 0.
    running: AtomicUsize,
}

/// Dispatch counter and steal RNG.
pub(crate) struct WorkerRng {
    tick: u64,
    state: u64,
}

impl WorkerRng {
    pub(crate) fn new(worker: usize) -> Self {
        Self {
            tick: 0,
            state: 0x9E37_79B9_7F4A_7C15 ^ (worker as u64 + 1),
        }
    }

    fn next(&mut self) -> u64 {
        // xorshift64*
        self.state ^= self.state >> 12;
        self.state ^= self.state << 25;
        self.state ^= self.state >> 27;
        self.state.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }
}

impl Shared {
    pub(crate) fn new(workers: usize, stack_bytes: usize, quantum: Duration) -> Self {
        Self {
            gfree_global: Mutex::new(Vec::new()),
            global: Mutex::new(LevelQueue::new()),
            global_sum: Summary::new(),
            slots: (0..workers)
                .map(|_| WorkerSlot {
                    gfree: Mutex::new(Vec::new()),
                    local: Mutex::new(LevelQueue::new()),
                    local_sum: Summary::new(),
                    running_level: AtomicU8::new(NLEVELS),
                    thread: OnceLock::new(),
                    running_loop: AtomicBool::new(false),
                    slice_id: AtomicU64::new(0),
                    stack_pool: StackPool::new(),
                    dynamic_pool: Mutex::new(Vec::new()),
                })
                .collect(),
            queued: AtomicUsize::new(0),
            idle: AtomicUsize::new(0),
            searching: AtomicUsize::new(0),
            sleep: Mutex::new(()),
            sleep_cv: Condvar::new(),
            stack_bytes,
            quantum,
            fifo: workers == 1,
            stop: AtomicBool::new(false),
            running: AtomicUsize::new(0),
        }
    }

    pub(crate) fn gfree_get(&self, w: Option<usize>) -> Option<Box<VirtualThread>> {
        let Some(w) = w else {
            return self.gfree_global.lock().pop().map(|g| g.0);
        };
        let mut local = self.slots[w].gfree.lock();
        if local.is_empty() {
            let mut global = self.gfree_global.lock();
            let take = global.len().min(GFREE_REFILL);
            let at = global.len() - take;
            local.extend(global.drain(at..));
        }
        local.pop().map(|g| g.0)
    }

    pub(crate) fn gfree_put(&self, w: usize, g: Box<VirtualThread>) {
        let mut local = self.slots[w].gfree.lock();
        local.push(FreeG(g));
        let spill = gfree_spill_count(local.len());
        if spill > 0 {
            let at = local.len() - spill;
            self.gfree_global.lock().extend(local.drain(at..));
        }
    }

    pub(crate) fn worker_started(&self) {
        self.running.fetch_add(1, Ordering::SeqCst);
    }

    pub(crate) fn worker_stopped(&self) {
        self.running.fetch_sub(1, Ordering::SeqCst);
    }

    pub(crate) fn running_workers(&self) -> usize {
        self.running.load(Ordering::SeqCst)
    }

    pub(crate) fn queued(&self) -> usize {
        self.queued.load(Ordering::SeqCst)
    }

    /// A queued task will then be picked up without preempting anyone.
    pub(crate) fn worker_free(&self) -> bool {
        self.idle.load(Ordering::SeqCst) > 0 || self.searching.load(Ordering::SeqCst) > 0
    }

    /// Whether a global or worker-`w` task is more urgent than `running`.
    pub(crate) fn outranked(&self, w: usize, running: u8) -> bool {
        let more_urgent = |mask: u8| mask != 0 && mask.trailing_zeros() < u32::from(running);
        more_urgent(self.global_sum.mask()) || more_urgent(self.slots[w].local_sum.mask())
    }

    /// Called periodically by sysmon so demoted threads compete again.
    pub(crate) fn boost(&self) {
        {
            let mut global = self.global.lock();
            global.rebucket(|task| reset_to_base(task));
            self.global_sum.publish(&global);
        }
        for slot in &self.slots {
            let mut local = slot.local.lock();
            local.rebucket(|task| reset_to_base(task));
            slot.local_sum.publish(&local);
        }
    }

    /// `front` is the LIFO hot end.
    pub(crate) fn push_local(&self, w: usize, task: Arc<Task>, front: bool) {
        self.queued.fetch_add(1, Ordering::SeqCst);
        {
            let slot = &self.slots[w];
            let level = level_of(&task);
            let mut local = slot.local.lock();
            local.push(task, level, front && !self.fifo);
            slot.local_sum.publish(&local);
        }
        self.wake_one();
    }

    pub(crate) fn push_global(&self, task: Arc<Task>) {
        self.queued.fetch_add(1, Ordering::SeqCst);
        {
            let level = level_of(&task);
            let mut global = self.global.lock();
            global.push(task, level, false);
            self.global_sum.publish(&global);
        }
        self.wake_one();
    }

    /// Wakes `w` itself: `wake_one` could pick a worker that cannot take the task.
    pub(crate) fn push_pinned(&self, w: usize, task: Arc<Task>) {
        self.queued.fetch_add(1, Ordering::SeqCst);
        {
            let slot = &self.slots[w];
            let level = level_of(&task);
            let mut local = slot.local.lock();
            local.push(task, level, false);
            slot.local_sum.publish(&local);
        }
        let _guard = self.sleep.lock();
        self.sleep_cv.notify_all();
    }

    pub(crate) fn requeue_yielded(&self, w: usize, task: Arc<Task>) {
        match task.affinity.load(Ordering::SeqCst) {
            NO_AFFINITY => self.push_local(w, task, false),
            target => self.push_pinned(target, task),
        }
    }

    /// A pinned thread returns to the worker it parked on.
    pub(crate) fn enqueue_woken(&self, task: Arc<Task>, origin: Option<usize>) {
        let affinity = task.affinity.load(Ordering::SeqCst);
        if affinity != NO_AFFINITY {
            self.push_pinned(affinity, task);
            return;
        }
        if task.pins.load(Ordering::SeqCst) > 0 {
            let home = task.home.load(Ordering::SeqCst);
            self.push_local(home, task, false);
            return;
        }
        match origin {
            Some(w) => self.push_local(w, task, true),
            None => self.push_global(task),
        }
    }

    /// Only if no worker is already searching.
    fn wake_one(&self) {
        if self.idle.load(Ordering::SeqCst) > 0 && self.searching.load(Ordering::SeqCst) == 0 {
            let _guard = self.sleep.lock();
            self.sleep_cv.notify_one();
        }
    }

    fn taken(&self, task: Arc<Task>) -> Arc<Task> {
        self.queued.fetch_sub(1, Ordering::SeqCst);
        task
    }

    fn pop_global(&self) -> Option<Arc<Task>> {
        if self.global_sum.len() == 0 {
            return None;
        }
        let mut global = self.global.lock();
        let task = global.pop_best()?;
        self.global_sum.publish(&global);
        drop(global);
        Some(self.taken(task))
    }

    /// `worst` takes the least urgent.
    fn pop_local(&self, w: usize, worst: bool) -> Option<Arc<Task>> {
        let slot = &self.slots[w];
        let task = {
            let mut local = slot.local.lock();
            let task = if worst {
                local.pop_worst()?
            } else {
                local.pop_best()?
            };
            slot.local_sum.publish(&local);
            task
        };
        Some(self.taken(task))
    }

    /// Order: global every `GLOBAL_CHECK_INTERVAL`th dispatch, local (least urgent every
    /// `STARVATION_INTERVAL`th), global, then stealing.
    fn find(&self, w: usize, rng: &mut WorkerRng) -> Option<Arc<Task>> {
        if self.queued.load(Ordering::SeqCst) == 0 {
            return None;
        }
        rng.tick += 1;
        if self.fifo {
            // One worker: global first, so an outside wake cannot wait behind a yielding thread.
            return self.pop_global().or_else(|| self.pop_local(w, false));
        }
        if rng.tick.is_multiple_of(GLOBAL_CHECK_INTERVAL)
            && let Some(task) = self.pop_global()
        {
            return Some(task);
        }
        let worst = rng.tick.is_multiple_of(STARVATION_INTERVAL);
        if let Some(task) = self.pop_local(w, worst) {
            return Some(task);
        }
        if let Some(task) = self.pop_global() {
            return Some(task);
        }
        self.steal(w, rng)
    }

    /// Tries random victims for half their most urgent level, skipping pinned threads; the
    /// first stolen task runs now, the rest are queued here.
    fn steal(&self, w: usize, rng: &mut WorkerRng) -> Option<Arc<Task>> {
        let n = self.slots.len();
        for _ in 0..n {
            let victim = (rng.next() % n as u64) as usize;
            if victim == w || self.slots[victim].local_sum.mask() == 0 {
                continue;
            }
            let stolen = {
                let slot = &self.slots[victim];
                let mut queue = slot.local.lock();
                let stolen = queue.steal_half(|task| {
                    task.pins.load(Ordering::SeqCst) == 0
                        && task.affinity.load(Ordering::SeqCst) == NO_AFFINITY
                });
                slot.local_sum.publish(&queue);
                stolen
            };
            if stolen.is_empty() {
                continue;
            }
            let mut stolen = stolen.into_iter();
            let first = stolen.next().expect("nonempty");
            let slot = &self.slots[w];
            let mut local = slot.local.lock();
            for task in stolen {
                let level = level_of(&task);
                local.push(task, level, false);
            }
            slot.local_sum.publish(&local);
            drop(local);
            return Some(self.taken(first));
        }
        None
    }

    pub(crate) fn acquire(&self, w: usize, rng: &mut WorkerRng) -> Option<Arc<Task>> {
        loop {
            if self.stop.load(Ordering::SeqCst) {
                return None;
            }

            crate::heap::sync::thread::Thread::block_if_gc_requested();

            if let Some(task) = self.find(w, rng) {
                return Some(task);
            }
            self.searching.fetch_add(1, Ordering::SeqCst);
            let mut found = None;
            for _ in 0..IDLE_SPINS {
                std::hint::spin_loop();
                if let Some(task) = self.find(w, rng) {
                    found = Some(task);
                    break;
                }
            }
            let last = self.searching.fetch_sub(1, Ordering::SeqCst) == 1;
            if let Some(task) = found {
                // The last searcher hands the search on: pushes during it woke nobody.
                if last && self.queued.load(Ordering::SeqCst) > 0 {
                    self.wake_one();
                }
                return Some(task);
            }
            let mut guard = self.sleep.lock();
            self.idle.fetch_add(1, Ordering::SeqCst);
            if self.queued.load(Ordering::SeqCst) == 0 && !self.stop.load(Ordering::SeqCst) {
                self.sleep_cv.wait_for(&mut guard, IDLE_RECHECK);
            }
            self.idle.fetch_sub(1, Ordering::SeqCst);
        }
    }

    pub(crate) fn for_each_queued(&self, mut f: impl FnMut(&Arc<Task>)) {
        self.global.lock().for_each(&mut f);
        for slot in &self.slots {
            slot.local.lock().for_each(&mut f);
        }
    }
}

#[cfg(test)]
mod level_queue_tests {
    use super::*;

    fn drain(q: &mut LevelQueue<u32>) -> Vec<u32> {
        let mut out = Vec::new();
        while let Some(x) = q.pop_best() {
            out.push(x);
        }
        out
    }

    #[test]
    fn serves_urgent_levels_first_and_fifo_within_one() {
        let mut q = LevelQueue::new();
        q.push(10, 2, false);
        q.push(11, 2, false);
        q.push(20, 0, false);
        q.push(12, 2, true); // the hot end of level 2
        assert_eq!(q.len(), 4);
        assert_eq!(q.mask(), 0b101);
        assert_eq!(drain(&mut q), vec![20, 12, 10, 11]);
        assert_eq!((q.len(), q.mask()), (0, 0));
    }

    #[test]
    fn pop_worst_takes_the_least_urgent_level() {
        let mut q = LevelQueue::new();
        q.push(1, 0, false);
        q.push(2, 1, false);
        assert_eq!(q.pop_worst(), Some(2));
        assert_eq!(q.mask(), 0b1);
        assert_eq!(q.pop_worst(), Some(1));
        assert_eq!(q.pop_worst(), None);
    }

    #[test]
    fn out_of_range_level_is_clamped() {
        let mut q = LevelQueue::new();
        q.push(7, 200, false);
        assert_eq!(q.len(), 1);
        assert_eq!(q.pop_best(), Some(7));
    }

    #[test]
    fn steal_half_takes_from_the_back_and_keeps_refused_items_in_order() {
        let mut q = LevelQueue::new();
        for x in 0..6 {
            q.push(x, 0, false);
        }
        // Wants 3 of 6 from the back. 4 is refused and stays, so the third taken is 2.
        let stolen = q.steal_half(|x| *x != 4);
        assert_eq!(stolen, vec![5, 3, 2]);
        assert_eq!(q.len(), 3);
        assert_eq!(drain(&mut q), vec![0, 1, 4]);
    }

    #[test]
    fn steal_half_on_empty_queue_is_empty() {
        let mut q: LevelQueue<u32> = LevelQueue::new();
        assert!(q.steal_half(|_| true).is_empty());
    }

    #[test]
    fn rebucket_refiles_and_preserves_counts() {
        let mut q = LevelQueue::new();
        for x in 0..8 {
            q.push(x, 0, false);
        }
        q.rebucket(|x| if x % 2 == 0 { 1 } else { 0 });
        assert_eq!(q.len(), 8);
        assert_eq!(q.mask(), 0b11);
        assert_eq!(drain(&mut q), vec![1, 3, 5, 7, 0, 2, 4, 6]);
    }
}
