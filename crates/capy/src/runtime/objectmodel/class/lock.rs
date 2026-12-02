//! The process-wide, reentrant metaobject mutation lock: method, combination, sealing and class
//! changes are read-decide-write over shared descriptors, run by parallel Scheme threads.
//! The locked section allocates, so a waiter blocks in native state, where stop-the-world does
//! not wait for it. A thread blocked here holds no Scheme values across the wait.

use parking_lot::ReentrantMutexGuard;

use crate::heap::sync::monitor::ReentrantMonitor;
use crate::runtime::MutationContext;

static MOP_LOCK: ReentrantMonitor = ReentrantMonitor::new(());

/// Proof that the calling thread holds the metaobject mutation lock.
#[must_use = "the lock is released when the guard is dropped"]
pub(crate) struct MopGuard(#[allow(dead_code)] ReentrantMutexGuard<'static, ()>);

/// Take the lock, waiting in native state if another thread holds it.
pub(crate) fn mop_lock<'gc>(ctx: MutationContext<'gc>) -> MopGuard {
    if let Some(guard) = MOP_LOCK.try_lock() {
        return MopGuard(guard);
    }
    MopGuard(ctx.call_in_native(|| MOP_LOCK.lock()))
}
