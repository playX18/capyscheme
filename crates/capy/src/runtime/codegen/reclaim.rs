//! Deferred release of dead machine code. The collector detaches a dead
//! [`CodeImage`]'s [`PublishedCode`] in the pause and queues it; a mutator
//! drops it later ([`drain`]), because dropping takes locks a collector thread
//! must not. Images are never resurrected, and weak references to them are
//! cleared in the same collection.

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock};

use mmtk::util::ObjectReference;
use parking_lot::Mutex;

use super::unit::PublishedCode;
use crate::heap::Gc;
use crate::heap::finalizer::ReclaimQueue;
use crate::runtime::objectmodel::CodeImage;

/// Whether a collection has queued native parts since the last drain.
static PENDING: AtomicBool = AtomicBool::new(false);

/// The native part of a dead image, on its way from the collector thread
/// that took it to the mutator that drops it.
struct Dead(#[allow(dead_code)] Box<PublishedCode>);

// SAFETY: its image is dead, so the one thread that holds the `Dead` is the
// only one that can reach the native part.
unsafe impl Send for Dead {}

/// The reclaim queue of every [`CodeImage`].
pub(crate) struct DeadImages {
    dead: Mutex<Vec<Dead>>,
}

// SAFETY: `reclaim` reads one non-reference field of the dead image and
// keeps neither the image nor any of its references.
unsafe impl ReclaimQueue for DeadImages {
    unsafe fn reclaim(&self, object: ObjectReference) {
        // SAFETY: every object registered on this queue is a `CodeImage`
        // (`CodeImage::alloc`).
        let image = unsafe { Gc::<CodeImage>::from_object_reference(object) };
        // SAFETY: the collector found it unreachable and does not resurrect it.
        if let Some(native) = unsafe { image.as_gc_ref().detach() } {
            self.dead.lock().push(Dead(native));
            PENDING.store(true, Ordering::Release);
        }
    }
}

pub(crate) static DEAD_IMAGES: LazyLock<Arc<DeadImages>> = LazyLock::new(|| {
    Arc::new(DeadImages {
        dead: Mutex::new(Vec::new()),
    })
});

pub(crate) fn pending() -> bool {
    PENDING.load(Ordering::Acquire)
}

/// Drains the queue when a collection has queued dead code.
pub(crate) fn drain_if_needed() {
    if pending() {
        drain();
    }
}

/// Releases everything the collector found dead.
pub(crate) fn drain() {
    PENDING.store(false, Ordering::Release);
    // The lock is held only to take the list, never while code is released.
    let dead = std::mem::take(&mut *DEAD_IMAGES.dead.lock());
    for native in dead {
        super::cache::note_reclaim();
        drop(native);
    }
}
