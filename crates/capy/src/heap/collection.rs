use mmtk::{
    util::{ObjectReference, VMThread, VMWorkerThread},
    vm::{ActivePlan, GCThreadContext, ObjectTracer, SlotVisitor, slot::Slot},
};

use crate::heap::{
    Gc, ObjectSlot,
    mm::MemoryManager,
    sync::thread::{
        GC_BLOCK_ADAPTER, Thread, ThreadState, deinit_current_thread, init_current_thread,
    },
    traits::Trace,
};

pub const CHECK_EDGES: bool = false;

#[derive(Default)]
pub struct Collection;

impl mmtk::vm::Collection<MemoryManager> for Collection {
    fn stop_all_mutators<F>(_tls: mmtk::util::VMWorkerThread, mut mutator_visitor: F)
    where
        F: FnMut(&'static mut mmtk::Mutator<MemoryManager>),
    {
        let gc = super::GarbageCollector::get();
        if crate::heap::mutator::regional_plan() {
            // Roots registered by a pause that processed no weak references. Every Regional
            // pause that processes them scans the roots again, and a thread registered
            // earlier may have exited since.
            gc.weak.clear_roots();
        }
        gc.constraints.write().did_start_marking();
        let threads = &gc.threads;
        {
            let _t = super::gcprof::time(super::gcprof::Phase::BlockMutators);
            threads.block_all_mutators_for_gc();
        }
        {
            let _t = super::gcprof::time(super::gcprof::Phase::FlushTlabs);
            unsafe { threads.flush_tlabs() };
        }
        super::migrate::world_stopped();
        for thread in super::active_plan::ActivePlan::mutators() {
            mutator_visitor(thread);
        }
        super::logging::gc_pause_started(&super::GarbageCollector::get().mmtk);
        crate::runtime::gc_stats::mark_pause_start(
            crate::runtime::vm::base::real_time_ms(),
            crate::runtime::vm::base::cpu_time_ms(),
        );
    }

    fn resume_mutators(_tls: mmtk::util::VMWorkerThread) {
        let gc = super::GarbageCollector::get();
        let resume_timer = super::gcprof::time(super::gcprof::Phase::Resume);
        gc.weak.restore_retained();
        gc.constraints.write().did_finish_marking();
        super::migrate::world_resuming();
        gc.threads.resume_all_mutators_from_gc();
        drop(resume_timer);
        super::logging::log_gc_completed(&gc.mmtk);
    }

    fn block_for_gc(tls: mmtk::util::VMMutatorThread) {
        let thread = Thread::from_mutator_thread(tls);
        assert!(
            matches!(
                thread.get_exec_status(),
                ThreadState::Mutating | ThreadState::MutatingToBlock
            ),
            "thread must be in mutating state to block for GC, got: {:?}",
            thread.get_exec_status()
        );

        thread.block(&GC_BLOCK_ADAPTER, false);
    }

    fn spawn_gc_thread(_tls: mmtk::util::VMThread, ctx: mmtk::vm::GCThreadContext<MemoryManager>) {
        static NEXT_WORKER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let index = NEXT_WORKER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        std::thread::Builder::new()
            .name(format!("capy-gc-{index}"))
            .spawn(move || match ctx {
                GCThreadContext::Worker(worker) => {
                    let thread = Thread::new(false);
                    init_current_thread(thread.clone());

                    let run = std::panic::AssertUnwindSafe(|| {
                        worker.run(
                            VMWorkerThread(thread.to_vm_thread()),
                            &super::GarbageCollector::get().mmtk,
                        )
                    });
                    if std::panic::catch_unwind(run).is_err() {
                        eprintln!("capy: a GC worker panicked; aborting");
                        std::process::abort();
                    }

                    deinit_current_thread();
                }
            })
            .expect("failed to spawn GC worker thread");
    }

    fn schedule_finalization(_tls: VMWorkerThread) {
        super::GarbageCollector::get().finalizers.schedule();
    }

    fn out_of_memory(_tls: VMThread, _err_kind: mmtk::util::alloc::AllocationError) {}

    fn post_forwarding(_tls: VMWorkerThread) {}

    fn vm_live_bytes() -> usize {
        0
    }

    fn create_gc_trigger() -> Box<dyn mmtk::util::heap::GCTriggerPolicy<MemoryManager>> {
        super::heuristics::create_gc_trigger()
    }
}

pub enum VisitorKind<'a> {
    Slot(&'a mut dyn SlotVisitor<ObjectSlot>),
    Trace(&'a mut dyn ObjectTracer),
}

impl<'a> From<&'a mut dyn ObjectTracer> for VisitorKind<'a> {
    fn from(val: &'a mut dyn ObjectTracer) -> Self {
        VisitorKind::Trace(val)
    }
}

pub struct Visitor<'a> {
    kind: VisitorKind<'a>,
    pub(crate) has_weak_refs: bool,
    pub(crate) current_object: Option<ObjectReference>,
    registered: Option<ObjectReference>,
}

impl<'a> SlotVisitor<ObjectSlot> for Visitor<'a> {
    fn visit_slot(&mut self, slot: ObjectSlot) {
        if CHECK_EDGES
            && let Some(value) = slot.load()
            && !mmtk::memory_manager::is_in_mmtk_spaces(value)
        {
            let slot_addr = slot.untagged_address().as_usize();
            match self.current_object {
                Some(parent) => {
                    let parent_addr = parent.to_raw_address().as_usize();
                    // SAFETY: `parent` is a valid heap object being scanned.
                    let header = unsafe { ((parent_addr - 8) as *const u64).read() };
                    crate::heap::logging::ensure_max_level(log::LevelFilter::Error);
                    log::error!(
                        target: "capy::gc",
                        "bad heap edge: object {parent_addr:#x} (class {class}) \
                         slot {slot_addr:#x} (offset {offset}) holds {value:#x}",
                        class = header & 0xff_ffff,
                        offset = slot_addr as isize - parent_addr as isize,
                        value = value.to_raw_address().as_usize(),
                    );
                }
                None => {
                    crate::heap::logging::ensure_max_level(log::LevelFilter::Error);
                    log::error!(
                        target: "capy::gc",
                        "bad root edge at {slot_addr:#x} holds {:#x}",
                        value.to_raw_address().as_usize(),
                    );
                }
            }
        }
        match &mut self.kind {
            VisitorKind::Slot(sv) => {
                sv.visit_slot(slot);
            }

            VisitorKind::Trace(tracer) => {
                let Some(obj) = slot.load() else {
                    return;
                };
                let new = tracer.trace_object(obj);
                slot.store(new);
            }
        }
    }
}

impl<'a> Visitor<'a> {
    /// Creates a visitor for tracing objects.
    /// # Safety
    /// Only the GC, at GC time, may create one: it may reach data that is valid only then.
    pub unsafe fn new(
        tracer: impl Into<VisitorKind<'a>>,
        current_object: Option<ObjectReference>,
    ) -> Self {
        Self {
            kind: tracer.into(),
            current_object,
            has_weak_refs: false,
            registered: None,
        }
    }

    pub fn has_weak_refs(&self) -> bool {
        self.has_weak_refs
    }

    /// Registers the scanned object for weak processing:
    /// [`process_weak_refs`](Trace::process_weak_refs) is invoked on it after the marking closure.
    pub fn register_for_weak_processing(&mut self) {
        self.has_weak_refs |= true;
        // Each weak field of an object calls this; the holder list must get the object once.
        if let Some(object_reference) = self.current_object
            && self.registered != Some(object_reference)
        {
            self.registered = Some(object_reference);
            add_weak_holder(object_reference);
        }
    }

    pub fn register_object_for_weak_processing<T>(&mut self, object: Gc<'_, T>) {
        self.has_weak_refs |= true;

        add_weak_holder(object.to_object_reference());
    }

    pub fn trace<T: Trace + ?Sized>(&mut self, value: &mut T) {
        unsafe {
            value.trace(self);
        }
    }
}

fn add_weak_holder(object: mmtk::util::ObjectReference) {
    // A Regional partial collection finds the references into the regions it evacuates
    // through remembered cards. Weak references are invisible to it, so have it scan this
    // object every time, which registers the object again.
    if crate::heap::mutator::regional_plan() {
        mmtk::plan::regional_cards::remember_object(object);
    }
    crate::heap::GarbageCollector::get()
        .weak
        .add_object_with_weak_ref(object);
}
