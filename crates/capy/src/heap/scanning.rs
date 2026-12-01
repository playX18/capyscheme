use std::collections::HashSet;

use mmtk::vm::SlotVisitor;

use crate::heap::{
    ObjectSlot,
    collection::{Visitor, VisitorKind},
    mm::MemoryManager,
    object::GcObject,
    sync::thread::Thread,
    traits::Trace,
};
pub struct RustScanning;

impl mmtk::vm::Scanning<MemoryManager> for RustScanning {
    const UNIQUE_OBJECT_ENQUEUING: bool = false;

    fn scan_object(
        _tls: mmtk::util::VMWorkerThread,
        object: mmtk::util::ObjectReference,
        slot_visitor: &mut impl mmtk::vm::SlotVisitor<<MemoryManager as mmtk::vm::VMBinding>::VMSlot>,
    ) {
        let mut visitor = unsafe { Visitor::new(VisitorKind::Slot(slot_visitor), Some(object)) };

        crate::heap::migrate::scanned(GcObject::from(object));
        GcObject::from(object).trace(&mut visitor);
    }

    fn support_slot_enqueuing(
        _tls: mmtk::util::VMWorkerThread,
        _object: mmtk::util::ObjectReference,
    ) -> bool {
        // True for all objects for now.
        true
    }

    fn scan_object_and_trace_edges<OT: mmtk::vm::ObjectTracer>(
        _tls: mmtk::util::VMWorkerThread,
        object: mmtk::util::ObjectReference,
        object_tracer: &mut OT,
    ) {
        let mut visitor = unsafe { Visitor::new(VisitorKind::Trace(object_tracer), Some(object)) };
        crate::heap::migrate::scanned(GcObject::from(object));
        GcObject::from(object).trace(&mut visitor);
    }

    fn notify_initial_thread_scan_complete(_partial_scan: bool, _tls: mmtk::util::VMWorkerThread) {}

    fn scan_roots_in_mutator_thread(
        _tls: mmtk::util::VMWorkerThread,
        mutator: &'static mut mmtk::Mutator<MemoryManager>,
        mut factory: impl mmtk::vm::RootsWorkFactory<<MemoryManager as mmtk::vm::VMBinding>::VMSlot>,
    ) {
        let mtls = mutator.mutator_tls;
        let thread = Thread::from_mutator_thread(mtls);
        let mut sv = RootSlotVisitor::new();
        let mut visitor = unsafe { Visitor::new(VisitorKind::Slot(&mut sv), None) };

        let home = thread.home_virtual_thread();
        unsafe {
            if home.sched.state_ready.get() {
                (*home.state_ptr()).trace(&mut visitor);
                (*home.tc_ptr()).trace(&mut visitor);
            }
        }

        let Some(mut state) = unsafe { &mut *thread.native_data_mut_ptr() }.mutator_state else {
            factory.create_process_roots_work(sv.set.into_iter().collect());
            return;
        };

        unsafe {
            state.as_mut().root.trace(&mut visitor);

            if visitor.has_weak_refs() {
                crate::heap::GarbageCollector::get()
                    .weak
                    .add_root_with_weak_ref(&mut state.as_mut().root as *mut dyn Trace);
            }

            factory.create_process_roots_work(sv.set.into_iter().collect());
        }
    }

    fn scan_vm_specific_roots(
        _tls: mmtk::util::VMWorkerThread,
        mut factory: impl mmtk::vm::RootsWorkFactory<<MemoryManager as mmtk::vm::VMBinding>::VMSlot>,
    ) {
        crate::heap::oop_storage::OopStorageSet::get().scan_strong(&mut factory);
        crate::heap::migrate::scan_roots(&mut factory);
        crate::heap::GarbageCollector::get()
            .finalizers
            .scan_ready(&mut factory);

        let threads = crate::heap::GarbageCollector::get().threads.threads();
        for thread in threads.iter() {
            if thread.native_data_mut_ptr().is_null() {
                continue;
            }
            let mut sv = RootSlotVisitor::new();
            let mut visitor = unsafe { Visitor::new(VisitorKind::Slot(&mut sv), None) };
            unsafe {
                let home = thread.home_virtual_thread();
                if home.sched.state_ready.get() {
                    (*home.state_ptr()).trace(&mut visitor);
                    (*home.tc_ptr()).trace(&mut visitor);
                }

                let mutator_state = (*thread.native_data_mut_ptr()).mutator_state;
                if let Some(mut mutator_state) = mutator_state {
                    let state = mutator_state.as_mut();
                    state.root.trace(&mut visitor);

                    if visitor.has_weak_refs() {
                        crate::heap::GarbageCollector::get()
                            .weak
                            .add_root_with_weak_ref(&mut state.root as *mut dyn Trace);
                    }
                }
            }
            factory.create_process_roots_work(sv.set.into_iter().collect());
        }

        unsafe {
            crate::runtime::sched::scheduler::trace_registered_virtual_threads(|g| {
                let mut sv = RootSlotVisitor::new();
                let mut visitor = Visitor::new(VisitorKind::Slot(&mut sv), None);
                if g.sched.state_ready.get() {
                    (*g.state_ptr()).trace(&mut visitor);
                }

                if g.sched.has_stack() {
                    (*g.tc_ptr()).trace(&mut visitor);
                }
                g.sched.trace_start(&mut visitor);
                factory.create_process_roots_work(sv.set.into_iter().collect());
            });
        }
        drop(threads);

        crate::heap::GarbageCollector::get()
            .global_registry
            .scan(factory);
    }

    fn supports_return_barrier() -> bool {
        false
    }

    fn prepare_for_roots_re_scanning() {}

    fn process_weak_refs(
        worker: &mut mmtk::scheduler::GCWorker<MemoryManager>,
        mut tracer_context: impl mmtk::vm::ObjectTracerContext<MemoryManager>,
    ) -> bool {
        let gc = crate::heap::GarbageCollector::get();
        // Weak reference, ephemeron and finalizer processing. It may extend the
        // transitive closure.
        let weak_dirty = gc.weak.run(worker, &mut tracer_context)
            || gc.finalizers.process(worker, &mut tracer_context);
        // Runs the GreyedByMarking constraints to convergence. This may schedule
        // VMRefClosure packets.
        let constraint_dirty = {
            let set = gc.constraints.read();
            set.execute_vmref_convergence(worker, &mut tracer_context)
        };

        let dirty = weak_dirty || constraint_dirty;
        if !dirty {
            // The last round: nothing is marked after it, so what is
            // unmarked now is dead.
            gc.finalizers.process_reclaims();
        }
        dirty
    }

    fn forward_weak_refs(
        _worker: &mut mmtk::scheduler::GCWorker<MemoryManager>,
        _tracer_context: impl mmtk::vm::ObjectTracerContext<MemoryManager>,
    ) {
    }
}

pub(crate) struct RootSlotVisitor {
    pub set: HashSet<ObjectSlot>,
}

impl RootSlotVisitor {
    pub fn new() -> Self {
        Self {
            set: HashSet::new(),
        }
    }
}

impl SlotVisitor<ObjectSlot> for RootSlotVisitor {
    fn visit_slot(&mut self, slot: ObjectSlot) {
        self.set.insert(slot);
    }
}
