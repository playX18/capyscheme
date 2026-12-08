use std::time::Instant;

use mmtk::{
    MMTK,
    plan::Plan,
    util::heap::{GCTriggerPolicy, SpaceStats},
};

use crate::heap::{logging::GC_LOG_TARGET, mm::MemoryManager};

pub(crate) struct ObservedTrigger {
    inner: Box<dyn GCTriggerPolicy<MemoryManager>>,
}

impl ObservedTrigger {
    pub(crate) fn new(inner: Box<dyn GCTriggerPolicy<MemoryManager>>) -> Self {
        Self { inner }
    }
}

impl GCTriggerPolicy<MemoryManager> for ObservedTrigger {
    fn on_pending_allocation(&self, pages: usize) {
        self.inner.on_pending_allocation(pages);
    }

    fn on_gc_start(&self, mmtk: &'static MMTK<MemoryManager>) {
        crate::runtime::GLOBAL_STATS
            .lock()
            .start_gc_at(Instant::now());
        self.inner.on_gc_start(mmtk);
    }

    fn on_gc_end(&self, mmtk: &'static MMTK<MemoryManager>) {
        crate::runtime::GLOBAL_STATS
            .lock()
            .end_gc_at(Instant::now());
        let used_bytes = mmtk::util::conversions::pages_to_bytes(mmtk.get_plan().get_used_pages());
        crate::runtime::gc_stats::mark_gc_end(used_bytes);
        self.inner.on_gc_end(mmtk);
        log::info!(
            target: GC_LOG_TARGET,
            "GC cycle finished: used={}",
            crate::utils::FormattedSize(used_bytes),
        );
    }

    fn on_pause_start(&self, mmtk: &'static MMTK<MemoryManager>) {
        self.inner.on_pause_start(mmtk);
    }

    fn on_pause_end(&self, mmtk: &'static MMTK<MemoryManager>) {
        self.inner.on_pause_end(mmtk);
        crate::runtime::gc_stats::mark_pause_end(
            crate::runtime::vm::base::real_time_ms(),
            crate::runtime::vm::base::cpu_time_ms(),
        );
    }

    fn on_gc_release(&self, mmtk: &'static MMTK<MemoryManager>) {
        self.inner.on_gc_release(mmtk);
        crate::runtime::gc_stats::mark_gc_release(mmtk::memory_manager::used_bytes(mmtk));
    }

    fn is_gc_required(
        &self,
        space_full: bool,
        space: Option<SpaceStats<MemoryManager>>,
        plan: &dyn Plan<VM = MemoryManager>,
    ) -> bool {
        self.inner.is_gc_required(space_full, space, plan)
    }

    fn is_heap_full(&self, plan: &dyn Plan<VM = MemoryManager>) -> bool {
        self.inner.is_heap_full(plan)
    }

    fn get_current_heap_size_in_pages(&self) -> usize {
        self.inner.get_current_heap_size_in_pages()
    }

    fn get_max_heap_size_in_pages(&self) -> usize {
        self.inner.get_max_heap_size_in_pages()
    }

    fn can_heap_size_grow(&self) -> bool {
        self.inner.can_heap_size_grow()
    }
}

pub(crate) unsafe fn observe_trigger(mmtk: &MMTK<MemoryManager>) {
    let trigger = &mmtk.get_plan().base().gc_trigger;
    unsafe {
        let trigger = &mut *std::sync::Arc::as_ptr(trigger).cast_mut();
        let inner = std::ptr::read(&trigger.policy);
        std::ptr::write(&mut trigger.policy, Box::new(ObservedTrigger::new(inner)));
    }
}
