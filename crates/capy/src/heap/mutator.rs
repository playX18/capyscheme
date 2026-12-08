use crate::heap::lab::FREE_LIST_WINDOWS;
use crate::{
    heap::{
        ObjectSlot,
        finalizer::Finalizers,
        mm::MemoryManager,
        object::{AllocationHooksOf, GcObject, HeapObjectHeader, OBJECT_REF_OFFSET},
        ptr::Gc,
        space::Space,
        sync::thread::{
            AllocFastPath, NativeCtx, Thread, VirtualThread, current_thread,
            current_virtual_thread, is_current_thread_registed,
        },
        traits::Trace,
    },
    runtime::{SchemeState, ThreadContext},
};
use mmtk::{
    AllocationSemantics, BarrierSelector, MutatorContext,
    util::{
        Address,
        alloc::{
            AllocatorSelector, BumpAllocator, ImmixAllocator,
            free_list_allocator::free_list_size_class,
        },
        conversions::raw_align_up,
        metadata::side_metadata::global_side_metadata_vm_base_address,
    },
};
use parking_lot::{Mutex, Once};
use std::{
    alloc::Layout,
    marker::PhantomData,
    mem::MaybeUninit,
    ops::Deref,
    panic::AssertUnwindSafe,
    ptr::NonNull,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};

pub(crate) static ALLOCATED_BYTES: AtomicUsize = AtomicUsize::new(0);

pub static GLOBAL_SIDE_METADATA_BASE_ADDRESS: AtomicUsize = AtomicUsize::new(0);

pub trait Rootable<'a> {
    type Root: ?Sized + 'a;
}

#[derive(Clone, Copy)]
pub struct UnpublishedAllocation {
    object: GcObject,
    payload_size: usize,
    semantics: AllocationSemantics,
}

impl UnpublishedAllocation {
    pub fn object(self) -> GcObject {
        self.object
    }
}

#[doc(hidden)]
pub struct __DynRootable<T: ?Sized>(PhantomData<T>);

impl<'a, T: ?Sized + Rootable<'a>> Rootable<'a> for __DynRootable<T> {
    type Root = <T as Rootable<'a>>::Root;
}

#[macro_export]
macro_rules! Rootable {
    ($gc:lifetime => $root: ty) => {
        $crate::__DynRootable<dyn for <$gc> $crate::Rootable<$gc, Root = $root>>
    };

    ($root: ty) => {
        $crate::Rootable!['__gc => $crate::__unelide_lifetimes!('__gc; $root)]
    };
}

pub(crate) const LOS_THRESHOLD_BYTES: usize = 8 * 1024;

const DEFAULT_ALLOC_OPTIONS: AllocationOptions = AllocationOptions {
    allow_oom_call: false,
    allow_overcommit: true,
    // Safe `#[scheme]` leaves and compiled alloc sites must not collect inline.
    // MMTk may schedule a GC. The mutator pauses only at compiled yieldpoints or
    // while `InNative` or in a nested Scheme call.
    at_safepoint: false,
};

pub type Root<'a, R> = <R as Rootable<'a>>::Root;

/// A mutator of the GC heap, one per native thread, "in managed" state inside [`mutate`]
/// or [`new`]. GC runs only at safepoints: safe `#[scheme]` leaves must not yield or
/// collect inline, and other native code polls [`take_yieldpoint`](Mutation::take_yieldpoint).
pub(crate) struct Mutator<R>
where
    R: for<'a> Rootable<'a>,
{
    state: NonNull<MutatorState<Root<'static, R>>>,
}

pub(crate) struct MutatorState<R: ?Sized> {
    pub(crate) root: R,
}

static INIT_COLLECTION: Once = Once::new();

impl<R> Mutator<R>
where
    R: for<'a> Rootable<'a>,
    for<'a> Root<'a, R>: Sized + Trace,
{
    pub fn new<F>(f: F) -> Self
    where
        F: for<'gc> FnOnce(Mutation<'gc>) -> Root<'gc, R>,
    {
        let thread = Thread::new(true);

        Self::try_new_with_thread::<_, ()>(thread, |mc| Ok(f(mc))).expect("invariant holds")
    }

    pub fn try_new<F, E>(f: F) -> Result<Self, E>
    where
        F: for<'gc> FnOnce(Mutation<'gc>) -> Result<Root<'gc, R>, E>,
    {
        let thread = Thread::new(true);

        Self::try_new_with_thread(thread, f)
    }

    /// `thread` must be a fresh, unregistered handle.
    /// # Panics
    /// If `thread` is already managed or the current thread already has a `Mutator`.
    pub fn try_new_with_thread<F, E>(thread: Arc<Thread>, init: F) -> Result<Self, E>
    where
        F: for<'gc> FnOnce(Mutation<'gc>) -> Result<Root<'gc, R>, E>,
    {
        assert!(!thread.is_managed(), "thread is already managed by GC");

        if is_current_thread_registed() {
            panic!("thread is already registered");
        }

        Thread::register(&thread);

        let native_data = unsafe { &mut *thread.native_data_mut_ptr() };
        if native_data.mutator_state.is_some() {
            panic!("Mutator is already registered for thread");
        }

        INIT_COLLECTION.call_once(|| {
            mmtk::memory_manager::initialize_collection(
                &super::GarbageCollector::get().mmtk,
                thread.to_vm_thread(),
            );

            GLOBAL_SIDE_METADATA_BASE_ADDRESS.store(
                global_side_metadata_vm_base_address().as_usize(),
                Ordering::Relaxed,
            );
            if crate::utils::flags::gc_log() {
                crate::heap::logging::set_gc_logging_enabled(true);
            }
        });

        let mutation = unsafe { Mutation::new() };
        let static_mutation: Mutation<'_> = unsafe { std::mem::transmute(mutation) };

        let res = std::panic::catch_unwind(AssertUnwindSafe(|| init(static_mutation)));
        Thread::enter_native();

        let init = match res {
            Ok(v) => v,
            Err(e) => {
                Thread::unregister();
                std::panic::resume_unwind(e);
            }
        };
        let root: Root<'static, R> = match init {
            Ok(root) => root,
            Err(err) => {
                Thread::unregister();
                return Err(err);
            }
        };

        let state = Box::leak(Box::new(MutatorState { root }));
        let state_ptr = NonNull::from(state);

        native_data.mutator_state = Some(state_ptr);

        Ok(Self { state: state_ptr })
    }
}

impl<R> Mutator<R>
where
    R: for<'a> Rootable<'a>,
{
    /// Runs `f` with the current `Mutation` and root; it returns any non-GC value.
    /// GC can run at explicit safepoints while the callback is active.
    #[inline]
    pub fn mutate<F, T>(&self, f: F) -> T
    where
        F: for<'gc> FnOnce(crate::runtime::MutationContext<'gc>, &'gc Root<'gc, R>) -> T,
    {
        unsafe {
            // A scope already open on this thread (Scheme running on a thread
            // calls back into its own mutator) is continued, not reopened.
            let nested = matches!(
                current_thread().get_exec_status(),
                crate::heap::sync::thread::ThreadState::Mutating
                    | crate::heap::sync::thread::ThreadState::MutatingToBlock
            );
            let mc = if nested {
                Mutation::new_nested()
            } else {
                Mutation::new()
            };
            let mc: Mutation<'static> = std::mem::transmute(mc);
            let ctx = crate::runtime::MutationContext::from(mc);
            let state = self.state.as_ptr().as_mut().expect("state must be valid");
            let res = std::panic::catch_unwind(AssertUnwindSafe(|| f(ctx, &mut state.root)));
            if !nested {
                Thread::enter_native();
            }
            match res {
                Ok(v) => v,
                Err(e) => std::panic::resume_unwind(e),
            }
        }
    }

    pub fn yieldpoint(&self) {
        Thread::leave_native();
        Thread::yieldpoint();
        Thread::enter_native();
    }

    pub fn collect_garbage(&self) -> bool {
        user_collect_garbage()
    }
}

/// Zero means off.
pub fn gc_stress_interval() -> u64 {
    static INTERVAL: std::sync::OnceLock<u64> = std::sync::OnceLock::new();
    *INTERVAL.get_or_init(|| crate::utils::flags::gc_stress() as u64)
}

static STRESS_ARMED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

pub fn arm_gc_stress() {
    STRESS_ARMED.store(true, std::sync::atomic::Ordering::Release);
}

/// Set by an allocation when a stress collection is due, cleared by the yieldpoint that runs it.
static STRESS_PENDING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

#[inline(never)]
fn stress_collect_if_due() {
    let interval = gc_stress_interval();
    if interval == 0 {
        return;
    }
    if !STRESS_ARMED.load(std::sync::atomic::Ordering::Acquire) {
        return;
    }
    static COUNT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    if !COUNT
        .fetch_add(1, std::sync::atomic::Ordering::Relaxed)
        .is_multiple_of(interval)
    {
        return;
    }
    STRESS_PENDING.store(true, std::sync::atomic::Ordering::Release);
    current_thread().request_yieldpoint(crate::heap::sync::thread::YieldpointKind::Full);
}

/// Run the stress collection an allocation requested, if any. The caller is at a yieldpoint,
/// in the mutating state.
pub(crate) fn run_pending_stress_collection() {
    if !STRESS_PENDING.swap(false, std::sync::atomic::Ordering::AcqRel) {
        return;
    }
    Thread::enter_native();
    let _ = user_collect_garbage();
    Thread::leave_native();
}

/// Like [`user_collect_garbage`], but traces the whole heap even under a generational plan.
pub(crate) fn user_collect_full_heap() {
    collect_on_request(true);
}

/// The caller must have left the mutating state, for example with
/// [`Thread::enter_native`](crate::heap::sync::thread::Thread::enter_native).
pub fn user_collect_garbage() -> bool {
    collect_on_request(false)
}

fn collect_on_request(exhaustive: bool) -> bool {
    static COLLECT_LOCK: Mutex<()> = Mutex::new(());
    let guard = COLLECT_LOCK.lock();
    Thread::leave_native();
    let did_run = crate::heap::GarbageCollector::get()
        .mmtk
        .handle_user_collection_request(current_thread().to_mutator_thread(), true, exhaustive);

    crate::runtime::codegen::reclaim::drain_if_needed();
    drop(guard);
    Thread::enter_native();

    did_run
}

impl<R> Drop for Mutator<R>
where
    R: for<'a> Rootable<'a>,
{
    fn drop(&mut self) {
        Thread::leave_native();
        let thread = current_thread();
        unsafe { &mut *thread.native_data_mut_ptr() }
            .mutator_state
            .take()
            .expect("must have state");
        Thread::unregister();
    }
}

#[derive(Copy, Clone)]
#[repr(transparent)]
pub struct Mutation<'gc> {
    /// The `TC` register value, passed to native procs as `ctx` (`NativeFn` takes a `Mutation`
    /// by value), so this must stay a bare pointer. See [`VirtualThread::native`] for the worker.
    nd: NonNull<VirtualThread>,
    _gc: PhantomData<&'gc ()>,
}

// Not `Send`/`Sync`: only the owning thread may touch its `VirtualThread`.

impl<'gc> Deref for Mutation<'gc> {
    type Target = SchemeState<'gc>;

    fn deref(&self) -> &Self::Target {
        debug_assert!(
            self.thread().is_thread_state_initialized(),
            "thread state is not initialized"
        );
        unsafe { &*(self.g().state_ptr() as *const SchemeState<'gc>) }
    }
}

use mmtk::util::alloc::AllocationOptions;

fn concurrent_gen_immix_plan() -> bool {
    *super::GarbageCollector::get().mmtk.get_options().plan
        == mmtk::util::options::PlanSelector::ConcurrentGenImmix
}

/// Whether the active plan is Regional.
pub(crate) fn regional_plan() -> bool {
    *super::GarbageCollector::get().mmtk.get_options().plan
        == mmtk::util::options::PlanSelector::Regional
}

impl<'gc> Mutation<'gc> {
    pub const OFFSET_OF_STATE: usize = std::mem::offset_of!(VirtualThread, state);

    #[inline(always)]
    fn g(&self) -> &'gc VirtualThread {
        // SAFETY: the slot outlives every `Mutation` handed out for it.
        unsafe { &*self.nd.as_ptr() }
    }

    #[inline(always)]
    fn nd(&self) -> &'gc NativeCtx {
        self.g().native()
    }

    /// Only the owning thread touches it.
    #[inline(always)]
    fn virtual_thread_ptr(&self) -> *mut VirtualThread {
        self.nd.as_ptr()
    }

    #[inline(always)]
    unsafe fn post_alloc(&self, object: GcObject, bytes: usize, semantics: AllocationSemantics) {
        unsafe {
            // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
            mmtk::memory_manager::post_alloc(
                self.nd().mutator_unchecked(),
                object
                    .to_object_reference()
                    .expect("gc object has object reference"),
                bytes,
                semantics,
            );
        }
    }

    #[inline(always)]
    /// # Safety
    /// `allocation` must come from an `allocate_*` call, and the caller must hold the
    /// GC's mutator lock.
    pub unsafe fn publish(&self, allocation: UnpublishedAllocation) {
        unsafe {
            self.post_alloc(
                allocation.object,
                allocation.payload_size + size_of::<HeapObjectHeader>(),
                allocation.semantics,
            );
        }
    }

    #[inline(always)]
    /// Publishes a default-space object allocated on the fast path.
    /// # Safety
    /// `object` must be a live default-space allocation with header and size initialized.
    pub unsafe fn publish_default_fast_alloc(&self, object: GcObject, payload_size: usize) {
        unsafe {
            self.post_alloc(
                object,
                payload_size + size_of::<HeapObjectHeader>(),
                AllocationSemantics::Default,
            );
        }
    }

    #[inline(always)]
    unsafe fn finish_unpublished_object(
        &self,
        object_start: Address,
        size: usize,
        semantics: AllocationSemantics,
    ) -> UnpublishedAllocation {
        let object = GcObject::from(object_start + OBJECT_REF_OFFSET);
        UnpublishedAllocation {
            object,
            payload_size: size,
            semantics,
        }
    }

    #[inline(always)]
    unsafe fn finish_unpublished_object_with_header(
        &self,
        object_start: Address,
        size: usize,
        header_word: u64,
        semantics: AllocationSemantics,
    ) -> UnpublishedAllocation {
        unsafe {
            object_start.store(HeapObjectHeader::from_word(header_word));
            self.finish_unpublished_object(object_start, size, semantics)
        }
    }

    #[inline(always)]
    pub fn state(&self) -> &'gc SchemeState<'gc> {
        debug_assert!(
            self.thread().is_thread_state_initialized(),
            "thread state is not initialized"
        );
        unsafe { &*(self.g().state_ptr() as *const SchemeState<'gc>) }
    }

    #[inline(always)]
    pub fn tc(&self) -> &'gc ThreadContext<'gc> {
        // The thread context is built with the thread and needs no init gate.
        unsafe { &*(self.g().tc_ptr() as *const ThreadContext<'gc>) }
    }

    pub fn as_ptr(self) -> *const () {
        self.nd.as_ptr() as *const ()
    }

    /// # Safety
    /// `ptr` must come from [`Mutation::as_ptr`] for a thread that outlives the handle.
    pub unsafe fn from_ptr(ptr: *const ()) -> Self {
        Mutation {
            // SAFETY: `ptr` is a live thread, see `as_ptr`.
            nd: unsafe { NonNull::new_unchecked(ptr as *mut VirtualThread) },
            _gc: PhantomData,
        }
    }

    #[inline(always)]
    pub(crate) fn native_data(&self) -> &'gc NativeCtx {
        self.nd()
    }

    #[inline(always)]
    pub fn init_state(&self, state: SchemeState<'gc>) {
        assert!(
            !self.thread().is_thread_state_initialized(),
            "thread state is already initialized"
        );
        unsafe {
            self.thread().initialize_state(state);
        }
    }

    #[inline(always)]
    pub fn thread(&self) -> &'gc Thread {
        self.nd().thread()
    }

    /// Non-zero means the thread must yield; this GC returns `1` when a GC is required.
    #[must_use]
    pub fn take_yieldpoint(&self) -> i32 {
        self.g()
            .take_yieldpoint
            .load(std::sync::atomic::Ordering::Relaxed)
    }

    pub fn finalizers(&self) -> &'gc Finalizers {
        &crate::heap::GarbageCollector::get().finalizers
    }

    pub fn is_movable<T: 'gc>(&self, obj: Gc<'gc, T>) -> bool {
        obj.to_object_reference().is_movable()
    }

    pub fn is_in_nonmoving_space<T: 'gc>(&self, obj: Gc<'gc, T>) -> bool {
        !obj.to_object_reference().is_movable()
    }

    #[inline(always)]
    pub fn allocate<T: 'gc + Trace>(&self, value: T) -> Gc<'gc, T> {
        self.allocate_with(value, AllocationHooksOf::<'gc, T>::class_header_word(*self))
    }

    #[inline(always)]
    pub fn allocate_with<T: 'gc>(&self, value: T, header_word: u64) -> Gc<'gc, T> {
        self.allocate_in(Space::Default, value, header_word)
    }

    #[inline(always)]
    pub fn allocate_in<T: 'gc>(&self, space: Space, value: T, header_word: u64) -> Gc<'gc, T> {
        unsafe {
            let allocation = self.allocate_raw_unpublished(
                size_of::<T>(),
                size_of::<usize>().max(align_of::<T>()),
                header_word,
                space,
            );
            let obj = allocation.object();
            obj.to_address().store(value);
            self.publish(allocation);

            Gc::from_gc_object(obj)
        }
    }

    /// `layout` may exceed `size_of::<T>()` for trailing data.
    pub fn allocate_layout<T: 'gc + Trace>(
        &self,
        layout: Layout,
        header_word: u64,
        space: Space,
    ) -> Gc<'gc, MaybeUninit<T>> {
        unsafe {
            let obj = self.allocate_raw(layout.size(), layout.align(), header_word, space);
            obj.to_address().store(MaybeUninit::<T>::uninit());
            Gc::from_gc_object(obj)
        }
    }

    /// Allocates `size` payload bytes with `header_word` as the class header.
    /// # Safety
    /// The header must match the object written, initialized before the next safepoint.
    #[inline(always)]
    pub unsafe fn allocate_raw(
        &self,
        size: usize,
        alignment: usize,
        header_word: u64,
        space: Space,
    ) -> GcObject {
        unsafe {
            let allocation = self.allocate_raw_unpublished(size, alignment, header_word, space);
            let object = allocation.object();
            self.publish(allocation);
            object
        }
    }

    /// # Safety
    /// As [`allocate_raw`](Self::allocate_raw), and `size` is a multiple of the word size.
    pub(crate) unsafe fn allocate_raw_hashed(
        &self,
        size: usize,
        header_word: u64,
        hashcode: u64,
    ) -> GcObject {
        debug_assert!(size.is_multiple_of(size_of::<u64>()));
        let with_hash = size + size_of::<u64>();
        unsafe {
            let allocation = self.allocate_raw_unpublished(
                with_hash,
                size_of::<u64>(),
                header_word,
                Space::Default,
            );

            let start = allocation.object().to_address() + (-OBJECT_REF_OFFSET);
            start.store::<u64>(hashcode);
            (start + size_of::<u64>()).store(HeapObjectHeader::from_word(header_word));
            let object = GcObject::from(start + size_of::<u64>() + OBJECT_REF_OFFSET as usize);
            object.mark_hash_stored();
            self.post_alloc(
                object,
                with_hash + size_of::<HeapObjectHeader>(),
                allocation.semantics,
            );
            object
        }
    }

    /// Like [`allocate_raw`](Self::allocate_raw), but not yet visible to MMTk metadata.
    /// # Safety
    /// Initialize every field GC sizing and tracing use before [`publish`](Self::publish).
    #[inline(always)]
    pub unsafe fn allocate_raw_unpublished(
        &self,
        size: usize,
        alignment: usize,
        header_word: u64,
        space: Space,
    ) -> UnpublishedAllocation {
        let mut semantics = self.nd().map_semantics(space.to_semantics());
        unsafe {
            // The 8 KiB cutoff is for the default space, which the JIT mirrors.
            // The non-moving space only spills to Los at the plan's own limit, and
            // at the largest object of an Immix space, which it is: Regional allows
            // larger objects in its default space.
            let cutoff = match semantics {
                AllocationSemantics::NonMoving => self
                    .nd()
                    .max_non_los_alloc_bytes()
                    .min(mmtk::plan::IMMIX_CONSTRAINTS.max_non_los_default_alloc_bytes),
                _ => LOS_THRESHOLD_BYTES,
            };
            if size + size_of::<HeapObjectHeader>() >= cutoff {
                semantics = AllocationSemantics::Los;
            }

            let alignment = alignment.max(std::mem::size_of::<usize>());
            let size = raw_align_up(size, alignment);
            debug_assert!(size.is_multiple_of(alignment));
            if semantics == AllocationSemantics::Default
                && self.nd().alloc_fastpath() == AllocFastPath::Tlab
            {
                let lab = &mut *self.virtual_thread_ptr();

                let object_start = lab.lab_allocate(
                    size + size_of::<HeapObjectHeader>(),
                    alignment,
                    OBJECT_REF_OFFSET as _,
                );
                if !object_start.is_zero() {
                    return self.finish_unpublished_object_with_header(
                        object_start,
                        size,
                        header_word,
                        semantics,
                    );
                }
            }

            self.pace_allocation(size, semantics);
            self.allocate_out_of_line(size, alignment, header_word, semantics)
        }
    }

    pub(crate) fn allocated_bytes(&self) -> usize {
        let unused = unsafe {
            let t = &*self.virtual_thread_ptr();
            if t.eap.is_zero() { 0 } else { t.eap - t.ap }
        };
        ALLOCATED_BYTES
            .load(Ordering::Relaxed)
            .saturating_sub(unused)
    }

    #[inline(never)]
    unsafe fn pace_allocation(&self, size: usize, semantics: AllocationSemantics) {
        use super::heuristics::pacer::PACER;
        if !PACER.is_active() {
            return;
        }
        let window = if semantics == AllocationSemantics::Default {
            self.nd().lab_window.replace(0)
        } else {
            0
        };
        PACER.pace(size.saturating_add(window), |delay| {
            Thread::enter_native();
            std::thread::sleep(delay);
            Thread::leave_native();
        });
    }

    unsafe fn allocate_out_of_line(
        &self,
        size: usize,
        alignment: usize,
        header_word: u64,
        mut semantics: AllocationSemantics,
    ) -> UnpublishedAllocation {
        let _no_preempt = crate::runtime::sched::preempt::NoPreempt::enter();
        stress_collect_if_due();
        if semantics == AllocationSemantics::Default
            && size + size_of::<HeapObjectHeader>() >= self.nd().max_non_los_alloc_bytes()
        {
            semantics = AllocationSemantics::Los;
        }

        unsafe {
            self.flush_tlab();
            let window = (self.nd().alloc_fastpath() == AllocFastPath::FreeList
                && semantics == AllocationSemantics::Default)
                .then(|| {
                    free_list_size_class::<MemoryManager>(
                        size + size_of::<HeapObjectHeader>(),
                        alignment,
                    )
                    .0
                })
                .filter(|&bin| bin < FREE_LIST_WINDOWS);
            if let Some(bin) = window {
                self.nd()
                    .return_free_list(&mut *self.virtual_thread_ptr(), bin);
            }
            // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
            let mutator = self.nd().mutator_unchecked();
            let bytes = size + size_of::<HeapObjectHeader>();
            ALLOCATED_BYTES.fetch_add(bytes, Ordering::Relaxed);
            let offset = OBJECT_REF_OFFSET as usize;
            let object_start = if semantics == AllocationSemantics::Los {
                mmtk::memory_manager::alloc_slow_with_options(
                    mutator,
                    bytes,
                    alignment,
                    offset,
                    semantics,
                    DEFAULT_ALLOC_OPTIONS,
                )
            } else {
                mmtk::memory_manager::alloc_with_options(
                    mutator,
                    bytes,
                    alignment,
                    offset,
                    semantics,
                    DEFAULT_ALLOC_OPTIONS,
                )
            };
            self.refill_tlab();

            let object_start = if object_start.is_zero() {
                // The failure may be fragmentation or a limit a full collection relieves.
                Thread::enter_native();
                let _ = user_collect_garbage();
                Thread::leave_native();
                self.flush_tlab();
                if let Some(bin) = window {
                    self.nd()
                        .return_free_list(&mut *self.virtual_thread_ptr(), bin);
                }
                let mutator = self.nd().mutator_unchecked();
                let retried = mmtk::memory_manager::alloc_slow_with_options(
                    mutator,
                    bytes,
                    alignment,
                    offset,
                    semantics,
                    DEFAULT_ALLOC_OPTIONS,
                );
                self.refill_tlab();
                retried
            } else {
                object_start
            };

            if let Some(bin) = window
                && gc_stress_interval() == 0
            {
                self.nd()
                    .borrow_free_list(&mut *self.virtual_thread_ptr(), bin);
            }

            if object_start.is_zero() {
                // Allocation cannot fail by signature; exit instead of hiding the cause in a panic.
                eprintln!(
                    "capy: out of memory: could not allocate {bytes} bytes \
                     (payload {size}, {semantics:?} space) after a full collection; \
                     raise CAPY_GC_MAX_HEAP or free data"
                );
                crate::heap::sync::thread::Thread::begin_process_exit();
                std::process::exit(137);
            }

            self.finish_unpublished_object_with_header(object_start, size, header_word, semantics)
        }
    }

    /// # Safety
    /// Must be called before MMTk allocation APIs such as
    /// [`allocate_out_of_line`](Self::allocate_out_of_line).
    pub unsafe fn flush_tlab(&self) {
        let (cursor, limit) = unsafe { (*self.virtual_thread_ptr()).lab_take() };

        if cursor.is_zero() {
            debug_assert!(limit.is_zero());
            return;
        }
        ALLOCATED_BYTES.fetch_sub(limit - cursor, Ordering::Relaxed);

        let selector = mmtk::memory_manager::get_allocator_mapping(
            &super::GarbageCollector::get().mmtk,
            AllocationSemantics::Default,
        );

        match selector {
            AllocatorSelector::Immix(_) => unsafe {
                // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
                let allocator = self
                    .nd()
                    .mutator_unchecked()
                    .allocator_impl_mut::<ImmixAllocator<MemoryManager>>(selector);
                allocator.bump_pointer.reset(cursor, limit);
            },

            AllocatorSelector::BumpPointer(_) => unsafe {
                // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
                let allocator = self
                    .nd()
                    .mutator_unchecked()
                    .allocator_impl_mut::<BumpAllocator<MemoryManager>>(selector);
                allocator.bump_pointer.reset(cursor, limit);
            },

            _ => (),
        }
    }

    /// # Safety
    /// Call after MMTk slow paths like [`allocate_out_of_line`](Self::allocate_out_of_line),
    /// or the TLAB holds stale data and corrupts memory.
    pub unsafe fn refill_tlab(&self) {
        // In stress mode every allocation must reach `allocate_out_of_line` to be counted.
        if gc_stress_interval() != 0 {
            return;
        }
        let selector = mmtk::memory_manager::get_allocator_mapping(
            &super::GarbageCollector::get().mmtk,
            AllocationSemantics::Default,
        );

        let window = match selector {
            AllocatorSelector::Immix(_) => unsafe {
                let allocator = self
                    .nd()
                    .mutator_unchecked()
                    .allocator_impl_mut::<ImmixAllocator<MemoryManager>>(selector);
                &mut allocator.bump_pointer
            },

            AllocatorSelector::BumpPointer(_) => unsafe {
                let allocator = self
                    .nd()
                    .mutator_unchecked()
                    .allocator_impl_mut::<BumpAllocator<MemoryManager>>(selector);
                &mut allocator.bump_pointer
            },

            _ => return,
        };

        let (cursor, limit) = (window.cursor, window.limit);
        window.reset(Address::ZERO, Address::ZERO);
        ALLOCATED_BYTES.fetch_add(limit - cursor, Ordering::Relaxed);
        // Remembered so the pacer can charge the window once it is used up.
        self.nd().lab_window.set(limit - cursor);
        unsafe { (*self.virtual_thread_ptr()).lab_rebind(cursor, limit) };
    }

    /// Raw weak reference load barrier.
    /// # Safety
    /// May be undefined behavior outside a concurrent mark.
    pub unsafe fn raw_weak_reference_load(&self, weak: GcObject) {
        if weak.is_null() {
            return;
        }

        // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
        unsafe {
            self.nd().mutator_unchecked().barrier().load_weak_reference(
                weak.to_object_reference()
                    .expect("gc object has object reference"),
            );
        }
    }

    /// Object reference write post barrier.
    /// # Safety
    /// `src` must be a valid GC object; `slot` and `target` may currently be null.
    pub unsafe fn raw_object_reference_write(
        &self,
        src: GcObject,
        slot: ObjectSlot,
        target: GcObject,
    ) {
        match self.nd().barrier() {
            BarrierSelector::ObjectBarrier | BarrierSelector::SATBBarrier => unsafe {
                let addr = src.to_address();
                let meta_addr = global_side_metadata_vm_base_address() + (addr >> 6);
                let shift = (addr >> 3) & 0b111;
                let byte_val = meta_addr.load::<u8>();

                // SAFETY: a worker runs one thread at a time, so this mutator borrow is exclusive.
                if (byte_val >> shift) & 1 == 1 {
                    self.nd()
                        .mutator_unchecked()
                        .barrier()
                        .object_reference_write_slow(
                            src.to_object_reference().unwrap_unchecked(),
                            slot,
                            target.to_object_reference(),
                        );
                }
            },

            // Safepoint free, so the card may be dirtied before the store.
            BarrierSelector::CardMarkingBarrier => {
                if let Some(src) = src.to_object_reference() {
                    mmtk::plan::regional_cards::dirty_object(src);
                }
            }

            BarrierSelector::FieldBarrier => {}

            BarrierSelector::NoBarrier => {}
        }
    }

    /// Logs `src`: MMTk's non-moving space leaves new objects logged, hiding their stores.
    /// # Safety
    /// `src` must be live, outside the nursery, with all reference fields initialized.
    pub unsafe fn remember_new_object(&self, src: GcObject) {
        // Regional collects parts of the heap too, and may have collected since the
        // object was allocated, with either of its barriers.
        if regional_plan() {
            if let Some(src) = src.to_object_reference() {
                // SAFETY: as in `raw_object_reference_write`.
                unsafe {
                    self.nd()
                        .mutator_unchecked()
                        .barrier()
                        .object_probable_write(src);
                }
            }
            return;
        }
        // ConcurrentGenImmix remembers through its SATB barrier. The other barriers need
        // nothing for a new object, or have no remembered set.
        if self.nd().barrier() == BarrierSelector::ObjectBarrier || concurrent_gen_immix_plan() {
            unsafe {
                let addr = src.to_address();
                let meta_addr = global_side_metadata_vm_base_address() + (addr >> 6);
                let shift = (addr >> 3) & 0b111;
                (*meta_addr.to_ptr::<std::sync::atomic::AtomicU8>())
                    .fetch_or(1 << shift, std::sync::atomic::Ordering::SeqCst);
                self.raw_object_reference_write(
                    src,
                    ObjectSlot::from_address(Address::ZERO),
                    GcObject::NULL,
                );
            }
        }
    }

    pub fn barrier(&self) -> BarrierSelector {
        self.nd().barrier()
    }

    /// # Safety
    /// The reference must not be used after the runtime thread is torn down.
    pub unsafe fn thread_unchecked(&self) -> &'static Thread {
        unsafe { std::mem::transmute(self.thread()) }
    }
}

impl<'gc> Mutation<'gc> {
    pub(crate) unsafe fn new() -> Self {
        let g = current_virtual_thread();

        Thread::leave_native();

        Self {
            nd: NonNull::from(g),
            _gc: PhantomData,
        }
    }

    /// A handle for a mutation scope that is already open on this thread.
    pub(crate) unsafe fn new_nested() -> Self {
        Self {
            nd: NonNull::from(current_virtual_thread()),
            _gc: PhantomData,
        }
    }
}
