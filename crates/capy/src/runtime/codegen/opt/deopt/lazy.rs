//! Lazy deoptimization of live frames: new calls avoid a broken unit, and each
//! return address into it is swapped for the call site's shadow address, which
//! deopts on return. [`evict`], [`on_switch_in`] and reinstatement patch
//! stacks; the running top frame leaves at its next watchpoint helper or yield,
//! which report a lazy status (see `opt::glue`).

use std::sync::Arc;
use std::sync::atomic::AtomicU64;
use std::sync::atomic::Ordering::{AcqRel, Acquire, Relaxed};

use crate::heap::Gc;
use crate::heap::sync::handshake::{self, HandshakeOp};
use crate::heap::sync::thread::Thread;
use crate::runtime::codegen::unit::{CodeUnit, owner_cell};
use crate::runtime::interp::stack::{self, Slot, StackState};
use crate::runtime::objectmodel::{CodeImage, Value};
use crate::runtime::sabi::{self, Ra};
use crate::runtime::thread::ThreadContext;

/// Bumped by every invalidation that must evict live frames; a stack whose
/// `lazy_epoch` is behind may hold return addresses into an invalidated unit.
pub(crate) static LAZY_EPOCH: AtomicU64 = AtomicU64::new(0);

/// The shadow address replacing `ra` if its Tier 2 unit was invalidated.
/// # Safety
/// `ra` is compiled, with a header whose toplink leads to the image owner word.
pub(crate) unsafe fn shadow_of(ra: Ra) -> Option<Ra> {
    // SAFETY: by the caller's contract, the toplink of `ra` leads to the
    // owner slot at the start of its image.
    let owner: Value<'static> = unsafe { *owner_cell::<'static>(ra) };
    if !owner.is::<CodeImage>() {
        return None;
    }
    let unit = CodeUnit::of_image(owner.downcast::<CodeImage>())?;
    let opt = unit.opt.as_ref()?;
    if opt.invalid.load(Acquire) == 0 {
        return None;
    }
    opt.shadow_for(unit.image.base(), ra as usize)
        .map(|shadow| shadow as Ra)
}

/// The `invalid` word of a unit whose assumption broke, so live frames are
/// evicted. `1` invalidates but leaves them running (their assumptions hold).
pub(crate) const ASSUMPTION_BROKEN: u32 = 2;

/// Marks an already invalidated unit as broken. Returns whether that is news
/// and the unit has call sites whose frames [`evict`] must patch.
pub(crate) fn break_assumption<'gc>(image: Gc<'gc, CodeImage<'gc>>) -> bool {
    let Some(unit) = CodeUnit::of_image(image) else {
        return false;
    };
    let Some(opt) = unit.opt.as_ref() else {
        return false;
    };
    opt.invalid.swap(ASSUMPTION_BROKEN, AcqRel) != ASSUMPTION_BROKEN && !opt.lazy_returns.is_empty()
}

/// Atomically replaces `fp[0]` with the shadow address for an invalidated unit.
/// # Safety
/// `fp` is a live frame whose return address `ra` returns into compiled code.
unsafe fn patch_frame(fp: Slot<'_>, ra: Ra) {
    // SAFETY: `ra` is a compiled return address, per the walker.
    if let Some(shadow) = unsafe { shadow_of(ra) } {
        // SAFETY: `fp` is a live frame; `fp[0]` is its return address word.
        unsafe { stack::set_return_address_atomic(fp, shadow) };
        if crate::utils::flags::jit_stats() {
            crate::runtime::codegen::jit::config::OPT_LAZY_PATCHES.fetch_add(1, Relaxed);
        }
    }
}

/// Patches every live frame of `stack` and records the epoch it is current with.
/// # Safety
/// As [`stack::visit_compiled_returns`].
pub(crate) unsafe fn patch_stack(tc: &ThreadContext<'_>) {
    // Read the epoch first. An invalidation during the walk leaves the
    // stack behind, so the next check walks it again.
    let epoch = LAZY_EPOCH.load(Acquire);
    // SAFETY: same contract as this function.
    unsafe { patch_stack_frames(&tc.stack) };
    tc.lazy_epoch.set(epoch);
}

unsafe fn patch_stack_frames(stack: &StackState<'_>) {
    // SAFETY: same contract as this function.
    unsafe {
        stack::visit_compiled_returns(stack, &mut |fp, ra| patch_frame(fp, ra));
    }
}

/// Patches `tc`'s stack if an invalidation happened since the last patch.
/// # Safety
/// As [`patch_stack`].
pub(crate) unsafe fn catch_up(tc: &ThreadContext<'_>) {
    if tc.lazy_epoch.get() != LAZY_EPOCH.load(Acquire) {
        // SAFETY: same contract as this function.
        unsafe { patch_stack(tc) };
    }
}

/// Called before switching `tc` in; it missed handshakes while parked or queued.
/// # Safety
/// `tc` is a parked thread about to run on this worker, with intact frames.
pub(crate) unsafe fn on_switch_in(tc: *const ThreadContext<'_>) {
    if tc.is_null() {
        return;
    }
    // SAFETY: `tc` is non-null here and parked, per this function's contract.
    unsafe { catch_up(&*tc) };
}

/// # Safety
/// As [`stack::visit_compiled_returns_in`].
pub(crate) unsafe fn patch_reinstated<'gc>(fp: Slot<'gc>, bottom: Slot<'gc>) {
    if LAZY_EPOCH.load(Relaxed) == 0 {
        return;
    }
    // SAFETY: same contract as this function.
    unsafe {
        stack::visit_compiled_returns_in(fp, bottom, &mut |fp, ra| patch_frame(fp, ra));
    }
}

/// The real return address for `ra` kept off the stack (e.g. in a continuation).
/// # Safety
/// `ra` is a return address with a return header: compiled, or a marker.
pub(crate) unsafe fn lazy_return_address(ra: Ra) -> Ra {
    if LAZY_EPOCH.load(Relaxed) == 0 {
        return ra;
    }
    // SAFETY: `ra` has a header, per the caller.
    let compiled = unsafe {
        let size = sabi::entry_frame_size(ra);
        size != 0 && size != sabi::INTERPRETER_FRAME_SIZE && sabi::entry_offset(ra) != 0
    };
    if !compiled {
        return ra;
    }
    // SAFETY: a compiled return address.
    unsafe { shadow_of(ra) }.unwrap_or(ra)
}

/// After an acquire (mutex, condition wait, join), an invalidation by the
/// releasing thread may be visible while its handshake is still queued, so the
/// stack catches up before returning into invalidated code.
pub(crate) fn acquire_fence(ctx: crate::runtime::MutationContext<'_>) {
    // SAFETY: a native procedure runs with its frame published.
    unsafe { catch_up(ctx.tc()) };
}

/// Whether `owner`'s unit is broken, so its frames must leave at a lazy point.
/// # Safety
/// `owner` is the owner word of a live code image.
pub(crate) unsafe fn assumption_broken(owner: *const u8) -> bool {
    // SAFETY: `owner` is a live image's owner word, per this function's contract.
    let owner: Value<'static> = unsafe { *(owner as *const Value<'static>) };
    if !owner.is::<CodeImage>() {
        return false;
    }
    CodeUnit::of_image(owner.downcast::<CodeImage>())
        .and_then(|unit| unit.opt.as_ref())
        .is_some_and(|opt| opt.invalid.load(Acquire) == ASSUMPTION_BROKEN)
}

static STRESS_TICKS: AtomicU64 = AtomicU64::new(0);

/// `CAPY_OPT_STRESS_LAZY_DEOPT=n`: every n-th call breaks the unit in `fp`.
/// # Safety
/// `owner`: its owner word; `fp`: its frame, closure in slot 1; stack published.
pub(crate) unsafe fn stress_tick(
    ctx: crate::runtime::MutationContext<'_>,
    owner: *const u8,
    fp: Slot<'_>,
) {
    let every = crate::runtime::codegen::jit::config::opt().stress_lazy_deopt as u64;
    if every == 0 || STRESS_TICKS.fetch_add(1, Relaxed) % every != every - 1 {
        return;
    }
    // SAFETY: `owner` and `fp` are as this function's contract states.
    let (owner, closure) = unsafe { (*(owner as *const Value<'_>), *fp.add(1)) };
    if !owner.is::<CodeImage>() || !closure.is::<crate::runtime::objectmodel::Closure>() {
        return;
    }
    let image = owner.downcast::<CodeImage>();
    let block = crate::runtime::objectmodel::Closure::code_block(
        crate::runtime::objectmodel::Closure::from_value(closure),
    );
    let _ = crate::runtime::codegen::jit::compile::invalidate_optimized(
        ctx,
        block,
        image,
        crate::runtime::codegen::recorder::Invalidation::Lazy,
    );
    if break_assumption(image) {
        evict();
    }
}

struct PatchStacks;

impl HandshakeOp for PatchStacks {
    fn do_thread(&self, thread: &Thread) {
        if !thread.is_mutator_thread() {
            return;
        }
        let tc = thread.tc_ptr();
        if tc.is_null() {
            return;
        }
        // SAFETY: the op runs on the thread itself at a yieldpoint, or for
        // it while it cannot run Scheme. Either way its stack registers
        // describe intact frames. The op only stores return-address words.
        unsafe { patch_stack(&*tc) };
    }

    fn name(&self) -> &'static str {
        "lazy-deopt"
    }
}

/// Evicts live frames of just-invalidated units (`invalid` already set): this
/// thread's stack now, other mutators at their next yieldpoint. The caller must
/// have published its frame pointer.
pub(crate) fn evict() {
    LAZY_EPOCH.fetch_add(1, AcqRel);
    if handshake::in_handshake_op() {
        // No handshake from inside one; others catch up at switch-in or the next
        // invalidation.
        if let Some(thread) = Thread::try_current_thread() {
            PatchStacks.do_thread(thread);
        }
        return;
    }
    handshake::handshake_async(Arc::new(PatchStacks));
}
