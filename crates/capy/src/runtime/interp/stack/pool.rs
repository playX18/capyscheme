use super::*;

/// Slot indices of the header a cached stack keeps in its first slots.
const CACHED_STACK_SIZE: usize = 0;
const CACHED_STACK_LINK: usize = 1;
const CACHED_STACK_SEGMENT: usize = 2;

/// Put an unused stack of `segment` on the thread's stack cache.
unsafe fn cache_stack<'gc>(
    tc: &ThreadContext<'gc>,
    segment: Value<'gc>,
    stack: Slot<'gc>,
    size: usize,
) {
    unsafe {
        if size <= CACHED_STACK_SEGMENT {
            return;
        }

        *stack.add(CACHED_STACK_SIZE) = Value::from_raw(size as u64);
        *stack.add(CACHED_STACK_LINK) = Value::from_raw(tc.stack.stack_cache.get() as u64);
        *stack.add(CACHED_STACK_SEGMENT) =
            std::mem::transmute::<Value<'gc>, Value<'static>>(segment);
        tc.stack.stack_cache.set(stack);
    }
}

/// Most stacks a [`StackPool`] keeps.
const STACK_POOL_CAP: usize = 64;

/// Stacks of finished threads, kept for the next thread the same worker starts, which
/// otherwise allocates a non-moving bytevector.
pub struct StackPool {
    head: Cell<Slot<'static>>,
    len: Cell<usize>,
}

// SAFETY: only the thread running on the owning worker (`Worker::stack_pool`) pushes or takes,
// and the collector calls `clear` with the world stopped, so access is never concurrent.
unsafe impl Sync for StackPool {}
unsafe impl Send for StackPool {}

impl StackPool {
    pub const fn new() -> Self {
        Self {
            head: Cell::new(std::ptr::null_mut()),
            len: Cell::new(0),
        }
    }

    /// Forget every stack. The collector calls this with the world stopped.
    pub fn clear(&self) {
        self.head.set(std::ptr::null_mut());
        self.len.set(0);
    }

    /// Keep the stack `[stack, stack + size)` of `segment` for reuse.
    /// # Safety
    /// Nothing uses the stack, and no collection runs before it is taken.
    unsafe fn put<'gc>(&self, segment: Value<'gc>, stack: Slot<'gc>, size: usize) {
        unsafe {
            if size <= CACHED_STACK_SEGMENT || self.len.get() >= STACK_POOL_CAP {
                return;
            }

            *stack.add(CACHED_STACK_SIZE) = Value::from_raw(size as u64);
            *stack.add(CACHED_STACK_LINK) = Value::from_raw(self.head.get() as u64);
            *stack.add(CACHED_STACK_SEGMENT) =
                std::mem::transmute::<Value<'gc>, Value<'static>>(segment);
            self.head.set(stack.cast());
            self.len.set(self.len.get() + 1);
        }
    }

    /// The most recently kept stack when it has at least `min` slots.
    unsafe fn take<'gc>(&self, min: usize) -> Option<(Value<'gc>, Slot<'gc>, usize)> {
        unsafe {
            let stack = self.head.get().cast::<Value<'gc>>();
            if stack.is_null() || ((*stack.add(CACHED_STACK_SIZE)).bits() as usize) < min {
                return None;
            }
            let size = (*stack.add(CACHED_STACK_SIZE)).bits() as usize;
            self.head
                .set((*stack.add(CACHED_STACK_LINK)).bits() as usize as Slot<'static>);
            self.len.set(self.len.get() - 1);

            Some((*stack.add(CACHED_STACK_SEGMENT), stack, size))
        }
    }
}

/// Give the finished thread's live and cached stacks to `pool`, leaving it with none.
/// # Safety
/// Its last activation has ended and it is mutating, so no collection has dropped its stacks.
pub unsafe fn retire_stacks<'gc>(tc: &ThreadContext<'gc>, pool: &StackPool) {
    unsafe {
        let stack = &tc.stack;
        let mut cached = stack.stack_cache.get();
        stack.stack_cache.set(std::ptr::null_mut());
        while !cached.is_null() {
            let size = (*cached.add(CACHED_STACK_SIZE)).bits() as usize;
            let next = (*cached.add(CACHED_STACK_LINK)).bits() as usize as Slot;

            pool.put(*cached.add(CACHED_STACK_SEGMENT), cached, size);
            cached = next;
        }
        let live = stack.scheme_stack.get();
        if !live.is_null() {
            pool.put(stack.segment.get(), live, stack.scheme_stack_size.get());
        }
        stack.scheme_stack.set(std::ptr::null_mut());
        stack.scheme_stack_size.set(0);
        stack.segment.set(Value::new(false));
        stack.fp.set(std::ptr::null_mut());
        stack.sp.set(std::ptr::null_mut());
        stack.stack_link.set(Value::new(false));
        stack.cached_frame.set(Value::new(false));
    }
}

/// Replace the live stack with one of at least `n` slots, cached or freshly allocated.
pub(super) unsafe fn reset_scheme_stack<'gc>(ctx: MutationContext<'gc>, n: usize, floor: usize) {
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;

        let mut n = n + (ONE_SHOT_HEADROOM >> 1);

        let mut x = stack.stack_cache.get();
        loop {
            if x.is_null() {
                if n < floor {
                    n = floor;
                }
                if let Some(pool) = crate::runtime::sched::scheduler::stack_pool()
                    && let Some((segment, base, size)) = pool.take(n)
                {
                    stack.segment.set(segment);
                    stack.scheme_stack.set(base);
                    stack.scheme_stack_size.set(size);
                    set_esp(tc);
                    return;
                }
                // stacks are non-moving bytevectors
                let bytes = ByteVector::new::<false>(ctx, n * size_of::<Value>(), false);
                stack.segment.set(bytes.into());
                stack
                    .scheme_stack
                    .set(bytes.contents().to_mut_ptr::<Value<'gc>>());
                break;
            }
            let m = (*x.add(CACHED_STACK_SIZE)).bits() as usize;
            let next = (*x.add(CACHED_STACK_LINK)).bits() as usize as Slot;
            if m >= n {
                n = m;

                stack.segment.set(*x.add(CACHED_STACK_SEGMENT));
                stack.scheme_stack.set(x);
                // Smaller stacks before this one are dropped too.
                stack.stack_cache.set(next);
                break;
            }
            x = next;
        }
        stack.scheme_stack_size.set(n);
        set_esp(tc);
    }
}

pub fn ensure_stack<'gc>(ctx: MutationContext<'gc>) {
    let stack = &ctx.tc().stack;
    if !stack.scheme_stack.get().is_null() {
        return;
    }
    // SAFETY: the thread has no stack yet, so nothing refers to one.
    unsafe {
        reset_scheme_stack(
            ctx,
            0,
            if crate::runtime::sched::scheduler::is_spawned_virtual_thread() {
                THREAD_STACK_SIZE
            } else {
                DEFAULT_STACK_SIZE
            },
        );
    }
    stack.sp.set(stack.scheme_stack.get());
    stack.stack_link.set(Value::new(false));
}

/// The most bytes of live Scheme stack a thread may use: `CAPY_STACK_LIMIT`, or a quarter of the
/// heap limit when that is 0.
fn stack_limit_bytes() -> usize {
    static LIMIT: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *LIMIT.get_or_init(|| match crate::utils::flags::stack_limit() {
        0 => (crate::heap::tuning::effective_max_heap_bytes(crate::heap::tuning::current()) / 4)
            .max(8 << 20),
        bytes => bytes,
    })
}

/// Bytes of live stack: the live segment up to `sp` and every continuation below it.
/// # Safety
/// The stack state describes the live stack of the thread.
unsafe fn live_stack_bytes<'gc>(ctx: MutationContext<'gc>) -> usize {
    unsafe {
        let stack = &ctx.tc().stack;
        let mut slots = stack.sp.get().offset_from(stack.scheme_stack.get()).max(0) as usize;
        let mut link = stack.stack_link.get();
        while link.is::<Continuation>() {
            let k = link.downcast::<Continuation>();
            slots += k.clength.get().max(0) as usize;
            link = k.link.get();
        }
        slots * std::mem::size_of::<usize>()
    }
}

/// Live bytes if `stack overflow` is due: once per descent, rearmed below half the limit.
/// # Safety
/// The stack state describes the live stack of the thread.
pub unsafe fn stack_overflow_due<'gc>(ctx: MutationContext<'gc>) -> Option<usize> {
    unsafe {
        let limit = stack_limit_bytes();
        let bytes = live_stack_bytes(ctx);
        let stack = &ctx.tc().stack;
        if bytes < limit / 2 {
            stack.overflow_raised.set(false);
            return None;
        }
        if bytes > limit && !stack.overflow_raised.get() {
            stack.overflow_raised.set(true);
            return Some(bytes);
        }
        None
    }
}

/// Move the top frames to a new stack, the rest becoming a continuation; returns the new `fp`.
/// # Safety
/// The stack state's `fp` is live with its return address written, and `sp` is at or above.
pub unsafe fn overflow<'gc>(ctx: MutationContext<'gc>, frame_request: usize) -> Slot<'gc> {
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;
        let sfp = stack.fp.get();
        let scheme_stack = stack.scheme_stack.get();
        let scheme_stack_size = stack.scheme_stack_size.get();

        let mut guard = sfp.wrapping_sub(UNDERFLOW_LIMIT);
        // Keeping STACK_SLOP free in the old stack reduces return-point overflow checks.
        let other_guard = scheme_stack
            .wrapping_add(scheme_stack_size)
            .wrapping_sub(STACK_SLOP);
        if other_guard < guard {
            guard = other_guard;
        }

        let mut split_point = scheme_stack;
        if guard > scheme_stack {
            let frame_size = caller_frame_size(sfp, return_address(sfp))
                .expect("a frame above the stack base has a caller");
            split_point = sfp.sub(frame_size);

            if split_point != scheme_stack {
                // Move down to the first frame above the guard (the first step may already be below it).
                loop {
                    let frame_size = caller_frame_size(split_point, return_address(split_point))
                        .expect("a frame above the stack base has a caller");
                    let p = split_point.sub(frame_size);
                    if p < guard {
                        break;
                    }
                    split_point = p;
                }

                let split_stack_clength = split_point.offset_from(scheme_stack);

                // A small stack gets no one-shot headroom: promote to multi-shot.
                let split_stack_length = if scheme_stack_size < DEFAULT_STACK_SIZE / 4 {
                    promote_to_multishot(stack.stack_link.get());
                    split_stack_clength
                } else {
                    scheme_stack_size as isize
                };

                let k = Continuation::make(
                    ctx,
                    stack.segment.get(),
                    scheme_stack,
                    split_stack_length,
                    split_stack_clength,
                    stack.stack_link.get(),
                    return_address(split_point),
                    Value::new(false),
                );
                stack.stack_link.set(k.into());

                set_return_address(split_point, markers::underflow());
            }
        }

        let above_split_size = scheme_stack_size - split_point.offset_from(scheme_stack) as usize;

        // Keep the same offsets from the split point.
        let sfp_offset = sfp.offset_from(split_point) as usize;
        let sp_offset = stack.sp.get().offset_from(split_point) as usize;
        reset_scheme_stack(ctx, above_split_size + frame_request, DEFAULT_STACK_SIZE);
        let new_stack = stack.scheme_stack.get();
        let fp = new_stack.add(sfp_offset);
        stack.fp.set(fp);
        stack.sp.set(new_stack.add(sp_offset));

        // The current frame's end is unknown, so copy through the end of the old stack.
        std::ptr::copy_nonoverlapping(split_point, new_stack, above_split_size);
        fp
    }
}

/// Ensure `need` free slots above `sp` for a native procedure, moving its frame if needed.
/// # Safety
/// The stack state's `fp` and `sp` describe the top frame of the live stack.
pub unsafe fn reserve<'gc>(ctx: MutationContext<'gc>, need: usize) {
    unsafe {
        let stack = &ctx.tc().stack;
        if stack.sp.get().add(need) <= stack.end() {
            return;
        }
        overflow(ctx, need);
    }
}

/// Turn the stack below `fp` into a continuation without copying; `one_shot` is for marks.
/// # Safety
/// `fp` is a live frame at or above the stack base, with its return address written.
pub unsafe fn reify_cc<'gc>(
    ctx: MutationContext<'gc>,
    fp: Slot<'gc>,
    one_shot: bool,
) -> Value<'gc> {
    unsafe {
        let stack = &ctx.tc().stack;
        let td = stack.stack_link.get();
        if !one_shot {
            promote_to_multishot(td);
        }

        let ref_ret = return_address(fp);
        if ref_ret == markers::underflow()
            && td.downcast::<Continuation>().attachments.get() != Value::new(false)
        {
            return td;
        }

        let xp = match stack.cached_frame.get() {
            cached if one_shot && cached != Value::new(false) => {
                stack.cached_frame.set(Value::new(false));
                cached.downcast::<Continuation>()
            }
            _ => Continuation::alloc(ctx),
        };
        // The frames are as current as the live stack they leave.
        xp.lazy_epoch.set(ctx.tc().lazy_epoch.get());
        // Barrier before the stores: a cached frame is an existing object (see `split`).
        let wxp = Gc::write(ctx, xp);
        // Marks and barriers must not run under the frames lock, so read marks first. The lock covers
        // every store a tracing collector thread could read: a cached frame may be being swept.
        let marks = ctx.state().current_marks();
        let base = stack.scheme_stack.get();
        let n = fp.offset_from(base);
        {
            let _frames = frames_lock();
            barrier::field!(wxp, Continuation, return_address)
                .unlock()
                .set(ref_ret);
            barrier::field!(wxp, Continuation, attachments)
                .unlock()
                .set(marks);
            set_return_address(fp, markers::underflow());
            barrier::field!(wxp, Continuation, link).unlock().set(td);
            barrier::field!(wxp, Continuation, stack).unlock().set(base);
            barrier::field!(wxp, Continuation, segment)
                .unlock()
                .set(stack.segment.get());
            xp.length.set(if one_shot {
                OPPORTUNISTIC_1_SHOT_FLAG
            } else {
                n
            });
            // `n` is 0 when reifying to hide a continuation link.
            xp.clength.set(n);
        }
        stack.stack_link.set(xp.into());
        stack.scheme_stack.set(fp);
        stack
            .scheme_stack_size
            .set(stack.scheme_stack_size.get() - n as usize);
        xp.into()
    }
}

/// Capture a one-shot continuation below `fp` and move that native frame to a new stack.
/// # Safety
/// `fp` is the stack state's live `fp`, return address written, live up to `sp`.
pub unsafe fn call1cc<'gc>(ctx: MutationContext<'gc>, fp: Slot<'gc>, sp: Slot<'gc>) -> Value<'gc> {
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;
        let td = stack.stack_link.get();
        let ref_ret = return_address(fp);
        if ref_ret == markers::underflow()
            && td.downcast::<Continuation>().attachments.get() != Value::new(false)
        {
            // Promote an opportunistic one before handing it out: once merged it could be reused as the
            // cached frame, which must never happen to an object Scheme holds.
            if td.downcast::<Continuation>().length.get() == OPPORTUNISTIC_1_SHOT_FLAG {
                promote_to_multishot(td);
            }
            return td;
        }
        let xp = Continuation::alloc(ctx);
        // SAFETY: new allocations do not need write barriers
        let wxp = Write::assume(&*xp);

        barrier::field!(wxp, Continuation, return_address)
            .unlock()
            .set(ref_ret);
        barrier::field!(wxp, Continuation, attachments)
            .unlock()
            .set(ctx.state().current_marks());
        barrier::field!(wxp, Continuation, link).unlock().set(td);
        stack.stack_link.set(xp.into());
        let base = stack.scheme_stack.get();
        barrier::field!(wxp, Continuation, stack).unlock().set(base);
        barrier::field!(wxp, Continuation, segment)
            .unlock()
            .set(stack.segment.get());
        xp.clength.set(fp.offset_from(base));

        let live = sp.offset_from(fp) as usize;
        let new_fp = if fp.wrapping_add(ONE_SHOT_HEADROOM * 2) <= tc.real_esp.get() {
            let new_fp = fp.add(ONE_SHOT_HEADROOM);
            let n = new_fp.offset_from(base);
            xp.length.set(n);
            stack.scheme_stack.set(new_fp);
            stack
                .scheme_stack_size
                .set(stack.scheme_stack_size.get() - n as usize);
            new_fp
        } else {
            xp.length.set(stack.scheme_stack_size.get() as isize);
            // The first cached stack must have room for the copied native frame.
            reset_scheme_stack(ctx, live, DEFAULT_STACK_SIZE);
            stack.scheme_stack.get()
        };
        // The carved branch copies from `fp` to `fp + ONE_SHOT_HEADROOM`, so
        // the ranges overlap unless the live frame fits in the headroom.
        debug_assert!(live <= ONE_SHOT_HEADROOM);
        std::ptr::copy_nonoverlapping(fp, new_fp, live);
        set_return_address(new_fp, markers::underflow());
        stack.fp.set(new_fp);
        stack.sp.set(new_fp.add(live));

        xp.into()
    }
}

/// Continue `k` with `count` values, abandoning the live stack above its base. Returns the
/// "returning" frame (values from slot 2) and return address, or `None` if `k` is shot.
unsafe fn nuate_help<'gc>(
    ctx: MutationContext<'gc>,
    k: Gc<'gc, Continuation<'gc>>,
    values: Slot<'gc>,
    count: usize,
) -> Option<(Slot<'gc>, Ra)> {
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;
        let sfp = stack.scheme_stack.get();
        let td = k.clength.get();
        let multishot = if k.length.get() == td {
            if td == SHOT_1_SHOT_FLAG {
                return None;
            }
            true
        } else if k.length.get() == OPPORTUNISTIC_1_SHOT_FLAG {
            // Opportunistic one-shot: merge with the current stack if contiguous, else multi-shot.
            if sfp == k.stack.get().offset(td) {
                // Barrier before the frames leave `k` for the live stack (see `split`).
                let _ = Gc::write(ctx, k);
                stack
                    .scheme_stack_size
                    .set(stack.scheme_stack_size.get() + td as usize);
                stack.scheme_stack.set(k.stack.get());
                stack.stack_link.set(k.link.get());
                {
                    // Before the first store into the frames: a collector thread
                    // sweeping `k` finishes first, or sees no frames.
                    let _frames = frames_lock();
                    k.clength.set(0);
                }

                stack.cached_frame.set(k.into());

                restore_attachments(ctx, k);
                std::ptr::copy(values, CallFrame::create(sfp).arguments_ptr(), count);

                let ra = reinstated(k, sfp, k.return_address.get(), k.stack.get());
                return Some((sfp, ra));
            }
            true
        } else {
            // A general one-shot too small for the frames and values is treated as multi-shot.
            k.length.get() < td + 2 + count as isize
        };

        if !multishot {
            // Barrier before the frames leave `k` (see `split`).
            let _ = Gc::write(ctx, k);
            stack.stack_link.set(k.link.get());
            // The old stack is cached only once the values are off it.
            let old_stack = sfp;
            let old_size = stack.scheme_stack_size.get();
            let old_segment = stack.segment.get();
            let new_stack = k.stack.get();
            stack.scheme_stack.set(new_stack);
            stack.segment.set(k.segment.get());
            stack.scheme_stack_size.set(k.length.get() as usize);
            set_esp(tc);
            let fp = new_stack.offset(td);
            std::ptr::copy(values, CallFrame::create(fp).arguments_ptr(), count);
            cache_stack(tc, old_segment, old_stack, old_size);
            restore_attachments(ctx, k);
            {
                let _frames = frames_lock();
                k.length.set(SHOT_1_SHOT_FLAG);
                k.clength.set(SHOT_1_SHOT_FLAG);
            }

            let ra = reinstated(k, fp, k.return_address.get(), new_stack);
            return Some((fp, ra));
        }

        if td > UNDERFLOW_LIMIT as isize || sfp.offset(td).add(2 + count) > tc.real_esp.get() {
            split_and_resize(ctx, k, count);
        }
        let td = k.clength.get();
        let sfp = stack.scheme_stack.get();
        stack.stack_link.set(k.link.get());
        restore_attachments(ctx, k);
        let fp = sfp.offset(td);
        std::ptr::copy(values, CallFrame::create(fp).arguments_ptr(), count);
        std::ptr::copy_nonoverlapping(k.stack.get(), sfp, td as usize);

        Some((fp, reinstated(k, fp, k.return_address.get(), sfp)))
    }
}

/// Patch returns into units invalidated since `k` left; returns the address to use.
/// # Safety
/// Frames from `fp` to `bottom` are live, `fp[-1]` included; `ra` returns into the top one.
unsafe fn reinstated<'gc>(
    k: Gc<'gc, Continuation<'gc>>,
    fp: Slot<'gc>,
    ra: Ra,
    bottom: Slot<'gc>,
) -> Ra {
    use crate::runtime::codegen::opt::deopt::lazy;
    if k.lazy_epoch.get() == lazy::LAZY_EPOCH.load(std::sync::atomic::Ordering::Acquire) {
        return ra;
    }
    unsafe {
        if let Some(size) = super::caller_frame_size(fp, ra) {
            lazy::patch_reinstated(fp.sub(size), bottom);
        }
        lazy::lazy_return_address(ra)
    }
}

fn restore_attachments<'gc>(ctx: MutationContext<'gc>, k: Gc<'gc, Continuation<'gc>>) {
    let attachments = k.attachments.get();
    if attachments != Value::new(false) {
        // SAFETY: these are the marks of the frames being returned into.
        unsafe { ctx.state().set_current_marks(attachments) }
    }
}

/// The base frame `fp` returned `count` values in `fp[2..]`: continue the one below.
/// # Safety
/// `fp` is the live stack base holding the values, and the stack link is a [`Continuation`].
pub unsafe fn dounderflow<'gc>(
    ctx: MutationContext<'gc>,
    fp: Slot<'gc>,
    count: usize,
) -> Option<(Slot<'gc>, Ra)> {
    unsafe {
        let stack = &ctx.tc().stack;
        debug_assert!(
            fp == stack.scheme_stack.get(),
            "dounderflow away from the stack base"
        );
        let link = stack.stack_link.get();
        assert!(
            link.is::<Continuation>(),
            "return through the bottom of a stack with no continuation below"
        );
        nuate_help(
            ctx,
            link.downcast::<Continuation>(),
            CallFrame::create(fp).arguments_ptr(),
            count,
        )
    }
}

/// Invoke the continuation `k` with the `count` values at `args`, see [`nuate_help`].
/// # Safety
/// `args` points at `count` readable values.
pub unsafe fn nuate<'gc>(
    ctx: MutationContext<'gc>,
    k: Gc<'gc, Continuation<'gc>>,
    args: Slot<'gc>,
    count: usize,
) -> Option<(Slot<'gc>, Ra)> {
    unsafe { nuate_help(ctx, k, args, count) }
}

/// Save the registers in `record` and enter an activation, on its own stack if frames are live.
/// # Safety
/// `record` is writable and stays put until the matching [`pop_activation`].
pub unsafe fn push_activation<'gc>(
    ctx: MutationContext<'gc>,
    record: *mut Activation<'gc>,
    need: usize,
) -> Slot<'gc> {
    unsafe {
        ensure_stack(ctx);
        let tc = ctx.tc();
        let stack = &tc.stack;
        record.write(Activation {
            prev: stack.activation.get(),
            fp: stack.fp.get(),
            sp: stack.sp.get(),
            scheme_stack: stack.scheme_stack.get(),
            scheme_stack_size: stack.scheme_stack_size.get(),
            segment: stack.segment.get(),
            stack_link: stack.stack_link.get(),
            top_ip: stack.top_ip.get(),
            marks: ctx.state().current_marks(),
        });
        stack.activation.set(record);

        if !stack.fp.get().is_null() || stack.scheme_stack.get().add(need) > tc.real_esp.get() {
            reset_scheme_stack(ctx, need, DEFAULT_STACK_SIZE);
        }
        let fp = stack.scheme_stack.get();
        stack.stack_link.set(Value::new(false));
        stack.top_ip.set(std::ptr::null());
        stack.fp.set(fp);
        stack.sp.set(fp);
        set_return_address(fp, markers::scheme_exit());
        fp
    }
}

/// Restore the registers saved by [`push_activation`], caching a stack it owned.
/// # Safety
/// `record` was filled by [`push_activation`], and the activation it started has ended.
pub unsafe fn pop_activation<'gc>(ctx: MutationContext<'gc>, record: *mut Activation<'gc>) {
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;
        let saved = &*record;
        stack.activation.set(saved.prev);
        if !saved.fp.is_null() {
            cache_stack(
                tc,
                stack.segment.get(),
                stack.scheme_stack.get(),
                stack.scheme_stack_size.get(),
            );
            stack.scheme_stack.set(saved.scheme_stack);
            stack.scheme_stack_size.set(saved.scheme_stack_size);
            stack.segment.set(saved.segment);
            set_esp(tc);
        }
        stack.fp.set(saved.fp);
        stack.sp.set(saved.sp);
        stack.stack_link.set(saved.stack_link);
        stack.top_ip.set(saved.top_ip);
        ctx.state().set_current_marks(saved.marks);
    }
}

/// First free slot above the frame at `fp`, to push a frame outside the call protocol.
/// # Safety
/// `fp` is a live frame whose slot 1 holds the value it was called with.
pub unsafe fn frame_top<'gc>(ctx: MutationContext<'gc>, fp: Slot<'gc>) -> Slot<'gc> {
    unsafe {
        let frame = CallFrame::create(fp);
        let closure = frame.callee();
        if closure.is::<Closure>() {
            let closure = closure.downcast::<Closure>();
            if !closure.code_block.is_native() {
                return fp.add((closure.code_block.frame_size as usize).max(2));
            }
        }
        ctx.tc().stack.sp.get().max(frame.arguments_ptr())
    }
}

#[cfg(test)]
mod pool_tests {
    use super::*;

    // Plain memory the pool threads its links through.
    fn fake_stack(slots: usize) -> Vec<Value<'static>> {
        vec![Value::new(false); slots]
    }

    fn put(pool: &StackPool, stack: &mut [Value<'static>]) {
        unsafe { pool.put(Value::new(true), stack.as_mut_ptr(), stack.len()) }
    }

    #[test]
    fn small_stacks_are_not_kept() {
        let pool = StackPool::new();
        let mut small = fake_stack(CACHED_STACK_SEGMENT);
        put(&pool, &mut small);
        assert!(unsafe { pool.take(1) }.is_none());
    }

    #[test]
    fn take_is_last_in_first_out_and_respects_the_minimum() {
        let pool = StackPool::new();
        let mut a = fake_stack(CACHED_STACK_SEGMENT + 10);
        let mut b = fake_stack(CACHED_STACK_SEGMENT + 20);
        put(&pool, &mut a);
        put(&pool, &mut b);
        // The head is b (20 extra slots): too small for a request above its size.
        assert!(unsafe { pool.take(CACHED_STACK_SEGMENT + 21) }.is_none());
        let (_, got, size) = unsafe { pool.take(CACHED_STACK_SEGMENT + 20) }.expect("b");
        assert_eq!(got, b.as_mut_ptr());
        assert_eq!(size, b.len());
        let (_, got, _) = unsafe { pool.take(1) }.expect("a");
        assert_eq!(got, a.as_mut_ptr());
        assert!(unsafe { pool.take(1) }.is_none());
    }

    #[test]
    fn the_pool_keeps_at_most_its_cap() {
        let pool = StackPool::new();
        let mut stacks: Vec<_> = (0..STACK_POOL_CAP + 5)
            .map(|_| fake_stack(CACHED_STACK_SEGMENT + 4))
            .collect();
        for stack in &mut stacks {
            put(&pool, stack);
        }
        let mut taken = 0;
        while unsafe { pool.take(1) }.is_some() {
            taken += 1;
        }
        assert_eq!(taken, STACK_POOL_CAP);
    }

    #[test]
    fn clear_forgets_every_stack() {
        let pool = StackPool::new();
        let mut a = fake_stack(CACHED_STACK_SEGMENT + 4);
        put(&pool, &mut a);
        pool.clear();
        assert!(unsafe { pool.take(1) }.is_none());
        put(&pool, &mut a);
        assert!(unsafe { pool.take(1) }.is_some());
    }
}
