use super::*;

/// Frames are `[stack, stack + clength)`, resumed via `return_address`; how depends on `length`:
///  * `== clength`: multi-shot, frames never written, copied onto the live stack on resume.
///  * `> clength`: one-shot, owns `[stack, stack + length)`, resumed in place, which shoots it.
///  * `OPPORTUNISTIC_1_SHOT_FLAG`: in place only if it ends at the live stack base, else multi-shot.
///  * `SHOT_1_SHOT_FLAG` (`clength` equal to it): shot, invoking it is an error.
#[repr(C)]
pub struct Continuation<'gc> {
    /// The bytevector holding `stack`.
    pub segment: Lock<Value<'gc>>,
    pub link: Lock<Value<'gc>>,
    /// The continuation marks of these frames, or `#f` when returning into
    /// them leaves the marks alone.
    pub attachments: Lock<Value<'gc>>,
    pub stack: Lock<Slot<'gc>>,
    pub length: Cell<isize>,
    pub clength: Cell<isize>,
    pub return_address: Lock<Ra>,
    /// Lazy-deopt epoch of the frames when they left the live stack. If stale, reinstatement
    /// patches returns into units invalidated since (`codegen::opt::deopt::lazy`).
    pub lazy_epoch: Cell<u64>,
}

static FRAMES: parking_lot::Mutex<()> = parking_lot::Mutex::new(());

#[inline]
pub(super) fn frames_lock() -> parking_lot::MutexGuard<'static, ()> {
    FRAMES.lock()
}

extern "C" fn trace_continuation(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `obj` is a `Continuation`, its frames lie in `segment`, which it keeps
    // alive, and are walked with the same rules as the live stack.
    unsafe {
        let continuation = obj.to_address().as_mut_ref::<Continuation>();
        visitor.trace(continuation.segment.get_mut());
        visitor.trace(continuation.link.get_mut());
        visitor.trace(continuation.attachments.get_mut());
        let _frames = frames_lock();
        if continuation.length.get() != SHOT_1_SHOT_FLAG {
            let base = continuation.stack.get();

            let check_edges = crate::heap::collection::CHECK_EDGES;

            let mut visit = |slot: Slot| {
                if check_edges {
                    let value = *slot;
                    if !crate::runtime::root::is_traceable_root(value) {
                        crate::heap::logging::ensure_max_level(log::LevelFilter::Error);
                        log::error!(
                            target: "capy::gc",
                            "continuation bad slot at stack+{} ({:#x}) holds {:#x} \
                             (clength={})",
                            slot as usize - base as usize,
                            slot as usize,
                            value.bits(),
                            continuation.clength.get(),
                        );
                    }
                }
                crate::runtime::root::trace_slot_guarded("continuation slot", slot, visitor);
            };

            sweep_stack(
                base,
                continuation.clength.get(),
                continuation.return_address.get(),
                &mut visit,
            );
        }
    }
}

extern "C" fn process_weak_continuation(_obj: GcObject, _weak_processor: &mut WeakProcessor) {}

impl<'gc> Continuation<'gc> {
    pub const HOOKS: AllocationHooks = AllocationHooks {
        alignment: align_of::<Continuation>(),
        compute_alignment: None,
        instance_size: size_of::<Continuation>(),
        compute_size: None,
        trace: trace_continuation,
        weak_proc: process_weak_continuation,
        type_name: "continuation",
    };

    pub(super) fn alloc(ctx: MutationContext<'gc>) -> Gc<'gc, Self> {
        // SAFETY: the allocation is `size_of::<Continuation>()` bytes and is fully
        // written, as an empty continuation, before it can be traced.
        unsafe {
            let object = ctx.allocate_raw(
                size_of::<Self>(),
                align_of::<Self>(),
                builtin_header_word(builtin_class_ids::CONTINUATION),
                Space::Default,
            );
            object
                .to_address()
                .to_mut_ptr::<Self>()
                .write(Continuation {
                    segment: Lock::new(Value::new(false)),
                    link: Lock::new(Value::new(false)),
                    attachments: Lock::new(Value::new(false)),
                    stack: Lock::new(std::ptr::null_mut()),
                    length: Cell::new(0),
                    clength: Cell::new(0),
                    return_address: Lock::new(std::ptr::null()),
                    // The frames come from the live stack, as current as it.
                    lazy_epoch: Cell::new(ctx.tc().lazy_epoch.get()),
                });
            Gc::from_gc_object(object)
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn make(
        ctx: MutationContext<'gc>,
        segment: Value<'gc>,
        stack: Slot<'gc>,
        length: isize,
        clength: isize,
        link: Value<'gc>,
        return_address: Ra,
        attachments: Value<'gc>,
    ) -> Gc<'gc, Self> {
        let k = Self::alloc(ctx);
        // SAFETY: new allocations do not need write barriers
        let kw = unsafe { Write::assume(&*k) };
        barrier::field!(kw, Continuation, segment)
            .unlock()
            .set(segment);
        barrier::field!(kw, Continuation, stack).unlock().set(stack);
        k.length.set(length);
        k.clength.set(clength);
        barrier::field!(kw, Continuation, link).unlock().set(link);
        barrier::field!(kw, Continuation, return_address)
            .unlock()
            .set(return_address);
        barrier::field!(kw, Continuation, attachments)
            .unlock()
            .set(attachments);
        k
    }
}

// SAFETY: Continuation stores its class ID in the heap header selected at construction time.
unsafe impl<'gc> ClassTagged for Continuation<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CONTINUATION];

    const TYPE_NAME: &'static str = "continuation";
}

/// True if `continuation` (a continuation object) was resumed in place and so cannot
/// be invoked again.
pub fn is_shot<'gc>(continuation: Value<'gc>) -> bool {
    continuation
        .try_as::<Continuation>()
        .is_some_and(|continuation| continuation.length.get() == SHOT_1_SHOT_FLAG)
}

/// Promote every one-shot continuation in the chain `k` to multi-shot.
pub fn promote_to_multishot<'gc>(mut k: Value<'gc>) {
    while let Some(continuation) = k.try_as::<Continuation>() {
        if continuation.length.get() == continuation.clength.get() {
            break;
        }
        continuation.length.set(continuation.clength.get());
        k = continuation.link.get();
    }
}

/// Split `k` at `s`. `k` must be a multi-shot continuation, and `s`
/// (the split point) must be strictly between the base and end of its
/// stack.
unsafe fn split<'gc>(ctx: MutationContext<'gc>, k: Gc<'gc, Continuation<'gc>>, s: Slot<'gc>) {
    unsafe {
        let m = s.offset_from(k.stack.get());
        let n = k.clength.get() - m;

        let lower = Continuation::make(
            ctx,
            k.segment.get(),
            k.stack.get(),
            m,
            m,
            k.link.get(),
            return_address(s),
            Value::new(false),
        );
        // `lower` holds `k`'s frames, so it is no more current than they were.
        lower.lazy_epoch.set(k.lazy_epoch.get());
        // Before the stores: `k`'s frames below `s` move to `lower`, and a
        // snapshot-at-the-beginning barrier must see them still in `k`.
        let kw = Gc::write(ctx, k);

        barrier::field!(kw, Continuation, link)
            .unlock()
            .set(lower.into());
        {
            let _frames = frames_lock();
            k.length.set(n);
            k.clength.set(n);
            barrier::field!(kw, Continuation, stack).unlock().set(s);
            set_return_address(s, markers::underflow());
        }
    }
}

/// Before copying `k` and `value_count` values onto the live stack: splits off its top
/// frames past the copy bound (promoting a one-shot) and grows the stack if needed.
pub(super) unsafe fn split_and_resize<'gc>(
    ctx: MutationContext<'gc>,
    k: Gc<'gc, Continuation<'gc>>,
    value_count: usize,
) {
    unsafe {
        if k.clength.get() > UNDERFLOW_LIMIT as isize {
            let front_stack_ptr = k.stack.get();
            let end_stack_ptr = front_stack_ptr.offset(k.clength.get());

            let guard = end_stack_ptr.sub(UNDERFLOW_LIMIT);

            if let Some(frame_size) = caller_frame_size(end_stack_ptr, k.return_address.get()) {
                let mut split_point = end_stack_ptr.sub(frame_size);

                if split_point != front_stack_ptr {
                    // Move down to the first frame above the guard (the top frame alone may be below it).
                    loop {
                        let frame_size =
                            caller_frame_size(split_point, return_address(split_point))
                                .expect("a continuation frame above its base has a caller");
                        let p = split_point.sub(frame_size);
                        if p < guard {
                            break;
                        }
                        split_point = p;
                    }

                    promote_to_multishot(k.into());

                    split(ctx, k, split_point);
                }
            }
        }

        // Conservative; the 2 is the returning frame's header.
        let n = k.clength.get() as usize + 2 + value_count + STACK_SLOP;
        if n >= ctx.tc().stack.scheme_stack_size.get() {
            reset_scheme_stack(ctx, n, DEFAULT_STACK_SIZE);
        }
    }
}

/// Number of frames in `k` and below it, stopping at a shot continuation or `#f`.
/// # Safety
/// `k` chains [`Continuation`]s to `#f`, with decodable return addresses and return points.
pub unsafe fn continuation_depth<'gc>(mut k: Value<'gc>) -> usize {
    unsafe {
        let mut n = 0;
        while let Some(continuation) = k.try_as::<Continuation>() {
            if continuation.length.get() == SHOT_1_SHOT_FLAG {
                break;
            }
            let stack_base = continuation.stack.get();
            let mut stack_ptr = stack_base.offset(continuation.clength.get());
            if stack_ptr != stack_base {
                let mut ret = continuation.return_address.get();
                let mut frame_size = caller_frame_size(stack_ptr, ret)
                    .expect("a continuation frame above its base has a caller");
                loop {
                    stack_ptr = stack_ptr.sub(frame_size);
                    n += 1;
                    if stack_ptr == stack_base {
                        break;
                    }
                    ret = return_address(stack_ptr);
                    frame_size = caller_frame_size(stack_ptr, ret)
                        .expect("a continuation frame above its base has a caller");
                }
            }
            k = continuation.link.get();
        }
        n
    }
}

/// The multi-shot continuation of frame `n` of `k` (top is 0), split out; `#f` if too few.
/// # Safety
/// `k` is a chain of [`Continuation`]s ending in `#f` with intact frames.
pub unsafe fn single_continuation<'gc>(
    ctx: MutationContext<'gc>,
    mut k: Value<'gc>,
    mut n: usize,
) -> Value<'gc> {
    unsafe {
        while let Some(continuation) = k.try_as::<Continuation>() {
            if continuation.length.get() == SHOT_1_SHOT_FLAG {
                break;
            }
            let stack_base = continuation.stack.get();
            let stack_top = stack_base.offset(continuation.clength.get());
            let mut stack_ptr = stack_top;
            if stack_ptr == stack_base {
                // An empty segment holds no frames, the frame is below it.
                k = continuation.link.get();
                continue;
            }
            let mut ret = continuation.return_address.get();
            let mut frame_size = caller_frame_size(stack_ptr, ret)
                .expect("a continuation frame above its base has a caller");
            loop {
                if n == 0 {
                    // Promote even without a split: the inspector assumes multi-shot.
                    promote_to_multishot(k);
                    if stack_ptr != stack_top {
                        split(ctx, continuation, stack_ptr);
                        k = continuation.link.get();
                    }
                    stack_ptr = stack_ptr.sub(frame_size);
                    if stack_ptr != stack_base {
                        split(ctx, k.downcast::<Continuation>(), stack_ptr);
                    }
                    return k;
                } else {
                    n -= 1;
                    stack_ptr = stack_ptr.sub(frame_size);
                    if stack_ptr == stack_base {
                        break;
                    }
                    ret = return_address(stack_ptr);
                    frame_size = caller_frame_size(stack_ptr, ret)
                        .expect("a continuation frame above its base has a caller");
                }
            }
            k = continuation.link.get();
        }
        Value::new(false)
    }
}
