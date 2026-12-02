//! The frame walk behind backtraces: every frame of a thread, through
//! continuation segments and outer activations.

use super::*;
use crate::runtime::objectmodel::CodeBlock;

/// One logical frame of a backtrace.
#[derive(Clone, Copy)]
pub struct BacktraceFrame<'gc> {
    /// The procedure of the frame, or `#f` for a procedure inlined into its
    /// caller, which has no procedure object on the stack.
    pub procedure: Value<'gc>,
    /// The bytecode of the frame, absent when its slot holds no closure.
    pub code_block: Option<Gc<'gc, CodeBlock<'gc>>>,
    /// The bytecode address the frame resumes at, or null when unknown: stub
    /// frames and a frame waiting on native code.
    pub resume: Ip,
    /// The slots of the frame, when it lays out its registers as the bytecode
    /// does: not the case in optimized code. Valid while the frame is live.
    pub slots: Option<Slot<'gc>>,
}

/// The unit of the optimizing tier that `ret` returns into, with its image.
///
/// # Safety
///
/// `ret` is a return address on the Scheme stack.
#[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
unsafe fn optimized_owner<'gc>(
    ret: Ra,
) -> Option<(
    Gc<'gc, crate::runtime::objectmodel::CodeImage<'gc>>,
    &'gc crate::runtime::codegen::unit::CodeUnit,
)> {
    use crate::runtime::codegen::unit::{CodeUnit, Tier, owner_cell};
    use crate::runtime::objectmodel::CodeImage;

    unsafe {
        // Interpreted frames and runtime stubs have no owning image.
        let size = entry_frame_size(ret);
        if size == INTERPRETER_FRAME_SIZE
            || size == 0
            || crate::runtime::sabi::entry_offset(ret) == 0
        {
            return None;
        }
        let owner: Value<'gc> = *owner_cell::<'gc>(ret);
        if !owner.is::<CodeImage>() {
            return None;
        }
        let owner = owner.downcast::<CodeImage>();
        let unit = CodeUnit::of_image(owner)?;
        (unit.tier == Tier::Optimizing).then_some((owner, unit))
    }
}

/// The fault of a raise frame that no instruction stands for.
pub const NO_FAULT: u64 = 0;

/// The instruction the bytecode frame `fp`, the running one, is failing at, or
/// `NO_FAULT`.
///
/// # Safety
///
/// `fp` is a live frame.
pub unsafe fn raise_fault<'gc>(ctx: MutationContext<'gc>, fp: Slot<'gc>) -> u64 {
    let ip = ctx.tc().ip.get();
    let Some(closure) = unsafe { *fp.add(1) }.try_as::<Closure>() else {
        return NO_FAULT;
    };
    if !closure.code_block.is_native() && closure.code_block.pc_of(ip).is_some() {
        ip as u64
    } else {
        NO_FAULT
    }
}

/// Collects frames until `limit` is reached.
struct Frames<'gc> {
    frames: Vec<BacktraceFrame<'gc>>,
    limit: usize,
}

impl<'gc> Frames<'gc> {
    fn full(&self) -> bool {
        self.frames.len() >= self.limit
    }

    fn add(&mut self, frame: BacktraceFrame<'gc>) {
        if !self.full() {
            self.frames.push(frame);
        }
    }

    /// Push the frame at `fp`, resuming at `resume`.
    ///
    /// # Safety
    ///
    /// Slot 1 of `fp` holds the frame's procedure.
    unsafe fn push(&mut self, fp: Slot<'gc>, resume: Ip) {
        let procedure = unsafe { *fp.add(1) };
        let code_block = procedure
            .try_as::<Closure>()
            .map(|closure| closure.code_block);
        self.add(BacktraceFrame {
            procedure,
            code_block,
            resume,
            slots: Some(fp),
        });
    }

    /// Push the frames that the return address `ret` of the frame at `fp`
    /// returns into. `caller` is that physical frame.
    ///
    /// `fp[-1]` holds the bytecode return point of an interpreted or baseline
    /// caller. Optimized code does not write it: its unit records the frames,
    /// inlined ones included, of each of its return addresses.
    ///
    /// # Safety
    ///
    /// `fp` is a live frame whose return address `ret` returns into
    /// `caller`.
    unsafe fn push_caller(&mut self, fp: Slot<'gc>, ret: Ra, caller: Slot<'gc>) {
        unsafe {
            if ret == markers::subr_ret() {
                self.push(caller, std::ptr::null());
                return;
            }
            if ret == markers::raise_ret() {
                let fault = (*fp.sub(2)).bits();
                // a debuggable runtime has noted the frame for `%raise-frames`
                if fault != NO_FAULT && crate::utils::flags::debuggable() {
                    return;
                }
                // The registers of this frame are dead to the collector.
                let procedure = *caller.add(1);
                self.add(BacktraceFrame {
                    procedure,
                    code_block: procedure
                        .try_as::<Closure>()
                        .map(|closure| closure.code_block),
                    resume: fault as Ip,
                    slots: None,
                });
                return;
            }
            #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
            if let Some((owner, unit)) = optimized_owner(ret) {
                let sites = unit
                    .opt
                    .as_ref()
                    .and_then(|opt| opt.frames_at(unit.image.base(), ret as usize));
                let Some(sites) = sites else {
                    self.push(caller, std::ptr::null());
                    return;
                };
                for (index, site) in sites.iter().enumerate() {
                    let code_block = owner
                        .ref_value(site.code_slot as usize)
                        .and_then(|value| value.try_as::<CodeBlock>());
                    let resume = code_block.map_or(std::ptr::null(), |block| {
                        block.buffer.entry().add(site.pc as usize)
                    });
                    // Only the outermost frame is the physical one, with its
                    // procedure in slot 1.
                    let procedure = if index + 1 == sites.len() {
                        *caller.add(1)
                    } else {
                        Value::new(false)
                    };
                    self.add(BacktraceFrame {
                        procedure,
                        code_block,
                        resume,
                        slots: None,
                    });
                }
                return;
            }
            self.push(caller, resume_ip(fp));
        }
    }

    /// Push the frames below `fp`, whose return address is `ret`, down to
    /// the bottom of its segment. Returns the return address that ended the
    /// walk.
    ///
    /// # Safety
    ///
    /// `fp` is a live frame and the frames below it are intact.
    unsafe fn below(&mut self, mut fp: Slot<'gc>, mut ret: Ra) -> Ra {
        unsafe {
            while !self.full() {
                let Below::Frame { size, .. } = frame_below(fp, ret) else {
                    break;
                };
                let caller = fp.sub(size);
                self.push_caller(fp, ret, caller);
                fp = caller;
                ret = return_address(fp);
            }
            ret
        }
    }

    /// Push the frames of the continuation `k` and of those it links to.
    ///
    /// # Safety
    ///
    /// `k` is a stack link: a continuation, or `#f`.
    unsafe fn continuations(&mut self, mut k: Value<'gc>) {
        unsafe {
            while !self.full() {
                let Some(continuation) = k.try_as::<Continuation>() else {
                    break;
                };
                if continuation.length.get() == SHOT_1_SHOT_FLAG {
                    break;
                }
                let base = continuation.stack.get();
                // The captured frames end below `base + clength`, and
                // `return_address` is how the frame above them returned.
                let mut fp = base.offset(continuation.clength.get());
                let mut ret = continuation.return_address.get();
                while fp != base && !self.full() {
                    let Below::Frame { size, .. } = frame_below(fp, ret) else {
                        break;
                    };
                    let caller = fp.sub(size);
                    self.push_caller(fp, ret, caller);
                    fp = caller;
                    if fp != base {
                        ret = return_address(fp);
                    }
                }
                k = continuation.link.get();
            }
        }
    }
}

/// The frames of the thread, innermost first, at most `limit` of them. For
/// backtraces.
///
/// The walk covers the live segment, the continuations below it and every
/// outer activation.
///
/// # Safety
///
/// Called by the thread that owns the stack, with the stack state's `fp`
/// either null or a live frame whose return-address chain is intact.
pub unsafe fn backtrace<'gc>(ctx: MutationContext<'gc>, limit: usize) -> Vec<BacktraceFrame<'gc>> {
    unsafe { backtrace_from(ctx, None, limit) }
}

/// [`backtrace`], starting at `top`, a frame and where it is, when given instead
/// of at the frame the thread has parked.
///
/// # Safety
///
/// As for [`backtrace`], and `top` is the running frame.
pub unsafe fn backtrace_from<'gc>(
    ctx: MutationContext<'gc>,
    top: Option<(Slot<'gc>, Ip)>,
    limit: usize,
) -> Vec<BacktraceFrame<'gc>> {
    let mut out = Frames {
        frames: Vec::new(),
        limit,
    };
    unsafe {
        let tc = ctx.tc();
        let stack = &tc.stack;
        let (mut fp, ip) = top.unwrap_or((stack.fp.get(), tc.ip.get()));
        let mut link = stack.stack_link.get();
        let mut activation = stack.activation.get();
        if !fp.is_null() {
            out.push(fp, ip);
        }
        loop {
            if !fp.is_null() {
                let ret = out.below(fp, return_address(fp));
                if ret == markers::underflow() {
                    out.continuations(link);
                }
            }
            if activation.is_null() || out.full() {
                break;
            }
            let record = &*activation;
            fp = record.fp;
            link = record.stack_link;
            activation = record.prev;
            // A compiled frame parked at a poll has `sp = fp + 1`: it only
            // carries the return address into the real frame below.
            if !fp.is_null() && (!record.top_ip.is_null() || record.sp > fp.add(1)) {
                out.push(fp, record.top_ip);
            }
        }
    }
    out.frames
}
