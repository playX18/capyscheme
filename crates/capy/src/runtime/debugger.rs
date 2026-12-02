//! Breakpoints, by patching bytecode.
//!
//! A breakpoint writes the `trap` opcode over the first byte of the instruction
//! at a stop point and remembers that byte. The Rust engine runs `trap` by
//! calling the debug hook and then the instruction the byte began. Code that is
//! not being debugged is untouched, so it costs nothing.
//!
//! Only code compiled with `-g` at level 0 or 1 has stop points, and only a
//! runtime started with `--debuggable` tracks it: that flag selects the Rust
//! engine, so no compiled code can skip a trap.

use std::cell::Cell as ThreadCell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU8, Ordering};

use crate::bytecode::def::OpcodeId;
use crate::heap::Gc;
use crate::runtime::interp::stack::{Ip, Slot};
use crate::runtime::objectmodel::proc::DebugInfo;
use crate::runtime::objectmodel::{Closure, CodeBlock, Str, Value, Vector};
use crate::runtime::vm::call_scheme;
use crate::runtime::{MutationContext, variable::Variable};
use crate::utils::flags;
use parking_lot::Mutex;

crate::global!(
    // The procedure a trap calls, or `#f`.
    loc_debug_hook<'gc>: Gc<'gc, Variable<'gc>> = (ctx) crate::runtime::variable::define(ctx, "%debug-hook", Value::new(false));
    // The code blocks that have stop points. Holding them keeps the addresses
    // of the patched instructions theirs.
    loc_debug_code<'gc>: Gc<'gc, Variable<'gc>> = (ctx) crate::runtime::variable::define(ctx, "%debug-code", Value::null());
);

/// A stop point that has been armed at least once.
struct Site {
    /// The byte the trap replaces.
    original: u8,
    /// The pool index of the registers live there.
    mask: u32,
    /// Whether a breakpoint was asked for here, as opposed to stepping.
    breakpoint: bool,
}

#[derive(Default)]
struct State {
    /// By instruction address. An entry stays after its trap is removed: a
    /// thread parked at the instruction still needs the mask.
    sites: HashMap<usize, Site>,
    /// The requested breakpoints, as a file and a line.
    breakpoints: Vec<(String, i32)>,
    /// Whether every stop point is armed.
    stepping: bool,
}

static STATE: Mutex<Option<State>> = Mutex::new(None);

thread_local! {
    /// Whether this thread is running the hook: traps are then passed over.
    static IN_HOOK: ThreadCell<bool> = const { ThreadCell::new(false) };
}

/// Whether the paths `a` and `b` name one file: equal, or one is the end of the
/// other after a `/`.
fn same_file(a: &str, b: &str) -> bool {
    let (long, short) = if a.len() >= b.len() { (a, b) } else { (b, a) };
    long == short
        || (long.ends_with(short) && long.as_bytes()[long.len() - short.len() - 1] == b'/')
}

/// The file and line of the instruction at `pc`.
fn line_at<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>, pc: u32) -> Option<(String, i32)> {
    let source = code_block.source_at_exact(pc as usize)?.span;
    let source = source.try_as::<Vector>()?;
    if source.len() < 2 {
        return None;
    }
    let file = source[0].get().try_as::<Str>()?.to_string();
    Some((file, source[1].get().int32()?))
}

/// Patch the stop points of `code_block` to what `state` asks for. Records the
/// breakpoints it sets in `resolved`.
fn apply<'gc>(state: &mut State, code_block: Gc<'gc, CodeBlock<'gc>>, resolved: &mut [bool]) {
    let Some(info) = DebugInfo::of(code_block) else {
        return;
    };
    // A breakpoint is set at the first stop point of its line in a block.
    let mut taken = vec![false; state.breakpoints.len()];
    for index in 0..info.stop_count() {
        let Some((pc, _, Some(mask))) = info.stop(index) else {
            continue;
        };
        let mut breakpoint = false;
        if !state.breakpoints.is_empty()
            && let Some((file, line)) = line_at(code_block, pc)
        {
            for (at, (wanted_file, wanted_line)) in state.breakpoints.iter().enumerate() {
                if !taken[at] && *wanted_line == line && same_file(wanted_file, &file) {
                    taken[at] = true;
                    breakpoint = true;
                    if let Some(flag) = resolved.get_mut(at) {
                        *flag = true;
                    }
                }
            }
        }
        // SAFETY: `pc` is a stop point, so an instruction of the block starts
        // there. The code buffer does not move, and engines read opcodes one
        // byte at a time.
        let byte = unsafe { &*(code_block.buffer.entry().add(pc as usize) as *const AtomicU8) };
        let address = byte as *const AtomicU8 as usize;
        let current = byte.load(Ordering::Relaxed);
        if breakpoint || state.stepping {
            let original = state
                .sites
                .get(&address)
                .map_or(current, |site| site.original);
            state.sites.insert(
                address,
                Site {
                    original,
                    mask,
                    breakpoint,
                },
            );
            byte.store(OpcodeId::OpTrap as u8, Ordering::Release);
        } else if let Some(site) = state.sites.get_mut(&address) {
            site.breakpoint = false;
            byte.store(site.original, Ordering::Release);
        }
    }
}

/// Patch every known code block, and report which breakpoints are set in some.
fn apply_all<'gc>(ctx: MutationContext<'gc>, state: &mut State) -> Vec<bool> {
    let mut resolved = vec![false; state.breakpoints.len()];
    let mut list = loc_debug_code(ctx).get();
    while list.is_pair() {
        if let Some(code_block) = list.car().try_as::<CodeBlock>() {
            apply(state, code_block, &mut resolved);
        }
        list = list.cdr();
    }
    resolved
}

/// Track a new code block: when it has stop points and the runtime is
/// debuggable, breakpoints and stepping apply to it from the start.
pub(crate) fn note_code_block<'gc>(ctx: MutationContext<'gc>, code_block: Gc<'gc, CodeBlock<'gc>>) {
    if !flags::debuggable() || !DebugInfo::keeps_frames(code_block) {
        return;
    }
    let list = loc_debug_code(ctx);
    loop {
        // No lock is held across an allocation: the collector reads `STATE`,
        // and a thread waiting for the lock never reaches a safepoint.
        let old = list.get();
        let extended = Value::cons(ctx, code_block.into(), old);
        let mut guard = STATE.lock();
        if list.get() == old {
            list.set(ctx, extended);
            apply(
                guard.get_or_insert_with(State::default),
                code_block,
                &mut [],
            );
            return;
        }
    }
}

/// Replace the breakpoints. The result tells which are set in code loaded now.
pub(crate) fn set_breakpoints<'gc>(
    ctx: MutationContext<'gc>,
    breakpoints: Vec<(String, i32)>,
) -> Vec<bool> {
    let mut guard = STATE.lock();
    let state = guard.get_or_insert_with(State::default);
    state.breakpoints = breakpoints;
    apply_all(ctx, state)
}

/// Arm every stop point, or only the breakpoints.
pub(crate) fn set_stepping<'gc>(ctx: MutationContext<'gc>, stepping: bool) {
    let mut guard = STATE.lock();
    let state = guard.get_or_insert_with(State::default);
    if state.stepping != stepping {
        state.stepping = stepping;
        apply_all(ctx, state);
    }
}

/// The byte the trap at `ip` replaced.
pub(crate) fn original_byte(ip: *const u8) -> u8 {
    STATE
        .lock()
        .as_ref()
        .and_then(|state| state.sites.get(&(ip as usize)))
        .map(|site| site.original)
        .expect("a trap instruction is a known stop point")
}

/// The bytecode of `code_block` as it was compiled, and the offsets in it that
/// have a breakpoint.
pub(crate) fn unpatched_code<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> (Vec<u8>, Vec<usize>) {
    let mut code = code_block.code().to_vec();
    let mut breakpoints = Vec::new();
    if let Some(state) = STATE.lock().as_ref() {
        let entry = code_block.buffer.entry() as usize;
        for (&address, site) in &state.sites {
            let pc = address.wrapping_sub(entry);
            if pc < code.len() {
                code[pc] = site.original;
                if site.breakpoint {
                    breakpoints.push(pc);
                }
            }
        }
    }
    (code, breakpoints)
}

/// The pool index of the registers live at the trap instruction `ip`, for the
/// stack scan of a frame parked there.
pub(crate) fn trap_mask(ip: Ip) -> u32 {
    STATE
        .lock()
        .as_ref()
        .and_then(|state| state.sites.get(&(ip as usize)))
        .map(|site| site.mask)
        .expect("a frame parked in the debugger is at a known stop point")
}

/// Run the debug hook for the trap at `ip` in the frame `fp`. Returns the
/// opcode byte the trap replaced and the frame, to go on with.
///
/// # Safety
///
/// `ip` is a `trap` that `fp`'s code block is about to run, between two
/// instructions: only the registers of the stop point's mask are live.
pub(crate) unsafe fn trap<'gc>(
    ctx: MutationContext<'gc>,
    fp: Slot<'gc>,
    ip: Ip,
) -> (u8, Slot<'gc>) {
    let (original, breakpoint) = {
        let guard = STATE.lock();
        let site = guard
            .as_ref()
            .and_then(|state| state.sites.get(&(ip as usize)))
            .expect("a trap instruction is a known stop point");
        (site.original, site.breakpoint)
    };
    let hook = loc_debug_hook(ctx).get();
    if hook == Value::new(false) || IN_HOOK.get() {
        return (original, fp);
    }
    unsafe {
        let tc = ctx.tc();
        park(ctx, fp, ip);
        let frames = crate::runtime::builtins::debug::backtrace_list(ctx, usize::MAX);
        IN_HOOK.set(true);
        let result = call_scheme(ctx, hook, [frames, Value::new(breakpoint)]);
        IN_HOOK.set(false);
        if let crate::runtime::objectmodel::ExecutionResult::Err(error) = result {
            log::warn!("the debug hook raised {error}");
        }
        unpark(ctx);
        (original, tc.stack.fp.get())
    }
}

/// Park the frame `fp` at the stop point `ip`: the collector scans it with the
/// stop's mask, and a nested activation goes above the whole frame.
///
/// # Safety
///
/// `fp` is the running frame and `STATE` knows `ip`.
unsafe fn park<'gc>(ctx: MutationContext<'gc>, fp: Slot<'gc>, ip: Ip) {
    unsafe {
        let tc = ctx.tc();
        let code_block = Closure::code_block(Closure::from_value(*fp.add(1)));
        tc.stack.fp.set(fp);
        tc.stack.sp.set(fp.add(code_block.frame_size as usize));
        tc.ip.set(ip);
        tc.stack.top_ip.set(ip);
    }
}

/// Park the frame `fp`, which is raising at `ip`, as a debugger's stop: its
/// registers can then be read across allocations. `false` when the runtime is
/// not debuggable or `ip` is not a stop point with a mask. Undo with `unpark`.
///
/// # Safety
///
/// `ip` is the instruction of the running frame `fp`, and nothing of the frame
/// has been overwritten.
pub(crate) unsafe fn park_raising<'gc>(ctx: MutationContext<'gc>, fp: Slot<'gc>, ip: Ip) -> bool {
    if !flags::debuggable() {
        return false;
    }
    unsafe {
        let code_block = Closure::code_block(Closure::from_value(*fp.add(1)));
        let Some(info) = DebugInfo::of(code_block) else {
            return false;
        };
        let pc = ip as usize - code_block.buffer.entry() as usize;
        let Some((_, Some(mask))) = info.stop_at(pc as u32) else {
            return false;
        };
        {
            let mut guard = STATE.lock();
            let state = guard.get_or_insert_with(State::default);
            state.sites.entry(ip as usize).or_insert_with(|| Site {
                // an address without a site has never been patched
                original: *ip,
                mask,
                breakpoint: false,
            });
        }
        park(ctx, fp, ip);
        true
    }
}

/// End a `park` or `park_raising`.
pub(crate) fn unpark<'gc>(ctx: MutationContext<'gc>) {
    ctx.tc().stack.top_ip.set(std::ptr::null());
}

/// Set the procedure traps call, `#f` for none.
pub(crate) fn set_hook<'gc>(ctx: MutationContext<'gc>, hook: Value<'gc>) {
    loc_debug_hook(ctx).set(ctx, hook);
}
