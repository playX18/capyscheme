//! Stack traces and other debugging entry points. The Scheme stack holds real frames, so
//! a backtrace walks them, mapping return addresses to sources through code source maps.

use crate::{
    bytecode::disasm,
    prelude::*,
    runtime::{
        MutationContext, debugger,
        interp::stack,
        objectmodel::{
            ByteVector, Closure, Str, Symbol, Value, Vector,
            proc::{DebugInfo, lookup_srcmap, procedure_field},
        },
        variable::Variable,
        vm::{control, thunks::make_io_error},
    },
};
const BACKTRACE_LIMIT: usize = 1024;

/// The innermost `limit` frames as `#(source procedure arguments name definition-source variables)`.
/// `procedure` is `#f` if inlined. `arguments` is empty (unrecoverable from a frame);
/// with `-g` the variables have them, see `frame_variables`.
fn backtrace_frames<'gc>(ctx: MutationContext<'gc>, limit: usize) -> Vec<Value<'gc>> {
    // SAFETY: the stack state is current whenever native code runs.
    let frames = unsafe { stack::backtrace(ctx, limit) };
    describe_frames(ctx, frames, limit)
}

/// Notes the frame raising `condition` at `ip`, for `%raise-frames`.
/// # Safety
/// `ip` is the running frame `fp`'s instruction and nothing of the frame is overwritten.
pub(crate) unsafe fn note_raise<'gc>(
    ctx: MutationContext<'gc>,
    fp: stack::Slot<'gc>,
    ip: stack::Ip,
    condition: Value<'gc>,
) {
    unsafe {
        let procedure = *fp.add(1);
        let Some(closure) = procedure.try_as::<Closure>() else {
            return;
        };
        // The variables are read only when a debugger can: that needs the
        // collector to know which registers are live.
        let parked = debugger::park_raising(ctx, fp, ip);
        let frame = stack::BacktraceFrame {
            procedure,
            code_block: Some(closure.code_block),
            resume: ip,
            slots: parked.then_some(fp),
        };
        let frames = describe_frames(ctx, vec![frame], BACKTRACE_LIMIT)
            .into_iter()
            .rev()
            .fold(Value::null(), |list, frame| Value::cons(ctx, frame, list));
        let raised = Value::cons(ctx, condition, frames);
        ctx.state().raised.set(raised);
        if parked {
            debugger::unpark(ctx);
        }
    }
}

/// Frames as vectors, one per inlined procedure too, up to `limit`. The frames must be live.
fn describe_frames<'gc>(
    ctx: MutationContext<'gc>,
    frames: Vec<stack::BacktraceFrame<'gc>>,
    limit: usize,
) -> Vec<Value<'gc>> {
    let mut out = Vec::new();
    for frame in frames {
        let no = Value::new(false);
        let closure = frame.procedure.try_as::<Closure>();
        let definition = frame
            .code_block
            .and_then(|block| metadata_source(ctx, block.metadata.get()))
            .or_else(|| closure.and_then(|closure| metadata_source(ctx, closure.meta.get())))
            .unwrap_or(no);
        let mut source = frame
            .code_block
            .and_then(|block| {
                let pc = block.pc_of(frame.resume)?;
                block.source_at_exact(pc)
            })
            .map(|hit| hit.span)
            .filter(|source| valid_stacktrace_source(*source))
            .unwrap_or(definition);
        let name = closure
            .and_then(|closure| closure.name(ctx))
            .or_else(|| {
                frame
                    .code_block
                    .and_then(|block| procedure_field(block, "name"))
            })
            .unwrap_or(no);
        let pc = frame
            .code_block
            .and_then(|block| block.pc_of(frame.resume))
            .map_or(no, |pc| Value::new(pc as i32));
        // SAFETY: the frames are live, and nothing has run since the walk.
        let variables = unsafe { frame_variables(ctx, &frame) };
        let mut push = |source, procedure, name, definition, pc| {
            if out.len() < limit {
                let fields = [
                    source,
                    procedure,
                    Value::null(),
                    name,
                    definition,
                    variables,
                    pc,
                ];
                out.push(Vector::from_slice(ctx, &fields).into());
            }
        };
        // An inlined procedure gets its own frame, sourced at the inline call site.
        while let Some(link) = inlining_of(source) {
            push(source, no, link.name, link.definition, no);
            source = if valid_stacktrace_source(link.call) {
                link.call
            } else {
                definition
            };
        }
        push(source, frame.procedure, name, definition, pc);
    }
    out
}

/// Calls `visit` with the name, the value and the box of each variable of
/// `frame`, where the box is the variable object of an assigned variable and
/// `#f` otherwise. `false` when the variables are not known: the code has no
/// debug information or the frame no readable registers.
///
/// # Safety
///
/// The slots of the frame are live.
pub(crate) unsafe fn visit_variables<'gc>(
    frame: &stack::BacktraceFrame<'gc>,
    mut visit: impl FnMut(Value<'gc>, Value<'gc>, Value<'gc>),
) -> bool {
    let no = Value::new(false);
    let Some((block, slots)) = frame.code_block.zip(frame.slots) else {
        return false;
    };
    let Some(visible) = DebugInfo::of(block)
        .zip(block.pc_of(frame.resume))
        .and_then(|(info, pc)| info.variables_at(pc as u32))
    else {
        return false;
    };
    for index in 0..visible.len() {
        let Some(binding) = visible[index].get().try_as::<Vector>() else {
            continue;
        };
        if binding.len() != 3 {
            continue;
        }
        let Some(register) = binding[1].get().int32() else {
            continue;
        };
        if register < 0 || register as u32 >= block.frame_size {
            continue;
        }
        // SAFETY: the register is inside the frame, and live at this stop
        // point, so it holds a value.
        let slot = unsafe { *slots.add(register as usize) };
        let (value, boxed) = match slot.try_as::<Variable>() {
            Some(variable) if binding[2].get() != no => (variable.get(), slot),
            _ => (slot, no),
        };
        visit(binding[0].get(), value, boxed);
    }
    true
}

/// The variables of `frame` as a list of `#(name value box)`, or `#f`.
///
/// # Safety
///
/// The slots of the frame are live.
pub(crate) unsafe fn frame_variables<'gc>(
    ctx: MutationContext<'gc>,
    frame: &stack::BacktraceFrame<'gc>,
) -> Value<'gc> {
    let mut variables = Vec::new();
    // SAFETY: the caller's contract.
    let known = unsafe {
        visit_variables(frame, |name, value, boxed| {
            variables.push([name, value, boxed]);
        })
    };
    if !known {
        return Value::new(false);
    }
    variables
        .into_iter()
        .rev()
        .fold(Value::null(), |list, fields| {
            let entry = Vector::from_slice(ctx, &fields).into();
            Value::cons(ctx, entry, list)
        })
}

/// Where the code at a source was inlined from, see
/// `(core compiler cps inline-chain)`.
pub(crate) struct Inlining<'gc> {
    pub(crate) name: Value<'gc>,
    pub(crate) call: Value<'gc>,
    definition: Value<'gc>,
}

const SOURCE_INLINING: usize = 9;

pub(crate) fn inlining_of<'gc>(source: Value<'gc>) -> Option<Inlining<'gc>> {
    let source = source.try_as::<Vector>()?;
    if source.len() <= SOURCE_INLINING {
        return None;
    }
    let link = source[SOURCE_INLINING].get().try_as::<Vector>()?;
    if link.len() != 3 {
        return None;
    }
    Some(Inlining {
        name: link[0].get(),
        call: link[1].get(),
        definition: link[2].get(),
    })
}

pub(crate) fn backtrace_list<'gc>(ctx: MutationContext<'gc>, limit: usize) -> Value<'gc> {
    backtrace_frames(ctx, limit)
        .into_iter()
        .rev()
        .fold(Value::null(), |list, frame| Value::cons(ctx, frame, list))
}

pub(crate) fn init_debug<'gc>(ctx: MutationContext<'gc>) {
    debug_ops::register(ctx);
}

#[scheme(path=capy)]
pub mod debug_ops {
    #[scheme(name = "print-stacktrace")]
    pub fn print_stacktrace(_args: &'gc [Value<'gc>]) -> () {
        print_stacktraces_impl(ctx);
    }

    /// Compile the procedure `proc` with the baseline JIT now.
    /// True if it has compiled code afterwards.
    #[scheme(name = "%jit-compile!")]
    pub fn jit_compile(proc: Value<'gc>) -> bool {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        if let Some(closure) = proc.try_as::<Closure>()
            && crate::runtime::codegen::template_image::runs_template(ctx)
        {
            let code_block = closure.code_block;
            if code_block.kind != crate::runtime::objectmodel::CodeBlockKind::Bytecode {
                return false;
            }
            if !code_block
                .entry
                .is_decided(std::sync::atomic::Ordering::Relaxed)
                && let Err(err) = crate::runtime::codegen::jit::compile(ctx, code_block)
            {
                log::warn!(target: crate::heap::logging::JIT_LOG_TARGET, " {err}");
            }
            return code_block
                .entry
                .entry(std::sync::atomic::Ordering::Relaxed)
                .is_some();
        }
        let _ = proc;
        false
    }

    /// The number of procedures with live compiled code.
    #[scheme(name = "%jit-compiled-count")]
    pub fn jit_compiled_count() -> usize {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        return crate::runtime::codegen::jit::compiled_count();
        #[cfg(not(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64"))))]
        0
    }

    /// The reasons Tier 2 builds failed, as a list of `(reason . count)` pairs, the most frequent
    /// first. Counts only while `CAPY_JIT_STATS` is on or builds fail; empty when nothing failed.
    #[scheme(name = "%jit-bailouts")]
    pub fn jit_bailouts() -> Value<'gc> {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        {
            let mut out = Value::null();
            for (reason, count) in crate::runtime::codegen::jit::config::bailouts()
                .into_iter()
                .rev()
            {
                let entry = Value::cons(
                    ctx,
                    Str::new(ctx, reason, true).into(),
                    Value::new(count as i32),
                );
                out = Value::cons(ctx, entry, out);
            }
            out
        }
        #[cfg(not(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64"))))]
        Value::null()
    }

    /// The complete flag list with defaults and descriptions, as printed by `capy --help-flags`.
    #[scheme(name = "%flags-help")]
    pub fn flags_help() -> Value<'gc> {
        Str::new(ctx, crate::utils::flags::help_text(), true).into()
    }

    /// Native disassembly of `proc`'s compiled code, or `#f` when it has
    /// none (native, uncompiled, or another engine). Shows the installed
    /// optimizing-tier code when there is one, else the baseline code.
    #[scheme(name = "%jit-disassembly")]
    pub fn jit_disassembly(proc: Value<'gc>) -> Value<'gc> {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        if let Some(closure) = proc.try_as::<Closure>()
            && let Some(listing) = crate::runtime::codegen::jit::listing_for(closure.code_block)
        {
            return Str::new(ctx, listing, true).into();
        }
        let _ = proc;
        Value::new(false)
    }

    /// The native instructions of the bytevector `bytes` as if loaded at `address`, as a list of
    /// `#(address length mnemonic operands)`. It is `%jit-disassembly` for recorded machine code.
    #[scheme(name = "%disassemble-native")]
    pub fn disassemble_native(bytes: Gc<'gc, ByteVector>, address: u64) -> Value<'gc> {
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        {
            let mut out = Value::null();
            for (at, length, mnemonic, operands) in
                crate::runtime::codegen::jit::disassemble_bytes(bytes.as_slice(), address)
                    .into_iter()
                    .rev()
            {
                let row = Vector::from_slice(
                    ctx,
                    &[
                        at.into_value(ctx),
                        length.into_value(ctx),
                        Str::new(ctx, mnemonic, true).into(),
                        Str::new(ctx, operands, true).into(),
                    ],
                );
                out = Value::cons(ctx, row.into(), out);
            }
            out
        }
        #[cfg(not(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64"))))]
        {
            let _ = (bytes, address);
            Value::null()
        }
    }

    /// The number of frames in the continuation `k` and below it
    /// (`S_continuation_depth`).
    #[scheme(name = "%continuation-depth")]
    pub fn continuation_depth(k: Value<'gc>) -> Value<'gc> {
        if !control::is_reified_continuation_value(k) {
            return call.wrong_argument_violation(
                "%continuation-depth",
                "expected a continuation",
                Some(k),
                Some(0),
                1,
                &[k],
            );
        }
        // Free var 1 of a reified continuation is the captured `Continuation` (or
        // `#f` for the null continuation).
        let continuation = k.downcast::<Closure>()[1].get();
        // SAFETY: the captured stack is intact while Scheme runs, and the
        // walk only reads return addresses.
        let depth = unsafe { stack::continuation_depth(continuation) };
        depth.into_value(ctx)
    }

    /// The continuation holding frame `n` of `k` (top is 0) and the frames below, or `#f`
    /// when `k` has fewer than `n + 1` frames (`S_single_continuation`).
    #[scheme(name = "%single-continuation")]
    pub fn single_continuation(k: Value<'gc>, n: usize) -> Value<'gc> {
        if !control::is_reified_continuation_value(k) {
            return call.wrong_argument_violation(
                "%single-continuation",
                "expected a continuation",
                Some(k),
                Some(0),
                2,
                &[k],
            );
        }
        let clos = k.downcast::<Closure>();
        let continuation = clos[1].get();
        let winders = clos[2].get();
        let marks = clos[3].get();
        // SAFETY: as above, splitting only allocates continuation objects,
        // and allocation never collects.
        let single = unsafe { stack::single_continuation(ctx, continuation, n) };
        if single == Value::new(false) {
            return single;
        }
        // The split piece is multi-shot: wrap it as `call/cc` does.
        let proc = control::make_closure_reified_cc(ctx, [single, winders, marks]);
        proc.into()
    }

    /// Whether the runtime was started with `--debuggable`.
    #[scheme(name = "%debuggable?")]
    pub fn debuggable() -> bool {
        crate::utils::flags::debuggable()
    }

    /// Call `(hook frames breakpoint?)` at every armed stop point, `#f` for no
    /// hook. `frames` is as `shadow-stack` returns it.
    #[scheme(name = "%debug-hook!")]
    pub fn debug_hook(hook: Value<'gc>) -> () {
        debugger::set_hook(ctx, hook);
    }

    /// Replace the breakpoints with those of the list of `(file . line)` pairs.
    /// Returns a list of booleans: whether each is set in code loaded now.
    #[scheme(name = "%debug-breakpoints!")]
    pub fn debug_breakpoints(breakpoints: Value<'gc>) -> Value<'gc> {
        let mut wanted = Vec::new();
        let mut rest = breakpoints;
        while rest.is_pair() {
            let entry = rest.car();
            let parsed = entry.is_pair().then(|| {
                Some((
                    entry.car().try_as::<Str>()?.to_string(),
                    entry.cdr().int32()?,
                ))
            });
            let Some(Some(breakpoint)) = parsed else {
                return call.wrong_argument_violation(
                    "%debug-breakpoints!",
                    "expected a list of (file . line)",
                    Some(breakpoints),
                    Some(0),
                    1,
                    &[breakpoints],
                );
            };
            wanted.push(breakpoint);
            rest = rest.cdr();
        }
        debugger::set_breakpoints(ctx, wanted)
            .into_iter()
            .rev()
            .fold(Value::null(), |list, set| {
                Value::cons(ctx, Value::new(set), list)
            })
    }

    /// Frames of the procedure whose instruction raised `condition`, as `shadow-stack` returns
    /// them (callers excluded: the handler call replaced the frame). Empty unless it is the
    /// last condition an instruction raised on this thread.
    #[scheme(name = "%raise-frames")]
    pub fn raise_frames(condition: Value<'gc>) -> Value<'gc> {
        let raised = ctx.state().raised.get();
        if raised.is_pair() && raised.car() == condition {
            raised.cdr()
        } else {
            Value::null()
        }
    }

    /// Stop at every stop point, or only at breakpoints.
    /// Sets the procedure `(expression variables)` that evaluates for a native
    /// debugger and returns the text to show.
    #[scheme(name = "%native-debug-evaluator!")]
    pub fn native_debug_evaluator(evaluator: Value<'gc>) -> () {
        crate::runtime::native_debug::set_evaluator(ctx, evaluator);
    }

    #[scheme(name = "%debug-step!")]
    pub fn debug_step(stepping: bool) -> () {
        debugger::set_stepping(ctx, stepping);
    }

    /// The current stack as a list of frames, innermost first, at most `limit`
    /// of them:
    /// `#(source procedure arguments name definition-source variables pc)`, where
    /// `procedure` is `#f` for a procedure inlined into its caller, `variables`
    /// is a list of `#(name value box)` or `#f`, and `pc` is the offset in the
    /// bytecode the frame is at, or `#f`.
    #[scheme(name = "shadow-stack")]
    pub fn shadow_stack(limit: Option<usize>) -> Value<'gc> {
        backtrace_list(ctx, limit.unwrap_or(BACKTRACE_LIMIT))
    }

    /// Attempt to resolve proper name for a given address
    #[scheme(name = "resolve-address-name")]
    pub fn resolve_address_name(addr: u64) -> Value<'gc> {
        let mut result = Value::new(false);
        backtrace::resolve(addr as _, |sym| {
            if let Some(name) = sym.name() {
                result = Symbol::from_str(ctx, &name.to_string()).into();
            }
        });
        result
    }

    /// Bytecode listing of a procedure. When `current`, an offset in its code, is
    /// given or a breakpoint is set in it, the lines have a margin: `->` marks
    /// `current` and `*` a breakpoint.
    #[scheme(name = "disassembly")]
    pub fn disassembly(
        proc: Gc<'gc, Closure<'gc>>,
        current: Option<usize>,
    ) -> Result<Value<'gc>, Value<'gc>> {
        if proc.code_block.is_native() {
            return Err(make_io_error(
                ctx,
                "disassembly",
                Str::new(ctx, "procedure is native and has no bytecode", true).into(),
                &[],
            ));
        }
        let code_block = proc.code_block;
        let srcmap = code_block.srcmap.get();
        let (code, breakpoints) = debugger::unpatched_code(code_block);
        let marked = current.is_some() || !breakpoints.is_empty();
        let rendered = disasm::disassemble_with_spans(
            &code,
            code_block.buffer.pool(),
            &|pc| lookup_srcmap(srcmap, pc),
            &|pc| match (current == Some(pc), breakpoints.contains(&pc)) {
                _ if !marked => "",
                (true, true) => "*> ",
                (true, false) => "-> ",
                (false, true) => "*  ",
                (false, false) => "   ",
            },
        );
        Ok(Str::new(ctx, rendered, true).into())
    }
}

fn metadata_source<'gc>(ctx: MutationContext<'gc>, metadata: Value<'gc>) -> Option<Value<'gc>> {
    if !metadata.is_pair() {
        return None;
    }

    let source = metadata.assq(Symbol::from_str(ctx, "source").into())?.cdr();
    valid_stacktrace_source(source).then_some(source)
}

fn valid_stacktrace_source<'gc>(source: Value<'gc>) -> bool {
    if !source.is::<Vector>() {
        return false;
    }
    let source = source.downcast::<Vector>();
    if source.len() < 3 {
        return false;
    }

    source[0].get().is::<Str>() && source[1].get().is_int32() && source[2].get().is_int32()
}

pub fn print_stacktraces_impl<'gc>(ctx: MutationContext<'gc>) {
    if !log::log_enabled!(log::Level::Trace) {
        return;
    }
    for frame in backtrace_frames(ctx, BACKTRACE_LIMIT) {
        let frame = frame.downcast::<Vector>();
        let source = frame[0].get();
        let location = if valid_stacktrace_source(source) {
            let source = source.downcast::<Vector>();
            format!(
                "{}:{}:{}",
                source[0].get().downcast::<Str>(),
                source[1].get(),
                source[2].get()
            )
        } else {
            "<unknown>".to_string()
        };
        let name = frame[3].get();
        let name = if name == Value::new(false) {
            "<anonymous>".to_string()
        } else {
            name.to_string()
        };
        log::trace!(" at {location}: {name}(...)");
    }
}
