//! Stack traces and other debugging entry points.
//!
//! The Scheme stack holds real frames, so a backtrace is a walk over it:
//! each frame names its closure, and each return address maps to a source
//! location through the source map of the code block it points into.

use crate::{
    bytecode::disasm,
    prelude::*,
    runtime::{
        MutationContext,
        interp::stack,
        objectmodel::{
            Closure, Str, Symbol, Value, Vector,
            proc::{lookup_srcmap, procedure_field},
        },
        vm::{control, thunks::make_io_error},
    },
};
/// Frames reported by a backtrace when the caller names no limit.
const BACKTRACE_LIMIT: usize = 1024;

/// The innermost `limit` frames, each
/// `#(source procedure arguments name definition-source)`. `procedure` is
/// `#f` for a procedure inlined into its caller. Arguments are not recoverable
/// from a frame, so the list is empty.
fn backtrace_frames<'gc>(ctx: MutationContext<'gc>, limit: usize) -> Vec<Value<'gc>> {
    // SAFETY: the stack state is current whenever native code runs.
    let frames = unsafe { stack::backtrace(ctx, limit) };
    frames
        .into_iter()
        .map(|frame| {
            let no = Value::new(false);
            let closure = frame.procedure.try_as::<Closure>();
            let definition = frame
                .code_block
                .and_then(|block| metadata_source(ctx, block.metadata.get()))
                .or_else(|| closure.and_then(|closure| metadata_source(ctx, closure.meta.get())))
                .unwrap_or(no);
            let source = frame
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
            Vector::from_slice(
                ctx,
                &[source, frame.procedure, Value::null(), name, definition],
            )
            .into()
        })
        .collect()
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

    /// The complete flag list with defaults and descriptions, as printed by
    /// `capy --help-flags` (served pre-boot; `--help` only points at it).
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
        (depth).into_value(ctx)
    }

    /// The continuation holding frame `n` of `k`, counting the top frame
    /// as 0 and linked to the frames below it, or `#f` when `k` holds
    /// fewer than `n + 1` frames (`S_single_continuation`).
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
        // The split piece is multi-shot, wrap it as `call/cc` does, with
        // the captured winders and marks.
        let proc = control::make_closure_reified_cc(ctx, [single, winders, marks]);
        proc.into()
    }

    /// The current stack as a list of frames, innermost first, at most `limit`
    /// of them: `#(source procedure arguments name definition-source)`, where
    /// `procedure` is `#f` for a procedure inlined into its caller.
    #[scheme(name = "shadow-stack")]
    pub fn shadow_stack(limit: Option<usize>) -> Value<'gc> {
        backtrace_frames(ctx, limit.unwrap_or(BACKTRACE_LIMIT))
            .into_iter()
            .rev()
            .fold(Value::null(), |acc, frame| Value::cons(ctx, frame, acc))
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

    /// Bytecode listing of a procedure.
    #[scheme(name = "disassembly")]
    pub fn disassembly(proc: Gc<'gc, Closure<'gc>>) -> Result<Value<'gc>, Value<'gc>> {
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
        let rendered =
            disasm::disassemble_with_spans(code_block.code(), code_block.buffer.pool(), &|pc| {
                lookup_srcmap(srcmap, pc)
            });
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
