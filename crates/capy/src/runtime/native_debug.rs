//! What a native debugger calls in a stopped process: backtraces, variables,
//! values and evaluation, as text. `tools/debugger/capy.py` is the user.
//!
//! The thread the debugger runs a call on is the one it describes. Reading
//! changes nothing. Evaluating allocates and runs Scheme, which only a
//! safepoint allows: `capy_debug_eval` asks the thread to evaluate at its next
//! one, and `capy_debug_eval_done` is where the debugger waits for the result.

use std::ffi::{CStr, CString, c_char};
use std::fmt::Write;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::atomic::{AtomicUsize, Ordering};

use parking_lot::Mutex;

use crate::heap::sync::thread::{current_virtual_thread, is_current_thread_registed};
use crate::runtime::MutationContext;
use crate::runtime::builtins::debug::{frame_variables, inlining_of, visit_variables};
use crate::runtime::interp::stack::{self, BacktraceFrame, Ip, Slot};
use crate::runtime::objectmodel::print::ValueFmt;
use crate::runtime::objectmodel::proc::{procedure_field, procedure_name, span_short};
use crate::runtime::objectmodel::{Closure, ExecutionResult, Str, Value};
use crate::runtime::profile::maps;
use crate::runtime::vm::call_scheme;

crate::global!(
    // The procedure that evaluates for a native debugger, or `#f`.
    loc_evaluator<'gc>: crate::heap::Gc<'gc, crate::runtime::variable::Variable<'gc>> = (ctx) crate::runtime::variable::define(ctx, "%native-debug-evaluator", Value::new(false));
);

/// The bytes of one value in a listing.
const VALUE_LIMIT: usize = 200;
const FRAME_LIMIT: usize = 200;

/// The text of the last call, which the debugger reads out of the process.
static REPLY: Mutex<Option<CString>> = Mutex::new(None);
/// The thread asked to evaluate, as the address of its `VirtualThread`, and the
/// expression.
static REQUESTED: AtomicUsize = AtomicUsize::new(0);
static EXPRESSION: Mutex<String> = Mutex::new(String::new());

fn reply(text: String) -> *const c_char {
    let text = CString::new(text.replace('\0', "\\0")).expect("no nul is left");
    REPLY.lock().insert(text).as_ptr()
}

/// A value as `write` shows it, cut off after `limit` bytes.
fn show(value: Value<'_>, limit: usize) -> String {
    struct Written<'gc>(Value<'gc>);
    impl std::fmt::Display for Written<'_> {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            ValueFmt::new(f).print(self.0, true, usize::MAX)
        }
    }
    struct Bounded {
        out: String,
        limit: usize,
    }
    impl Write for Bounded {
        fn write_str(&mut self, text: &str) -> std::fmt::Result {
            for c in text.chars() {
                if self.out.len() >= self.limit {
                    self.out.push_str("...");
                    return Err(std::fmt::Error);
                }
                self.out.push(c);
            }
            Ok(())
        }
    }
    let mut bounded = Bounded {
        out: String::new(),
        limit,
    };
    // An error only means the value was cut off.
    let _ = write!(bounded, "{}", Written(value));
    bounded.out
}

/// Runs `body` with the context of the calling thread, if it is a Scheme one.
fn with_context(body: impl for<'gc> FnOnce(MutationContext<'gc>) -> String) -> *const c_char {
    if !is_current_thread_registed() {
        return reply(String::from("not a Scheme thread\n"));
    }
    let thread = current_virtual_thread() as *const _ as *const ();
    // SAFETY: the pointer is the calling thread's, which runs this call.
    let ctx = unsafe { MutationContext::from_ptr(thread) };
    let result = catch_unwind(AssertUnwindSafe(|| body(ctx)));
    reply(result.unwrap_or_else(|_| String::from("the runtime panicked\n")))
}

/// The frames from `fp`, the Scheme frame register of the innermost compiled
/// frame, which is at the machine address `address` or, for the interpreter, at
/// the bytecode address `ip`. A null `fp` starts at the frame the thread has
/// parked.
///
/// # Safety
///
/// `fp` is null or the frame register of the stopped thread.
unsafe fn frames<'gc>(
    ctx: MutationContext<'gc>,
    fp: usize,
    address: u64,
    ip: usize,
) -> Vec<BacktraceFrame<'gc>> {
    let fp = fp as Slot<'gc>;
    let top = (!fp.is_null()).then(|| {
        // SAFETY: slot 1 of a frame holds its procedure.
        let code_block = unsafe { *fp.add(1) }
            .try_as::<Closure>()
            .map(|closure| closure.code_block);
        let ip = match (code_block, maps::bytecode_pc(address)) {
            // SAFETY: the pc is in the code the address was compiled from.
            (Some(block), Some(pc)) => unsafe { block.buffer.entry().add(pc as usize) as Ip },
            _ => ip as Ip,
        };
        (fp, ip)
    });
    // Optimized code parked at a poll leaves only a return address to the frame
    // it runs in: nothing to list.
    let stack = &ctx.tc().stack;
    let placeholder = top.is_none()
        && !stack.fp.get().is_null()
        && stack.top_ip.get().is_null()
        && stack.sp.get() <= unsafe { stack.fp.get().add(1) };
    // SAFETY: the caller's contract.
    let mut frames = unsafe { stack::backtrace_from(ctx, top, FRAME_LIMIT) };
    if placeholder && !frames.is_empty() {
        frames.remove(0);
    }
    frames
}

fn name_and_source<'gc>(frame: &BacktraceFrame<'gc>) -> (String, Option<Value<'gc>>) {
    let Some(block) = frame.code_block else {
        return (String::from("<native>"), None);
    };
    let name = procedure_name(block).unwrap_or_else(|| String::from("<anonymous>"));
    let source = block
        .pc_of(frame.resume)
        .and_then(|pc| block.source_at_exact(pc))
        .map(|hit| hit.span)
        .filter(|span| span_short(*span).is_some())
        .or_else(|| procedure_field(block, "source"));
    (name, source)
}

/// The backtrace of the calling thread, with the variables of each frame when
/// `variables` is not zero. `top_source`, when not null, is where the debugger
/// knows frame 0 to be.
///
/// # Safety
///
/// `fp` is as for [`frames`], and `top_source` is null or a C string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_debug_backtrace(
    fp: usize,
    address: u64,
    ip: usize,
    top_source: *const c_char,
    variables: i32,
) -> *const c_char {
    // SAFETY: the caller's contract.
    let top_source = (!top_source.is_null()).then(|| {
        unsafe { CStr::from_ptr(top_source) }
            .to_string_lossy()
            .into_owned()
    });
    with_context(|ctx| {
        let mut out = String::new();
        let mut number = 0;
        // SAFETY: the caller's contract.
        for frame in unsafe { frames(ctx, fp, address, ip) } {
            let (name, mut source) = name_and_source(&frame);
            let mut here = |name: &str, source: Option<Value<'_>>| {
                let place = match &top_source {
                    Some(place) if number == 0 => Some(place.clone()),
                    _ => source.and_then(span_short),
                };
                match place {
                    Some(place) => {
                        let _ = writeln!(out, "#{number}  {name} at {place}");
                    }
                    None => {
                        let _ = writeln!(out, "#{number}  {name}");
                    }
                }
                number += 1;
            };
            while let Some(link) = source.and_then(inlining_of) {
                here(&show(link.name, VALUE_LIMIT), source);
                source = Some(link.call);
            }
            here(&name, source);
            if variables != 0 {
                // SAFETY: the frame is live and nothing has run since the walk.
                unsafe {
                    visit_variables(&frame, |name, value, _| {
                        let _ = writeln!(
                            out,
                            "      {} = {}",
                            show(name, VALUE_LIMIT),
                            show(value, VALUE_LIMIT)
                        );
                    });
                }
            }
        }
        out
    })
}

/// The value of the variable `name` in physical frame `number`, counting from
/// the innermost.
///
/// # Safety
///
/// `fp` is as for [`frames`], and `name` is a C string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_debug_variable(
    fp: usize,
    address: u64,
    ip: usize,
    number: usize,
    name: *const c_char,
) -> *const c_char {
    // SAFETY: the caller's contract.
    let wanted = unsafe { CStr::from_ptr(name) }
        .to_string_lossy()
        .into_owned();
    with_context(|ctx| {
        // SAFETY: the caller's contract.
        let frames = unsafe { frames(ctx, fp, address, ip) };
        let Some(frame) = frames.get(number) else {
            return String::from("no such frame\n");
        };
        let mut found = None;
        // SAFETY: the frame is live and nothing has run since the walk. Of two
        // variables of a name the later one is the inner.
        let known = unsafe {
            visit_variables(frame, |name, value, _| {
                if show(name, VALUE_LIMIT) == wanted {
                    found = Some(value);
                }
            })
        };
        match found {
            Some(value) => format!("{}\n", show(value, 100 * VALUE_LIMIT)),
            None if known => format!("no variable {wanted} in this frame\n"),
            None => String::from(
                "the variables of this frame are not known: compile with -g, and look from a call\n",
            ),
        }
    })
}

/// The value with the bits `bits`, such as a register holds.
#[unsafe(no_mangle)]
pub extern "C" fn capy_debug_value(bits: u64) -> *const c_char {
    with_context(|_| {
        // A debugger passes whatever the user names: a bad pointer faults, and
        // the debugger abandons the call.
        let value = Value::from_raw(bits);
        format!("{}\n", show(value, 100 * VALUE_LIMIT))
    })
}

/// Asks the calling thread to evaluate `expression` at its next safepoint.
///
/// # Safety
///
/// `expression` is a C string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_debug_eval(expression: *const c_char) -> *const c_char {
    // SAFETY: the caller's contract.
    let expression = unsafe { CStr::from_ptr(expression) }
        .to_string_lossy()
        .into_owned();
    if !is_current_thread_registed() {
        return reply(String::from("not a Scheme thread\n"));
    }
    let thread = current_virtual_thread();
    *EXPRESSION.lock() = expression;
    REQUESTED.store(thread as *const _ as usize, Ordering::SeqCst);
    // A poll is either of the flag or, on a procedure's entry, of a null stack
    // limit: both are set, as for preemption.
    thread.take_yieldpoint.store(1, Ordering::SeqCst);
    // SAFETY: the pointer is the calling thread's context.
    unsafe { &*thread.tc_ptr() }
        .esp
        .store(std::ptr::null_mut(), Ordering::SeqCst);
    reply(String::new())
}

/// The text of the last call.
#[unsafe(no_mangle)]
pub extern "C" fn capy_debug_reply() -> *const c_char {
    REPLY
        .lock()
        .as_ref()
        .map_or(c"".as_ptr(), |text| text.as_ptr())
}

/// Where a debugger stops to read the result of an evaluation.
#[unsafe(no_mangle)]
#[inline(never)]
pub extern "C" fn capy_debug_eval_done() {
    std::hint::black_box(());
}

/// Evaluates what a debugger asked this thread to, at a safepoint.
pub(crate) fn run_requested<'gc>(ctx: MutationContext<'gc>) {
    let this = current_virtual_thread() as *const _ as usize;
    if REQUESTED.load(Ordering::Relaxed) != this
        || REQUESTED
            .compare_exchange(this, 0, Ordering::SeqCst, Ordering::SeqCst)
            .is_err()
    {
        return;
    }
    let expression = std::mem::take(&mut *EXPRESSION.lock());
    let evaluator = loc_evaluator(ctx).get();
    let text = if evaluator == Value::new(false) {
        String::from("this program has no evaluator\n")
    } else {
        // SAFETY: the thread is at a safepoint, with its frame parked.
        let variables = unsafe {
            frames(ctx, 0, 0, 0)
                .first()
                .map_or(Value::new(false), |frame| frame_variables(ctx, frame))
        };
        let expression = Str::new(ctx, expression, true).into();
        // SAFETY: the same safepoint.
        match unsafe { call_scheme(ctx, evaluator, [expression, variables]) } {
            ExecutionResult::Ok(result) => match result.try_as::<Str>() {
                Some(text) => text.to_string(),
                None => show(result, 100 * VALUE_LIMIT),
            },
            ExecutionResult::Err(error) => format!("{}\n", show(error, 100 * VALUE_LIMIT)),
        }
    };
    reply(text);
    capy_debug_eval_done();
}

/// Set the procedure that evaluates for a native debugger.
pub(crate) fn set_evaluator<'gc>(ctx: MutationContext<'gc>, evaluator: Value<'gc>) {
    loc_evaluator(ctx).set(ctx, evaluator);
}
