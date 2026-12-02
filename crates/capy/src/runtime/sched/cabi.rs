//! The scheduler's C ABI.
use std::cell::RefCell;
use std::ffi::{c_int, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::time::Duration;

use super::scheduler::{
    Builder, FdWait, Interest, JoinError, JoinHandle, Killed, current, ensure_gc,
};
use crate::heap::mutator::Mutator;
use crate::heap::sync::thread::try_current_native_data;

/// Opaque to C.
pub enum CapyThread {}

type GoFn = unsafe extern "C" fn(arg: *mut c_void);

const KILLED: c_int = 2;
const CAPY_THREAD_READABLE: c_int = 1;
const CAPY_THREAD_WRITABLE: c_int = 2;

type AttachedMutator = Mutator<crate::Rootable!(())>;

thread_local! {
    /// Set by `capy_sched_attach`.
    static ATTACHED: RefCell<Option<AttachedMutator>> = const { RefCell::new(None) };
}

/// Maps a panic, including a kill payload, to `fallback`, since the C ABI cannot unwind.
fn guard<T>(fallback: T, f: impl FnOnce() -> T) -> T {
    catch_unwind(AssertUnwindSafe(f)).unwrap_or(fallback)
}

/// A thread, or an attached OS thread.
fn callable() -> bool {
    current().is_some() || try_current_native_data().is_some()
}

/// Sets errno to `code`, returns -1.
fn fail(code: c_int) -> c_int {
    errno::set_errno(errno::Errno(code));
    -1
}

fn killed_or(ok: c_int, outcome: Result<(), Killed>) -> c_int {
    match outcome {
        Ok(()) => ok,
        Err(Killed) => KILLED,
    }
}

/// Runs `f(arg)` on a `stack_kb` KiB stack (0 = default); null on failure.
/// # Safety
/// `f` must accept `arg`, and `arg` must stay valid until `f` returns.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_thread_spawn(
    f: Option<GoFn>,
    arg: *mut c_void,
    stack_kb: usize,
) -> *mut CapyThread {
    guard(std::ptr::null_mut(), || {
        let Some(f) = f else {
            return fail_null(libc::EINVAL);
        };
        if !callable() {
            return fail_null(libc::EPERM);
        }
        let arg = arg as usize;
        let mut builder = Builder::new();
        if stack_kb > 0 {
            builder = builder.stack_size(stack_kb.saturating_mul(1024));
        }
        let handle = builder.spawn(move |cx| {
            // SAFETY: the caller guarantees `f` and `arg` for the call.
            unsafe { f(arg as *mut c_void) };
            // A kill pending after C returned unwinds here, through Rust frames only.
            if cx.is_killed() {
                Killed.unwind();
            }
        });
        Box::into_raw(Box::new(handle)).cast::<CapyThread>()
    })
}

fn fail_null<T>(code: c_int) -> *mut T {
    errno::set_errno(errno::Errno(code));
    std::ptr::null_mut()
}

/// Waits for `g`. Returns 0 finished, 1 panicked, 2 `g` or caller killed, -1 error.
/// # Safety
/// `g` must be a live handle from `capy_thread_spawn`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_thread_join(g: *mut CapyThread) -> c_int {
    guard(-1, || {
        let Some(handle) = (unsafe { handle_ref(g) }) else {
            return fail(libc::EINVAL);
        };
        if !callable() {
            return fail(libc::EPERM);
        }
        match current() {
            Some(cx) => {
                if let Err(Killed) = handle.wait(&cx) {
                    return KILLED;
                }
            }
            None => handle.wait_blocking(),
        }
        match handle.take_result() {
            Ok(()) => 0,
            Err(JoinError::Panicked(_)) => 1,
            Err(JoinError::Killed) => KILLED,
        }
    })
}

/// Requests a kill without waiting; idempotent.
/// # Safety
/// `g` must be a live handle from `capy_thread_spawn`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_thread_kill(g: *mut CapyThread) {
    guard((), || {
        if let Some(handle) = unsafe { handle_ref(g) } {
            handle.kill();
        }
    })
}

/// Releases the handle; the thread keeps running.
/// # Safety
/// `g` must be a handle from `capy_thread_spawn`, not used afterwards.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn capy_thread_free(g: *mut CapyThread) {
    guard((), || {
        if !g.is_null() {
            // SAFETY: from `Box::into_raw` in `capy_thread_spawn`, freed once by contract.
            drop(unsafe { Box::from_raw(g.cast::<JoinHandle>()) });
        }
    })
}

/// 0 when the caller is not a thread.
#[unsafe(no_mangle)]
pub extern "C" fn capy_thread_id() -> u64 {
    guard(0, || current().map_or(0, |cx| cx.id().as_u64()))
}

/// Returns 0, 2 when killed, -1 if the caller is not a thread.
#[unsafe(no_mangle)]
pub extern "C" fn capy_thread_yield() -> c_int {
    guard(-1, || match current() {
        Some(cx) => killed_or(0, cx.yield_now()),
        None => fail(libc::EPERM),
    })
}

/// Returns 0, 2 when killed, -1 if the caller is not a thread.
#[unsafe(no_mangle)]
pub extern "C" fn capy_thread_sleep_ms(ms: u64) -> c_int {
    guard(-1, || match current() {
        Some(cx) => killed_or(0, cx.sleep(Duration::from_millis(ms))),
        None => fail(libc::EPERM),
    })
}

/// `events` is exactly one of `CAPY_THREAD_READABLE`/`WRITABLE`; negative `timeout_ms`
/// waits forever. Returns 0 ready, 1 timeout, 2 killed, 3 fd closed, -1 (errno set).
#[unsafe(no_mangle)]
pub extern "C" fn capy_thread_await_fd(fd: c_int, events: c_int, timeout_ms: i64) -> c_int {
    guard(-1, || {
        let interest = match events {
            CAPY_THREAD_READABLE => Interest::Read,
            CAPY_THREAD_WRITABLE => Interest::Write,
            _ => return fail(libc::EINVAL),
        };
        let Some(cx) = current() else {
            return fail(libc::EPERM);
        };
        let timeout = u64::try_from(timeout_ms).ok().map(Duration::from_millis);
        match cx.await_fd(fd, interest, timeout) {
            Ok(FdWait::Ready) => 0,
            Ok(FdWait::TimedOut) => 1,
            Ok(FdWait::Closed) => 3,
            Ok(FdWait::Failed(err)) => fail(err.raw_os_error().unwrap_or(libc::EINVAL)),
            Err(Killed) => KILLED,
        }
    })
}

/// 1 if the running thread is killed or unwinding, else 0 (also when not a thread).
#[unsafe(no_mangle)]
pub extern "C" fn capy_thread_is_killed() -> c_int {
    guard(0, || current().is_some_and(|cx| cx.is_killed()) as c_int)
}

/// Binds this OS thread to the collector for the C and SNI APIs; idempotent, 0 or -1.
/// Call `capy_sched_detach` before the thread exits.
#[unsafe(no_mangle)]
pub extern "C" fn capy_sched_attach() -> c_int {
    guard(-1, || {
        if try_current_native_data().is_some() {
            return 0;
        }
        ensure_gc();
        ATTACHED.with(|slot| {
            *slot.borrow_mut() = Some(Mutator::new(|_mc| ()));
        });
        0
    })
}

/// Returns -1 if the thread was not attached by `capy_sched_attach`.
#[unsafe(no_mangle)]
pub extern "C" fn capy_sched_detach() -> c_int {
    guard(-1, || {
        let mutator = ATTACHED.with(|slot| slot.borrow_mut().take());
        match mutator {
            Some(mutator) => {
                drop(mutator);
                0
            }
            None => -1,
        }
    })
}

/// # Safety
///
/// `g` must be null or a live handle from `capy_thread_spawn`.
unsafe fn handle_ref<'a>(g: *mut CapyThread) -> Option<&'a JoinHandle> {
    // SAFETY: forwarded from this function's contract.
    unsafe { g.cast::<JoinHandle>().as_ref() }
}
