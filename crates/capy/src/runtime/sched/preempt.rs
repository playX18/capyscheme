//! Preemption: sysmon sends `SIGURG` to a worker whose thread overran its quantum. The
//! handler arms the yieldpoint and preempt flags and pokes `ThreadContext::esp`, so the
//! thread parks at its next `enter`/`loop_hint` with precise stack state.

use std::ffi::c_void;
use std::io;
use std::sync::Once;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering, compiler_fence};

use crate::heap::sync::thread::try_current_native_data;

pub(crate) const PREEMPT_SIGNAL: libc::c_int = libc::SIGURG;

const ALTSTACK_BYTES: usize = 64 * 1024;

pub(crate) struct Stats {
    pub(crate) seen: AtomicU64,
    pub(crate) armed: AtomicU64,
    /// Dropped: the worker was in a `NoPreempt` region.
    pub(crate) no_preempt: AtomicU64,
    /// Dropped: the worker had no thread.
    pub(crate) no_virtual_thread: AtomicU64,
    /// For a slice other than the one sysmon asked to preempt.
    pub(crate) stale: AtomicU64,
}

pub(crate) static STATS: Stats = Stats {
    seen: AtomicU64::new(0),
    armed: AtomicU64::new(0),
    no_preempt: AtomicU64::new(0),
    no_virtual_thread: AtomicU64::new(0),
    stale: AtomicU64::new(0),
};

pub(crate) fn enabled() -> bool {
    crate::utils::flags::signal_preempt()
}

static INSTALL: Once = Once::new();

pub(crate) fn install() {
    INSTALL.call_once(|| unsafe {
        let mut act: libc::sigaction = std::mem::zeroed();
        act.sa_sigaction = on_preempt as *const () as usize;
        act.sa_flags = libc::SA_SIGINFO | libc::SA_ONSTACK;
        libc::sigemptyset(&mut act.sa_mask);
        let rc = libc::sigaction(PREEMPT_SIGNAL, &act, std::ptr::null_mut());
        assert_eq!(rc, 0, "sigaction(SIGURG) failed");
    });
}

extern "C" fn on_preempt(_sig: libc::c_int, _info: *mut libc::siginfo_t, _uctx: *mut c_void) {
    STATS.seen.fetch_add(1, Ordering::Relaxed);
    let Some(nd) = try_current_native_data() else {
        return;
    };
    // Runtime-critical sections and the worker's home context are not preempted.
    if nd.no_preempt.load(Ordering::Relaxed) > 0 {
        STATS.no_preempt.fetch_add(1, Ordering::Relaxed);
        return;
    }
    let gp = nd.current_virtual_thread;
    // SAFETY: the header is live while bound and published under the thread monitor, which
    // this handler runs beside on the same thread; the flag and `esp` writes are atomic.
    unsafe {
        if gp.is_null() || (*gp).sched.task_is_null() {
            STATS.no_virtual_thread.fetch_add(1, Ordering::Relaxed);
            return;
        }
        // The signal may land after the targeted slice switched out; do not arm the next thread.
        let wanted = nd.preempt_epoch.swap(0, Ordering::AcqRel);
        if wanted == 0 || wanted != (*gp).sched.epoch.get() {
            STATS.stale.fetch_add(1, Ordering::Relaxed);
            return;
        }

        (*gp).sched.preempt.store(true, Ordering::SeqCst);
        (*gp).take_yieldpoint.store(1, Ordering::SeqCst);
        (*(*gp).tc_ptr())
            .esp
            .store(std::ptr::null_mut(), Ordering::SeqCst);
    }

    // Only arms the flag: the thread parks at its next poll.
    STATS.armed.fetch_add(1, Ordering::Relaxed);
}

#[inline]
pub(crate) fn retry_eintr<T: Copy + PartialEq + From<i8>>(mut call: impl FnMut() -> T) -> T {
    loop {
        let ret = call();
        if ret != T::from(-1) || std::io::Error::last_os_error().raw_os_error() != Some(libc::EINTR)
        {
            return ret;
        }
    }
}

/// Taken around runtime-critical sections (allocator slow paths, GC handshakes,
/// scheduler code) where the handler must not poke a thread. No-op without a worker.
pub(crate) struct NoPreempt(Option<&'static AtomicU32>);

impl NoPreempt {
    #[inline(always)]
    pub(crate) fn enter() -> Self {
        let counter = try_current_native_data().map(|nd| &nd.no_preempt);
        if let Some(counter) = counter {
            counter.fetch_add(1, Ordering::Relaxed);
            compiler_fence(Ordering::SeqCst);
        }
        Self(counter)
    }
}

impl Drop for NoPreempt {
    #[inline(always)]
    fn drop(&mut self) {
        if let Some(counter) = self.0 {
            compiler_fence(Ordering::SeqCst);
            counter.fetch_sub(1, Ordering::Relaxed);
        }
    }
}

pub(crate) struct AltStack {
    prev: libc::stack_t,
    base: *mut c_void,
    len: usize,
}

impl AltStack {
    pub(crate) fn install() -> io::Result<Self> {
        // SAFETY: sysconf has no preconditions.
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
        let len = ALTSTACK_BYTES + page;
        // SAFETY: anonymous private mapping, no existing memory is touched.
        let base = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                len,
                libc::PROT_READ | libc::PROT_WRITE,
                libc::MAP_PRIVATE | libc::MAP_ANON,
                -1,
                0,
            )
        };
        if base == libc::MAP_FAILED {
            return Err(io::Error::last_os_error());
        }
        // SAFETY: the guard page is the first page of the mapping just made.
        unsafe { libc::mprotect(base, page, libc::PROT_NONE) };
        let mut prev: libc::stack_t = unsafe { std::mem::zeroed() };
        let new = libc::stack_t {
            ss_sp: unsafe { (base as *mut u8).add(page) } as *mut c_void,
            ss_size: ALTSTACK_BYTES,
            ss_flags: 0,
        };
        // SAFETY: both pointers refer to valid stack_t values.
        let rc = unsafe { libc::sigaltstack(&new, &mut prev) };
        if rc != 0 {
            let err = io::Error::last_os_error();
            // SAFETY: unmapping the mapping created above.
            unsafe { libc::munmap(base, len) };
            return Err(err);
        }
        Ok(Self { prev, base, len })
    }
}

impl Drop for AltStack {
    fn drop(&mut self) {
        // SAFETY: restores the `stack_t` saved at install, then unmaps the replaced stack.
        unsafe {
            libc::sigaltstack(&self.prev, std::ptr::null_mut());
            libc::munmap(self.base, self.len);
        }
    }
}

/// Marks code a forced switch could interrupt; this build forces none.
/// # Safety
/// `f` must be bounded: no Rust allocation, locks, `Gc`/`Value`/`MutationContext` or Scheme.
#[inline(always)]
pub unsafe fn preemptible<R>(f: impl FnOnce() -> R) -> R {
    let result = f();
    region_exit_hook();
    result
}

/// Delivers a kill that arrived inside [`preemptible`].
#[inline(always)]
fn region_exit_hook() {
    if let Err(killed) = super::scheduler::check_kill_now() {
        killed.unwind();
    }
}
