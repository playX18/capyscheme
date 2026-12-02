//! VirtualThreads: Capy threads scheduled M:N with preemption onto worker OS threads.
//! Each owns a Scheme stack and a Rust stack, and Rust code can park it too.
//! Spawn with [`spawn`] or [`Builder`]; wait with [`JoinHandle::join`], or
//! [`JoinHandle::join_blocking`] from a plain OS thread. [`JoinHandle::kill`] unwinds the
//! thread (`Drop` and `dynamic-wind` after-thunks run); joiners see [`JoinError::Killed`]
//! and blocking [`SchedContext`] calls return `Err(`[`Killed`]`)`.

#[cfg(not(all(unix, any(target_arch = "x86_64", target_arch = "aarch64"))))]
compile_error!("capy::runtime::sched supports only Unix on x86_64 and AArch64");

pub(crate) mod blocking;
pub(crate) mod context;
pub(crate) mod introspect;
pub(crate) mod preempt;
pub(crate) mod queue;
pub(crate) mod reactor;
pub(crate) mod scheduler;
pub(crate) mod stack;
pub(crate) mod sync;
pub(crate) mod sysmon;

mod cabi;

pub use preempt::preemptible;
pub use scheduler::{
    Builder, Config, FdWait, Interest, JoinError, JoinHandle, Killed, SchedContext, Scheduler,
    VirtualThreadId, Waker, spawn,
};
