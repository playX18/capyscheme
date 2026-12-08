//! The sysmon thread. Every [`TICK`] it preempts a slice that has run a whole quantum
//! while others are queued, or early when a more urgent thread waits and no worker
//! is free. Every [`BOOST_TICKS`] queued threads return to their base level.

use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::time::Duration;

use super::queue::Shared;

/// Sampling period. A slice can overrun its quantum by at most this much.
pub(crate) const TICK: Duration = Duration::from_millis(2);

const IDLE_TICKS: u64 = 50;
const IDLE_PERIOD: Duration = Duration::from_millis(20);

/// Ticks between priority boosts (100 ms).
const BOOST_TICKS: u64 = 50;

pub(crate) fn spawn(shared: Arc<Shared>) {
    std::thread::Builder::new()
        .name("capy-sysmon".into())
        .spawn(move || sysmon_main(shared))
        .expect("failed to start sysmon thread");
}

fn sysmon_main(shared: Arc<Shared>) {
    let mut seen = vec![(0u64, 0u64); shared.slots.len()];
    let quantum_ticks = shared.quantum.as_nanos().div_ceil(TICK.as_nanos()) as u64;
    let mut ticks = 0u64;
    let mut quiet = 0u64;
    loop {
        std::thread::sleep(if quiet >= IDLE_TICKS {
            IDLE_PERIOD
        } else {
            TICK
        });
        quiet = if shared.queued() == 0 { quiet + 1 } else { 0 };
        if shared.stop.load(Ordering::Relaxed) {
            return;
        }
        ticks += 1;
        if ticks.is_multiple_of(BOOST_TICKS) {
            shared.boost();
        }
        for (index, (slot, seen)) in shared.slots.iter().zip(seen.iter_mut()).enumerate() {
            let id = slot.slice_id.load(Ordering::Acquire);
            if id != seen.0 {
                *seen = (id, 0);
                continue;
            }
            if id == 0 {
                continue;
            }
            seen.1 += 1;

            if shared.queued() == 0 {
                continue;
            }

            let running = slot.running_level.load(Ordering::SeqCst);
            let urgent = !shared.worker_free() && shared.outranked(index, running);
            if seen.1 < quantum_ticks && !urgent {
                continue;
            }
            let Some(thread) = slot.thread.get() else {
                continue;
            };
            thread.preempt_running(|g| !g.sched.task_is_null() && g.sched.epoch.get() == id);
        }
    }
}
