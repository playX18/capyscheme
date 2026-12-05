//! Optimization passes over the SSA IR.
//!
//! [`run`] applies the passes in rounds until a round changes nothing or the
//! gas budget runs out. A pass is a complete rewrite of the function and
//! leaves the IR valid, so the pipeline may stop between passes.

pub(crate) mod bce;
mod carry;
pub(crate) mod ce;
mod fsa;
mod sink;
mod clone;
pub(crate) mod consts;
pub(crate) mod dce;
pub(crate) mod devirt;
pub(crate) mod forward;
pub(crate) mod gvn;
mod join;
pub(crate) mod layout;
pub(crate) mod lcssa;
pub(crate) mod licm;
pub(crate) mod loops;
pub(crate) mod osralias;
pub(crate) mod pea;
pub(crate) mod peel;
pub(crate) mod polls;
pub(crate) mod predicate;
pub(crate) mod range;
pub(crate) mod repr;
pub(crate) mod simplify;
pub(crate) mod strength;
pub(crate) mod strip;
pub(crate) mod typeprop;
pub(crate) mod unroll;
pub(crate) mod unswitch;
pub(crate) mod version;

#[cfg(test)]
pub(crate) mod testutil;

use std::sync::atomic::{AtomicU64, Ordering};

use cranelift_entity::{EntityList, ListPool, SecondaryMap};

use super::ir::func::{Block, Func, Value};
use super::ir::inst::{Edge, EffectFlags, MemoryRanges, Op, Terminator};
use super::ir::verify::verify;
use crate::runtime::codegen::jit::config::opt;
use crate::utils::flags;

pub(crate) const DEFAULT_GAS: usize = 400_000;
/// Gas per instruction of the builder's output. A round costs about 25 per
/// instruction, so a large function gets about eight rounds.
const GAS_PER_INST: usize = 200;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct PassOutcome {
    pub(crate) changed: bool,
    pub(crate) work: usize,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct PipelineStats {
    pub(crate) rounds: usize,
    pub(crate) gas_used: usize,
    pub(crate) ran_out_of_gas: bool,
    pub(crate) insts_before: usize,
    pub(crate) insts_after: usize,
}

struct PassDef {
    name: &'static str,
    run: fn(&mut Func) -> PassOutcome,
}

const PIPELINE: [PassDef; 21] = [
    PassDef {
        name: "simplify",
        run: simplify::run,
    },
    PassDef {
        name: "range",
        run: range::run,
    },
    PassDef {
        name: "typeprop",
        run: typeprop::run,
    },
    PassDef {
        name: "ce",
        run: ce::run,
    },
    PassDef {
        name: "gvn",
        run: gvn::run,
    },
    PassDef {
        name: "devirt",
        run: devirt::run,
    },
    PassDef {
        name: "peel",
        run: peel::run,
    },
    PassDef {
        name: "licm",
        run: licm::run,
    },
    PassDef {
        name: "version",
        run: version::run,
    },
    PassDef {
        name: "unswitch",
        run: unswitch::run,
    },
    PassDef {
        name: "strength",
        run: strength::run,
    },
    // Before `predicate` and the unrollers: predication needs a raw counter,
    // and the unrollers should copy a loop whose carried values are already
    // raw and whose guards sit on the entry edges.
    PassDef {
        name: "repr",
        run: repr::run,
    },
    PassDef {
        name: "predicate",
        run: predicate::run,
    },
    PassDef {
        name: "unroll_full",
        run: peel::run_full,
    },
    PassDef {
        name: "unroll",
        run: unroll::run,
    },
    PassDef {
        name: "unroll_all",
        run: peel::run_unroll,
    },
    PassDef {
        name: "forward",
        run: forward::run,
    },
    PassDef {
        name: "carry",
        run: carry::run,
    },
    PassDef {
        name: "bce",
        run: bce::run,
    },
    PassDef {
        name: "pea",
        run: pea::run,
    },
    PassDef {
        name: "dce",
        run: dce::run,
    },
];

/// Wall time spent in each pass of [`PIPELINE`], summed over every
/// compile, in microseconds. Only filled under `CAPY_JIT_STATS`.
static PASS_MICROS: [AtomicU64; PIPELINE.len()] = [const { AtomicU64::new(0) }; PIPELINE.len()];

/// The per-pass time totals, one line per pass that ran.
pub(crate) fn pass_time_report() -> String {
    let mut out = String::from("tier 2 passes (us):");
    for (pass, micros) in PIPELINE.iter().zip(&PASS_MICROS) {
        let micros = micros.load(Ordering::Relaxed);
        if micros > 0 {
            out.push_str(&format!(" {}={micros}", pass.name));
        }
    }
    out
}

/// Passes that are off by default are skipped without being entered; each
/// still checks its own flag when called directly.
fn enabled(config: &crate::runtime::codegen::jit::config::OptConfig, pass: &str) -> bool {
    match pass {
        "version" => config.version,
        "unswitch" => config.unswitch,
        "unroll_all" => config.unroll_all,
        "unroll_full" => config.unroll_full,
        "predicate" => config.predicate,
        "ce" => config.ce,
        _ => true,
    }
}

/// Runs the pass pipeline on `func` until it reaches a fixed point or runs
/// out of gas. `name` names the dump files.
pub(crate) fn run(func: &mut Func, name: &str) -> Result<PipelineStats, String> {
    let config = opt();
    // On the builder's output, before any pass folds a branch, so every path
    // the interpreter may have taken before an OSR transfer is still here.
    osralias::compute(func);
    consts::place(func);
    let timed = crate::utils::flags::jit_stats();
    let mut stats = PipelineStats {
        insts_before: func.insts.len(),
        ..PipelineStats::default()
    };
    let mut gas = DEFAULT_GAS.max(GAS_PER_INST * func.insts.len());
    'rounds: loop {
        stats.rounds += 1;
        let mut changed = false;
        for (index, pass) in PIPELINE.iter().enumerate() {
            if !enabled(config, pass.name) {
                continue;
            }
            if gas == 0 {
                stats.ran_out_of_gas = true;
                break 'rounds;
            }
            let started = timed.then(std::time::Instant::now);
            let outcome = (pass.run)(func);
            consts::place(func);
            if let Some(started) = started {
                let micros = u64::try_from(started.elapsed().as_micros()).unwrap_or(u64::MAX);
                PASS_MICROS[index].fetch_add(micros, Ordering::Relaxed);
            }
            gas = gas.saturating_sub(outcome.work);
            stats.gas_used += outcome.work;
            changed |= outcome.changed;
            if config.verify {
                verify(func).map_err(|errors| {
                    format!(
                        "pass {} produced invalid IR: {}",
                        pass.name,
                        errors.join("; ")
                    )
                })?;
            }
            if config.dump.iter().any(|stage| stage == pass.name) {
                dump(func, name, pass.name, stats.rounds);
            }
        }
        if !changed {
            break;
        }
    }
    if simplify::fold_terminators(func) {
        dce::run(func);
    }
    // Removes the polls that earlier passes read their frames from, so it
    // follows the rounds.
    if config.strip_mine && strip::run(func).changed {
        consts::place(func);
        dce::run(func);
        if config.verify {
            verify(func).map_err(|errors| {
                format!("pass strip produced invalid IR: {}", errors.join("; "))
            })?;
        }
        if config.dump.iter().any(|stage| stage == "strip") {
            dump(func, name, "strip", stats.rounds);
        }
    }
    // After every pass that copies a loop, so it sees all the copied polls.
    if polls::run(func).changed {
        if config.verify {
            verify(func).map_err(|errors| {
                format!("pass polls produced invalid IR: {}", errors.join("; "))
            })?;
        }
        if config.dump.iter().any(|stage| stage == "polls") {
            dump(func, name, "polls", stats.rounds);
        }
    }
    // Frames gain pending stores here, which no pass before lowering but
    // `fsa` keeps.
    let sunk = sink::run(func);
    if sunk > 0 && config.verify {
        verify(func)
            .map_err(|errors| format!("pass sink produced invalid IR: {}", errors.join("; ")))?;
    }
    if sunk > 0 && config.dump.iter().any(|stage| stage == "sink") {
        dump(func, name, "sink", stats.rounds);
    }
    let moved = fsa::run(func);
    if moved > 0 {
        log::debug!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            " fsa: {moved} guards resume at an earlier state"
        );
        if config.verify {
            verify(func)
                .map_err(|errors| format!("pass fsa produced invalid IR: {}", errors.join("; ")))?;
        }
        if config.dump.iter().any(|stage| stage == "fsa") {
            dump(func, name, "fsa", stats.rounds);
        }
    }
    if !config.verify {
        verify(func)
            .map_err(|errors| format!("pipeline produced invalid IR: {}", errors.join("; ")))?;
    }
    stats.insts_after = func.insts.len();
    log::debug!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        " opt passes {name}: {} rounds, {} gas, {} -> {} insts{}",
        stats.rounds,
        stats.gas_used,
        stats.insts_before,
        stats.insts_after,
        if stats.ran_out_of_gas { ", out of gas" } else { "" }
    );
    Ok(stats)
}

/// Writes `func` after `pass` ran in `round`, for `CAPY_OPT_DUMP`.
fn dump(func: &Func, name: &str, pass: &str, round: usize) {
    let text = func.to_string();
    let Some(dir) = flags::jit_dump_dir() else {
        crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
        log::info!(
            target: crate::heap::logging::DUMP_LOG_TARGET,
            "{name} after {pass} round {round}\n{text}"
        );
        return;
    };
    let file = format!(
        "opt-{pass}-{:04}-{}-{round}.ir",
        super::next_dump_id(),
        super::file_safe(name)
    );
    let written =
        std::fs::create_dir_all(dir).and_then(|()| std::fs::write(dir.join(&file), &text));
    if let Err(err) = written {
        crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
        log::warn!(
            target: crate::heap::logging::DUMP_LOG_TARGET,
            "cannot write {pass} dump to {}: {err}",
            dir.display()
        );
    }
}

/// A map from values to their replacements, applied in one sweep by
/// [`replace_uses`]. A replacement may itself be replaced, so lookups go
/// through [`Subst::resolve`].
#[derive(Default)]
pub(crate) struct Subst {
    map: SecondaryMap<Value, Option<Value>>,
    len: usize,
}

impl Subst {
    /// Makes every use of `from` use `to` instead. `from` must not already
    /// have a replacement, and `to` must not resolve to `from`.
    pub(crate) fn add(&mut self, from: Value, to: Value) {
        debug_assert!(self.map[from].is_none(), "{from} is replaced twice");
        let to = self.resolve(to);
        debug_assert_ne!(to, from, "replacement cycle at {from}");
        if to == from {
            return;
        }
        self.map[from] = Some(to);
        self.len += 1;
    }

    pub(crate) fn resolve(&self, value: Value) -> Value {
        let mut cur = value;
        let mut steps = 0;
        while let Some(next) = self.map[cur] {
            cur = next;
            steps += 1;
            debug_assert!(steps <= self.len, "replacement cycle through {value}");
            if steps > self.len {
                break;
            }
        }
        cur
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub(crate) fn contains(&self, value: Value) -> bool {
        self.map[value].is_some()
    }
}

/// Rewrites every operand, edge argument and frame-state value of
/// instructions and terminators through `subst`.
pub(crate) fn replace_uses(func: &mut Func, subst: &Subst) {
    if subst.is_empty() {
        return;
    }
    let Func {
        blocks,
        insts,
        frames,
        pool,
        ..
    } = func;
    for (_, data) in blocks.iter_mut() {
        for &inst in &data.insts {
            let args = insts[inst].args;
            if let Some(new) = remap_list(pool, args, subst) {
                insts[inst].args = new;
            }
        }
        if let Some(term) = data.term.as_mut() {
            remap_terminator(term, pool, subst);
        }
    }
    for (_, frame) in frames.iter_mut() {
        frame.map_values(|value| subst.resolve(value));
    }
}

fn remap_list(
    pool: &mut ListPool<Value>,
    list: EntityList<Value>,
    subst: &Subst,
) -> Option<EntityList<Value>> {
    let old: Vec<Value> = list.as_slice(pool).to_vec();
    if old.iter().all(|&value| subst.resolve(value) == value) {
        return None;
    }
    let new: Vec<Value> = old.iter().map(|&value| subst.resolve(value)).collect();
    Some(EntityList::from_slice(&new, pool))
}

fn remap_edge(edge: &mut Edge, pool: &mut ListPool<Value>, subst: &Subst) {
    if let Some(new) = remap_list(pool, edge.args, subst) {
        edge.args = new;
    }
}

fn remap_terminator(term: &mut Terminator, pool: &mut ListPool<Value>, subst: &Subst) {
    match term {
        Terminator::Jump(edge) => remap_edge(edge, pool, subst),
        Terminator::Branch {
            cond,
            then,
            otherwise,
        } => {
            *cond = subst.resolve(*cond);
            remap_edge(then, pool, subst);
            remap_edge(otherwise, pool, subst);
        }
        Terminator::Switch {
            value,
            cases,
            default,
            ..
        } => {
            *value = subst.resolve(*value);
            for (_, edge) in cases.iter_mut() {
                remap_edge(edge, pool, subst);
            }
            remap_edge(default, pool, subst);
        }
        Terminator::Return(value) => *value = subst.resolve(*value),
        Terminator::ReturnMany { values, .. } => {
            for value in values.iter_mut() {
                *value = subst.resolve(*value);
            }
        }
        Terminator::TailCall { callee, args, .. } => {
            *callee = subst.resolve(*callee);
            if let Some(new) = remap_list(pool, *args, subst) {
                *args = new;
            }
        }
        Terminator::Deopt { .. } | Terminator::Unreachable => {}
    }
}

pub(crate) fn reachable(func: &Func) -> SecondaryMap<Block, bool> {
    let mut seen: SecondaryMap<Block, bool> = SecondaryMap::new();
    for block in func.reverse_postorder() {
        seen[block] = true;
    }
    seen
}

/// Whether `op` only reads memory and can neither fail nor call. Its result
/// stays valid until a clobber of the region it reads.
fn is_load(op: Op) -> bool {
    let effects = op.effects();
    op.has_result()
        && !op.is_call()
        && !op.can_deopt()
        && effects.causes.is_empty()
        && effects.writes.is_empty()
        && !effects.reads.is_empty()
}

/// The memory an operation may write in an *existing* object. Allocations and
/// write barriers are effects, but cannot change what a load of another
/// object reads, so they do not invalidate loads.
pub(crate) fn writes_existing(op: Op) -> MemoryRanges {
    if op == Op::WriteBarrier || op.effects().allocation_only() {
        MemoryRanges::NONE
    } else {
        clobbers(op)
    }
}

/// The memory an operation may write; arbitrary code (a Scheme call, a
/// safepoint) gives [`MemoryRanges::CALL_WRITES`]. A primitive call's effect summary
/// is trusted, and `EXITS_SIDEWAYS` marks those that run arbitrary code.
fn clobbers(op: Op) -> MemoryRanges {
    let effects = op.effects();
    let barrier = effects.flags.contains(EffectFlags::EXITS_SIDEWAYS)
        || effects.flags.contains(EffectFlags::TERMINAL)
        || effects.flags.contains(EffectFlags::WRITES_LOCAL_STATE)
        || effects.flags.contains(EffectFlags::WRITES_PINNED)
        || effects.flags.contains(EffectFlags::FENCE);
    if barrier {
        MemoryRanges::CALL_WRITES
    } else {
        effects.writes
    }
}
