//! Deopt to the last state.
//!
//! A guard reached from an earlier deopt point of the same bytecode frame,
//! with no write to an existing object, call or fence on any path between
//! them, resumes at that point's state: the interpreter re-runs the bytecodes
//! in between, which compute the same values from the same memory. Guards
//! then share frames, so they share deopt points and keep fewer values alive.
//! The exit profile still charges each guard's own pc (`Func::guard_pc`).

use super::loops::find_loops;
use super::{reachable, writes_existing};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::HashSet;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{EffectFlags, Op};
use cranelift_entity::SecondaryMap;

/// How many values an earlier state may keep alive that the guard's own state
/// does not.
const MAX_EXTRA: usize = 2;

pub(super) fn run(func: &mut Func) -> usize {
    if !opt().fsa {
        return 0;
    }
    let dom = func.dom_tree();
    let headers: HashSet<Block> = find_loops(func, &dom).iter().map(|lp| lp.header).collect();
    let preds = func.predecessors();
    let live = reachable(func);
    let mut done: SecondaryMap<Block, bool> = SecondaryMap::new();
    let mut out: SecondaryMap<Block, Option<FrameState>> = SecondaryMap::new();
    let mut moved = 0;
    for block in func.reverse_postorder() {
        let mut avail = if headers.contains(&block) {
            None
        } else {
            meet(&preds[block], &live, &done, &out)
        };
        for i in 0..func.blocks[block].insts.len() {
            let inst = func.blocks[block].insts[i];
            let op = func.insts[inst].op;
            let frame = func.insts[inst].frame;
            if resets(op) || frame.is_some_and(|f| func.frames[f].returned.is_some()) {
                avail = None;
                continue;
            }
            let Some(frame) = frame else { continue };
            if !op.can_deopt() {
                continue;
            }
            match avail {
                Some(state) if state == frame => {}
                Some(state) if same_frame(func, state, frame) && cheap(func, state, frame) => {
                    let pc = func.frames[frame].pc;
                    func.guard_pc.entry(inst).or_insert(pc);
                    func.insts[inst].frame = Some(state);
                    moved += 1;
                }
                _ => avail = Some(frame),
            }
        }
        done[block] = true;
        out[block] = avail;
    }
    moved
}

/// The state every reachable predecessor ends with, if they agree.
fn meet(
    preds: &[Block],
    live: &SecondaryMap<Block, bool>,
    done: &SecondaryMap<Block, bool>,
    out: &SecondaryMap<Block, Option<FrameState>>,
) -> Option<FrameState> {
    let mut state = None;
    for &pred in preds.iter().filter(|&&pred| live[pred]) {
        if !done[pred] {
            return None;
        }
        let here = out[pred]?;
        if state.is_some_and(|s| s != here) {
            return None;
        }
        state = Some(here);
    }
    state
}

/// Whether re-running bytecodes across `op` could differ from running them once.
fn resets(op: Op) -> bool {
    op.is_call()
        || op.effects().flags.contains(EffectFlags::MAY_CALL)
        || !writes_existing(op).is_empty()
}

/// Whether `a` and `b` are states of the same bytecode activation, so a deopt
/// may resume at either.
fn same_frame(func: &Func, a: FrameState, b: FrameState) -> bool {
    let (a, b) = (&func.frames[a], &func.frames[b]);
    a.code == b.code
        && a.parent == b.parent
        && a.call_base == b.call_base
        && a.inline_site == b.inline_site
        && a.rest == b.rest
        && a.stores == b.stores
        && a.returned.is_none()
}

fn is_const(func: &Func, value: Value) -> bool {
    matches!(
        func.value_def(value),
        ValueDef::Inst(inst) if matches!(func.insts[inst].op, Op::Const(_))
    )
}

fn cheap(func: &Func, state: FrameState, frame: FrameState) -> bool {
    let own: HashSet<Value> = func.frame_values(frame).into_iter().collect();
    func.frame_values(state)
        .into_iter()
        .filter(|&v| !own.contains(&v) && !is_const(func, v))
        .count()
        <= MAX_EXTRA
}
