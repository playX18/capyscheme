//! Store sinking.
//!
//! In an innermost loop with no calls, a field that `carry` passes around in a
//! header parameter is written only on the way out: each exit stores the value
//! the field has there. Every frame state in the loop lists the store as
//! pending, so a deopt makes it before the interpreter resumes.

use super::forward::{Slot, access};
use super::loops::{Loop, find_loops, loop_defined};
use super::{Subst, writes_existing};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::frame_state::{FrameState, PendingStore};
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{
    EffectFlags, Inst, MemoryRanges, MemoryRegion, Op, Terminator,
};
use crate::runtime::codegen::opt::lir::VRepr;
use crate::runtime::codegen::opt::{HashMap, HashSet};
use cranelift_entity::SecondaryMap;

/// A field of one loop whose stores move to the exits.
struct Plan {
    obj: Value,
    field: u32,
    region: MemoryRegion,
    stores: Vec<Inst>,
    /// The field's value at the end of each loop block.
    out: SecondaryMap<Block, Option<Value>>,
    /// The value at the start of the header: the carried parameter.
    carried: Value,
}

pub(super) fn run(func: &mut Func) -> usize {
    if !opt().sink {
        return 0;
    }
    let mut sunk = 0;
    loop {
        let dom = func.dom_tree();
        let loops = find_loops(func, &dom);
        let found = loops
            .iter()
            .filter(|lp| innermost(&loops, lp))
            .find_map(|lp| plan(func, lp).map(|plan| (lp, plan)));
        let Some((lp, plan)) = found else { break };
        log::debug!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            " sink: {} stores of word {} in the loop at {}",
            plan.stores.len(),
            plan.field,
            lp.header
        );
        apply(func, lp, &plan);
        sunk += 1;
    }
    sunk
}

fn innermost(loops: &[Loop], lp: &Loop) -> bool {
    !loops
        .iter()
        .any(|other| other.header != lp.header && lp.member[other.header])
}

fn plan(func: &Func, lp: &Loop) -> Option<Plan> {
    let subst = Subst::default();
    let defined = loop_defined(func, lp);
    for &block in &lp.blocks {
        let data = &func.blocks[block];
        if !matches!(
            data.term,
            Some(Terminator::Jump(_) | Terminator::Branch { .. } | Terminator::Switch { .. })
                | Some(Terminator::Deopt { .. } | Terminator::Unreachable)
        ) {
            return None;
        }
        for &inst in &data.insts {
            let op = func.insts[inst].op;
            if op.is_call() || op.effects().flags.contains(EffectFlags::MAY_CALL) {
                return None;
            }
        }
    }
    // A field stored through two different values is left alone.
    let mut groups: Vec<(Slot, Option<Value>, Vec<Inst>)> = Vec::new();
    for &block in &lp.blocks {
        for &inst in &func.blocks[block].insts {
            let Some((slot @ Slot::Field { .. }, Some(value))) = access(func, &subst, inst) else {
                continue;
            };
            if !matches!(func.insts[inst].op, Op::Store { .. } | Op::StoreElement)
                || VRepr::of_type(func.value_type(value)) != VRepr::Tagged
            {
                continue;
            }
            let obj = func.args(inst)[0];
            match groups.iter_mut().find(|(s, _, _)| *s == slot) {
                Some((_, o, stores)) if *o == Some(obj) => stores.push(inst),
                Some((_, o, _)) => *o = None,
                None => groups.push((slot, Some(obj), vec![inst])),
            }
        }
    }
    groups.into_iter().find_map(|(slot, obj, stores)| {
        let obj = obj.filter(|obj| !defined.contains(obj))?;
        let Slot::Field { field, region, .. } = slot else {
            return None;
        };
        plan_field(func, lp, slot, obj, field, region, stores)
    })
}

fn plan_field(
    func: &Func,
    lp: &Loop,
    slot: Slot,
    obj: Value,
    field: u32,
    region: MemoryRegion,
    stores: Vec<Inst>,
) -> Option<Plan> {
    let range = MemoryRanges::region(region);
    let own: HashSet<Inst> = stores.iter().copied().collect();
    let stored: HashSet<Value> = stores
        .iter()
        .map(|&s| *func.args(s).last().unwrap())
        .collect();
    for &block in &lp.blocks {
        for &inst in &func.blocks[block].insts {
            if own.contains(&inst) {
                continue;
            }
            let op = func.insts[inst].op;
            let args = func.args(inst);
            if op == Op::WriteBarrier && args[0] == obj && stored.contains(&args[1]) {
                continue;
            }
            if op.effects().reads.overlaps(range) || writes_existing(op).overlaps(range) {
                return None;
            }
        }
    }

    let carried = carried_param(func, lp, slot)?;
    let preds = func.predecessors();
    let order: Vec<Block> = func
        .reverse_postorder()
        .into_iter()
        .filter(|&b| lp.member[b])
        .collect();
    let mut out: SecondaryMap<Block, Option<Value>> = SecondaryMap::new();
    for &block in &order {
        let mut cur = if block == lp.header {
            carried
        } else {
            let mut agreed = None;
            for &pred in &preds[block] {
                let value = out[pred]?;
                if agreed.is_some_and(|a| a != value) {
                    return None;
                }
                agreed = Some(value);
            }
            agreed?
        };
        for &inst in &func.blocks[block].insts {
            if own.contains(&inst) {
                cur = *func.args(inst).last().unwrap();
            }
        }
        out[block] = Some(cur);
    }

    let index = header_param_index(func, lp, carried)?;
    for &block in &lp.blocks {
        let term = func.blocks[block].term.as_ref()?;
        for edge in term.edges() {
            if edge.block == lp.header && func.edge_args(&edge)[index] != out[block]? {
                return None;
            }
        }
    }
    for &block in &lp.blocks {
        for succ in func.successors(block) {
            if !lp.member[succ] && preds[succ].len() != 1 {
                return None;
            }
        }
    }
    Some(Plan {
        obj,
        field,
        region,
        stores,
        out,
        carried,
    })
}

/// The header parameter whose entry value is a load of `slot`.
fn carried_param(func: &Func, lp: &Loop, slot: Slot) -> Option<Value> {
    let subst = Subst::default();
    let preds = func.predecessors();
    let entries: Vec<Block> = preds[lp.header]
        .iter()
        .copied()
        .filter(|&p| !lp.member[p])
        .collect();
    let [entry] = entries[..] else { return None };
    let term = func.blocks[entry].term.as_ref()?;
    let edges = term.edges();
    let edge = edges.iter().find(|edge| edge.block == lp.header)?;
    let args = func.edge_args(edge);
    let params = func.params(lp.header);
    args.iter().zip(params.iter()).find_map(|(&arg, &param)| {
        let ValueDef::Inst(load) = func.value_def(arg) else {
            return None;
        };
        matches!(access(func, &subst, load), Some((s, None)) if s == slot).then_some(param)
    })
}

fn header_param_index(func: &Func, lp: &Loop, param: Value) -> Option<usize> {
    func.params(lp.header).iter().position(|&p| p == param)
}

fn apply(func: &mut Func, lp: &Loop, plan: &Plan) {
    let preds = func.predecessors();
    let mut cache: HashMap<(FrameState, Value), FrameState> = HashMap::default();
    let mut with_store = |func: &mut Func, frame: FrameState, value: Value| {
        *cache.entry((frame, value)).or_insert_with(|| {
            let mut data = func.frames[frame].clone();
            data.stores.push(PendingStore {
                obj: plan.obj,
                word: plan.field,
                value,
            });
            func.push_frame(data)
        })
    };
    let own: HashSet<Inst> = plan.stores.iter().copied().collect();
    let stored: HashSet<Value> = plan
        .stores
        .iter()
        .map(|&s| *func.args(s).last().unwrap())
        .collect();
    let blocks: Vec<Block> = lp.blocks.iter().copied().collect();
    for &block in &blocks {
        let mut cur = if block == lp.header {
            plan.carried
        } else {
            plan.out[preds[block][0]].expect("every loop block has a value")
        };
        let insts = func.blocks[block].insts.clone();
        let mut dead: HashSet<Inst> = HashSet::default();
        for inst in insts {
            let op = func.insts[inst].op;
            if own.contains(&inst) {
                cur = *func.args(inst).last().unwrap();
                dead.insert(inst);
                continue;
            }
            if op == Op::WriteBarrier {
                let args = func.args(inst);
                if args[0] == plan.obj && stored.contains(&args[1]) {
                    dead.insert(inst);
                    continue;
                }
            }
            if let Some(frame) = func.insts[inst].frame {
                func.insts[inst].frame = Some(with_store(func, frame, cur));
            }
        }
        func.blocks[block].insts.retain(|inst| !dead.contains(inst));
        if let Some(Terminator::Deopt { frame }) = func.blocks[block].term.clone() {
            let frame = with_store(func, frame, cur);
            func.set_terminator(block, Terminator::Deopt { frame });
        }
        for succ in func.successors(block) {
            if lp.member[succ] {
                continue;
            }
            let value = plan.out[block].expect("every loop block has a value");
            for op in [
                Op::Store {
                    field: plan.field,
                    region: plan.region,
                },
                Op::WriteBarrier,
            ] {
                func.push_inst(succ, op, &[plan.obj, value], None, None);
                let inst = func.blocks[succ].insts.pop().expect("just pushed");
                func.blocks[succ].insts.insert(0, inst);
            }
        }
    }
}
