//! Store sinking: in an innermost loop without calls, a field lives in tagged
//! block parameters and is stored only on the exit edges. Frame states in the
//! loop list the store as pending, so a deopt makes it first.

use super::carry::dominating_base;
use super::forward::{Slot, access};
use super::loops::{Loop, ensure_preheader, find_loops, loop_defined};
use super::{Subst, replace_uses, writes_existing};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::frame_state::{FrameState, PendingStore};
use crate::runtime::codegen::opt::ir::func::{Block, DomTree, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{
    EffectFlags, Inst, MemoryRanges, MemoryRegion, Op, Repr, Terminator,
};
use crate::runtime::codegen::opt::ir::types::Type;
use crate::runtime::codegen::opt::lir::VRepr;
use crate::runtime::codegen::opt::{HashMap, HashSet};
use cranelift_entity::EntityList;
use cranelift_entity::SecondaryMap;

struct Plan {
    obj: Value,
    field: u32,
    region: MemoryRegion,
    accesses: HashSet<Inst>,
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
            .find_map(|lp| plan(func, &dom, lp).map(|plan| (lp, plan)));
        let Some((lp, plan)) = found else { break };
        log::debug!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            " sink: word {} of {} in the loop at {}",
            plan.field,
            plan.obj,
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

fn plan(func: &Func, dom: &DomTree, lp: &Loop) -> Option<Plan> {
    let none = Subst::default();
    for &block in &lp.blocks {
        let data = &func.blocks[block];
        if !matches!(
            data.term,
            Some(
                Terminator::Jump(_)
                    | Terminator::Branch { .. }
                    | Terminator::Switch { .. }
                    | Terminator::Deopt { .. }
                    | Terminator::Unreachable
            )
        ) {
            return None;
        }
        for &inst in &data.insts {
            let op = func.insts[inst].op;
            if (op.is_call() && op != Op::Safepoint)
                || op.effects().flags.contains(EffectFlags::MAY_CALL)
            {
                return None;
            }
        }
    }
    let preds = func.predecessors();
    let rpo: HashMap<Block, usize> = func
        .reverse_postorder()
        .into_iter()
        .enumerate()
        .map(|(i, b)| (b, i))
        .collect();
    for &block in &lp.blocks {
        if block != lp.header && preds[block].iter().any(|&p| rpo[&p] >= rpo[&block]) {
            return None;
        }
    }
    let defined = loop_defined(func, lp);
    let mut tried: HashSet<Slot> = HashSet::default();
    for &block in &lp.blocks {
        for &inst in &func.blocks[block].insts {
            let Some((slot @ Slot::Field { field, region, .. }, Some(_))) =
                access(func, &none, inst)
            else {
                continue;
            };
            if !matches!(func.insts[inst].op, Op::Store { .. } | Op::StoreElement)
                || !tried.insert(slot)
            {
                continue;
            }
            let obj = func.args(inst)[0];
            if defined.contains(&obj) {
                continue;
            }
            let typed = matches!(
                func.value_type(obj),
                Type::Heap(_) | Type::Vector | Type::Pair
            );
            if !typed && dominating_base(func, dom, lp, slot).is_none() {
                continue;
            }
            if let Some(accesses) = field_accesses(func, lp, slot, obj, region) {
                return Some(Plan {
                    obj,
                    field,
                    region,
                    accesses,
                });
            }
        }
    }
    None
}

/// The loads and stores of `slot` in the loop, if nothing else there touches its
/// region and every store writes a tagged value through `obj`.
fn field_accesses(
    func: &Func,
    lp: &Loop,
    slot: Slot,
    obj: Value,
    region: MemoryRegion,
) -> Option<HashSet<Inst>> {
    let none = Subst::default();
    let range = MemoryRanges::region(region);
    let mut accesses = HashSet::default();
    let mut barriers = Vec::new();
    let mut stored = HashSet::default();
    for &block in &lp.blocks {
        for &inst in &func.blocks[block].insts {
            let op = func.insts[inst].op;
            let args = func.args(inst);
            if op == Op::WriteBarrier {
                barriers.push((args[0], args[1]));
                continue;
            }
            match access(func, &none, inst) {
                Some((s, value)) if s == slot => {
                    if let Some(value) = value {
                        if args[0] != obj || VRepr::of_type(func.value_type(value)) != VRepr::Tagged
                        {
                            return None;
                        }
                        stored.insert(value);
                    }
                    accesses.insert(inst);
                }
                Some((Slot::Field { field, .. }, _)) if !matches!(slot, Slot::Field { field: f, .. } if f == field) =>
                    {}
                _ => {
                    if op.effects().reads.overlaps(range) || writes_existing(op).overlaps(range) {
                        return None;
                    }
                }
            }
        }
    }
    barriers
        .iter()
        .all(|&(o, v)| o != obj || stored.contains(&v))
        .then_some(accesses)
}

fn apply(func: &mut Func, lp: &Loop, plan: &Plan) {
    let (pre, _) = ensure_preheader(func, lp).expect("a reachable loop has an entry");
    let init = func
        .push_inst(
            pre,
            Op::Load {
                field: plan.field,
                region: plan.region,
            },
            &[plan.obj],
            Some(Type::Any),
            None,
        )
        .expect("a load has a result");
    let header_value = func.append_param(lp.header, Type::Any);
    func.edit_term(pre, |func, term| {
        term.for_each_edge_mut(|edge| {
            if edge.block == lp.header {
                edge.args.push(init, &mut func.pool);
            }
            true
        });
    });

    let preds = func.predecessors();
    let order: Vec<Block> = func
        .reverse_postorder()
        .into_iter()
        .filter(|&b| lp.member[b])
        .collect();
    let mut out: SecondaryMap<Block, Option<Value>> = SecondaryMap::new();
    let mut frames: HashMap<(FrameState, Value), FrameState> = HashMap::default();
    let mut with_store = |func: &mut Func, frame: FrameState, value: Value| {
        *frames.entry((frame, value)).or_insert_with(|| {
            let mut data = func.frames[frame].clone();
            data.stores.push(PendingStore {
                obj: plan.obj,
                word: plan.field,
                value,
            });
            func.push_frame(data)
        })
    };
    let mut subst = Subst::default();
    let mut joins: Vec<Block> = Vec::new();
    for &block in &order {
        let mut cur = if block == lp.header {
            header_value
        } else {
            let values: Vec<Value> = preds[block]
                .iter()
                .map(|&p| out[p].expect("a forward predecessor is done"))
                .collect();
            if values.iter().all(|&v| v == values[0]) {
                values[0]
            } else {
                joins.push(block);
                func.append_param(block, Type::Any)
            }
        };
        let mut dead: HashSet<Inst> = HashSet::default();
        for inst in func.blocks[block].insts.clone() {
            let op = func.insts[inst].op;
            if plan.accesses.contains(&inst) {
                match func.insts[inst].result {
                    Some(result) => subst.add(result, cur),
                    None => cur = *func.args(inst).last().expect("a store has a value"),
                }
                dead.insert(inst);
                continue;
            }
            if op == Op::WriteBarrier && func.args(inst)[0] == plan.obj {
                dead.insert(inst);
                continue;
            }
            if let Some(frame) = func.insts[inst].frame {
                func.insts[inst].frame = Some(with_store(func, frame, cur));
            }
        }
        func.blocks[block].insts.retain(|inst| !dead.contains(inst));
        if let Some(Terminator::Deopt { frame, unreached }) = func.blocks[block].term.clone() {
            let frame = with_store(func, frame, cur);
            func.set_terminator(block, Terminator::Deopt { frame, unreached });
        }
        out[block] = Some(cur);
    }

    for &block in &order {
        let value = out[block].expect("every loop block is done");
        for succ in func.successors(block) {
            if succ == lp.header || joins.contains(&succ) {
                func.edit_term(block, |func, term| {
                    term.for_each_edge_mut(|edge| {
                        if edge.block == succ {
                            edge.args.push(value, &mut func.pool);
                        }
                        true
                    });
                });
            } else if !lp.member[succ] {
                let targets = if preds[succ].len() == 1 {
                    vec![succ]
                } else {
                    split_exits(func, block, succ)
                };
                for target in targets {
                    for op in [
                        Op::Store {
                            field: plan.field,
                            region: plan.region,
                        },
                        Op::WriteBarrier,
                    ] {
                        func.push_inst(target, op, &[plan.obj, value], None, None);
                        let inst = func.blocks[target].insts.pop().expect("just pushed");
                        func.blocks[target].insts.insert(0, inst);
                    }
                }
            }
        }
    }
    replace_uses(func, &subst);
    unbox_checks(func, lp);
}

/// A block on each edge from `block` to `succ`, which has other predecessors.
fn split_exits(func: &mut Func, block: Block, succ: Block) -> Vec<Block> {
    let mut mids = Vec::new();
    func.edit_term(block, |func, term| {
        term.for_each_edge_mut(|edge| {
            if edge.block == succ {
                let args = edge.args.as_slice(&func.pool).to_vec();
                let mid = func.new_block();
                let onward = func.edge(succ, &args);
                func.set_terminator(mid, Terminator::Jump(onward));
                *edge = func.edge(mid, &[]);
                mids.push(mid);
            }
            true
        });
    });
    mids
}

/// `check.int64 (box.int64 x)` deopts only when `x` is outside the fixnum
/// range: promoted loads pass the boxed value along.
fn unbox_checks(func: &mut Func, lp: &Loop) {
    for &block in &lp.blocks {
        for inst in func.blocks[block].insts.clone() {
            if func.insts[inst].op != Op::CheckInt64 {
                continue;
            }
            let ValueDef::Inst(boxed) = func.value_def(func.args(inst)[0]) else {
                continue;
            };
            if func.insts[boxed].op == Op::Box(Repr::Int64) {
                let raw = func.args(boxed)[0];
                let data = &mut func.insts[inst];
                data.op = Op::CheckFitsI32;
                data.args = EntityList::from_slice(&[raw], &mut func.pool);
            }
        }
    }
}
