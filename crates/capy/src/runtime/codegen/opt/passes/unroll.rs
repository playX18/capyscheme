//! Unrolls canonical counted loops (counter step `±1`) by a factor of 2 or 4:
//! a new header tests the first and the last iteration of a group. A group cut
//! short enters the last header copy, which runs one iteration, so OSR entries
//! and leftover counts run the right number. Each iteration keeps the header's
//! guards and frame states. Calls may sit only in the builder's cold blocks.

use crate::runtime::codegen::opt::HashMap;

use cranelift_entity::{EntityList, SecondaryMap};

use super::PassOutcome;
use super::clone::FrameCloner;
use super::lcssa::form_lcssa;
use super::loops::{Loop, find_loops, induction_step, outside_uses_loop_values};
use super::range;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Cmp, Constant, Edge, Inst, Op, Terminator};
use crate::runtime::codegen::opt::ir::types::Type;

/// The largest loop, in hot instructions, that one run will duplicate.
const MAX_LOOP_INSTS: usize = 96;
/// The factor for a loop of at most `MAX_LOOP_INSTS / MAX_FACTOR` hot
/// instructions.
const MAX_FACTOR: usize = 4;

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let dom = func.dom_tree();
    let mut loops = find_loops(func, &dom);
    loops.sort_by_key(|lp| lp.blocks.len());
    let mut work = func.blocks.len();
    for lp in &loops {
        if let Some(mut plan) = plan_loop(func, lp) {
            // Duplicating the header replaces it on every path in, so values read outside
            // the loop go through exit-block parameters first. That retargets the exit
            // edge, so plan again.
            if outside_uses_loop_values(func, lp) {
                if !form_lcssa(func, lp) {
                    work += lp.blocks.len();
                    continue;
                }
                match plan_loop(func, lp) {
                    Some(replanned) => plan = replanned,
                    None => {
                        return PassOutcome {
                            changed: true,
                            work: work + func.insts.len(),
                        };
                    }
                }
            }
            log::debug!(
                target: crate::heap::logging::JIT_LOG_TARGET,
                " unroll: {}x the loop at {}",
                plan.factor,
                lp.header
            );
            apply(func, lp, plan);
            return PassOutcome {
                changed: true,
                work: work + func.insts.len(),
            };
        }
        work += lp.blocks.len();
    }
    PassOutcome {
        changed: false,
        work,
    }
}

/// The canonical loop shape this pass can duplicate.
struct Plan {
    cond: Value,
    step: i64,
    raw: Value,
    cmp: Cmp,
    counter_is_lhs: bool,
    bound: Value,
    continue_edge: Edge,
    exit_edge: Edge,
    /// Whether the header's continuation is the branch's `then` arm.
    continue_is_then: bool,
    /// The first deopting instruction's frame in the header, for the checked
    /// `i + step`.
    header_frame: Option<FrameState>,
    /// Whether the range proves `raw + step` fits `i64`, so the total add is
    /// enough.
    small: bool,
    factor: usize,
}

/// Whether the counted 2x unroller can take `lp`.
pub(super) fn counted(func: &Func, lp: &Loop) -> bool {
    plan_loop(func, lp).is_some()
}

/// The counter of a loop whose header branches on a comparison of a ±1
/// counter with an invariant bound.
pub(super) struct Counter {
    pub(super) cond: Value,
    pub(super) cmp: Cmp,
    pub(super) param: Value,
    /// The int64 view of the counter that the comparison reads.
    pub(super) raw: Value,
    pub(super) counter_is_lhs: bool,
    pub(super) bound: Value,
    pub(super) step: i64,
    pub(super) continue_edge: Edge,
    pub(super) exit_edge: Edge,
    pub(super) continue_is_then: bool,
}

/// Finds the [`Counter`] of `lp`, if its header has that shape.
pub(super) fn counter(func: &Func, lp: &Loop) -> Option<Counter> {
    let inst_block = super::loops::inst_blocks(func);
    let mut step = 0;
    let test =
        super::loops::exit_test(
            func,
            lp,
            &inst_block,
            &mut |index, bound| match induction_step(func, lp, lp.header, index) {
                Some(found) if found.delta.abs() == 1 => {
                    step = found.delta;
                    bound_invariant(func, lp, &inst_block, bound)
                }
                _ => false,
            },
        )?;
    Some(Counter {
        cond: test.cond,
        cmp: test.cmp,
        param: func.params(lp.header)[test.position],
        raw: test.raw,
        counter_is_lhs: test.counter_is_lhs,
        bound: test.bound,
        step,
        continue_edge: test.continue_edge,
        exit_edge: test.exit_edge,
        continue_is_then: test.continue_is_then,
    })
}

fn plan_loop(func: &Func, lp: &Loop) -> Option<Plan> {
    let header = lp.header;
    let body = lp.body();
    if body.is_empty() {
        return None;
    }
    let mut hot_size = 0;
    let mut size = 0;
    for &block in &lp.blocks {
        let cold = func.cold_blocks.contains(&block);
        if matches!(func.blocks[block].term, Some(Terminator::TailCall { .. })) {
            return None;
        }
        for &inst in &func.blocks[block].insts {
            let op = func.insts[inst].op;
            if op.is_call() && op != Op::Safepoint && !cold {
                return None;
            }
            size += 1;
            if !cold && !matches!(op, Op::Const(_)) {
                hot_size += 1;
            }
        }
    }
    if hot_size > MAX_LOOP_INSTS || size > 2 * MAX_LOOP_INSTS {
        return None;
    }

    let Counter {
        cond,
        cmp,
        raw,
        counter_is_lhs,
        bound,
        step,
        continue_edge,
        exit_edge,
        continue_is_then,
        ..
    } = counter(func, lp)?;

    let analysis = range::analyze(func);
    let small = analysis.fits_i32(header, raw);
    drop(analysis);
    let header_frame = func.blocks[header]
        .insts
        .iter()
        .find_map(|&inst| func.insts[inst].frame);
    if !small && header_frame.is_none() {
        return None;
    }

    // Testing the first and last iteration of a group proves the ones between
    // only for an ordering test.
    let factor = if matches!(cmp, Cmp::Eq | Cmp::Ne) || hot_size * MAX_FACTOR > MAX_LOOP_INSTS {
        2
    } else {
        MAX_FACTOR
    };

    Some(Plan {
        cond,
        step,
        raw,
        cmp,
        counter_is_lhs,
        bound,
        continue_edge,
        exit_edge,
        continue_is_then,
        header_frame,
        small,
        factor,
    })
}

/// Whether `value` has the same value on every iteration of `lp`.
pub(super) fn bound_invariant(
    func: &Func,
    lp: &Loop,
    inst_block: &SecondaryMap<Inst, Option<Block>>,
    value: Value,
) -> bool {
    fn check(
        func: &Func,
        lp: &Loop,
        inst_block: &SecondaryMap<Inst, Option<Block>>,
        value: Value,
        seen: &mut HashMap<Value, bool>,
    ) -> bool {
        if let Some(&known) = seen.get(&value) {
            return known;
        }
        seen.insert(value, false);
        let result = match func.value_def(value) {
            ValueDef::Param { .. } => super::loops::invariant(func, lp, inst_block, value),
            ValueDef::Inst(inst) => match inst_block[inst] {
                Some(block) if lp.member[block] => {
                    let data = &func.insts[inst];
                    let effects = data.op.effects();
                    // Pure operations and deterministic guards on invariant operands are
                    // invariant (they cannot fail on only some iterations); memory reads and
                    // calls are not.
                    !data.op.is_call()
                        && effects.writes.is_empty()
                        && effects.reads.is_empty()
                        && func
                            .args(inst)
                            .iter()
                            .all(|&arg| check(func, lp, inst_block, arg, seen))
                }
                _ => true,
            },
        };
        seen.insert(value, result);
        result
    }
    check(func, lp, inst_block, value, &mut HashMap::default())
}

fn apply(func: &mut Func, lp: &Loop, plan: Plan) {
    let header = lp.header;
    let body = lp.body();
    let header_params: Vec<Value> = func.params(header).to_vec();

    let (hot, hot_map, hot_frames) = clone_header(func, header);
    let copies: Vec<(Block, HashMap<Value, Value>)> = (1..plan.factor)
        .map(|_| {
            let (block, map, _) = clone_header(func, header);
            (block, map)
        })
        .collect();
    let check = func.new_block();

    let entries: Vec<Block> = (0..plan.factor)
        .map(|j| {
            let base = if j == 0 { &hot_map } else { &copies[j - 1].1 };
            let target = copies.get(j).map_or(hot, |&(block, _)| block);
            clone_body(func, &body, header, &base.clone(), target).0
        })
        .collect();

    let cond_hot = resolve(&hot_map, plan.cond);
    let exit_args = remap_args(func, &plan.exit_edge, |value| resolve(&hot_map, value));
    let exit_hot = Edge {
        block: plan.exit_edge.block,
        args: EntityList::from_slice(&exit_args, &mut func.pool),
    };
    let check_edge = func.edge(check, &[]);
    let hot_term = if plan.continue_is_then {
        Terminator::Branch {
            cond: cond_hot,
            then: check_edge,
            otherwise: exit_hot,
        }
    } else {
        Terminator::Branch {
            cond: cond_hot,
            then: exit_hot,
            otherwise: check_edge,
        }
    };
    func.set_terminator(hot, hot_term);

    let raw_hot = resolve(&hot_map, plan.raw);
    let bound_hot = resolve(&hot_map, plan.bound);
    let span = func
        .push_inst(
            check,
            Op::Const(Constant::Int64(plan.step * (plan.factor as i64 - 1))),
            &[],
            Some(Type::Int64),
            None,
        )
        .expect("a constant has a result");
    let frame = plan
        .header_frame
        .and_then(|frame| hot_frames.get(&frame).copied());
    let last = if plan.small {
        func.push_inst(check, Op::AddI64, &[raw_hot, span], Some(Type::Int64), None)
    } else {
        func.push_inst(
            check,
            Op::AddI64Ovf,
            &[raw_hot, span],
            Some(Type::Int64),
            frame,
        )
    }
    .expect("an add has a result");
    let operands = if plan.counter_is_lhs {
        [last, bound_hot]
    } else {
        [bound_hot, last]
    };
    let cond_last = func
        .push_inst(
            check,
            Op::CmpI64(plan.cmp),
            &operands,
            Some(Type::Bool),
            None,
        )
        .expect("a comparison has a result");
    let first_args = remap_args(func, &plan.continue_edge, |value| resolve(&hot_map, value));
    let group_edge = func.edge(entries[0], &first_args);
    let (single, _) = copies.last().expect("the factor is at least 2");
    let single = *single;
    let single_params: Vec<Value> = header_params
        .iter()
        .map(|&param| resolve(&hot_map, param))
        .collect();
    let single_edge = func.edge(single, &single_params);
    let check_term = if plan.continue_is_then {
        Terminator::Branch {
            cond: cond_last,
            then: group_edge,
            otherwise: single_edge,
        }
    } else {
        Terminator::Branch {
            cond: cond_last,
            then: single_edge,
            otherwise: group_edge,
        }
    };
    func.set_terminator(check, check_term);

    for (j, (copy, map)) in copies.iter().enumerate() {
        let args = remap_args(func, &plan.continue_edge, |value| resolve(map, value));
        let edge = Edge {
            block: entries[j + 1],
            args: EntityList::from_slice(&args, &mut func.pool),
        };
        func.set_terminator(*copy, Terminator::Jump(edge));
    }

    // Outside edges (the preheader and the OSR entry) now enter `hot`.
    for block in func.blocks.keys().collect::<Vec<_>>() {
        if !lp.member[block] {
            func.retarget(block, header, hot);
        }
    }
    for entry in &mut func.osr {
        if entry.header == header {
            entry.header = hot;
        }
    }
}

fn remap_args(func: &Func, edge: &Edge, resolve: impl Fn(Value) -> Value) -> Vec<Value> {
    func.edge_args(edge).iter().map(|&v| resolve(v)).collect()
}

fn resolve(map: &HashMap<Value, Value>, value: Value) -> Value {
    map.get(&value).copied().unwrap_or(value)
}

/// Clones a header block without its terminator. Returns the new block, the
/// value map, and the cloned frame states.
fn clone_header(
    func: &mut Func,
    old: Block,
) -> (
    Block,
    HashMap<Value, Value>,
    HashMap<FrameState, FrameState>,
) {
    let new = func.new_block();
    let mut map: HashMap<Value, Value> = HashMap::default();
    for &param in func.params(old).to_vec().iter() {
        let ty = func.value_type(param);
        let copy = func.append_param(new, ty);
        map.insert(param, copy);
    }
    let insts = func.blocks[old].insts.clone();
    let mut pending: Vec<(Inst, FrameState)> = Vec::new();
    for inst in insts {
        let data = func.insts[inst];
        let args: Vec<Value> = func.args(inst).iter().map(|&v| resolve(&map, v)).collect();
        let ty = data.result.map(|result| func.value_type(result));
        let copy = func.push_inst(new, data.op, &args, ty, None);
        if let (Some(result), Some(original)) = (copy, data.result) {
            map.insert(original, result);
        }
        if let Some(frame) = data.frame {
            pending.push((
                func.blocks[new].insts.last().copied().expect("just pushed"),
                frame,
            ));
        }
    }
    let mut cloner = FrameCloner::default();
    let mut frames = HashMap::default();
    for (inst, old_frame) in pending {
        let cloned = cloner.clone_frame(func, &|v| resolve(&map, v), old_frame);
        func.insts[inst].frame = Some(cloned);
        frames.insert(old_frame, cloned);
    }
    (new, map, frames)
}

/// Clones every block of `blocks`, redirecting edges into `header` at
/// `latch_target`. Returns the copy of the block `header`'s continue edge
/// names, which is the clone region's entry.
fn clone_body(
    func: &mut Func,
    blocks: &[Block],
    header: Block,
    base: &HashMap<Value, Value>,
    latch_target: Block,
) -> (Block, HashMap<Value, Value>) {
    let mut map: HashMap<Value, Value> = base.clone();
    let mut block_map: HashMap<Block, Block> = HashMap::default();
    for &block in blocks {
        let new = func.new_block();
        block_map.insert(block, new);
        if func.cold_blocks.contains(&block) {
            func.cold_blocks.insert(new);
        }
        for &param in func.params(block).to_vec().iter() {
            let ty = func.value_type(param);
            let copy = func.append_param(new, ty);
            map.insert(param, copy);
        }
    }
    // Instructions first, so every value a frame names is mapped.
    let mut pending: Vec<(Inst, FrameState)> = Vec::new();
    for &block in blocks {
        let new = block_map[&block];
        let insts = func.blocks[block].insts.clone();
        for inst in insts {
            let data = func.insts[inst];
            let args: Vec<Value> = func.args(inst).iter().map(|&v| resolve(&map, v)).collect();
            let ty = data.result.map(|result| func.value_type(result));
            let copy = func.push_inst(new, data.op, &args, ty, None);
            if let (Some(result), Some(original)) = (copy, data.result) {
                map.insert(original, result);
            }
            if let Some(frame) = data.frame {
                pending.push((
                    func.blocks[new].insts.last().copied().expect("just pushed"),
                    frame,
                ));
            }
        }
    }
    let mut cloner = FrameCloner::default();
    for (inst, old_frame) in pending {
        let cloned = cloner.clone_frame(func, &|v| resolve(&map, v), old_frame);
        func.insts[inst].frame = Some(cloned);
    }
    for &block in blocks {
        let new = block_map[&block];
        let Some(mut term) = func.blocks[block].term.clone() else {
            continue;
        };
        cloner.remap_term(func, &mut term, &|v| resolve(&map, v), &|target| {
            if target == header {
                latch_target
            } else {
                block_map.get(&target).copied().unwrap_or(target)
            }
        });
        func.blocks[new].term = Some(term);
    }
    // The entry the header's continue edge names.
    let entry = func.blocks[header]
        .term
        .as_ref()
        .and_then(|term| {
            term.edges()
                .into_iter()
                .map(|edge| edge.block)
                .find(|&target| block_map.contains_key(&target))
        })
        .and_then(|target| block_map.get(&target).copied())
        .expect("a planned loop has a body edge");
    (entry, map)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A frame whose chain has virtual objects in both frames. Cloning it
    /// through a value map rewrites the aliases and the fields, and keeps the
    /// entries' kinds and the sharing of one clone per original.
    #[test]
    fn cloning_a_frame_remaps_its_virtuals() {
        use crate::runtime::codegen::opt::ir::frame_state::{FrameStateData, VirtualObject};
        use crate::runtime::codegen::opt::ir::inst::RematKind;
        use crate::runtime::codegen::opt::ir::types::CodeRef;
        use crate::runtime::codegen::opt::passes::testutil::{const_any, push};
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let x = func.append_param(entry, Type::Any);
        let y = func.append_param(entry, Type::Any);
        let p = push(&mut func, entry, Op::Remat(RematKind::Pair), &[], Type::Any);
        let q = push(&mut func, entry, Op::Remat(RematKind::Pair), &[], Type::Any);
        let x2 = const_any(&mut func, entry, 0x10);
        let y2 = const_any(&mut func, entry, 0x20);
        let p2 = push(&mut func, entry, Op::Remat(RematKind::Pair), &[], Type::Any);
        let q2 = push(&mut func, entry, Op::Remat(RematKind::Pair), &[], Type::Any);
        let parent = func.push_frame(FrameStateData {
            stores: Vec::new(),
            code: CodeRef::from_u32(0),
            pc: 1,
            closure: x,
            registers: vec![(1, q)],
            parent: None,
            call_base: None,
            returned: None,
            rest: None,
            inline_site: None,
            virtuals: vec![VirtualObject {
                alias: q,
                kind: RematKind::Pair,
                fields: vec![y, x],
            }],
        });
        let inner = func.push_frame(FrameStateData {
            stores: Vec::new(),
            code: CodeRef::from_u32(0),
            pc: 2,
            closure: x,
            registers: vec![(1, p), (2, p)],
            parent: Some(parent),
            call_base: Some(0),
            returned: None,
            rest: None,
            inline_site: None,
            virtuals: vec![VirtualObject {
                alias: p,
                kind: RematKind::Pair,
                fields: vec![q, y],
            }],
        });
        let map: HashMap<Value, Value> = [(x, x2), (y, y2), (p, p2), (q, q2)].into_iter().collect();
        let lookup = |v| resolve(&map, v);
        let mut cloner = FrameCloner::default();
        let cloned = cloner.clone_frame(&mut func, &lookup, inner);
        assert_ne!(cloned, inner);
        let data = func.frames[cloned].clone();
        assert_eq!(data.closure, x2);
        assert_eq!(data.registers, vec![(1, p2), (2, p2)], "F3: one alias");
        assert_eq!(data.virtuals.len(), 1);
        assert_eq!(data.virtuals[0].alias, p2);
        assert_eq!(data.virtuals[0].kind, RematKind::Pair);
        assert_eq!(data.virtuals[0].fields, vec![q2, y2]);
        let cloned_parent = data.parent.expect("the parent is cloned too");
        assert_ne!(cloned_parent, parent);
        let up = &func.frames[cloned_parent];
        assert_eq!(up.virtuals[0].alias, q2);
        assert_eq!(up.virtuals[0].fields, vec![y2, x2]);
        // The original states are untouched.
        assert_eq!(func.frames[inner].virtuals[0].alias, p);
        assert_eq!(func.frames[parent].virtuals[0].fields, vec![y, x]);
        // A second request for the same frame shares the clone.
        assert_eq!(cloner.clone_frame(&mut func, &lookup, inner), cloned);
    }
}
