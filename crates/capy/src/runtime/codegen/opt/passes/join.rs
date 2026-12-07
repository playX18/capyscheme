//! Duplication of join points.
//!
//! A block with several ways in that ends in a branch is copied onto an
//! incoming edge whose arguments already decide that branch, so the copy's
//! branch folds and the edge goes straight to the arm it takes. A join is
//! copied only when nothing past it reads a value it defines, which keeps
//! every use dominated by its definition without placing new parameters.

use cranelift_entity::SecondaryMap;

use super::clone::FrameCloner;
use crate::runtime::codegen::opt::HashMap;
use crate::runtime::codegen::opt::ir::func::{Block, DomTree, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{EffectFlags, Inst, Terminator};

/// The most instructions a copied join may hold.
const MAX_INSTS: usize = 8;
/// The most edges one run gives a copy of their join.
const MAX_COPIES: usize = 16;

/// The joins that may be copied: reachable, entered more than once, not a
/// loop header or an entry, ending in a branch, and small enough.
pub(super) fn candidates(func: &Func, dom: &DomTree) -> Vec<Block> {
    let mut preds: SecondaryMap<Block, u32> = SecondaryMap::new();
    for &block in dom.rpo() {
        if let Some(term) = &func.blocks[block].term {
            for edge in term.edges() {
                preds[edge.block] += 1;
            }
        }
    }
    let mut reserved: Vec<Block> = func.osr.iter().map(|entry| entry.block).collect();
    reserved.extend(func.case_clauses.iter().map(|clause| clause.block));
    let mut joins: Vec<Block> = dom
        .rpo()
        .iter()
        .copied()
        .filter(|&block| {
            let data = &func.blocks[block];
            block != func.entry
                && preds[block] >= 2
                && !reserved.contains(&block)
                && matches!(data.term, Some(Terminator::Branch { .. }))
                && data.insts.len() <= MAX_INSTS
                && data.insts.iter().all(|&inst| copyable(func, inst))
        })
        .collect();
    // A loop header has a predecessor it dominates.
    joins.retain(|&join| {
        dom.rpo().iter().all(|&pred| {
            !dom.dominates(join, pred)
                || func.blocks[pred]
                    .term
                    .as_ref()
                    .is_none_or(|term| term.edges().iter().all(|edge| edge.block != join))
        })
    });
    let escaping = escaping(func, dom, &joins);
    joins.retain(|join| !escaping.contains(join));
    joins
}

fn copyable(func: &Func, inst: Inst) -> bool {
    let op = func.insts[inst].op;
    if op.is_call()
        || func.osr_checks.contains(&inst)
        || func.cell_checks.contains_key(&inst)
        || func.osr_unaliased.contains(&inst)
    {
        return false;
    }
    let effects = op.effects();
    effects.effect_free()
        || (op.can_deopt()
            && effects.causes.is_empty()
            && effects.writes.is_empty()
            && !effects.flags.contains(
                EffectFlags::MAY_CALL
                    .union(EffectFlags::TERMINAL)
                    .union(EffectFlags::WRITES_LOCAL_STATE)
                    .union(EffectFlags::WRITES_PINNED),
            ))
}

/// The joins some block other than themselves reads a value of.
fn escaping(func: &Func, dom: &DomTree, joins: &[Block]) -> Vec<Block> {
    let mut owner: HashMap<Value, Block> = HashMap::default();
    for &join in joins {
        for &param in func.params(join) {
            owner.insert(param, join);
        }
        for &inst in &func.blocks[join].insts {
            if let Some(result) = func.insts[inst].result {
                owner.insert(result, join);
            }
        }
    }
    let mut out = Vec::new();
    let mut note = |block: Block, value: Value| {
        if let Some(&join) = owner.get(&value)
            && join != block
            && !out.contains(&join)
        {
            out.push(join);
        }
    };
    for &block in dom.rpo() {
        let data = &func.blocks[block];
        for &inst in &data.insts {
            for &arg in func.args(inst) {
                note(block, arg);
            }
            if let Some(frame) = func.insts[inst].frame {
                for value in func.frame_values(frame) {
                    note(block, value);
                }
            }
        }
        if let Some(term) = &data.term {
            for value in func.terminator_uses(term) {
                note(block, value);
            }
            if let Terminator::TailCall { frame, .. } | Terminator::Deopt { frame, .. } = term {
                for value in func.frame_values(*frame) {
                    note(block, value);
                }
            }
        }
    }
    out
}

/// Copies each join onto the incoming edges `decides` accepts, given the
/// join, the source block and the edge's position among the source's edges.
/// Returns whether anything was copied.
pub(super) fn duplicate(
    func: &mut Func,
    joins: &[Block],
    mut decides: impl FnMut(&Func, Block, Block, usize) -> bool,
) -> bool {
    let mut sources: Vec<(Block, Block, usize)> = Vec::new();
    for (block, data) in func.blocks.iter() {
        let Some(term) = &data.term else {
            continue;
        };
        let edges = term.edges();
        for (position, edge) in edges.iter().enumerate() {
            let once = edges.iter().filter(|e| e.block == edge.block).count() == 1;
            if once && block != edge.block && joins.contains(&edge.block) {
                sources.push((edge.block, block, position));
            }
        }
    }
    let mut copies = 0;
    for (join, source, position) in sources {
        if copies == MAX_COPIES {
            break;
        }
        if decides(func, join, source, position) {
            copy_onto_edge(func, join, source, position);
            copies += 1;
        }
    }
    copies > 0
}

fn copy_onto_edge(func: &mut Func, join: Block, source: Block, position: usize) {
    let edge = func.blocks[source]
        .term
        .as_ref()
        .expect("a source has a terminator")
        .edges()[position];
    let mut map: HashMap<Value, Value> = func
        .params(join)
        .iter()
        .copied()
        .zip(func.edge_args(&edge).iter().copied())
        .collect();
    let copy = func.new_block();
    let mut frames = FrameCloner::default();
    for inst in func.blocks[join].insts.clone() {
        let data = func.insts[inst];
        let args: Vec<Value> = func
            .args(inst)
            .iter()
            .map(|value| map.get(value).copied().unwrap_or(*value))
            .collect();
        let lookup = |value: Value| map.get(&value).copied().unwrap_or(value);
        let frame = data
            .frame
            .map(|frame| frames.clone_frame(func, &lookup, frame));
        let ty = data.result.map(|result| func.value_type(result));
        let result = func.push_inst(copy, data.op, &args, ty, frame);
        if let (Some(old), Some(new)) = (data.result, result) {
            map.insert(old, new);
        }
    }
    let mut term = func.blocks[join]
        .term
        .clone()
        .expect("a join has a terminator");
    let lookup = |value: Value| map.get(&value).copied().unwrap_or(value);
    frames.remap_term(func, &mut term, &lookup, &|block| block);
    func.set_terminator(copy, term);
    if func.cold_blocks.contains(&join) {
        func.cold_blocks.insert(copy);
    }
    if let Some(hint) = func.branch_hints.get(&join).copied() {
        func.branch_hints.insert(copy, hint);
    }
    func.edit_term(source, |func, term| {
        let edge = term
            .edges_mut()
            .into_iter()
            .nth(position)
            .expect("the edge is still there");
        *edge = func.edge(copy, &[]);
    });
}

/// The parameter of `join` that `value` is, if it is one.
pub(super) fn param_index(func: &Func, join: Block, value: Value) -> Option<usize> {
    match func.value_def(value) {
        ValueDef::Param { block, index } if block == join => Some(index as usize),
        _ => None,
    }
}

/// Whether the branch ending `join` reads a raw boolean parameter that the
/// edge from `source` at `position` passes as a constant.
pub(super) fn constant_condition(func: &Func, join: Block, source: Block, position: usize) -> bool {
    let Some(Terminator::Branch { cond, .. }) = &func.blocks[join].term else {
        return false;
    };
    let Some(index) = param_index(func, join, *cond) else {
        return false;
    };
    let Some(term) = &func.blocks[source].term else {
        return false;
    };
    let edge = term.edges()[position];
    func.edge_args(&edge)
        .get(index)
        .is_some_and(|&arg| func.const_bits_of(arg).is_some())
}
