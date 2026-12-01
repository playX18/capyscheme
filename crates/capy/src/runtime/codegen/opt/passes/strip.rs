//! Strip mining of counted loops, to remove the safepoint poll from the loop
//! that does the work.
//!
//! A counted loop is split into an outer loop that polls and an inner loop
//! that runs at most one chunk of iterations without polling:
//!
//! ```text
//! O(i, xs): safepoint
//!           lim = i moved `chunk` steps toward n, not past it
//!           jump H(i, xs)
//! H(i, xs): ... br (i < lim) -> body, X
//! X:        br (i < n) -> O(i, xs), exit
//! ```
//!
//! This is Graal's `LoopSafepointPlacement` and HotSpot's loop strip mining.
//! The outer poll keeps every service of the original one (GC, interrupts,
//! preemption, kill, lazy invalidation) at an interval bounded by the chunk
//! size. Its frame is the header's poll frame read over the outer parameters,
//! so a deopt there resumes at the same bytecode state.
//!
//! A loop whose range facts bound the whole run to one chunk loses its polls
//! without the outer loop.
//!
//! A loop qualifies when it is innermost, makes no call, and its header
//! polls, writes nothing, and branches on a comparison of a raw int64
//! parameter `i` with a bound defined outside the loop. Every back edge must
//! move `i` by a constant of one sign, in the direction the comparison ends
//! the loop. Loops the unroller has already doubled qualify, since the deltas
//! are followed through the blocks of the loop. A loop that exits on
//! equality must step by exactly one.
//!
//! The pass runs once, after the pipeline has reached its fixed point:
//! predication, hoisting and unrolling all read the header's poll frame.

use std::collections::{HashMap, HashSet};

use super::PassOutcome;
use super::forward::def_inst;
use super::licm::entry_frame_in;
use super::loops::{Loop, canon, find_loops, inst_blocks, int_const, loop_defined, retarget};
use super::range;
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Cmp, Constant, Inst, Op, Terminator};
use crate::runtime::codegen::opt::ir::types::Type;

/// The largest step of one trip from the header back to it. Anything larger
/// would make the iterations between polls differ too much from the chunk.
const MAX_STEP: i64 = 16;

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let config = opt();
    if !config.strip_mine {
        return PassOutcome::default();
    }
    let chunk = i64::try_from(config.strip_chunk.max(1)).unwrap_or(i64::MAX);
    let dom = func.dom_tree();
    let loops = find_loops(func, &dom);
    let mut changed = false;
    let mut work = func.blocks.len();
    for lp in &loops {
        // Only innermost loops: transforming one leaves the others' block
        // sets as they were.
        let innermost = loops
            .iter()
            .all(|other| other.header == lp.header || !lp.member[other.header]);
        if !innermost {
            continue;
        }
        work += lp.blocks.len() + func.insts.len();
        changed |= strip_loop(func, lp, chunk);
    }
    PassOutcome { changed, work }
}

/// What [`strip_loop`] needs to know about a qualifying loop.
struct Shape {
    poll: FrameState,
    /// The position of the counter among the header parameters.
    position: usize,
    cond: Value,
    cmp: Cmp,
    counter_is_lhs: bool,
    bound: Value,
    /// `counter ? bound` while the loop continues.
    relation: Cmp,
    /// Whether the counter grows.
    up: bool,
    continue_is_then: bool,
}

fn swapped(cmp: Cmp) -> Cmp {
    match cmp {
        Cmp::Lt => Cmp::Gt,
        Cmp::Le => Cmp::Ge,
        Cmp::Gt => Cmp::Lt,
        Cmp::Ge => Cmp::Le,
        other => other,
    }
}

fn negated(cmp: Cmp) -> Cmp {
    match cmp {
        Cmp::Eq => Cmp::Ne,
        Cmp::Ne => Cmp::Eq,
        Cmp::Lt => Cmp::Ge,
        Cmp::Le => Cmp::Gt,
        Cmp::Gt => Cmp::Le,
        Cmp::Ge => Cmp::Lt,
    }
}

/// The smallest and largest amount `value` adds to the header parameter
/// `counter`, following the parameters of blocks inside the loop.
fn delta_of(
    func: &Func,
    lp: &Loop,
    counter: Value,
    value: Value,
    memo: &mut HashMap<Value, Option<(i64, i64)>>,
    depth: usize,
) -> Option<(i64, i64)> {
    let value = canon(func, value);
    if value == counter {
        return Some((0, 0));
    }
    if let Some(&known) = memo.get(&value) {
        return known;
    }
    if depth > 64 {
        return None;
    }
    // Break cycles. A value that depends on itself has no constant delta.
    memo.insert(value, None);
    let result = match func.value_def(value) {
        ValueDef::Param { block, index } => {
            if !lp.member[block] || block == lp.header {
                None
            } else {
                let mut joined: Option<(i64, i64)> = None;
                for &pred in &lp.blocks {
                    let Some(term) = &func.blocks[pred].term else {
                        continue;
                    };
                    for edge in term.edges() {
                        if edge.block != block {
                            continue;
                        }
                        let arg = *func.edge_args(&edge).get(index as usize)?;
                        let (lo, hi) = delta_of(func, lp, counter, arg, memo, depth + 1)?;
                        joined = Some(match joined {
                            None => (lo, hi),
                            Some((a, b)) => (a.min(lo), b.max(hi)),
                        });
                    }
                }
                joined
            }
        }
        ValueDef::Inst(inst) => {
            let args = func.args(inst);
            let (base, step) = match func.insts[inst].op {
                Op::AddI64 | Op::AddI64Ovf | Op::AddI32Ovf => {
                    match (int_const(func, args[1]), int_const(func, args[0])) {
                        (Some(c), _) => (args[0], c),
                        (None, Some(c)) => (args[1], c),
                        _ => return None,
                    }
                }
                Op::SubI64 | Op::SubI64Ovf | Op::SubI32Ovf => {
                    (args[0], int_const(func, args[1])?.checked_neg()?)
                }
                _ => return None,
            };
            let (lo, hi) = delta_of(func, lp, counter, base, memo, depth + 1)?;
            Some((lo.checked_add(step)?, hi.checked_add(step)?))
        }
    };
    memo.insert(value, result);
    result
}

/// The [`Shape`] of `lp`, if it qualifies.
fn shape(func: &Func, lp: &Loop) -> Option<Shape> {
    let header = lp.header;
    for &block in &lp.blocks {
        if matches!(func.blocks[block].term, Some(Terminator::TailCall { .. })) {
            return None;
        }
        let calls = func.blocks[block].insts.iter().any(|&inst| {
            let op = func.insts[inst].op;
            op.is_call() && op != Op::Safepoint
        });
        if calls {
            return None;
        }
    }

    let mut poll = None;
    for &inst in &func.blocks[header].insts {
        let op = func.insts[inst].op;
        if op == Op::Safepoint {
            poll = poll.or(func.insts[inst].frame);
        } else if !op.effects().writes.is_empty() {
            // `X` enters the header again after the outer poll, so the
            // header runs twice for that value of the counter.
            return None;
        }
    }
    let poll = poll?;

    let Some(Terminator::Branch {
        cond,
        then,
        otherwise,
    }) = &func.blocks[header].term
    else {
        return None;
    };
    let continue_is_then = lp.member[then.block];
    if continue_is_then == lp.member[otherwise.block] {
        return None;
    }
    let cond = *cond;
    let compare = def_inst(func, cond)?;
    let Op::CmpI64(cmp) = func.insts[compare].op else {
        return None;
    };
    let inst_block = inst_blocks(func);
    if inst_block[compare] != Some(header) {
        return None;
    }
    let args = func.args(compare);
    let outside = |value: Value| match func.value_def(value) {
        ValueDef::Param { block, .. } => !lp.member[block],
        ValueDef::Inst(def) => !inst_block[def].is_some_and(|block| lp.member[block]),
    };
    let params = func.params(header);
    let find = |value: Value| {
        let value = canon(func, value);
        params
            .iter()
            .position(|&p| p == value && func.value_type(p) == Type::Int64)
    };
    // The bound is defined outside the loop, or is a header parameter that no
    // back edge changes.
    let invariant =
        |value: Value| outside(value) || super::loops::header_param_invariant(func, lp, value);
    let (position, bound, counter_is_lhs) = match (find(args[0]), find(args[1])) {
        (Some(position), _) if invariant(args[1]) => (position, args[1], true),
        (_, Some(position)) if invariant(args[0]) => (position, args[0], false),
        _ => return None,
    };
    let mut relation = if counter_is_lhs { cmp } else { swapped(cmp) };
    if !continue_is_then {
        relation = negated(relation);
    }

    let counter = params[position];
    let mut memo = HashMap::new();
    let mut deltas: Option<(i64, i64)> = None;
    for &pred in &lp.blocks {
        let Some(term) = &func.blocks[pred].term else {
            continue;
        };
        for edge in term.edges() {
            if edge.block != header {
                continue;
            }
            let arg = *func.edge_args(&edge).get(position)?;
            let (lo, hi) = delta_of(func, lp, counter, arg, &mut memo, 0)?;
            deltas = Some(match deltas {
                None => (lo, hi),
                Some((a, b)) => (a.min(lo), b.max(hi)),
            });
        }
    }
    let (lo, hi) = deltas?;
    let up = if lo >= 1 && hi <= MAX_STEP {
        true
    } else if hi <= -1 && lo >= -MAX_STEP {
        false
    } else {
        return None;
    };
    match relation {
        Cmp::Lt | Cmp::Le if up => {}
        Cmp::Gt | Cmp::Ge if !up => {}
        Cmp::Ne if lo == hi && lo.abs() == 1 => {}
        _ => return None,
    }

    // The outer poll reads its frame over the outer parameters, so the frame
    // may name only header parameters, constants and values from outside.
    let defined = loop_defined(func, lp);
    let header_params: HashSet<Value> = params.iter().copied().collect();
    let unavailable = |value: Value| {
        defined.contains(&value)
            && !header_params.contains(&value)
            && !def_inst(func, value).is_some_and(|def| matches!(func.insts[def].op, Op::Const(_)))
    };
    if super::loops::frame_uses(func, poll, &unavailable) {
        return None;
    }

    Some(Shape {
        poll,
        position,
        cond,
        cmp,
        counter_is_lhs,
        bound,
        relation,
        up,
        continue_is_then,
    })
}

/// Whether range facts show the whole loop runs at most `chunk` iterations.
fn fits_one_chunk(func: &Func, lp: &Loop, shape: &Shape, chunk: i64) -> bool {
    if shape.relation == Cmp::Ne {
        return false;
    }
    let counter = func.params(lp.header)[shape.position];
    let analysis = range::analyze(func);
    let (Some(counter), Some(bound)) = (
        analysis.range_of(lp.header, counter),
        analysis.range_of(lp.header, shape.bound),
    ) else {
        return false;
    };
    let span = if shape.up {
        i128::from(bound.1) - i128::from(counter.0)
    } else {
        i128::from(counter.1) - i128::from(bound.0)
    };
    span <= i128::from(chunk)
}

fn remove_polls(func: &mut Func, lp: &Loop) {
    for &block in &lp.blocks {
        let insts: Vec<Inst> = func.blocks[block]
            .insts
            .iter()
            .copied()
            .filter(|&inst| func.insts[inst].op != Op::Safepoint)
            .collect();
        func.blocks[block].insts = insts;
    }
}

/// Appends to `block` the value the inner loop compares the counter with: at
/// most `chunk` steps from `start` toward `bound`, and never past it.
fn chunk_limit(
    func: &mut Func,
    block: Block,
    shape: &Shape,
    start: Value,
    bound: Value,
    chunk: i64,
) -> Value {
    fn emit(func: &mut Func, block: Block, op: Op, args: &[Value], ty: Type) -> Value {
        func.push_inst(block, op, args, Some(ty), None)
            .expect("the operation has a result")
    }
    let chunk = func.push_i64(block, chunk);
    let step = if shape.up { Op::AddI64 } else { Op::SubI64 };
    let far = emit(func, block, step, &[start, chunk], Type::Int64);
    if shape.relation == Cmp::Ne {
        // The distance to the bound in the direction of travel, with
        // wrapping, so a counter that is already past the bound keeps going
        // as it did before.
        let pair = if shape.up {
            [bound, start]
        } else {
            [start, bound]
        };
        let distance = emit(func, block, Op::SubI64, &pair, Type::Int64);
        let zero = emit(func, block, Op::Const(Constant::Int64(0)), &[], Type::Int64);
        let ahead = emit(
            func,
            block,
            Op::CmpI64(Cmp::Ge),
            &[distance, zero],
            Type::Bool,
        );
        let near = emit(
            func,
            block,
            Op::CmpI64(Cmp::Lt),
            &[distance, chunk],
            Type::Bool,
        );
        let within = emit(func, block, Op::Select, &[near, bound, far], Type::Int64);
        return emit(func, block, Op::Select, &[ahead, within, far], Type::Int64);
    }
    // `far` wrapped if it ended up behind `start`, and the bound is then less
    // than a chunk away. Both tests check whether one value comes before another
    // in the direction of travel.
    let before = if shape.up { Cmp::Lt } else { Cmp::Gt };
    let wrapped = emit(func, block, Op::CmpI64(before), &[far, start], Type::Bool);
    let closer = emit(func, block, Op::CmpI64(before), &[far, bound], Type::Bool);
    let near = emit(func, block, Op::Select, &[closer, far, bound], Type::Int64);
    emit(
        func,
        block,
        Op::Select,
        &[wrapped, bound, near],
        Type::Int64,
    )
}

fn strip_loop(func: &mut Func, lp: &Loop, chunk: i64) -> bool {
    let Some(shape) = shape(func, lp) else {
        return false;
    };
    if fits_one_chunk(func, lp, &shape, chunk) {
        remove_polls(func, lp);
        return true;
    }
    let header = lp.header;
    let header_params = func.params(header).to_vec();

    let outer = func.new_block();
    let outer_params: Vec<Value> = header_params
        .iter()
        .map(|&param| {
            let ty = func.value_type(param);
            func.append_param(outer, ty)
        })
        .collect();

    // Every way in from outside the loop now goes through the outer header.
    let entering: Vec<Block> = func
        .blocks
        .keys()
        .filter(|&block| block != outer && !lp.member[block])
        .collect();
    for block in entering {
        if let Some(term) = &mut func.blocks[block].term {
            retarget(term, header, outer);
        }
    }
    for entry in &mut func.osr {
        if entry.header == header {
            entry.header = outer;
        }
    }

    let frame = entry_frame_in(func, lp, outer, &outer_params, shape.poll);
    func.push_inst(outer, Op::Safepoint, &[], None, Some(frame));
    let start = outer_params[shape.position];
    let bound = match header_params.iter().position(|&p| p == shape.bound) {
        Some(index) => outer_params[index],
        None => shape.bound,
    };
    let limit = chunk_limit(func, outer, &shape, start, bound, chunk);
    let enter = func.edge(header, &outer_params);
    func.set_terminator(outer, Terminator::Jump(enter));

    remove_polls(func, lp);

    // The inner loop compares with the limit. `again` repeats the original
    // comparison, then either jumps to the outer loop to poll or leaves.
    let counter = header_params[shape.position];
    let operands = if shape.counter_is_lhs {
        [counter, limit]
    } else {
        [limit, counter]
    };
    let inner = func
        .push_inst(
            header,
            Op::CmpI64(shape.cmp),
            &operands,
            Some(Type::Bool),
            None,
        )
        .expect("a comparison has a result");
    let Some(Terminator::Branch {
        then, otherwise, ..
    }) = func.blocks[header].term.clone()
    else {
        unreachable!("the shape saw a branch here")
    };
    let (stay, leave) = if shape.continue_is_then {
        (then, otherwise)
    } else {
        (otherwise, then)
    };
    let again = func.new_block();
    let to_again = func.edge(again, &[]);
    let (then, otherwise) = if shape.continue_is_then {
        (stay, to_again)
    } else {
        (to_again, stay)
    };
    func.set_terminator(
        header,
        Terminator::Branch {
            cond: inner,
            then,
            otherwise,
        },
    );
    let back = func.edge(outer, &header_params);
    let (then, otherwise) = if shape.continue_is_then {
        (back, leave)
    } else {
        (leave, back)
    };
    func.set_terminator(
        again,
        Terminator::Branch {
            cond: shape.cond,
            then,
            otherwise,
        },
    );
    true
}
