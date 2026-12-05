//! Natural-loop discovery and the induction-value helpers shared by
//! [`licm`](super::licm), [`unroll`](super::unroll) and
//! [`strength`](super::strength).

use crate::runtime::codegen::opt::HashSet;

use cranelift_entity::SecondaryMap;

use super::forward::def_inst;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, DomTree, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Cmp, Constant, Edge, Inst, Op, Repr, Terminator};
use crate::runtime::codegen::opt::ir::types::Type;
use crate::runtime::objectmodel::Value as SchemeValue;

pub(super) struct Loop {
    pub(super) header: Block,
    pub(super) blocks: Vec<Block>,
    pub(super) member: SecondaryMap<Block, bool>,
}

impl Loop {
    pub(super) fn body(&self) -> Vec<Block> {
        self.blocks
            .iter()
            .copied()
            .filter(|&block| block != self.header)
            .collect()
    }
}

pub(super) fn find_loops(func: &Func, dom: &DomTree) -> Vec<Loop> {
    let rpo = dom.rpo();
    let mut preds: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    let mut latches: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    let mut headers = Vec::new();
    for &block in rpo {
        for succ in func.successors(block) {
            preds[succ].push(block);
            if dom.dominates(succ, block) {
                if latches[succ].is_empty() {
                    headers.push(succ);
                }
                if !latches[succ].contains(&block) {
                    latches[succ].push(block);
                }
            }
        }
    }

    let mut loops = Vec::new();
    for header in headers {
        // The entry has no outside predecessor to use as a preheader. It is
        // only a loop header after a self tail call, which this skips.
        if header == func.entry {
            continue;
        }
        let mut member: SecondaryMap<Block, bool> = SecondaryMap::new();
        member[header] = true;
        let mut stack = latches[header].clone();
        while let Some(block) = stack.pop() {
            if member[block] {
                continue;
            }
            member[block] = true;
            stack.extend(preds[block].iter().copied());
        }
        let blocks = rpo.iter().copied().filter(|&b| member[b]).collect();
        loops.push(Loop {
            header,
            blocks,
            member,
        });
    }
    loops
}

/// The state on entry to `block`: the frame of its first instruction that
/// polls or can deopt, if nothing before it has an effect. An edge guard into
/// `block` deopts with it, with the parameters replaced by the edge's arguments.
pub(super) fn entry_frame(func: &Func, block: Block) -> Option<FrameState> {
    for &inst in &func.blocks[block].insts {
        let data = &func.insts[inst];
        if data.op == Op::Safepoint || data.op.can_deopt() {
            return data.frame;
        }
        let effects = data.op.effects();
        if data.op.is_call() || !effects.writes.is_empty() || !effects.causes.is_empty() {
            return None;
        }
    }
    None
}

pub(super) fn inst_blocks(func: &Func) -> SecondaryMap<Inst, Option<Block>> {
    let mut map: SecondaryMap<Inst, Option<Block>> = SecondaryMap::new();
    for (block, data) in func.blocks.iter() {
        for &inst in &data.insts {
            map[inst] = Some(block);
        }
    }
    map
}

/// Whether header parameter `value` is the same on every iteration: each in-loop
/// edge passes it back. The caller must only accept definitions it chose to move.
pub(super) fn header_param_invariant(func: &Func, lp: &Loop, value: Value) -> bool {
    let ValueDef::Param { block, index } = func.value_def(value) else {
        return false;
    };
    if block != lp.header {
        return false;
    }
    let slot = index as usize;
    for &pred in &lp.blocks {
        let Some(term) = &func.blocks[pred].term else {
            continue;
        };
        for edge in term.edges() {
            if edge.block != lp.header {
                continue;
            }
            let Some(&arg) = func.edge_args(&edge).get(slot) else {
                return false;
            };
            if arg != value {
                return false;
            }
        }
    }
    true
}

/// Whether `value` is the same on every iteration of `lp`: defined outside
/// it, or a header parameter that every back edge passes through unchanged.
/// Constants live in the entry block, so they are always outside.
pub(super) fn invariant(
    func: &Func,
    lp: &Loop,
    inst_block: &SecondaryMap<Inst, Option<Block>>,
    value: Value,
) -> bool {
    match func.value_def(value) {
        ValueDef::Param { block, .. } => {
            !lp.member[block] || header_param_invariant(func, lp, value)
        }
        ValueDef::Inst(def) => !inst_block[def].is_some_and(|block| lp.member[block]),
    }
}

/// The preheader of `lp` (reused or created, outside edges retargeted) and the
/// values it passes to the header. `None` if no reachable edge enters from outside.
pub(super) fn ensure_preheader(func: &mut Func, lp: &Loop) -> Option<(Block, Vec<Value>)> {
    let header = lp.header;
    let live = super::reachable(func);
    let mut entering: Vec<Block> = Vec::new();
    for block in func.blocks.keys().collect::<Vec<_>>() {
        if !live[block] || lp.member[block] {
            continue;
        }
        if let Some(term) = &func.blocks[block].term {
            for edge in term.edges() {
                if edge.block == header && !entering.contains(&block) {
                    entering.push(block);
                }
            }
        }
    }
    if entering.is_empty() {
        return None;
    }
    let header_params: Vec<Value> = func.params(header).to_vec();
    match entering.as_slice() {
        [only] if matches!(func.blocks[*only].term, Some(Terminator::Jump(_))) => {
            let Some(Terminator::Jump(edge)) = &func.blocks[*only].term else {
                unreachable!("matched a jump above")
            };
            Some((*only, func.edge_args(edge).to_vec()))
        }
        _ => {
            let pre = func.new_block();
            let params: Vec<Value> = header_params
                .iter()
                .map(|&param| {
                    let ty = func.value_type(param);
                    func.append_param(pre, ty)
                })
                .collect();
            for &block in &entering {
                func.retarget(block, header, pre);
            }
            let edge = func.edge(header, &params);
            func.set_terminator(pre, Terminator::Jump(edge));
            Some((pre, params))
        }
    }
}

pub(super) fn loop_defined(func: &Func, lp: &Loop) -> HashSet<Value> {
    let mut defined: HashSet<Value> = HashSet::default();
    for &block in &lp.blocks {
        defined.extend(func.params(block).iter().copied());
        for &inst in &func.blocks[block].insts {
            if let Some(result) = func.insts[inst].result {
                defined.insert(result);
            }
        }
    }
    defined
}

/// Calls `f` on every value `block` reads: instruction operands, frame
/// states (with their parent chains), terminator operands and edge arguments.
pub(super) fn for_each_block_use(func: &Func, block: Block, f: &mut dyn FnMut(Value)) {
    fn frame(func: &Func, fs: FrameState, f: &mut dyn FnMut(Value)) {
        let data = &func.frames[fs];
        f(data.closure);
        for &(_, value) in &data.registers {
            f(value);
        }
        // A virtual object's fields are read at a deopt like registers.
        for object in &data.virtuals {
            for &field in &object.fields {
                f(field);
            }
        }
        if let Some(parent) = data.parent {
            frame(func, parent, f);
        }
    }
    let data = &func.blocks[block];
    for &inst in &data.insts {
        for &arg in func.args(inst) {
            f(arg);
        }
        if let Some(fs) = func.insts[inst].frame {
            frame(func, fs, f);
        }
    }
    if let Some(term) = &data.term {
        for value in func.terminator_uses(term) {
            f(value);
        }
        if let Some(fs) = term.frame() {
            frame(func, fs, f);
        }
    }
}

/// The values defined inside `lp` that a reachable block outside it reads,
/// in discovery order. Edge arguments of loop-to-outside edges belong to
/// loop blocks and are not counted, because cloning re-points them.
pub(super) fn outside_used_values(func: &Func, lp: &Loop) -> Vec<Value> {
    let defined = loop_defined(func, lp);
    let mut found: Vec<Value> = Vec::new();
    if defined.is_empty() {
        return found;
    }
    let live = super::reachable(func);
    let mut seen: HashSet<Value> = HashSet::default();
    for block in func.blocks.keys() {
        if lp.member[block] || !live[block] {
            continue;
        }
        for_each_block_use(func, block, &mut |value| {
            if defined.contains(&value) && seen.insert(value) {
                found.push(value);
            }
        });
    }
    found
}

/// Whether any block outside `lp` uses a value defined inside it directly.
/// [`lcssa::form_lcssa`](super::lcssa::form_lcssa) repairs such loops.
pub(super) fn outside_uses_loop_values(func: &Func, lp: &Loop) -> bool {
    !outside_used_values(func, lp).is_empty()
}

/// Whether a frame state names a value the check rejects, including the
/// parent chain of an inlined body.
pub(super) fn frame_uses(func: &Func, frame: FrameState, check: &dyn Fn(Value) -> bool) -> bool {
    let data = &func.frames[frame];
    if check(data.closure)
        || data.registers.iter().any(|&(_, value)| check(value))
        || data
            .virtuals
            .iter()
            .any(|object| object.fields.iter().any(|&field| check(field)))
    {
        return true;
    }
    data.parent
        .is_some_and(|parent| frame_uses(func, parent, check))
}

/// The canonical numeric value: guards and unboxing do not change the number.
pub(super) fn canon(func: &Func, mut value: Value) -> Value {
    for _ in 0..4096 {
        let Some(inst) = def_inst(func, value) else {
            break;
        };
        match func.insts[inst].op {
            Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Int32ToInt64 => value = func.args(inst)[0],
            Op::Int64ToInt32 if narrows_fixnum(func, func.args(inst)[0]) => {
                value = func.args(inst)[0]
            }
            _ => break,
        }
    }
    value
}

/// The immediate value of an integer constant, in either raw lane. A tagged
/// fixnum constant counts too.
pub(super) fn int_const(func: &Func, value: Value) -> Option<i64> {
    let inst = def_inst(func, value)?;
    match func.insts[inst].op {
        Op::Const(Constant::Int32(n)) => Some(n as i64),
        Op::Const(Constant::Int64(n)) => Some(n),
        Op::Const(Constant::Bits(bits)) => SchemeValue::from_raw(bits).int32().map(|n| n as i64),
        _ => None,
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Step {
    pub(super) delta: i64,
}

/// The constant step of header parameter `index` when every back edge adds it:
/// `add`/`sub` of the unboxed parameter, seen through boxes and fixnum guards.
pub(super) fn induction_step(func: &Func, lp: &Loop, header: Block, index: usize) -> Option<Step> {
    let param = func.params(header).get(index).copied()?;
    let mut delta: Option<i64> = None;
    let mut any = false;
    for pred in func.blocks.keys().collect::<Vec<_>>() {
        if !lp.member[pred] || pred == header {
            continue;
        }
        let Some(term) = &func.blocks[pred].term else {
            continue;
        };
        for edge in term.edges() {
            if edge.block != header {
                continue;
            }
            let arg = func.edge_args(&edge).get(index).copied()?;
            let delta_here = step_of(func, param, arg)?;
            any = true;
            match delta {
                None => delta = Some(delta_here),
                Some(previous) if previous == delta_here => {}
                Some(_) => return None,
            }
        }
    }
    if !any {
        return None;
    }
    Some(Step { delta: delta? })
}

/// Whether `value` is the result of a fixnum guard, so truncating it to
/// int32 keeps the number.
pub(super) fn narrows_fixnum(func: &Func, value: Value) -> bool {
    def_inst(func, value)
        .is_some_and(|inst| matches!(func.insts[inst].op, Op::CheckFitsI32 | Op::CheckInt64))
}

fn step_of(func: &Func, param: Value, mut value: Value) -> Option<i64> {
    // Unwrap the boxes and guards that retag the updated counter.
    for _ in 0..64 {
        let Some(inst) = def_inst(func, value) else {
            break;
        };
        match func.insts[inst].op {
            Op::Box(_)
            | Op::Unbox(_)
            | Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckBigIntFits64
            | Op::Int32ToInt64 => value = func.args(inst)[0],
            _ => break,
        }
    }
    let inst = def_inst(func, value)?;
    let args = func.args(inst);
    let (delta, base) = match func.insts[inst].op {
        Op::AddI64 | Op::AddI64Ovf | Op::AddI32Ovf => match (
            int_const(func, *args.get(1)?),
            int_const(func, *args.first()?),
        ) {
            (Some(c), _) => (c, args[0]),
            (None, Some(c)) => (c, args[1]),
            _ => return None,
        },
        Op::SubI64 | Op::SubI64Ovf | Op::SubI32Ovf => {
            let c = int_const(func, *args.get(1)?)?;
            (c.checked_neg()?, args[0])
        }
        _ => return None,
    };
    // The increment is relative to the parameter, directly or through its guard
    // chain. `base` is the raw value the header's comparison reads.
    if canon(func, base) != param {
        return None;
    }
    Some(delta)
}

/// The exit test of a loop whose header ends in a branch on
/// `CmpI64(counter, bound)`, where `counter` is an int64 header parameter.
pub(super) struct ExitTest {
    pub(super) cond: Value,
    pub(super) cmp: Cmp,
    /// The index of the counter among the header's parameters.
    pub(super) position: usize,
    /// The int64 view of the counter that the comparison reads.
    pub(super) raw: Value,
    pub(super) bound: Value,
    pub(super) counter_is_lhs: bool,
    pub(super) continue_edge: Edge,
    pub(super) exit_edge: Edge,
    pub(super) continue_is_then: bool,
}

/// Finds the [`ExitTest`] of `lp`. `accept` decides, for a header parameter
/// index and the other operand, whether that pair is the counter and its
/// bound; the first accepted pair wins, left operand first.
pub(super) fn exit_test(
    func: &Func,
    lp: &Loop,
    inst_block: &SecondaryMap<Inst, Option<Block>>,
    accept: &mut dyn FnMut(usize, Value) -> bool,
) -> Option<ExitTest> {
    let header = lp.header;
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
    let (continue_edge, exit_edge) = if continue_is_then {
        (*then, *otherwise)
    } else {
        (*otherwise, *then)
    };
    let cond = *cond;
    let compare = def_inst(func, cond)?;
    let Op::CmpI64(cmp) = func.insts[compare].op else {
        return None;
    };
    if inst_block[compare] != Some(header) {
        return None;
    }
    let args = func.args(compare);
    if args.len() != 2 {
        return None;
    }
    let params = func.params(header);
    let position = |value: Value| {
        let value = canon(func, value);
        params
            .iter()
            .position(|&p| p == value && func.value_type(p) == Type::Int64)
    };
    let (position, raw, bound, counter_is_lhs) =
        [(args[0], args[1], true), (args[1], args[0], false)]
            .into_iter()
            .find_map(|(raw, bound, lhs)| {
                let index = position(raw)?;
                accept(index, bound).then_some((index, raw, bound, lhs))
            })?;
    Some(ExitTest {
        cond,
        cmp,
        position,
        raw,
        bound,
        counter_is_lhs,
        continue_edge,
        exit_edge,
        continue_is_then,
    })
}
