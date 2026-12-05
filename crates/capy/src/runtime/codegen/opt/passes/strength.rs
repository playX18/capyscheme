//! Strength reduction using range facts: multiplication by a power of two,
//! division by a constant, reassociation of constant adds and compares,
//! loop-counter products turned into carried values, and the floor shift
//! `(x - (x & (2^j - 1))) >> k`, which is `x >> k` for `j <= k`.

use crate::runtime::codegen::opt::HashMap;

use super::loops::Loop;
use super::loops::{canon, find_loops, induction_step, int_const};
use super::range;
use super::{PassOutcome, Subst, replace_uses};
use crate::runtime::codegen::opt::ir::frame_state::{FrameState, FrameStateData, VirtualObject};
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{BitOp, Constant, Inst, Op, ShiftKind, Terminator};
use crate::runtime::codegen::opt::ir::types::Type;
use cranelift_entity::{EntityList, SecondaryMap};

#[derive(Clone, Copy)]
enum Rep {
    Value(Value),
    Int32(i32),
    Int64(i64),
    /// The result is `base + delta`, or `0 - base` when `op` is a subtraction.
    AddConst {
        base: Value,
        delta: i64,
        op: Op,
        frame: Option<FrameState>,
    },
    /// The comparison keeps its operator, and its operands become `base` and a
    /// new immediate `constant`, in the original order.
    CompareShifted {
        base: Value,
        constant: i64,
        constant_first: bool,
    },
    /// `mod`, `rem` or `quot` by `2^shift`: a mask, or a shift biased toward zero
    /// that a `nonneg` operand does not need.
    PowerOfTwo {
        base: Value,
        shift: u8,
        quotient: bool,
        nonneg: bool,
    },
    /// The result is the one-operand `op` (a shift by an immediate) of
    /// `base`, with `frame` when `op` can deopt.
    Unary {
        op: Op,
        base: Value,
        frame: Option<FrameState>,
    },
    /// The result is `base * 2^k`, optionally negated, built by doubling
    /// with `op`.
    Double {
        base: Value,
        times: u32,
        negate: bool,
        op: Op,
        frame: Option<FrameState>,
    },
}

struct Plan {
    inst: Inst,
    block: Block,
    rep: Rep,
}

pub(super) fn run(func: &mut Func) -> PassOutcome {
    // Induction products first: a local rewrite would replace the multiply with
    // doublings before it can become one loop-carried add per iteration.
    let mut changed = induction_reduce(func);
    let analysis = range::analyze(func);
    let rpo = func.reverse_postorder();
    let mut plans: Vec<Plan> = Vec::new();
    let mut work = func.blocks.len();
    for &block in &rpo {
        let insts = func.blocks[block].insts.clone();
        for inst in insts {
            work += 1;
            if !func.insts[inst].op.has_result() {
                continue;
            }
            let Some(rep) = classify(func, &analysis, block, inst) else {
                continue;
            };
            plans.push(Plan { inst, block, rep });
        }
    }
    drop(analysis);

    let mut subst = Subst::default();
    let mut removed: Vec<(Block, Inst)> = Vec::new();
    for plan in &plans {
        let data = func.insts[plan.inst];
        let Some(result) = data.result else {
            continue;
        };
        let ty = func.value_type(result);
        if let Some(replaced) = apply(func, plan, ty, &mut subst)
            && replaced
        {
            removed.push((plan.block, plan.inst));
            changed = true;
        }
    }
    replace_uses(func, &subst);
    for (block, inst) in removed {
        work += 1;
        func.blocks[block]
            .insts
            .retain(|&candidate| candidate != inst);
    }
    PassOutcome { changed, work }
}

fn classify(func: &Func, analysis: &range::Analysis<'_>, block: Block, inst: Inst) -> Option<Rep> {
    let data = &func.insts[inst];
    let args = func.args(inst);
    let result = data.result?;
    let ty = func.value_type(result);
    let left = *args.first()?;
    if let Op::ShiftI64(ShiftKind::Sar, shift) | Op::ShiftI32(ShiftKind::Sar, shift) = data.op {
        return floor_shift_rep(func, data.op, left, shift);
    }
    // A checked shift whose operand range keeps the product in `i32`, for
    // example once a later round bounds a loop counter.
    if let Op::ShlI32Ovf(shift) = data.op {
        let (lo, hi) = analysis.range_of(block, left)?;
        let scale = 1i128 << shift;
        let fits = lo as i128 * scale >= i32::MIN as i128 && hi as i128 * scale <= i32::MAX as i128;
        return fits.then_some(Rep::Unary {
            op: Op::ShiftI32(ShiftKind::Shl, shift),
            base: left,
            frame: None,
        });
    }
    let right = *args.get(1)?;

    match data.op {
        Op::AddI64 | Op::AddI32Ovf => {
            if int_const(func, right) == Some(0) {
                Some(Rep::Value(left))
            } else if int_const(func, left) == Some(0) {
                Some(Rep::Value(right))
            } else if data.op == Op::AddI64 {
                let (value, outer) = constant_operand(func, left, right)?;
                reassociate(func, value, outer)
            } else {
                None
            }
        }
        Op::SubI64 | Op::SubI32Ovf => {
            if int_const(func, right) == Some(0) {
                Some(Rep::Value(left))
            } else if data.op == Op::SubI64 {
                let outer = int_const(func, right)?;
                reassociate(func, left, outer.wrapping_neg())
            } else {
                None
            }
        }
        Op::CmpI64(_) => compare_shifted(func, analysis, block, left, right),
        Op::MulI64 => {
            let (value, constant) = constant_operand(func, left, right)?;
            if ty == Type::Int64 && constant >= 4 && (constant as u64).is_power_of_two() {
                return Some(Rep::Unary {
                    op: Op::ShiftI64(ShiftKind::Shl, constant.trailing_zeros() as u8),
                    base: value,
                    frame: None,
                });
            }
            mul_rep(ty, value, constant)
        }
        Op::MulI32Ovf => {
            let (value, constant) = constant_operand(func, left, right)?;
            mul32_rep(func, analysis, block, value, constant, data.frame)
        }
        Op::QuotI64 | Op::RemI64 | Op::ModI64 | Op::QuotI32 | Op::RemI32 | Op::ModI32 => {
            // A divisor is never commutative: it must be the right operand.
            let constant = int_const(func, right)?;
            division_rep(
                func, analysis, block, ty, data.op, left, constant, data.frame,
            )
        }
        _ => None,
    }
}

/// `(x - (x & (2^j - 1))) >> k` as `x >> k`, for `j <= k`: the total
/// subtraction cannot wrap and clears only bits the shift drops.
fn floor_shift_rep(func: &Func, op: Op, value: Value, shift: u8) -> Option<Rep> {
    let (sub, and) = match op {
        Op::ShiftI64(..) => (Op::SubI64, Op::BitI64(BitOp::And)),
        _ => (Op::SubI32, Op::BitI32(BitOp::And)),
    };
    let inst = super::forward::def_inst(func, value)?;
    if func.insts[inst].op != sub {
        return None;
    }
    let &[x, low] = func.args(inst) else {
        return None;
    };
    let masked = super::forward::def_inst(func, low)?;
    if func.insts[masked].op != and {
        return None;
    }
    let mask_args = func.args(masked);
    let (other, mask) = constant_operand(func, mask_args[0], mask_args[1])?;
    if other != x || mask < 0 {
        return None;
    }
    // `mask + 1` is a power of two no larger than `2^shift`.
    let bits = (mask as u64).wrapping_add(1);
    if !bits.is_power_of_two() || bits.trailing_zeros() > u32::from(shift) {
        return None;
    }
    Some(Rep::Unary {
        op,
        base: x,
        frame: None,
    })
}

fn reassociate(func: &Func, value: Value, outer: i64) -> Option<Rep> {
    let (base, inner) = offset_of(func, value)?;
    let delta = inner.wrapping_add(outer);
    Some(if delta == 0 {
        Rep::Value(base)
    } else {
        Rep::AddConst {
            base,
            delta,
            op: Op::AddI64,
            frame: None,
        }
    })
}

/// `(base, c)` when `value` is `base + c` or `base - c` in the total i64 ops.
fn offset_of(func: &Func, value: Value) -> Option<(Value, i64)> {
    let inst = super::forward::def_inst(func, value)?;
    let args = func.args(inst);
    match func.insts[inst].op {
        Op::AddI64 => constant_operand(func, args[0], args[1]),
        Op::SubI64 => int_const(func, args[1]).map(|c| (args[0], c.wrapping_neg())),
        _ => None,
    }
}

/// `(x + c) cmp k` as `x cmp (k - c)`, when `x`'s range proves `x + c` does
/// not wrap and `k - c` is representable.
fn compare_shifted(
    func: &Func,
    analysis: &range::Analysis<'_>,
    block: Block,
    left: Value,
    right: Value,
) -> Option<Rep> {
    let (sum, constant, constant_first) = match (int_const(func, left), int_const(func, right)) {
        (None, Some(k)) => (left, k, false),
        (Some(k), None) => (right, k, true),
        _ => return None,
    };
    let (base, offset) = offset_of(func, sum)?;
    let (lo, hi) = analysis.range_of(block, base)?;
    let fits = |n: i128| i64::try_from(n).is_ok();
    if !fits(lo as i128 + offset as i128) || !fits(hi as i128 + offset as i128) {
        return None;
    }
    let shifted = constant.checked_sub(offset)?;
    Some(Rep::CompareShifted {
        base,
        constant: shifted,
        constant_first,
    })
}

/// The value and the constant when one operand of a binary op is an integer
/// constant.
fn constant_operand(func: &Func, left: Value, right: Value) -> Option<(Value, i64)> {
    if let Some(c) = int_const(func, right) {
        Some((left, c))
    } else {
        int_const(func, left).map(|c| (right, c))
    }
}

fn mul_rep(ty: Type, value: Value, constant: i64) -> Option<Rep> {
    if constant == 0 {
        return Some(match ty {
            Type::Int32 => Rep::Int32(0),
            _ => Rep::Int64(0),
        });
    }
    if constant == 1 {
        return Some(Rep::Value(value));
    }
    let magnitude = constant.unsigned_abs();
    if !magnitude.is_power_of_two() {
        return None;
    }
    // Doubling is `x + x`, never `x * x`: the latter would be squaring.
    Some(Rep::Double {
        base: value,
        times: magnitude.trailing_zeros(),
        negate: constant < 0,
        op: Op::AddI64,
        frame: None,
    })
}

/// The multiply rewrites for `mul.i32.ovf`, guarded by a range proof that no
/// doubling overflows.
fn mul32_rep(
    func: &Func,
    analysis: &range::Analysis<'_>,
    block: Block,
    value: Value,
    constant: i64,
    frame: Option<FrameState>,
) -> Option<Rep> {
    let _ = func;
    if constant == 0 {
        return Some(Rep::Int32(0));
    }
    if constant == 1 {
        return Some(Rep::Value(value));
    }
    let magnitude = constant.unsigned_abs();
    if !magnitude.is_power_of_two() {
        return None;
    }
    let times = magnitude.trailing_zeros();
    let range = analysis.range_of(block, value);
    // Every intermediate (and the final negation) must fit i32 for the
    // total forms.
    let fits = range.is_some_and(|(lo, hi)| {
        let scale = 1i128 << times;
        lo as i128 * scale >= i32::MIN as i128 && hi as i128 * scale <= i32::MAX as i128
    });
    if constant > 0 {
        // A product the range keeps in `i32` is a plain shift. Otherwise the
        // checked shift deopts exactly when the multiply would.
        return Some(Rep::Unary {
            op: if fits {
                Op::ShiftI32(ShiftKind::Shl, times as u8)
            } else {
                Op::ShlI32Ovf(times as u8)
            },
            base: value,
            frame: if fits { None } else { frame },
        });
    }
    let (lo, _) = range?;
    if !fits {
        return None;
    }
    let scale: i128 = 1 << times;
    if constant < 0 && lo as i128 * scale == i32::MIN as i128 {
        return None;
    }
    Some(Rep::Double {
        base: value,
        times,
        negate: constant < 0,
        op: Op::AddI32Ovf,
        frame,
    })
}

fn division_rep(
    func: &Func,
    analysis: &range::Analysis<'_>,
    block: Block,
    ty: Type,
    op: Op,
    value: Value,
    constant: i64,
    frame: Option<FrameState>,
) -> Option<Rep> {
    if constant == 0 {
        // Always deopts; leave the original guard alone.
        return None;
    }
    let int64 = matches!(ty, Type::Int64);
    let zero = || if int64 { Rep::Int64(0) } else { Rep::Int32(0) };

    match op {
        Op::QuotI64 | Op::QuotI32 => {
            if constant == 1 {
                return Some(Rep::Value(value));
            }
            if constant == -1 && excludes_min(analysis, func, block, value, ty) {
                return Some(negate_rep(value, ty, frame));
            }
            if magnitude_lt(analysis, block, value, constant) {
                return Some(zero());
            }
            power_of_two_rep(op, value, constant, nonneg(analysis, block, value))
        }
        Op::RemI64 | Op::RemI32 => {
            if constant == 1 || constant == -1 {
                return Some(zero());
            }
            if magnitude_lt(analysis, block, value, constant) {
                // The remainder of a value smaller than the divisor is the
                // value itself.
                return Some(Rep::Value(value));
            }
            // The remainder of a non-negative value takes its sign, so it is
            // the modulo, a mask for a power of two.
            if nonneg(analysis, block, value) {
                return power_of_two_rep(op, value, constant, true);
            }
            None
        }
        Op::ModI64 | Op::ModI32 => {
            if constant == 1 || constant == -1 {
                return Some(zero());
            }
            let Some(delta) = period_offset(analysis, block, value, constant, int64) else {
                return power_of_two_rep(op, value, constant, nonneg(analysis, block, value));
            };
            if delta == 0 {
                return Some(Rep::Value(value));
            }
            if int64 {
                Some(Rep::AddConst {
                    base: value,
                    delta,
                    op: Op::AddI64,
                    frame: None,
                })
            } else {
                let delta32 = i32::try_from(delta).ok()?;
                Some(Rep::AddConst {
                    base: value,
                    delta: delta32 as i64,
                    op: Op::AddI32Ovf,
                    frame,
                })
            }
        }
        _ => None,
    }
}

/// `mod`, `quot` and `rem` (non-negative operand) by a positive power of two
/// above one. `quot` adds `2^k - 1` to negative operands before the shift. No
/// frame is needed: such a divisor cannot fail.
fn power_of_two_rep(op: Op, value: Value, constant: i64, nonneg: bool) -> Option<Rep> {
    if constant < 2 || constant & (constant - 1) != 0 {
        return None;
    }
    let shift = constant.trailing_zeros() as u8;
    match op {
        Op::ModI64 | Op::ModI32 => Some(Rep::PowerOfTwo {
            base: value,
            shift,
            quotient: false,
            nonneg,
        }),
        Op::RemI64 | Op::RemI32 if nonneg => Some(Rep::PowerOfTwo {
            base: value,
            shift,
            quotient: false,
            nonneg,
        }),
        Op::QuotI64 | Op::QuotI32 => Some(Rep::PowerOfTwo {
            base: value,
            shift,
            quotient: true,
            nonneg,
        }),
        _ => None,
    }
}

fn nonneg(analysis: &range::Analysis<'_>, block: Block, value: Value) -> bool {
    analysis
        .range_of(block, value)
        .is_some_and(|(lo, _)| lo >= 0)
}

/// `0 - value`, as an `i64` total subtraction or a proved-safe `i32` one.
fn negate_rep(value: Value, ty: Type, frame: Option<FrameState>) -> Rep {
    Rep::AddConst {
        base: value,
        delta: 0,
        op: if matches!(ty, Type::Int64) {
            Op::SubI64
        } else {
            Op::SubI32Ovf
        },
        frame,
    }
}

fn excludes_min(
    analysis: &range::Analysis<'_>,
    _func: &Func,
    block: Block,
    value: Value,
    ty: Type,
) -> bool {
    let min = if matches!(ty, Type::Int32) {
        i32::MIN as i64
    } else {
        i64::MIN
    };
    matches!(analysis.range_of(block, value), Some((lo, hi)) if lo > min || hi < min)
}

/// Whether the range of `value` is strictly inside `(-|d|, |d|)`.
fn magnitude_lt(analysis: &range::Analysis<'_>, block: Block, value: Value, constant: i64) -> bool {
    let Some((lo, hi)) = analysis.range_of(block, value) else {
        return false;
    };
    let d = (constant as i128).abs();
    (lo as i128) > -d && (hi as i128) < d
}

/// The constant `delta` with `x mod d == x + delta` when the range of `x`
/// lies in one period of the modulo.
fn period_offset(
    analysis: &range::Analysis<'_>,
    block: Block,
    value: Value,
    constant: i64,
    int64: bool,
) -> Option<i64> {
    let (lo, hi) = analysis.range_of(block, value)?;
    let d = constant as i128;
    let k = floor_div(lo as i128, d);
    if floor_div(hi as i128, d) != k {
        return None;
    }
    let delta = i64::try_from(-k * d).ok()?;
    if !int64 {
        i32::try_from(delta).ok()?;
    }
    Some(delta)
}

fn floor_div(a: i128, b: i128) -> i128 {
    let q = a / b;
    let r = a % b;
    if r != 0 && (r < 0) != (b < 0) {
        q - 1
    } else {
        q
    }
}

/// Applies one planned rewrite. Returns `Some(true)` when the original
/// instruction was replaced and can be removed.
fn apply(func: &mut Func, plan: &Plan, ty: Type, subst: &mut Subst) -> Option<bool> {
    let result = func.insts[plan.inst].result?;
    match plan.rep {
        Rep::Value(value) => {
            subst.add(result, value);
            Some(true)
        }
        Rep::Int32(constant) => {
            if !matches!(ty, Type::Int32) {
                return None;
            }
            let data = &mut func.insts[plan.inst];
            data.op = Op::Const(Constant::Int32(constant));
            data.args = EntityList::new();
            data.frame = None;
            Some(false)
        }
        Rep::Int64(constant) => {
            if !matches!(ty, Type::Int64) {
                return None;
            }
            let data = &mut func.insts[plan.inst];
            data.op = Op::Const(Constant::Int64(constant));
            data.args = EntityList::new();
            data.frame = None;
            Some(false)
        }
        Rep::AddConst {
            base,
            delta,
            op,
            frame,
        } => {
            let block = plan.block;
            let start = func.blocks[block].insts.len();
            let constant = func.push_inst(
                block,
                Op::Const(constant_for(ty, delta)),
                &[],
                Some(ty),
                None,
            )?;
            let value = if matches!(op, Op::SubI64 | Op::SubI32Ovf) {
                let zero =
                    func.push_inst(block, Op::Const(constant_for(ty, 0)), &[], Some(ty), None)?;
                let _ = constant;
                func.push_inst(block, op, &[zero, base], Some(ty), frame)?
            } else {
                func.push_inst(block, op, &[base, constant], Some(ty), frame)?
            };
            move_new_insts(func, block, start, plan.inst);
            subst.add(result, value);
            Some(true)
        }
        Rep::CompareShifted {
            base,
            constant,
            constant_first,
        } => {
            let block = plan.block;
            let start = func.blocks[block].insts.len();
            let immediate = func.push_inst(
                block,
                Op::Const(Constant::Int64(constant)),
                &[],
                Some(Type::Int64),
                None,
            )?;
            move_new_insts(func, block, start, plan.inst);
            let args = if constant_first {
                [immediate, base]
            } else {
                [base, immediate]
            };
            func.insts[plan.inst].args = EntityList::from_slice(&args, &mut func.pool);
            Some(false)
        }
        Rep::PowerOfTwo {
            base,
            shift,
            quotient,
            nonneg,
        } => {
            let (sar, shr, add, and, width) = match ty {
                Type::Int64 => (
                    Op::ShiftI64(ShiftKind::Sar, 0),
                    Op::ShiftI64(ShiftKind::Shr, 0),
                    Op::AddI64,
                    Op::BitI64(BitOp::And),
                    64u8,
                ),
                Type::Int32 => (
                    Op::ShiftI32(ShiftKind::Sar, 0),
                    Op::ShiftI32(ShiftKind::Shr, 0),
                    Op::AddI32,
                    Op::BitI32(BitOp::And),
                    32u8,
                ),
                _ => return None,
            };
            let shift_op = |op: Op, n: u8| match op {
                Op::ShiftI64(kind, _) => Op::ShiftI64(kind, n),
                Op::ShiftI32(kind, _) => Op::ShiftI32(kind, n),
                other => other,
            };
            let block = plan.block;
            let start = func.blocks[block].insts.len();
            let lane = Some(ty);
            let result_value = if quotient {
                let dividend = if nonneg {
                    base
                } else {
                    let sign =
                        func.push_inst(block, shift_op(sar, width - 1), &[base], lane, None)?;
                    let bias =
                        func.push_inst(block, shift_op(shr, width - shift), &[sign], lane, None)?;
                    func.push_inst(block, add, &[base, bias], lane, None)?
                };
                func.push_inst(block, shift_op(sar, shift), &[dividend], lane, None)?
            } else {
                let mask = func.push_inst(
                    block,
                    Op::Const(constant_for(ty, (1i64 << shift) - 1)),
                    &[],
                    lane,
                    None,
                )?;
                func.push_inst(block, and, &[base, mask], lane, None)?
            };
            move_new_insts(func, block, start, plan.inst);
            subst.add(result, result_value);
            Some(true)
        }
        Rep::Unary { op, base, frame } => {
            let block = plan.block;
            let start = func.blocks[block].insts.len();
            let value = func.push_inst(block, op, &[base], Some(ty), frame)?;
            move_new_insts(func, block, start, plan.inst);
            subst.add(result, value);
            Some(true)
        }
        Rep::Double {
            base,
            times,
            negate,
            op,
            frame,
        } => {
            let block = plan.block;
            let start = func.blocks[block].insts.len();
            let mut current = base;
            for _ in 0..times {
                current = func.push_inst(block, op, &[current, current], Some(ty), frame)?;
            }
            if negate {
                let zero =
                    func.push_inst(block, Op::Const(constant_for(ty, 0)), &[], Some(ty), None)?;
                let sub = if matches!(ty, Type::Int32) {
                    Op::SubI32Ovf
                } else {
                    Op::SubI64
                };
                current = func.push_inst(block, sub, &[zero, current], Some(ty), frame)?;
            }
            move_new_insts(func, block, start, plan.inst);
            if current == result {
                return None;
            }
            subst.add(result, current);
            Some(true)
        }
    }
}

fn constant_for(ty: Type, value: i64) -> Constant {
    if matches!(ty, Type::Int32) {
        Constant::Int32(value as i32)
    } else {
        Constant::Int64(value)
    }
}

/// Moves the instructions appended after `start` to just before `anchor`, so
/// a rewritten value still dominates every later use in the block.
fn move_new_insts(func: &mut Func, block: Block, start: usize, anchor: Inst) {
    let insts = &mut func.blocks[block].insts;
    if start >= insts.len() {
        return;
    }
    let appended: Vec<Inst> = insts.split_off(start);
    if let Some(position) = insts.iter().position(|&inst| inst == anchor) {
        insts.splice(position..position, appended);
    } else {
        insts.extend(appended);
    }
}

fn induction_reduce(func: &mut Func) -> bool {
    let dom = func.dom_tree();
    let mut loops = find_loops(func, &dom);
    loops.sort_by_key(|lp| lp.blocks.len());
    for lp in &loops {
        let Some(action) = plan_induction(func, lp) else {
            continue;
        };
        apply_induction(func, lp, action);
        return true;
    }
    false
}

struct Induction {
    header: Block,
    /// `step * constant`, already checked to fit `i64`.
    delta: i64,
    mul: Inst,
    mul_block: Block,
    constant: i64,
    counter_index: usize,
    counter_type: Type,
    /// The edges into the header from outside the loop: predecessor and edge
    /// index in its terminator.
    outside: Vec<(Block, usize)>,
    /// The header frame state the seeded guard resumes at.
    frame: Option<FrameState>,
}

/// Finds a total `mul.i64` of a header counter with a constant.
fn plan_induction(func: &Func, lp: &Loop) -> Option<Induction> {
    let header = lp.header;
    let params = func.params(header);
    let inst_block = super::loops::inst_blocks(func);
    let header_frame = func.blocks[header]
        .insts
        .iter()
        .find_map(|&inst| func.insts[inst].frame);
    for (index, &param) in params.iter().enumerate() {
        let Some(step) = induction_step(func, lp, header, index) else {
            continue;
        };
        if step.delta == 0 {
            continue;
        }
        let counter_type = func.value_type(param);
        if counter_type != Type::Int64 && counter_type != Type::Any {
            continue;
        }
        // A tagged counter is unboxed in the seed block, which needs the
        // header's frame state and a frame whose values all map onto the
        // edge's arguments.
        if counter_type == Type::Any {
            let Some(frame) = header_frame else {
                continue;
            };
            if !entry_frame_ok(func, lp, &inst_block, frame, header) {
                continue;
            }
        }
        let mut outside: Vec<(Block, usize)> = Vec::new();
        for (pred, data) in func.blocks.iter() {
            if lp.member[pred] {
                continue;
            }
            let Some(term) = &data.term else {
                continue;
            };
            for (k, edge) in term.edges().iter().enumerate() {
                if edge.block == header {
                    outside.push((pred, k));
                }
            }
        }
        if outside.is_empty() {
            continue;
        }
        for &block in &lp.blocks {
            for &inst in &func.blocks[block].insts {
                if !matches!(func.insts[inst].op, Op::MulI64) {
                    continue;
                }
                let args = func.args(inst);
                if args.len() != 2 {
                    continue;
                }
                let Some((value, constant)) = constant_operand(func, args[0], args[1]) else {
                    continue;
                };
                if canon(func, value) != param
                    || func.value_type(value) != Type::Int64
                    || constant == 0
                    || constant == 1
                {
                    continue;
                }
                let Some(delta) = (step.delta as i128)
                    .checked_mul(constant as i128)
                    .and_then(|product| i64::try_from(product).ok())
                else {
                    continue;
                };
                return Some(Induction {
                    header,
                    delta,
                    mul: inst,
                    mul_block: block,
                    constant,
                    counter_index: index,
                    counter_type,
                    outside,
                    frame: if counter_type == Type::Any {
                        header_frame
                    } else {
                        None
                    },
                });
            }
        }
    }
    None
}

/// Whether every value of `frame` can be read on an edge into `header`: it is
/// a header parameter, or it is defined outside the loop (and so dominates
/// the header).
fn entry_frame_ok(
    func: &Func,
    lp: &Loop,
    inst_block: &SecondaryMap<Inst, Option<Block>>,
    frame: FrameState,
    header: Block,
) -> bool {
    let params = func.params(header);
    for value in func.frame_values(frame) {
        if params.contains(&value) {
            continue;
        }
        match func.value_def(value) {
            ValueDef::Param { block, .. } => {
                if lp.member[block] {
                    return false;
                }
            }
            ValueDef::Inst(inst) => {
                if inst_block[inst].is_some_and(|block| lp.member[block]) {
                    return false;
                }
            }
        }
    }
    true
}

fn apply_induction(func: &mut Func, lp: &Loop, action: Induction) {
    let Induction {
        header,
        delta,
        mul,
        mul_block,
        constant,
        counter_index,
        counter_type,
        outside,
        frame,
    } = action;
    let Some(mul_result) = func.insts[mul].result else {
        return;
    };
    let old_params: Vec<Value> = func.params(header).to_vec();
    let product = func.append_param(header, Type::Int64);

    // Every outside edge enters through a seed block that computes the
    // product once, then jumps to the header with the extra argument.
    for (pred, k) in outside {
        let seed = func.new_block();
        let seed_params: Vec<Value> = old_params
            .iter()
            .map(|&param| {
                let ty = func.value_type(param);
                func.append_param(seed, ty)
            })
            .collect();
        let counter = seed_params[counter_index];
        let raw = if counter_type == Type::Int64 {
            counter
        } else {
            let frame = clone_entry_frame(
                func,
                frame.expect("a tagged counter has a frame"),
                &old_params,
                &seed_params,
            );
            func.push_inst(
                seed,
                Op::CheckInt64,
                &[counter],
                Some(Type::Int64),
                Some(frame),
            )
            .expect("a check has a result")
        };
        let c = func
            .push_inst(
                seed,
                Op::Const(Constant::Int64(constant)),
                &[],
                Some(Type::Int64),
                None,
            )
            .expect("a constant has a result");
        let seeded = func
            .push_inst(seed, Op::MulI64, &[raw, c], Some(Type::Int64), None)
            .expect("a multiply has a result");
        let mut args = seed_params.clone();
        args.push(seeded);
        let jump = func.edge(header, &args);
        func.set_terminator(seed, Terminator::Jump(jump));
        func.edit_term(pred, |_, term| {
            if let Some(edge) = term.edges_mut().into_iter().nth(k) {
                edge.block = seed;
            }
        });
    }

    // Every back edge advances the product by `step * C`.
    let mut backs: Vec<(Block, usize)> = Vec::new();
    for (pred, data) in func.blocks.iter() {
        if !lp.member[pred] {
            continue;
        }
        let Some(term) = &data.term else {
            continue;
        };
        for (k, edge) in term.edges().iter().enumerate() {
            if edge.block == header {
                backs.push((pred, k));
            }
        }
    }
    for (pred, k) in backs {
        let constant = func
            .push_inst(
                pred,
                Op::Const(Constant::Int64(delta)),
                &[],
                Some(Type::Int64),
                None,
            )
            .expect("a constant has a result");
        let advanced = func
            .push_inst(
                pred,
                Op::AddI64,
                &[product, constant],
                Some(Type::Int64),
                None,
            )
            .expect("an add has a result");
        push_edge_arg(func, pred, k, advanced);
    }

    let mut subst = Subst::default();
    subst.add(mul_result, product);
    replace_uses(func, &subst);
    func.blocks[mul_block]
        .insts
        .retain(|&candidate| candidate != mul);
}

fn push_edge_arg(func: &mut Func, block: Block, k: usize, arg: Value) {
    func.edit_term(block, |func, term| {
        if let Some(edge) = term.edges_mut().into_iter().nth(k) {
            let mut args = func.edge_args(edge).to_vec();
            args.push(arg);
            edge.args = EntityList::from_slice(&args, &mut func.pool);
        }
    });
}

/// Clones a header frame state with each header parameter read as the matching
/// seed-block parameter.
fn clone_entry_frame(
    func: &mut Func,
    frame: FrameState,
    header_params: &[Value],
    seed_params: &[Value],
) -> FrameState {
    fn clone(
        func: &mut Func,
        frame: FrameState,
        header_params: &[Value],
        seed_params: &[Value],
        memo: &mut HashMap<FrameState, FrameState>,
    ) -> FrameState {
        if let Some(&cloned) = memo.get(&frame) {
            return cloned;
        }
        let data = func.frames[frame].clone();
        let resolve = |value: Value| {
            header_params
                .iter()
                .position(|&param| param == value)
                .map(|index| seed_params[index])
                .unwrap_or(value)
        };
        let closure = resolve(data.closure);
        let registers: Vec<(u32, Value)> = data
            .registers
            .iter()
            .map(|&(reg, value)| (reg, resolve(value)))
            .collect();
        let virtuals = data
            .virtuals
            .iter()
            .map(|object| VirtualObject {
                alias: resolve(object.alias),
                kind: object.kind,
                fields: object.fields.iter().map(|&f| resolve(f)).collect(),
            })
            .collect();
        let parent = data
            .parent
            .map(|parent| clone(func, parent, header_params, seed_params, memo));
        let cloned = func.push_frame(FrameStateData {
            stores: Vec::new(),
            code: data.code,
            pc: data.pc,
            closure,
            registers,
            parent,
            call_base: data.call_base,
            returned: data.returned,
            rest: data.rest,
            inline_site: data.inline_site,
            virtuals,
        });
        memo.insert(frame, cloned);
        cloned
    }
    let mut memo = HashMap::default();
    clone(func, frame, header_params, seed_params, &mut memo)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::inst::BitOp;
    use crate::runtime::codegen::opt::ir::verify::verify;
    use crate::runtime::codegen::opt::passes::testutil::{frame, push, ret};

    /// `(x mod c, x quot c)` for an i64 `x`, returned through `box.int64`.
    fn divide_by(c: i64) -> Func<'static> {
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let closure = func.append_param(entry, Type::Any);
        let x = func.append_param(entry, Type::Int64);
        let state = frame(&mut func, closure);
        let c = push(
            &mut func,
            entry,
            Op::Const(Constant::Int64(c)),
            &[],
            Type::Int64,
        );
        let m = func
            .push_inst(entry, Op::ModI64, &[x, c], Some(Type::Int64), Some(state))
            .unwrap();
        let q = func
            .push_inst(entry, Op::QuotI64, &[x, c], Some(Type::Int64), Some(state))
            .unwrap();
        let sum = push(&mut func, entry, Op::AddI64, &[m, q], Type::Int64);
        ret(&mut func, entry, sum);
        func
    }

    fn count(func: &Func<'_>, pred: impl Fn(Op) -> bool) -> usize {
        func.blocks
            .values()
            .flat_map(|data| data.insts.iter())
            .filter(|&&inst| pred(func.insts[inst].op))
            .count()
    }

    #[test]
    fn mod_and_quot_by_a_power_of_two_need_no_division() {
        let mut func = divide_by(8);
        verify(&func).expect("valid before");
        super::run(&mut func);
        verify(&func).expect("valid after");
        assert_eq!(count(&func, |op| matches!(op, Op::ModI64 | Op::QuotI64)), 0);
        assert_eq!(count(&func, |op| op == Op::BitI64(BitOp::And)), 1);
        assert_eq!(count(&func, |op| matches!(op, Op::ShiftI64(..))), 3);
    }

    #[test]
    fn mod_and_quot_by_other_constants_stay() {
        for c in [3, 6, 1000, -4] {
            let mut func = divide_by(c);
            super::run(&mut func);
            verify(&func).expect("valid after");
            assert_eq!(
                count(&func, |op| matches!(op, Op::ModI64 | Op::QuotI64)),
                2,
                "divisor {c}"
            );
        }
    }
}
