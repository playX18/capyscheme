//! Control flow: jumps, fused tests, numeric compares, switches, loop headers.

use onlineasm::onlineasm;

use crate::bytecode::def::OpcodeId;
use crate::bytecode::def::{
    OpJump, OpJumpIfEq, OpJumpIfFalse, OpJumpIfFixnum, OpJumpIfGreater, OpJumpIfGreaterEqual,
    OpJumpIfLess, OpJumpIfLessEqual, OpJumpIfNotEq, OpJumpIfNotFixnum, OpJumpIfNotGreater,
    OpJumpIfNotGreaterEqual, OpJumpIfNotLess, OpJumpIfNotLessEqual, OpJumpIfNotNull,
    OpJumpIfNotNumberEqual, OpJumpIfNotPair, OpJumpIfNotUndefined, OpJumpIfNull,
    OpJumpIfNumberEqual, OpJumpIfPair, OpJumpIfTrue, OpJumpIfUndefined, OpSwitchChar,
    OpSwitchFixnum, OpSwitchSymbol,
};
use crate::runtime::codegen::masm::{Cmp, Masm};
use crate::runtime::codegen::stubs;
use crate::runtime::codegen::template::{
    ArithShape, Condition, Operand, SlowPath, TemplateContext, emit_branch_register_immediate,
    emit_branch_register_register, ftmp, metadata_field_offset, tmp,
};
use crate::runtime::interp::profile::BranchProfile;
use crate::runtime::interp::profile::{
    ARITH_FIX_FLON, ARITH_FIXNUMS, ARITH_FLON_FIX, ARITH_FLON_FLON,
};
use crate::runtime::objectmodel::Value;
use crate::runtime::sabi::{builtin_class_ids, regs};
use std::mem::offset_of;

/// Bumps the [`BranchProfile`] counter for the outcome `test` selects. `base` addresses the
/// profile shifted by `delta` bytes; `test` jumps to its label when the branch is
/// `jumps_when_taken`, and falls through otherwise.
fn count_branch(
    masm: &mut Masm,
    base: onlineasm::VReg,
    scratch: onlineasm::VReg,
    delta: i32,
    jumps_when_taken: bool,
    test: impl FnOnce(&mut Masm, onlineasm::Label),
) {
    let taken = offset_of!(BranchProfile, taken) as i32 + delta;
    let not_taken = offset_of!(BranchProfile, not_taken) as i32 + delta;
    let (jumped, fell) = if jumps_when_taken {
        (taken, not_taken)
    } else {
        (not_taken, taken)
    };
    let jump = masm.label();
    let done = masm.label();
    test(masm, jump);
    stubs::emit_bump_counter(masm, base, fell as usize, scratch);
    onlineasm!(*masm.assembler(); jmp {done};);
    masm.bind(jump);
    stubs::emit_bump_counter(masm, base, jumped as usize, scratch);
    masm.bind(done);
}

fn emit_compare_branch(
    masm: &mut Masm,
    cond: Condition,
    a: Operand,
    b: Operand,
    label: onlineasm::Label,
) {
    match (a, b) {
        (Operand::Register(a), Operand::Register(b)) => {
            emit_branch_register_register(masm, cond, a, b, label)
        }
        (Operand::Register(a), Operand::Immediate(b)) => {
            emit_branch_register_immediate(masm, cond, a, b, label)
        }
        _ => unreachable!("a counted branch compares a register with a register or constant"),
    }
}

/// Counts a branch in the metadata of kind `kind`, whose [`BranchProfile`] is field `field`.
fn count_test<C: TemplateContext>(
    masm: &mut Masm,
    context: &mut C,
    kind: usize,
    field: usize,
    jumps_when_taken: bool,
    test: impl FnOnce(&mut Masm, onlineasm::Label),
) {
    context.metadata(masm, kind, field, tmp::T0, tmp::T3);
    count_branch(masm, tmp::T0, tmp::T3, 0, jumps_when_taken, test);
}

/// `branch_if` that first counts the outcome in the instruction's branch profile.
fn counted_branch_if<C: TemplateContext>(
    masm: &mut Masm,
    context: &mut C,
    (kind, field): (usize, usize),
    cond: Condition,
    a: Operand,
    b: Operand,
    target: usize,
) {
    if context.counts_branches() {
        count_test(masm, context, kind, field, true, |masm, label| {
            emit_compare_branch(masm, cond, a, b, label)
        });
    }
    context.branch_if(masm, cond, a, b, target);
}

pub fn op_jump<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.jump(masm, OpJump::OPERAND_TARGET);
}

pub fn op_jump_if_true<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfTrue::OPERAND_COND, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (OpJumpIfTrue::METADATA_KIND, OpJumpIfTrue::METADATA_BRANCH),
        Condition::Ne,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_FALSE),
        OpJumpIfTrue::OPERAND_TARGET,
    );
}

pub fn op_jump_if_false<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfFalse::OPERAND_COND, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (OpJumpIfFalse::METADATA_KIND, OpJumpIfFalse::METADATA_BRANCH),
        Condition::Eq,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_FALSE),
        OpJumpIfFalse::OPERAND_TARGET,
    );
}

pub fn op_jump_if_null<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNull::OPERAND_SRC, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (OpJumpIfNull::METADATA_KIND, OpJumpIfNull::METADATA_BRANCH),
        Condition::Eq,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_NULL),
        OpJumpIfNull::OPERAND_TARGET,
    );
}

pub fn op_jump_if_not_null<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNotNull::OPERAND_SRC, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (
            OpJumpIfNotNull::METADATA_KIND,
            OpJumpIfNotNull::METADATA_BRANCH,
        ),
        Condition::Ne,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_NULL),
        OpJumpIfNotNull::OPERAND_TARGET,
    );
}

pub fn op_jump_if_pair<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfPair::OPERAND_SRC, tmp::T1);
    if context.counts_branches() {
        count_test(
            masm,
            context,
            OpJumpIfPair::METADATA_KIND,
            OpJumpIfPair::METADATA_BRANCH,
            false,
            |masm, label| pair_test(masm, tmp::T1, tmp::T3, label),
        );
    }
    let fall = masm.label();
    pair_test(masm, tmp::T1, tmp::T0, fall);
    context.jump(masm, OpJumpIfPair::OPERAND_TARGET);
    masm.bind(fall);
    context.next(masm);
}

pub fn op_jump_if_not_pair<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNotPair::OPERAND_SRC, tmp::T1);
    if context.counts_branches() {
        count_test(
            masm,
            context,
            OpJumpIfNotPair::METADATA_KIND,
            OpJumpIfNotPair::METADATA_BRANCH,
            true,
            |masm, label| pair_test(masm, tmp::T1, tmp::T3, label),
        );
    }
    let taken = masm.label();
    pair_test(masm, tmp::T1, tmp::T0, taken);
    context.next(masm);
    context.slow_jump(masm, taken, OpJumpIfNotPair::OPERAND_TARGET);
}

fn pair_test(
    masm: &mut Masm,
    val: onlineasm::VReg,
    tmp: onlineasm::VReg,
    not_pair: onlineasm::Label,
) {
    masm.branch_not_heap_class(val, builtin_class_ids::PAIR, tmp, not_pair);
}

pub fn op_jump_if_fixnum<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfFixnum::OPERAND_SRC, tmp::T1);
    let taken = masm.label();
    let number_tag = regs::NUMBER_TAG;
    if context.counts_branches() {
        count_test(
            masm,
            context,
            OpJumpIfFixnum::METADATA_KIND,
            OpJumpIfFixnum::METADATA_BRANCH,
            true,
            |masm, label| {
                onlineasm!(*masm.assembler(); bqaeq {tmp::T1}, {number_tag}, {label};);
            },
        );
    }
    onlineasm!(*masm.assembler();
        bqaeq {tmp::T1}, {number_tag}, {taken};
    );
    context.next(masm);
    context.slow_jump(masm, taken, OpJumpIfFixnum::OPERAND_TARGET);
}

pub fn op_jump_if_not_fixnum<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNotFixnum::OPERAND_SRC, tmp::T1);
    let taken = masm.label();
    let number_tag = regs::NUMBER_TAG;
    if context.counts_branches() {
        count_test(
            masm,
            context,
            OpJumpIfNotFixnum::METADATA_KIND,
            OpJumpIfNotFixnum::METADATA_BRANCH,
            true,
            |masm, label| {
                onlineasm!(*masm.assembler(); bqb {tmp::T1}, {number_tag}, {label};);
            },
        );
    }
    onlineasm!(*masm.assembler();
        bqb {tmp::T1}, {number_tag}, {taken};
    );
    context.next(masm);
    context.slow_jump(masm, taken, OpJumpIfNotFixnum::OPERAND_TARGET);
}

pub fn op_jump_if_undefined<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfUndefined::OPERAND_SRC, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (
            OpJumpIfUndefined::METADATA_KIND,
            OpJumpIfUndefined::METADATA_BRANCH,
        ),
        Condition::Eq,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_UNDEFINED),
        OpJumpIfUndefined::OPERAND_TARGET,
    );
}

pub fn op_jump_if_not_undefined<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNotUndefined::OPERAND_SRC, tmp::T1);
    counted_branch_if(
        masm,
        context,
        (
            OpJumpIfNotUndefined::METADATA_KIND,
            OpJumpIfNotUndefined::METADATA_BRANCH,
        ),
        Condition::Ne,
        Operand::Register(tmp::T1),
        Operand::Immediate(Value::VALUE_UNDEFINED),
        OpJumpIfNotUndefined::OPERAND_TARGET,
    );
}

pub fn op_jump_if_eq<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfEq::OPERAND_LHS, tmp::T1);
    context.load_register(masm, OpJumpIfEq::OPERAND_RHS, tmp::T2);
    counted_branch_if(
        masm,
        context,
        (OpJumpIfEq::METADATA_KIND, OpJumpIfEq::METADATA_BRANCH),
        Condition::Eq,
        Operand::Register(tmp::T1),
        Operand::Register(tmp::T2),
        OpJumpIfEq::OPERAND_TARGET,
    );
}

pub fn op_jump_if_not_eq<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.load_register(masm, OpJumpIfNotEq::OPERAND_LHS, tmp::T1);
    context.load_register(masm, OpJumpIfNotEq::OPERAND_RHS, tmp::T2);
    counted_branch_if(
        masm,
        context,
        (OpJumpIfNotEq::METADATA_KIND, OpJumpIfNotEq::METADATA_BRANCH),
        Condition::Ne,
        Operand::Register(tmp::T1),
        Operand::Register(tmp::T2),
        OpJumpIfNotEq::OPERAND_TARGET,
    );
}

macro_rules! numeric_jump {
    ($name:ident, $Op:ident, $cond:expr, $taken:expr, $jump:expr) => {
        pub fn $name<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
            let slow = masm.label();
            let spec = context.arith_site($Op::METADATA_KIND, $Op::METADATA_PROFILE);
            let shape = spec.shape;
            if shape.is_deferred() {
                context.slow_entry(masm, &spec, SlowPath::CompareJump);
                return;
            }
            let both = shape == ArithShape::Full;
            let flonum = masm.label();
            let lhs_flonum = masm.label();
            let rhs_fixnum = masm.label();
            let compared = masm.label();
            context.load_register(masm, $Op::OPERAND_LHS, tmp::T1);
            context.load_register(masm, $Op::OPERAND_RHS, tmp::T2);
            if context.profiling() {
                context.metadata(
                    masm,
                    $Op::METADATA_KIND,
                    $Op::METADATA_PROFILE,
                    tmp::T0,
                    tmp::T3,
                );
            }
            if both {
                masm.check_fixnums(tmp::T1, tmp::T2, tmp::T3, flonum);
            } else if shape.emit_fixnum() {
                masm.check_fixnums(tmp::T1, tmp::T2, tmp::T3, slow);
            }
            let to_branch = (metadata_field_offset(OpcodeId::$Op, $Op::METADATA_BRANCH)
                - metadata_field_offset(OpcodeId::$Op, $Op::METADATA_PROFILE)) as i32;
            if shape.emit_fixnum() {
                masm.maybe_or_profile_immediate(context.profiling(), tmp::T0, ARITH_FIXNUMS, tmp::T3);
                if context.counts_branches() {
                    count_branch(masm, tmp::T0, tmp::T3, to_branch, true, |masm, label| {
                        emit_branch_register_register(masm, $cond, tmp::T1, tmp::T2, label)
                    });
                }
                context.branch_if(
                    masm,
                    $cond,
                    Operand::Register(tmp::T1),
                    Operand::Register(tmp::T2),
                    $Op::OPERAND_TARGET,
                );
            }
            if both {
                masm.bind(flonum);
            }
            if shape.emit_flonum() {
                if both {
                    masm.branch_if_not_fixnum(tmp::T1, tmp::T3, lhs_flonum);
                    masm.branch_if_not_double(tmp::T2, tmp::T3, slow);
                    masm.maybe_or_profile_immediate(context.profiling(), tmp::T0, ARITH_FIX_FLON, tmp::T3);
                    masm.fixnum_to_double(ftmp::F0, tmp::T1);
                    masm.unbox_double_fpr(ftmp::F1, tmp::T2, tmp::T3);
                    onlineasm!(*masm.assembler();
                        jmp {compared};
                    );
                    masm.bind(lhs_flonum);
                    masm.branch_if_not_double(tmp::T1, tmp::T3, slow);
                    masm.branch_if_fixnum(tmp::T2, tmp::T3, rhs_fixnum);
                    masm.branch_if_not_double(tmp::T2, tmp::T3, slow);
                    masm.maybe_or_profile_immediate(context.profiling(), tmp::T0, ARITH_FLON_FLON, tmp::T3);
                    masm.unbox_double_fpr(ftmp::F0, tmp::T1, tmp::T3);
                    masm.unbox_double_fpr(ftmp::F1, tmp::T2, tmp::T3);
                    onlineasm!(*masm.assembler();
                        jmp {compared};
                    );
                    masm.bind(rhs_fixnum);
                    masm.maybe_or_profile_immediate(context.profiling(), tmp::T0, ARITH_FLON_FIX, tmp::T3);
                    masm.unbox_double_fpr(ftmp::F0, tmp::T1, tmp::T3);
                    masm.fixnum_to_double(ftmp::F1, tmp::T2);
                    masm.bind(compared);
                } else {
                    masm.branch_if_not_double(tmp::T1, tmp::T3, slow);
                    masm.branch_if_not_double(tmp::T2, tmp::T3, slow);
                    masm.maybe_or_profile_immediate(context.profiling(), tmp::T0, ARITH_FLON_FLON, tmp::T3);
                    masm.unbox_double_fpr(ftmp::F0, tmp::T1, tmp::T3);
                    masm.unbox_double_fpr(ftmp::F1, tmp::T2, tmp::T3);
                }
                masm.flonum_cmp_bool(tmp::T3, ftmp::F0, ftmp::F1, $taken);
                if context.counts_branches() {
                    count_branch(masm, tmp::T0, tmp::T1, to_branch, true, |masm, label| {
                        emit_branch_register_immediate(masm, $jump, tmp::T3, Value::VALUE_FALSE, label)
                    });
                }
                context.branch_if(
                    masm,
                    $jump,
                    Operand::Register(tmp::T3),
                    Operand::Immediate(Value::VALUE_FALSE),
                    $Op::OPERAND_TARGET,
                );
            }
            context.slow_site(masm, slow, &spec, SlowPath::CompareJump);
        }
    };
}

numeric_jump!(
    op_jump_if_less,
    OpJumpIfLess,
    Condition::Lt32,
    Cmp::Lt,
    Condition::Ne
);
numeric_jump!(
    op_jump_if_less_equal,
    OpJumpIfLessEqual,
    Condition::Le32,
    Cmp::Le,
    Condition::Ne
);
numeric_jump!(
    op_jump_if_number_equal,
    OpJumpIfNumberEqual,
    Condition::Eq32,
    Cmp::Eq,
    Condition::Ne
);
numeric_jump!(
    op_jump_if_greater_equal,
    OpJumpIfGreaterEqual,
    Condition::Ge32,
    Cmp::Ge,
    Condition::Ne
);
numeric_jump!(
    op_jump_if_greater,
    OpJumpIfGreater,
    Condition::Gt32,
    Cmp::Gt,
    Condition::Ne
);
numeric_jump!(
    op_jump_if_not_less,
    OpJumpIfNotLess,
    Condition::Ge32,
    Cmp::Lt,
    Condition::Eq
);
numeric_jump!(
    op_jump_if_not_less_equal,
    OpJumpIfNotLessEqual,
    Condition::Gt32,
    Cmp::Le,
    Condition::Eq
);
numeric_jump!(
    op_jump_if_not_number_equal,
    OpJumpIfNotNumberEqual,
    Condition::Ne32,
    Cmp::Eq,
    Condition::Eq
);
numeric_jump!(
    op_jump_if_not_greater_equal,
    OpJumpIfNotGreaterEqual,
    Condition::Lt32,
    Cmp::Ge,
    Condition::Eq
);
numeric_jump!(
    op_jump_if_not_greater,
    OpJumpIfNotGreater,
    Condition::Le32,
    Cmp::Gt,
    Condition::Eq
);

pub fn op_switch_fixnum<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.switch_int(
        masm,
        OpSwitchFixnum::OPERAND_SRC,
        OpSwitchFixnum::OPERAND_TABLE,
        false,
    );
}

pub fn op_switch_char<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.switch_int(
        masm,
        OpSwitchChar::OPERAND_SRC,
        OpSwitchChar::OPERAND_TABLE,
        true,
    );
}

pub fn op_switch_symbol<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    context.switch_sym(
        masm,
        OpSwitchSymbol::OPERAND_SRC,
        OpSwitchSymbol::OPERAND_TABLE,
    );
}

pub fn op_loop_hint<C: TemplateContext>(masm: &mut Masm, context: &mut C) {
    let (yield_slow, hot_slow) = (masm.label(), masm.label());
    masm.yieldpoint_check(tmp::T0, yield_slow, true);
    masm.maybe_hot_check_step(
        tmp::T1,
        tmp::T2,
        hot_slow,
        crate::utils::flags::jit_loop_heat() as i64,
    );
    context.next(masm);
    context.slow_control(masm, yield_slow, SlowPath::YieldLoop);
    if context.profiling() {
        context.slow_control(masm, hot_slow, SlowPath::HotLoop);
    }
}
