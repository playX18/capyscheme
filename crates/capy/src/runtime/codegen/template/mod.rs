mod control;
pub mod emit;
mod tables;
pub(crate) mod target;

pub(crate) use control::{SiteOperand, emit_control, emit_site_slow_call, emit_staged_control};
pub(crate) use tables::{
    metadata_entry_size, metadata_field_offset, metadata_id_operand, metadata_kind, op_len,
};
pub use tables::{opcode_name, parse_bail_filter};
pub(crate) use target::{Placement, Target, Targets, emit_branch_to, emit_jump_to};

use onlineasm::{Extern, Label, VReg, onlineasm};

use super::masm::{Masm, ValuesError};
pub use super::operation::{OpArg, OpContinue, OpResult, OpTarget, OperationCall};

pub mod tmp {
    use onlineasm::VReg;
    use onlineasm::regs::{t1, t5, t6, t7};

    pub const T0: VReg = t1;
    pub const T1: VReg = t6;
    pub const T2: VReg = t5;
    pub const T3: VReg = t7;
}

pub mod ftmp {
    use onlineasm::VReg;
    use onlineasm::regs::{ft0, ft1, ft2};

    pub const F0: VReg = ft0;
    pub const F1: VReg = ft1;
    pub const F2: VReg = ft2;
}

/// A decoded operand: a register (interpreter) or an immediate (JIT).
#[derive(Clone, Copy)]
pub enum Operand {
    Register(VReg),
    Immediate(i64),
}

/// A prim id for [`Slow::prim_slow`]: a register (the interpreter's cold fallthrough) or a
/// static id (an inline guard failure).
#[derive(Clone, Copy)]
pub enum PrimSlowId {
    Register(VReg),
    Immediate(u16),
}

/// A 64-bit comparison, or a signed 32-bit one over boxed fixnums.
#[derive(Clone, Copy)]
pub enum Condition {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    Eq32,
    Ne32,
    Lt32,
    Le32,
    Gt32,
    Ge32,
}

#[derive(Clone, Copy)]
pub enum SlowPath {
    HotEnter,
    YieldLoop,
    HotLoop,
    Overflow,
    Arity,
    EnterCase,
    /// `capy_call_slow` at a call (`MD` is staged for the link).
    CallSlow,
    /// `capy_return_mv`: a runtime-owned return address, or a count the return point rejects
    /// (`AC` holds the count, `RV` the single value).
    ReturnMv,
    Raise,
    /// `capy_raise_kind`: the value register holds the irritant, the byte
    /// the [`RaiseKind`](crate::runtime::vm::exceptions::RaiseKind) code.
    RaiseKind(VReg, u8),
    NumberArith,
    CompareJump,
    VectorOp,
    VectorLength,
    /// `capy_prim_n` for a whole variadic `call_primitive_n`: direct wrappers take at most
    /// three values. Fixed-arity cold prims use [`Slow::prim_slow`].
    PrimN,
    /// `capy_prim_error` for a failed direct prim call: kind code in the value register,
    /// irritant in `state().exit_value`. JIT only.
    PrimError(VReg),
    GetSlot,
    PutSlot,
    RuntimeProc,
    Nop,
}

#[derive(Clone, Copy)]
pub struct SlowPaths {
    pub hot_enter: Extern,
    pub yield_loop: Extern,
    pub hot_loop: Extern,
    pub overflow: Extern,
    pub arity: Extern,
    pub enter_case: Extern,
    pub call_slow: Extern,
    pub return_mv: Extern,
    pub raise: Extern,
    pub raise_kind: Extern,
    pub number_arith: Extern,
    pub compare_jump: Extern,
    pub vector_op: Extern,
    pub vector_length: Extern,
    pub prim_n: Extern,
    pub prim_error: Extern,
    pub get_slot: Extern,
    pub put_slot: Extern,
    pub runtime_proc: Extern,
    pub nop: Extern,
}

/// Which arithmetic fast paths a site emits, selected from its `ArithProfile`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ArithShape {
    FixnumOnly,
    FlonumOnly,
    Full,
    /// No fast path: both sides saw only non-numbers.
    Generic,
    /// No fast path: a side has observed nothing.
    Cold,
}

impl ArithShape {
    pub fn emit_fixnum(self) -> bool {
        matches!(self, ArithShape::FixnumOnly | ArithShape::Full)
    }

    pub fn emit_flonum(self) -> bool {
        matches!(self, ArithShape::FlonumOnly | ArithShape::Full)
    }

    /// Whether a live site can outgrow this narrow shape towards `Full`.
    pub fn is_specialized(self) -> bool {
        matches!(self, ArithShape::FixnumOnly | ArithShape::FlonumOnly)
    }

    /// Nothing is inlined: the first miss at the live slow edge specializes the site.
    pub fn is_deferred(self) -> bool {
        matches!(self, ArithShape::Generic | ArithShape::Cold)
    }

    pub fn from_profile(word: u32) -> Self {
        use crate::runtime::interp::profile::*;
        let lhs = word & NUMBER_KIND_MASK;
        let rhs = (word >> ARITH_RHS_SHIFT) & NUMBER_KIND_MASK;
        if lhs == 0 || rhs == 0 {
            return ArithShape::Cold;
        }
        if lhs == NUMBER_FIXNUM && rhs == NUMBER_FIXNUM {
            return ArithShape::FixnumOnly;
        }
        if lhs == NUMBER_FLONUM && rhs == NUMBER_FLONUM {
            return ArithShape::FlonumOnly;
        }
        if lhs == NUMBER_NON_NUMBER && rhs == NUMBER_NON_NUMBER {
            return ArithShape::Generic;
        }
        ArithShape::Full
    }
}

/// How an arithmetic site's slow edges link to a stub site.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SiteLink {
    /// No site: slow blocks use the shared slow path (interpreter, terminal stubs).
    None,
    /// A live site is created when the shape can still narrow (JIT compile).
    Live,
    /// The stub being generated repatches the site whose cell has this index in the unit's arena.
    Resident(usize),
}

/// An arithmetic site as a template sees it: the shape, the profile cell it came from
/// (re-read on a miss) and how slow edges link to a site.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct ArithSpec {
    pub shape: ArithShape,
    pub profile_cell: Option<usize>,
    pub link: SiteLink,
}

impl ArithSpec {
    pub fn full() -> Self {
        ArithSpec {
            shape: ArithShape::Full,
            profile_cell: None,
            link: SiteLink::None,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Known {
    Any,
    Fixnum,
    Flonum,
    Pair,
    Null,
    Bool,
    HeapClass(u32),
}

impl Known {
    pub fn join(self, other: Known) -> Known {
        if self == other { self } else { Known::Any }
    }
}

/// Where operands come from: registers, constants, metadata, immediates.
pub trait Operands {
    fn load_register(&mut self, masm: &mut Masm, field: usize, dst: VReg);
    fn store_register(&mut self, masm: &mut Masm, field: usize, src: VReg, tmp: VReg);
    /// The raw operand value. The interpreter decodes into `tmp::T0`, so it only survives
    /// until the next context call that touches `T0`.
    fn operand(&mut self, masm: &mut Masm, field: usize, signed: bool) -> Operand;
    fn constant(&mut self, masm: &mut Masm, field: usize, dst: VReg);
    /// Address of metadata `field` of kind `kind` -> `dst`. Clobbers `tmp`.
    fn metadata(&mut self, masm: &mut Masm, kind: usize, field: usize, dst: VReg, tmp: VReg);
    /// The machine entry for a new closure (`interpreter_enter_cp`) -> `dst`.
    fn machine_entry(&mut self, masm: &mut Masm, dst: VReg);
}

/// How control continues: the next instruction, jumps, calls and returns.
pub trait Flow {
    fn next(&mut self, masm: &mut Masm);
    fn jump(&mut self, masm: &mut Masm, field: usize);
    fn branch_if(&mut self, masm: &mut Masm, cond: Condition, a: Operand, b: Operand, field: usize);
    /// Writes the return point for the callee frame in `frame`: `interpreter_return` into
    /// `frame[0]`, the next bytecode address into `frame[-1]`. Clobbers `tmp::T0`.
    fn call_return_point(&mut self, masm: &mut Masm, frame: VReg);
    /// Transfers to the closure in `CP`, whose frame `SFP` points at, through its machine
    /// entry (interpreter, compiled code or `subr_call`). Terminal.
    fn enter_callee(&mut self, masm: &mut Masm);
    /// Transfers to the running closure after a self call. The interpreter overrides this to
    /// skip the code reload when the JIT is off, since nothing can have healed. Terminal.
    fn enter_self(&mut self, masm: &mut Masm) {
        self.enter_callee(masm);
    }
    /// Returns the single value in `RV` (`AC` = 1) to an interpreted caller. Otherwise `slow`
    /// gets the return address in `tmp::T0`. Terminal; clobbers `T0`/`T1`.
    fn resume_caller(&mut self, masm: &mut Masm, slow: Label);
    /// Where the `values_error` stub is, for headers whose mv entry is a
    /// values error.
    fn values_error(&self) -> ValuesError;
    /// Returns multiple values (in `fp[2..]`): an interpreted caller resumes at `fp[-1]`, others
    /// at their header's `%mv-jump` target. Terminal; clobbers `T0`/`T1`/`T2`.
    fn resume_caller_mv(&mut self, masm: &mut Masm) {
        let other = masm.label();
        self.resume_caller(masm, other);
        masm.bind(other);
        let values_error = self.values_error();
        masm.emit_mv_jump(tmp::T0, tmp::T1, tmp::T2, values_error);
    }
    /// Reload the code registers for the frame in `SFP` after a pop.
    /// Clobbers `tmp::T0`.
    fn reload_code(&mut self, masm: &mut Masm);
    /// Emits the native-entry check for a `nop`; returns whether `slow` is reachable (never in
    /// the JIT, where `PC`/`CONSTANT_POINTER` are dead). Templates must not read them.
    fn nop_native_check(&mut self, masm: &mut Masm, slow: Label) -> bool;
    /// `switch-fixnum`/`switch_char`: falls through on a type mismatch, else dispatches through
    /// aux-pool table `table`. Terminal.
    fn switch_int(&mut self, masm: &mut Masm, src: usize, table: usize, is_char: bool);
    /// `switch-symbol`: like [`Flow::switch_int`] over a symbol table. Terminal.
    fn switch_sym(&mut self, masm: &mut Masm, src: usize, table: usize);
    /// `enter_case`: picks the clause of `table` matching `AC`, puts its closure in `r1` and
    /// enters it. Variadic rows move extras to the rest area (`overflow` if they do not fit);
    /// no match leaves through `slow`. Terminal.
    fn enter_case(&mut self, masm: &mut Masm, table: usize, slow: Label, overflow: Label);
}

/// Where slow blocks go and how they leave.
pub trait Slow {
    /// Leaves through a control slow path. Terminal.
    fn control(&mut self, masm: &mut Masm, path: SlowPath);

    /// Binds `label` and leaves through `path`; the JIT defers the block to the end of the code.
    fn slow_control(&mut self, masm: &mut Masm, label: Label, path: SlowPath);

    /// Binds `label` and branches to `field`; deferred like [`Slow::slow_control`].
    fn slow_jump(&mut self, masm: &mut Masm, label: Label, field: usize);

    /// An arithmetic instruction with no inline fast path: leaves for `path` through the site
    /// `spec` names, so it can still be specialized. Terminal, no `next`.
    fn slow_entry(&mut self, masm: &mut Masm, spec: &ArithSpec, path: SlowPath);

    /// A slow block of the arithmetic site `spec`. A site that can still narrow gets a
    /// repatching edge; non-arithmetic paths use `slow_control`.
    fn slow_site(&mut self, masm: &mut Masm, label: Label, spec: &ArithSpec, path: SlowPath);

    /// A slow block that calls an operation and continues where it says. The interpreter emits
    /// it inline, so call this after the fast path; the JIT defers it.
    fn call_operation(&mut self, masm: &mut Masm, slow: Label, call: OperationCall);

    /// Calls prim `id` on the `args` fields into `dst`. The JIT overrides this with a direct
    /// wrapper call and a deferred [`SlowPath::PrimError`] block; the interpreter never uses it.
    fn prim_direct(&mut self, masm: &mut Masm, id: i64, args: &[usize], dst: usize) {
        let slow = masm.label();
        self.prim_slow(masm, slow, PrimSlowId::Immediate(id as u16), args, dst);
    }
    /// A cold prim call of at most three `args`: errors leave through [`SlowPath::PrimError`].
    /// Variadics use [`SlowPath::PrimN`].
    fn prim_slow(
        &mut self,
        masm: &mut Masm,
        slow: Label,
        id: PrimSlowId,
        args: &[usize],
        dst: usize,
    ) {
        let target = match id {
            PrimSlowId::Immediate(id) => OpTarget::Prim(id),
            PrimSlowId::Register(id) => OpTarget::PrimIndexed(id),
        };
        let mut operands = smallvec::smallvec![OpArg::Imm(args.len() as i64)];
        operands.extend(args.iter().map(|field| OpArg::Slot(*field)));
        self.call_operation(
            masm,
            slow,
            OperationCall {
                target,
                args: operands,
                preserve: smallvec::SmallVec::new(),
                result: OpResult::Slot(dst),
                checks_error: true,
                cont: OpContinue::Next,
            },
        );
    }
}

/// Codegen-time decisions about speculation: arithmetic site shapes,
/// profiling, and link checks.
pub trait Speculation {
    /// The shape and linking of the arithmetic site in metadata `field` of `kind`. The default
    /// (the interpreter) is [`ArithShape::Full`] without a link.
    fn arith_site(&mut self, kind: usize, field: usize) -> ArithSpec {
        let _ = (kind, field);
        ArithSpec::full()
    }
    /// Whether to collect profiles and heat. False only in the interpreter with the JIT off.
    fn profiling(&self) -> bool {
        true
    }
    /// Whether conditional jumps count their outcomes. The interpreter's samples are enough
    /// for Tier 2, and counting costs compiled code more than the profiles win.
    fn counts_branches(&self) -> bool {
        self.profiling()
    }
    /// Whether call templates check the call-site link. False only in the interpreter with the
    /// JIT off; otherwise it profiles links for the JIT tiers. Fixed at codegen time.
    fn link_checks(&self) -> bool {
        true
    }

    /// Whether every call goes to a lazy call site (Baseline JIT only).
    fn lazy_calls(&self) -> bool {
        false
    }

    /// Declares this instruction's lazy call edge. `base` is the callee frame's slot offset
    /// from `SFP`, ignored for tail calls.
    fn lazy_call_edge(
        &mut self,
        _masm: &mut Masm,
        _kind: usize,
        _field: usize,
        _base: usize,
        _tail: bool,
    ) -> Option<Label> {
        None
    }

    /// Whether slot template misses go to a lazy slot site (Baseline JIT only).
    fn lazy_slots(&self) -> bool {
        false
    }

    /// Declares a lazy slot edge at `label`; `obj`/`arg` are the object and value operand
    /// fields. On false the caller keeps its slow path.
    #[allow(clippy::too_many_arguments)]
    fn lazy_slot_edge(
        &mut self,
        _masm: &mut Masm,
        _label: Label,
        _kind: usize,
        _field: usize,
        _is_put: bool,
        _obj: usize,
        _arg: usize,
    ) -> bool {
        false
    }

    fn known(&self, field: usize) -> Known {
        let _ = field;
        Known::Any
    }

    fn refine(&mut self, field: usize, known: Known) {
        let _ = (field, known);
    }
}

pub trait TemplateContext: Operands + Flow + Slow + Speculation {}

impl<T: Operands + Flow + Slow + Speculation> TemplateContext for T {}

/// [`Operands::operand`] materialized into `dst`. Prefer [`operand_register`] unless the
/// value must live outside the interpreter's operand scratch `T0`.
pub fn operand_register_in<C: TemplateContext>(
    masm: &mut Masm,
    context: &mut C,
    field: usize,
    signed: bool,
    dst: VReg,
) -> VReg {
    match context.operand(masm, field, signed) {
        Operand::Register(r) if r == dst => dst,
        Operand::Register(r) => {
            onlineasm!(*masm.assembler();
                move {dst}, {r};
            );
            dst
        }
        Operand::Immediate(i) => {
            onlineasm!(*masm.assembler();
                move {dst}, {i};
            );
            dst
        }
    }
}

/// [`operand_register_in`] into the interpreter's operand scratch.
pub fn operand_register<C: TemplateContext>(
    masm: &mut Masm,
    context: &mut C,
    field: usize,
    signed: bool,
) -> VReg {
    operand_register_in(masm, context, field, signed, tmp::T0)
}

/// Reloads `CONSTANT_POINTER` and `MD` for the frame in `SFP` through `fp[1]`'s code block.
/// Clobbers `tmp::T0`.
pub(crate) fn emit_reload_code(masm: &mut Masm) {
    use crate::runtime::sabi::{self, regs};
    let (sfp, constant_pointer, md) = (regs::SFP, regs::CONSTANT_POINTER, regs::MD);
    let clo_at = masm.assembler().mem(sfp, 8);
    let block_at = masm
        .assembler()
        .mem(tmp::T0, sabi::CLOSURE_CODE_BLOCK as i32);
    let entry_at = masm
        .assembler()
        .mem(tmp::T0, sabi::CODE_BLOCK_ENTRYPOINT as i32);
    let md_at = masm.assembler().mem(constant_pointer, -8);
    onlineasm!(*masm.assembler();
        loadq {tmp::T0}, {clo_at};
        loadq {tmp::T0}, {block_at};
        loadp {constant_pointer}, {entry_at};
        loadp {md}, {md_at};
    );
}

pub(crate) fn emit_branch_register_register(
    masm: &mut Masm,
    cond: Condition,
    a: VReg,
    b: VReg,
    taken: Label,
) {
    match cond {
        Condition::Eq => onlineasm!(*masm.assembler(); bqeq {a}, {b}, {taken};),
        Condition::Ne => onlineasm!(*masm.assembler(); bqneq {a}, {b}, {taken};),
        Condition::Lt => onlineasm!(*masm.assembler(); bqlt {a}, {b}, {taken};),
        Condition::Le => onlineasm!(*masm.assembler(); bqlteq {a}, {b}, {taken};),
        Condition::Gt => onlineasm!(*masm.assembler(); bqgt {a}, {b}, {taken};),
        Condition::Ge => onlineasm!(*masm.assembler(); bqgteq {a}, {b}, {taken};),
        Condition::Eq32 => onlineasm!(*masm.assembler(); bieq {a}, {b}, {taken};),
        Condition::Ne32 => onlineasm!(*masm.assembler(); bineq {a}, {b}, {taken};),
        Condition::Lt32 => onlineasm!(*masm.assembler(); bilt {a}, {b}, {taken};),
        Condition::Le32 => onlineasm!(*masm.assembler(); bilteq {a}, {b}, {taken};),
        Condition::Gt32 => onlineasm!(*masm.assembler(); bigt {a}, {b}, {taken};),
        Condition::Ge32 => onlineasm!(*masm.assembler(); bigteq {a}, {b}, {taken};),
    }
}

/// Mirrors a comparison with the constant on the left: `branch_if` compares register-first.
pub(crate) fn mirror(cond: Condition) -> Condition {
    match cond {
        Condition::Lt => Condition::Gt,
        Condition::Le => Condition::Ge,
        Condition::Gt => Condition::Lt,
        Condition::Ge => Condition::Le,
        Condition::Lt32 => Condition::Gt32,
        Condition::Le32 => Condition::Ge32,
        Condition::Gt32 => Condition::Lt32,
        Condition::Ge32 => Condition::Le32,
        other => other,
    }
}

pub(crate) fn holds(cond: Condition, a: i64, b: i64) -> bool {
    let (a32, b32) = (a as i32, b as i32);
    match cond {
        Condition::Eq => a == b,
        Condition::Ne => a != b,
        Condition::Lt => a < b,
        Condition::Le => a <= b,
        Condition::Gt => a > b,
        Condition::Ge => a >= b,
        Condition::Eq32 => a32 == b32,
        Condition::Ne32 => a32 != b32,
        Condition::Lt32 => a32 < b32,
        Condition::Le32 => a32 <= b32,
        Condition::Gt32 => a32 > b32,
        Condition::Ge32 => a32 >= b32,
    }
}

pub(crate) fn emit_branch_register_immediate(
    masm: &mut Masm,
    cond: Condition,
    a: VReg,
    b: i64,
    taken: Label,
) {
    match cond {
        Condition::Eq => onlineasm!(*masm.assembler(); bqeq {a}, {b}, {taken};),
        Condition::Ne => onlineasm!(*masm.assembler(); bqneq {a}, {b}, {taken};),
        Condition::Lt => onlineasm!(*masm.assembler(); bqlt {a}, {b}, {taken};),
        Condition::Le => onlineasm!(*masm.assembler(); bqlteq {a}, {b}, {taken};),
        Condition::Gt => onlineasm!(*masm.assembler(); bqgt {a}, {b}, {taken};),
        Condition::Ge => onlineasm!(*masm.assembler(); bqgteq {a}, {b}, {taken};),
        Condition::Eq32 => onlineasm!(*masm.assembler(); bieq {a}, {b}, {taken};),
        Condition::Ne32 => onlineasm!(*masm.assembler(); bineq {a}, {b}, {taken};),
        Condition::Lt32 => onlineasm!(*masm.assembler(); bilt {a}, {b}, {taken};),
        Condition::Le32 => onlineasm!(*masm.assembler(); bilteq {a}, {b}, {taken};),
        Condition::Gt32 => onlineasm!(*masm.assembler(); bigt {a}, {b}, {taken};),
        Condition::Ge32 => onlineasm!(*masm.assembler(); bigteq {a}, {b}, {taken};),
    }
}
