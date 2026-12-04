use crate::bytecode::def::{self, OpcodeId};
use crate::heap::Gc;
use crate::runtime::codegen::jit::context::DecodedInstruction;
use crate::runtime::codegen::template::ArithShape;
use crate::runtime::codegen::template::metadata_kind;
use crate::runtime::interp::profile::{BranchProfile, ValueShape};
use crate::runtime::interp::profile::{
    ARITH_RHS_SHIFT, ARITH_WIDE_RATIONAL, NUMBER_BIGNUM, NUMBER_COMPLEX, NUMBER_FIXNUM,
    NUMBER_FLONUM, NUMBER_KIND_MASK, NUMBER_NON_NUMBER, NUMBER_RATNUM,
};
use crate::runtime::interp::profile::{CALL_IC_CASES, CallLinkInfo, GenericCacheEntry, LINK_MEGA};
use crate::runtime::objectmodel::{CodeBlock, CodeBuffer, Value as SchemeValue};
use std::sync::atomic::{AtomicU32, Ordering::Relaxed};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ProfileKind {
    Arith,
    Value,
    Array,
}

impl ProfileKind {
    /// The kind of a metadata field declared with the profile type `ty`.
    fn of_type(ty: &str) -> Option<Self> {
        match ty {
            "ArithProfile" => Some(Self::Arith),
            "ValueProfile" => Some(Self::Value),
            "ArrayProfile" => Some(Self::Array),
            _ => None,
        }
    }
}

macro_rules! profile_fields_table {
    ($(($Op:ident, $Meta:ident, $kind:expr, { $($field:ident : $ty:ty),* }),)*) => {
        #[allow(unused_assignments)]
        fn profile_fields(op: OpcodeId) -> Vec<(usize, ProfileKind)> {
            match op {
                $(OpcodeId::$Op => {
                    let mut out = Vec::new();
                    let mut field = 0;
                    $(
                        if let Some(kind) = ProfileKind::of_type(stringify!($ty)) {
                            out.push((field, kind));
                        }
                        field += 1;
                    )*
                    out
                })*
                _ => Vec::new(),
            }
        }
    };
}

def::for_each_metadata!(profile_fields_table);

macro_rules! branch_field_table {
    ($(($Op:ident, $Meta:ident, $kind:expr, { $($field:ident : $ty:ty),* }),)*) => {
        #[allow(unused_assignments)]
        fn branch_field(op: OpcodeId) -> Option<usize> {
            match op {
                $(OpcodeId::$Op => {
                    let mut index = 0;
                    $(
                        if stringify!($ty) == "BranchProfile" {
                            return Some(index);
                        }
                        index += 1;
                    )*
                    None
                })*
                _ => None,
            }
        }
    };
}

def::for_each_metadata!(branch_field_table);

pub fn decode(buffer: &CodeBuffer<'_>, pc: usize) -> DecodedInstruction {
    let entry = buffer.code().as_ptr();
    let md = buffer.metadata();
    // SAFETY: `pc` starts a decoded instruction within the code.
    let (width, op, _) = unsafe { def::decode_header(entry.add(pc)) };
    let len = unsafe { def::instruction_size(entry.add(pc)) };
    DecodedInstruction {
        op,
        width,
        ip: unsafe { entry.add(pc) },
        len,
        entry,
        constant_pointer: entry as usize,
        md: md as usize,
    }
}

pub fn profile_words(buffer: &CodeBuffer<'_>, pc: usize) -> Vec<(ProfileKind, u32)> {
    if buffer.metadata().is_null() {
        return Vec::new();
    }
    let insn = decode(buffer, pc);
    profile_fields(insn.op)
        .into_iter()
        .map(|(field, kind)| {
            let addr = insn.metadata_addr(metadata_kind(insn.op), field);
            // SAFETY: `addr` is this site's profile word in the live metadata
            // area, which never moves, and profile words are atomic.
            let word = unsafe { &*(addr as *const AtomicU32) }.load(Relaxed);
            (kind, word)
        })
        .collect()
}

/// How often the conditional jump at `pc` was taken and fell through, or `None` for any
/// other instruction.
pub fn branch_counts(buffer: &CodeBuffer<'_>, pc: usize) -> Option<(u32, u32)> {
    if buffer.metadata().is_null() {
        return None;
    }
    let insn = decode(buffer, pc);
    let field = branch_field(insn.op)?;
    let addr = insn.metadata_addr(metadata_kind(insn.op), field);
    // SAFETY: `addr` is this site's `BranchProfile` in the live metadata area, which never
    // moves.
    Some(unsafe { &*(addr as *const BranchProfile) }.counts())
}

pub fn return_shape(buffer: &CodeBuffer<'_>, pc: usize) -> ValueShape {
    profile_words(buffer, pc)
        .into_iter()
        .find_map(|(kind, word)| {
            (kind == ProfileKind::Value).then(|| ValueShape::from_profile(word))
        })
        .unwrap_or(ValueShape::Never)
}

#[derive(Clone, Copy)]
pub struct CallTarget<'gc> {
    pub callee: Gc<'gc, CodeBlock<'gc>>,
    pub hits: u32,
}

/// What a call site's link held when it was read.
#[derive(Clone)]
pub enum CallShape<'gc> {
    /// [`LINK_MONO`](crate::runtime::interp::profile::LINK_MONO): the one
    /// callee recorded (by the interpreter or the call IC stub), `None` when
    /// the site never called a procedure.
    Mono(Option<CallTarget<'gc>>),
    /// Two or more recorded callees, hottest first.
    Poly(Vec<CallTarget<'gc>>),
    /// [`LINK_MEGA`]: more callees than the stub holds.
    Mega,
}

/// The call shape of the instruction at `pc`, or `None` when `pc` is not a call.
pub fn call_shape<'gc>(buffer: &CodeBuffer<'gc>, pc: usize) -> Option<CallShape<'gc>> {
    if buffer.metadata().is_null() {
        return None;
    }
    let insn = decode(buffer, pc);
    if !matches!(
        insn.op,
        OpcodeId::OpCall
            | OpcodeId::OpTailCall
            | OpcodeId::OpCallSelf
            | OpcodeId::OpTailCallSelf
            | OpcodeId::OpApply
            | OpcodeId::OpTailApply
    ) {
        return None;
    }
    let addr = insn.metadata_addr(metadata_kind(insn.op), 0);
    // SAFETY: `addr` is this site's `CallLinkInfo` in the live metadata area,
    // which never moves.
    let link = unsafe { &*(addr as *const CallLinkInfo) };
    let site_hits = link.hits.load(Relaxed);
    Some(match link.polymorphic.load(Relaxed) {
        LINK_MEGA => CallShape::Mega,
        _ => {
            let mut targets = observed_targets(link, site_hits);
            match targets.len() {
                0 => CallShape::Mono(None),
                1 => CallShape::Mono(targets.pop()),
                _ => CallShape::Poly(targets),
            }
        }
    })
}

/// The cached effective method function of the site at `pc`.
pub fn generic_emf_at<'gc>(buffer: &CodeBuffer<'gc>, pc: usize) -> Option<GenericCacheEntry<'gc>> {
    if buffer.metadata().is_null() {
        return None;
    }
    let insn = decode(buffer, pc);
    if !matches!(
        insn.op,
        OpcodeId::OpCall
            | OpcodeId::OpTailCall
            | OpcodeId::OpCallSelf
            | OpcodeId::OpTailCallSelf
            | OpcodeId::OpApply
            | OpcodeId::OpTailApply
    ) {
        return None;
    }
    let addr = insn.metadata_addr(metadata_kind(insn.op), 0);
    // SAFETY: as in `call_shape`, this site's link lives in the metadata
    // area, which never moves.
    let link = unsafe { &*(addr as *const CallLinkInfo) };
    link.read_generic().filter(|entry| entry.emf.is_some())
}

fn observed_targets<'gc>(link: &CallLinkInfo, site_hits: u32) -> Vec<CallTarget<'gc>> {
    let mut targets: Vec<CallTarget<'gc>> = link.cases[..CALL_IC_CASES]
        .iter()
        .enumerate()
        .filter_map(|(index, case)| {
            let callee = case.get().filter(|callee| !callee.is_retired())?;
            let hits = if index == 0 && link.case_hits[0].load(Relaxed) == 0 {
                site_hits
            } else {
                link.case_hits[index].load(Relaxed)
            };
            Some(CallTarget { callee, hits })
        })
        .collect();

    if let Some(callee) = link.callee.get()
        && !callee.is_retired()
        && !targets.iter().any(|target| {
            SchemeValue::from(target.callee).bits() == SchemeValue::from(callee).bits()
        })
    {
        targets.push(CallTarget {
            callee,
            hits: site_hits,
        });
    }
    targets.sort_by_key(|target| std::cmp::Reverse(target.hits));
    targets
}

/// How Tier 2 lowers one arithmetic or comparison site, from its profile.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ArithPlan {
    /// Both operands only ever fixnums: the int32 path, deopting before the
    /// instruction on any other kind or on overflow.
    Fixnum,
    /// Both operands only ever flonums: the double path, deopting otherwise.
    Flonum,
    /// Fixnums and flonums mixed: an inline path per pair. A fixnum pair whose
    /// result leaves the int32 range takes the generic helper.
    Dual,
    /// Exact integers only, with at least one bignum. Each operand is widened to
    /// i64 through a fixnum test or `check.bigint.fits64`.
    Wide,
    /// Exact rationals, possibly with integers. Operands are lifted to `n/d` i64
    /// pairs; a bignum component or integer operand deopts.
    Rational,
    /// The same site, but it observed a rational operand with a `BIGINT`
    /// component.
    RationalWide,
    /// Anything else, no profile, or a blocked pc: the generic helper, which
    /// deopts only on a non-number.
    Generic,
}

/// The plan of a site whose arithmetic profile word is `word`, or `None` when
/// the procedure keeps no profile.
pub fn plan_for(word: Option<u32>) -> ArithPlan {
    let Some(word) = word else {
        return ArithPlan::Generic;
    };
    match ArithShape::from_profile(word) {
        ArithShape::FixnumOnly => ArithPlan::Fixnum,
        ArithShape::FlonumOnly => ArithPlan::Flonum,
        _ => {
            let lhs = word & NUMBER_KIND_MASK;
            let rhs = (word >> ARITH_RHS_SHIFT) & NUMBER_KIND_MASK;
            // At least one rational side and the other an exact integer. Other kinds
            // stay generic, which keeps the double paths available.
            if lhs != 0 && rhs != 0 {
                let kinds = lhs | rhs;
                let inexact = NUMBER_FLONUM | NUMBER_COMPLEX | NUMBER_NON_NUMBER;
                if kinds & NUMBER_RATNUM != 0 && kinds & inexact == 0 {
                    return if word & ARITH_WIDE_RATIONAL != 0 {
                        ArithPlan::RationalWide
                    } else {
                        ArithPlan::Rational
                    };
                }
            }
            let ints = NUMBER_FIXNUM | NUMBER_BIGNUM;
            let numeric = NUMBER_FIXNUM | NUMBER_FLONUM;
            if lhs != 0 && rhs != 0 {
                let kinds = lhs | rhs;
                if kinds & NUMBER_BIGNUM != 0 && kinds & !ints == 0 {
                    return ArithPlan::Wide;
                }
                // Mixed fixnum/flonum. Must stay outside the exact-integer guard, or a
                // fixnum/flonum pair can never select it.
                if lhs & !numeric == 0 && rhs & !numeric == 0 {
                    return ArithPlan::Dual;
                }
            }
            ArithPlan::Generic
        }
    }
}
