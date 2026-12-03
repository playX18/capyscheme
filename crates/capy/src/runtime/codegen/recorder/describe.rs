//! What the recorder writes about a procedure, read from the runtime's own structures: its
//! source span, bytecode, observed types and call targets, and the address-to-source rows of
//! its machine code.

use std::sync::atomic::Ordering::Relaxed;

use super::datum::Datum;
use crate::bytecode::def::{self, Instruction};
use crate::bytecode::disasm::disassemble_insn;
use crate::heap::Gc;
use crate::runtime::codegen::jit::registry::InstructionRange;
use crate::runtime::codegen::opt::build::profile::{ArithPlan, CallShape};
use crate::runtime::codegen::opt::build::profile::{
    ProfileKind, call_shape, plan_for, profile_words,
};
use crate::runtime::interp::profile::{
    ARITH_RHS_SHIFT, NUMBER_BIGNUM, NUMBER_COMPLEX, NUMBER_FIXNUM, NUMBER_FLONUM, NUMBER_KIND_MASK,
    NUMBER_NON_NUMBER, NUMBER_RATNUM, ValueShape,
};
use crate::runtime::objectmodel::proc::{procedure_field, procedure_label};
use crate::runtime::objectmodel::{CodeBlock, Str, Value, Vector};

/// A source span as the runtime has it: the file, the line (from one), the column (from zero)
/// and the byte range in the file when the span has one.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub(crate) struct Span {
    pub(crate) file: String,
    pub(crate) line: i64,
    pub(crate) column: i64,
    pub(crate) bytes: Option<(i64, i64)>,
}

impl Span {
    pub(crate) fn of(value: Value<'_>) -> Option<Span> {
        let span = value.try_as::<Vector>()?;
        if span.len() < 3 {
            return None;
        }
        let file = span[0].get().try_as::<Str>()?.to_string();
        let line = i64::from(span[1].get().int32()?);
        let column = i64::from(span[2].get().int32()?);
        let bytes = if span.len() >= 7 {
            span[5]
                .get()
                .int32()
                .zip(span[6].get().int32())
                .map(|(start, end)| (i64::from(start), i64::from(end)))
        } else {
            None
        };
        Some(Span {
            file,
            line,
            column,
            bytes,
        })
    }

    pub(crate) fn datum(&self) -> Datum {
        let (start, end) = match self.bytes {
            Some((start, end)) => (Datum::Int(start), Datum::Int(end)),
            None => (Datum::Bool(false), Datum::Bool(false)),
        };
        Datum::Vector(vec![
            Datum::str(self.file.clone()),
            Datum::Int(self.line),
            Datum::Int(self.column),
            start,
            end,
        ])
    }
}

/// A value in its written form, which `read` takes back: symbols that need it are in bars.
pub(crate) fn written(value: Value<'_>) -> String {
    struct Written<'gc>(Value<'gc>);
    impl std::fmt::Display for Written<'_> {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            crate::runtime::objectmodel::print::ValueFmt::new(f).print(self.0, true, usize::MAX)
        }
    }
    Written(value).to_string()
}

pub(crate) fn definition_span<'gc>(block: Gc<'gc, CodeBlock<'gc>>) -> Option<Span> {
    Span::of(procedure_field(block, "source")?)
}

pub(crate) fn span_at<'gc>(block: Gc<'gc, CodeBlock<'gc>>, pc: usize) -> Option<Span> {
    Span::of(block.source_at_exact(pc)?.span)
}

pub(crate) fn span_datum(span: Option<Span>) -> Datum {
    Datum::opt(span.map(|span| span.datum()))
}

/// One place in machine code and the source it comes from: the code at `offset` from the
/// image base until the next row is bytecode `pc` of the procedure `code` (an index of the
/// unit's `codes`), whose source is `span`.
pub(crate) struct AddrRow {
    pub(crate) offset: usize,
    pub(crate) code: u32,
    pub(crate) pc: u32,
    pub(crate) span: Option<Span>,
}

/// The rows of a baseline unit: one per bytecode instruction.
pub(crate) fn baseline_rows<'gc>(
    block: Gc<'gc, CodeBlock<'gc>>,
    ranges: &[InstructionRange],
) -> Vec<AddrRow> {
    ranges
        .iter()
        .map(|range| AddrRow {
            offset: range.offset,
            code: 0,
            pc: range.pc as u32,
            span: span_at(block, range.pc),
        })
        .collect()
}

pub(crate) fn bytecode<'gc>(block: Gc<'gc, CodeBlock<'gc>>) -> Datum {
    let code = block.code();
    let pool = block.buffer.pool();
    let mut listing = Vec::new();
    let mut pc = 0;
    while pc < code.len() {
        let Some((instruction, width, len)) = Instruction::decode_slice(code, pc) else {
            break;
        };
        listing.push(Datum::Pair(Box::new((
            Datum::int(pc),
            Datum::str(disassemble_insn(&instruction, width, pc, pool)),
        ))));
        pc += len;
    }
    Datum::alist(vec![
        ("code", Datum::Bytes(code.to_vec())),
        (
            "pool",
            Datum::List(pool.iter().map(|&word| Datum::from(word)).collect()),
        ),
        ("listing", Datum::List(listing)),
    ])
}

fn kinds(mask: u32) -> Datum {
    const NAMES: [(u32, &str); 6] = [
        (NUMBER_FIXNUM, "fixnum"),
        (NUMBER_FLONUM, "flonum"),
        (NUMBER_BIGNUM, "bignum"),
        (NUMBER_RATNUM, "ratnum"),
        (NUMBER_COMPLEX, "complex"),
        (NUMBER_NON_NUMBER, "non-number"),
    ];
    Datum::List(
        NAMES
            .iter()
            .filter(|(bit, _)| mask & bit != 0)
            .map(|(_, name)| Datum::Sym(name))
            .collect(),
    )
}

pub(crate) fn plan_name(plan: ArithPlan) -> &'static str {
    match plan {
        ArithPlan::Fixnum => "fixnum",
        ArithPlan::Flonum => "flonum",
        ArithPlan::Dual => "dual",
        ArithPlan::Wide => "wide",
        ArithPlan::Rational => "rational",
        ArithPlan::RationalWide => "rational-wide",
        ArithPlan::Generic => "generic",
    }
}

/// The observed operand kinds of an arithmetic site and the plan Tier 2 lowers it by.
pub(crate) fn arith_observed(word: u32) -> (Datum, Datum, &'static str) {
    (
        kinds(word & NUMBER_KIND_MASK),
        kinds((word >> ARITH_RHS_SHIFT) & NUMBER_KIND_MASK),
        plan_name(plan_for(Some(word))),
    )
}

pub(crate) fn value_shape_name(shape: ValueShape) -> String {
    format!("{shape:?}").to_lowercase()
}

/// The type feedback and call targets of every site of `block`: `(pc kind ...)` rows, read
/// from the profile words without changing them. `proc_of` names a target by its procedure id
/// when the recorder knows it.
pub(crate) fn feedback<'gc>(
    block: Gc<'gc, CodeBlock<'gc>>,
    proc_of: &dyn Fn(Gc<'gc, CodeBlock<'gc>>) -> Option<u32>,
) -> Datum {
    let code = block.code();
    let buffer = block.buffer;
    let mut rows = Vec::new();
    let mut pc = 0;
    while pc < code.len() {
        // SAFETY: `pc` starts an instruction of verified bytecode.
        let len = unsafe { def::instruction_size(code.as_ptr().add(pc)) };
        for (kind, word) in profile_words(&buffer, pc) {
            let row = match kind {
                ProfileKind::Arith => {
                    let (lhs, rhs, plan) = arith_observed(word);
                    vec![Datum::Sym("arith"), lhs, rhs, Datum::Sym(plan)]
                }
                ProfileKind::Value => vec![
                    Datum::Sym("value"),
                    Datum::str(value_shape_name(ValueShape::from_profile(word))),
                ],
                ProfileKind::Array => vec![Datum::Sym("array"), Datum::from(word)],
            };
            rows.push(site_row(pc, row));
        }
        if let Some(shape) = call_shape(&buffer, pc) {
            let row = match shape {
                CallShape::Mono(None) => vec![Datum::Sym("call"), Datum::Sym("none")],
                CallShape::Mono(Some(target)) => vec![
                    Datum::Sym("call"),
                    Datum::Sym("mono"),
                    call_target(target.callee, target.hits, proc_of),
                ],
                CallShape::Poly(targets) => {
                    let mut row = vec![Datum::Sym("call"), Datum::Sym("poly")];
                    row.extend(
                        targets
                            .iter()
                            .map(|target| call_target(target.callee, target.hits, proc_of)),
                    );
                    row
                }
                CallShape::Mega => vec![Datum::Sym("call"), Datum::Sym("mega")],
            };
            rows.push(site_row(pc, row));
        }
        pc += len;
    }
    Datum::List(rows)
}

fn site_row(pc: usize, mut rest: Vec<Datum>) -> Datum {
    let mut row = vec![Datum::int(pc)];
    row.append(&mut rest);
    Datum::List(row)
}

pub(crate) fn call_target<'gc>(
    callee: Gc<'gc, CodeBlock<'gc>>,
    hits: u32,
    proc_of: &dyn Fn(Gc<'gc, CodeBlock<'gc>>) -> Option<u32>,
) -> Datum {
    Datum::List(vec![
        Datum::opt(proc_of(callee).map(Datum::from)),
        Datum::str(procedure_label(callee)),
        Datum::from(hits),
    ])
}

pub(crate) fn heat<'gc>(block: Gc<'gc, CodeBlock<'gc>>) -> u32 {
    block.hot_count.load(Relaxed)
}
