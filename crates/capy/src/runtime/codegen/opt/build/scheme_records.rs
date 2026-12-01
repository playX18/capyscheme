//! Records defined in Scheme.
//!
//! `define-record-type` (`core/records.scm`, and SRFI 136 through it) expands
//! an accessor into inline code:
//!
//! ```scheme
//! (if (and (tuple? obj) (fx>? (tuple-size obj) off) (eq? (tuple-ref obj 0) rtd))
//!     (tuple-ref obj off)
//!     (%record-ref-slow obj rtd off))
//! ```
//!
//! and a predicate into the same `and`. Built as is, that is a class test, a
//! length compare, an indexed load of slot 0 and a compare, each a branch,
//! then an indexed heap load of the field. The procedural records of
//! `records.rs` get a fixed load of the type slot behind one deopting guard
//! instead, which `gvn` and `licm` merge and hoist. [`Builder::speculate_records`]
//! gives the Scheme form the same shape once the function is built:
//!
//! - A compare of slot 0 of a tuple with a descriptor known at build time
//!   reads the slot in [`MemoryRegion::Fixed`].
//! - When the test failing leads only to cold code (an error or slow-path
//!   call, see [`Builder::note_cold_call`]), the compare becomes a guard that
//!   deopts, and so do the `tuple?` and `tuple-size` tests before it. The
//!   length test becomes `len == size`. The descriptor fixes the size of its
//!   records, so `range` proves every later length test and index check of
//!   the same object. A deopt resumes at the test that failed, and baseline
//!   takes the slow path, which also serves the instances of a subtype.
//! - Below a passed compare, `tuple-ref` of a field the descriptor declares
//!   immutable is a fixed load, and `tuple-set!` of a mutable field is a heap
//!   store, which writes no fixed word.
//!
//! A test whose failure is ordinary control flow (a predicate in a `cond`, or
//! the subtype check of a predicate) keeps its branches.

use std::collections::{HashMap, HashSet};

use cranelift_entity::EntityList;

use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{
    Cmp, Constant, Inst, MemoryRegion, Op, Repr, Terminator,
};
use crate::runtime::codegen::opt::ir::types::{ClassRef, Type};
use crate::runtime::objectmodel::Value as SchemeValue;
use crate::runtime::objectmodel::proc::Closure;
use crate::runtime::record::Rtd;

use super::Builder;
use super::profile::{self, CallShape};
use crate::bytecode::def::Instruction;

/// Procedures whose call is an error path or a record slow path.
const COLD_CALLEES: &[&str] = &[
    "%record-ref-slow",
    "%record-set-slow!",
    "assertion-violation",
    "error",
    "raise",
    "syntax-violation",
];

/// Procedures that raise and never return to their caller.
const NORETURN_CALLEES: &[&str] = &["assertion-violation", "error", "raise", "syntax-violation"];

/// Blocks [`Builder::follow_to_cold`] visits before it gives up.
const FOLLOW_STEPS: usize = 12;

/// A region where an object is known to be a record of exactly the
/// descriptor `shape` holds (a key of [`RecordCx::shapes`]). The region is the
/// blocks `region` dominates. `sized` is set when a guard on the object's
/// exact length dominates it too.
#[derive(Clone, Copy)]
struct Proven {
    obj: Value,
    shape: Value,
    region: Block,
    sized: bool,
}

/// One branch of a record test before the type compare.
#[derive(Clone, Copy)]
enum Link {
    /// `(tuple? obj)`: the branch's block.
    Tuple { block: Block },
    /// `(fx>? (tuple-size obj) off)`: the block, the raw length and `off`
    /// (the smallest length the test lets through is `off + 1`).
    Size {
        block: Block,
        len: Value,
        least: i64,
    },
}

impl<'s, 'gc> Builder<'s, 'gc> {
    /// Records the frame a guard in place of the branch on `cond` at `pc`
    /// would deopt with, when `cond` may be one of the tests of an inline
    /// record test.
    pub(super) fn note_record_cond(&mut self, cond: Value, pc: usize) -> Result<(), String> {
        if self.cond_frames.contains_key(&cond) || !self.is_record_cond(cond) {
            return Ok(());
        }
        let frame = self.frame(pc, pc)?;
        self.cond_frames.insert(cond, frame);
        Ok(())
    }

    /// [`Self::note_record_cond`] with the frame of the instruction that
    /// computed `cond`.
    pub(super) fn note_record_cond_at(&mut self, cond: Value, frame: FrameState) {
        if !self.cond_frames.contains_key(&cond) && self.is_record_cond(cond) {
            self.cond_frames.insert(cond, frame);
        }
    }

    fn is_record_cond(&self, cond: Value) -> bool {
        let ValueDef::Inst(inst) = self.func.value_def(cond) else {
            return false;
        };
        let args = self.func.args(inst);
        match self.func.insts[inst].op {
            Op::TestClass(class) => class == ClassRef::TUPLE,
            Op::CmpI32(_) => args.iter().any(|&arg| {
                let raw = int_source(&self.func, arg);
                op_of(&self.func, raw) == Some(Op::VectorLength)
            }),
            Op::EqBits => args
                .iter()
                .any(|&arg| op_of(&self.func, arg) == Some(Op::LoadElement)),
            _ => false,
        }
    }

    /// Marks the current block cold when the call at `pc` through
    /// `callee_reg` is an error or slow path. That is the case when the site
    /// never called a procedure in a function hot enough to reach this tier,
    /// or when it calls one of [`COLD_CALLEES`].
    ///
    /// A call to one of [`NORETURN_CALLEES`] through a constant callee also
    /// ends its path: the return point after it deopts, so the code that
    /// follows is not joined by the error path (see `Builder::lower`).
    pub(super) fn note_cold_call(&mut self, pc: usize, callee_reg: u32) {
        let shape = profile::call_shape(self.buffer, pc);
        let constant = self
            .reg(callee_reg)
            .ok()
            .and_then(|callee| self.constant_closure(callee))
            .map(|closure| Closure::code_block(closure.downcast::<Closure>()));
        let block = constant.or(match shape {
            Some(CallShape::Mono(Some(target))) => Some(target.callee),
            _ => None,
        });
        let name = block.and_then(crate::runtime::objectmodel::proc::procedure_name);
        let named = |names: &[&str]| name.as_deref().is_some_and(|name| names.contains(&name));
        if matches!(shape, Some(CallShape::Mono(None))) || named(COLD_CALLEES) {
            self.cold_blocks.insert(self.cur);
        }
        if constant.is_some()
            && named(NORETURN_CALLEES)
            && let Some((Instruction::OpCall(_), _, len)) = Instruction::decode_slice(self.code, pc)
            && let Some((Instruction::OpReturnPoint(_), _, _)) =
                Instruction::decode_slice(self.code, pc + len)
        {
            self.noreturn_at = Some(pc + len);
        }
    }

    /// Rewrites the inline record tests of the built function (see the
    /// module documentation).
    pub(super) fn speculate_records(&mut self) {
        let mut shapes = HashMap::new();
        let mut operands = Vec::new();
        for block in self.func.blocks.keys() {
            for &inst in &self.func.blocks[block].insts {
                if self.func.insts[inst].op == Op::EqBits {
                    operands.extend_from_slice(self.func.args(inst));
                }
            }
        }
        for value in operands {
            if shapes.contains_key(&value) {
                continue;
            }
            let Some(rtd_value) = self.constant_value(value).filter(|value| value.is::<Rtd>())
            else {
                continue;
            };
            let rtd = rtd_value.downcast::<Rtd>();
            let slot = self.func.heap_constant(rtd_value);
            let mutable = (0..=rtd.field_count as i32)
                .map(|offset| own_field_mutable(&rtd, offset))
                .collect();
            shapes.insert(
                value,
                RecordShape {
                    constant: Constant::Table(slot),
                    field_count: rtd.field_count,
                    mutable,
                },
            );
        }
        if shapes.is_empty() {
            return;
        }
        let descriptors: Vec<SchemeValue<'gc>> = shapes
            .keys()
            .filter_map(|&value| self.constant_value(value))
            .collect();
        for rtd in descriptors {
            self.depend_on_record(rtd);
        }
        let cx = RecordCx {
            cond_frames: &self.cond_frames,
            cold_blocks: &self.cold_blocks,
            blocked: self.blocked,
            shapes: &shapes,
        };
        speculate_records(&mut self.func, &cx);
    }
}

/// What the rewrite of a function's record tests knows from its build.
pub(super) struct RecordCx<'a> {
    /// The frame a guard in place of a branch on the condition deopts with.
    pub(super) cond_frames: &'a HashMap<Value, FrameState>,
    /// Blocks that start an error or slow path.
    pub(super) cold_blocks: &'a HashSet<Block>,
    /// Whether speculation is blocked at a pc.
    pub(super) blocked: &'a dyn Fn(usize) -> bool,
    /// The record descriptors known at build time, by the value that holds
    /// one.
    pub(super) shapes: &'a HashMap<Value, RecordShape>,
}

/// A record descriptor as the rewrite sees it.
#[derive(Clone, Debug)]
pub(super) struct RecordShape {
    /// The descriptor as a constant.
    pub(super) constant: Constant,
    /// Fields of its records, inherited ones included.
    pub(super) field_count: u32,
    /// By flat `tuple-ref` index: whether the descriptor declares that
    /// field mutable, `None` for slot 0 and inherited fields.
    pub(super) mutable: Vec<Option<bool>>,
}

impl RecordShape {
    fn own_field_mutable(&self, index: i64) -> Option<bool> {
        usize::try_from(index)
            .ok()
            .and_then(|index| self.mutable.get(index).copied().flatten())
    }
}

/// Rewrites the inline record tests of `func` (see the module
/// documentation).
pub(super) fn speculate_records(func: &mut Func<'_>, cx: &RecordCx<'_>) {
    Rewrite { func, cx }.run();
}

struct Rewrite<'a, 'f, 'gc> {
    func: &'a mut Func<'gc>,
    cx: &'a RecordCx<'f>,
}

impl Rewrite<'_, '_, '_> {
    fn run(&mut self) {
        let mut candidates = Vec::new();
        for block in self.func.blocks.keys() {
            for &inst in &self.func.blocks[block].insts {
                if self.func.insts[inst].op == Op::EqBits {
                    candidates.push(inst);
                }
            }
        }
        // Regions below a passed type compare: object, descriptor, block.
        let mut proven: Vec<Proven> = Vec::new();
        for inst in candidates {
            if let Some(found) = self.record_compare(inst) {
                proven.extend(found);
            }
        }
        if !proven.is_empty() {
            self.record_fields(&proven);
        }
    }

    /// Lowers the type compare `inst` if it is one, and returns the regions
    /// it proves.
    fn record_compare(&mut self, inst: Inst) -> Option<Vec<Proven>> {
        let args = self.func.args(inst).to_vec();
        let (slot, other) = match (self.slot_load(args[0]), self.slot_load(args[1])) {
            (Some(slot), _) => (slot, args[1]),
            (None, Some(slot)) => (slot, args[0]),
            _ => return None,
        };
        let (tuple, load) = slot;
        let shape = self.cx.shapes.get(&other)?;
        let obj = strip_checks(self.func, tuple);
        let flag = self.func.insts[inst].result?;
        let block = block_of(self.func, inst)?;

        // The type slot is a fixed word. The load itself becomes one, so
        // every reader of the slot (a frame, an ancestry test) reads the
        // hoistable word. The descriptor is a fresh constant next to the
        // compare (it may have been a join of constants).
        let index = self.func.args(load)[1];
        let fixed = self.func.insts[load].result?;
        let region = fixed_region(self.func, tuple);
        {
            let data = &mut self.func.insts[load];
            data.op = Op::Load { field: 1, region };
            data.args = EntityList::from_slice(&[tuple], &mut self.func.pool);
        }
        let constant = insert_before(
            self.func,
            block,
            inst,
            Op::Const(shape.constant),
            &[],
            Type::Any,
        );
        self.func.insts[inst].args =
            EntityList::from_slice(&[fixed, constant], &mut self.func.pool);

        let uses = uses_of(self.func, flag);
        let mut proven = Vec::new();
        if self.compare_misses_are_cold(&uses)
            && let Some((region, sized)) = self.guard_compare(
                inst,
                flag,
                block,
                &uses,
                (load, index),
                obj,
                shape.field_count,
            )
        {
            proven.push(Proven {
                obj,
                shape: other,
                region,
                sized,
            });
            return Some(proven);
        }
        // An ordinary test: the then arm of a branch on it is still a region
        // where the object is a record of `rtd`.
        let preds = self.func.predecessors();
        for use_ in uses {
            if let Use::Branch(at) = use_
                && let Some(Terminator::Branch { then, .. }) = &self.func.blocks[at].term
                && preds[then.block].len() == 1
            {
                proven.push(Proven {
                    obj,
                    shape: other,
                    region: then.block,
                    sized: false,
                });
            }
        }
        Some(proven)
    }

    /// `(tuple, load)` when `value` is `tuple-ref` of slot 0 of a checked
    /// tuple.
    fn slot_load(&self, value: Value) -> Option<(Value, Inst)> {
        let ValueDef::Inst(load) = self.func.value_def(value) else {
            return None;
        };
        if self.func.insts[load].op != Op::LoadElement {
            return None;
        }
        let args = self.func.args(load);
        let (tuple, index) = (args[0], args[1]);
        if self.func.value_type(tuple) != Type::Heap(ClassRef::TUPLE) {
            return None;
        }
        (self.const_index(index) == Some(0)).then_some((tuple, load))
    }

    /// The constant index `index` checks, for an index from `check.index`.
    fn const_index(&self, index: Value) -> Option<i64> {
        let ValueDef::Inst(inst) = self.func.value_def(index) else {
            return None;
        };
        match self.func.insts[inst].op {
            Op::CheckIndex => fixnum_constant(self.func, self.func.args(inst)[1]).map(i64::from),
            Op::Const(Constant::Int32(n)) => Some(i64::from(n)),
            _ => None,
        }
    }

    /// Whether every way the compare `flag` can come out false leads to
    /// cold code: a branch on it, or its boolean passed to a join that
    /// tests it.
    fn compare_misses_are_cold(&self, uses: &[Use]) -> bool {
        let mut any = false;
        for &use_ in uses {
            match use_ {
                Use::Branch(block) => {
                    let Some(Terminator::Branch { otherwise, .. }) = &self.func.blocks[block].term
                    else {
                        return false;
                    };
                    let args = self.func.edge_args(otherwise).to_vec();
                    if !self.follow_to_cold(otherwise.block, &args, &HashMap::new()) {
                        return false;
                    }
                    any = true;
                }
                Use::Inst(user) if self.func.insts[user].op == Op::BoolToValue => {
                    let Some(boxed) = self.func.insts[user].result else {
                        return false;
                    };
                    let mut known = HashMap::new();
                    known.insert(boxed, SchemeValue::VALUE_FALSE as u64);
                    for box_use in uses_of(self.func, boxed) {
                        let Use::Edge(block, index) = box_use else {
                            return false;
                        };
                        let Some(term) = &self.func.blocks[block].term else {
                            return false;
                        };
                        let edge = term.edges()[index];
                        let args = self.func.edge_args(&edge).to_vec();
                        if !self.follow_to_cold(edge.block, &args, &known) {
                            return false;
                        }
                        any = true;
                    }
                }
                // The compare itself is the only other user left alone.
                _ => {}
            }
        }
        any
    }

    /// Whether control entering `block` with `args` reaches only cold code:
    /// a block of [`Builder::cold_blocks`], a deopt, or nothing. A branch
    /// whose condition compares two words known on the path takes its arm;
    /// any other branch is cold when both arms are. At most
    /// [`FOLLOW_STEPS`] blocks are visited.
    fn follow_to_cold(&self, block: Block, args: &[Value], known: &HashMap<Value, u64>) -> bool {
        let mut env: HashMap<Value, u64> = HashMap::new();
        for (&param, &arg) in self.func.params(block).iter().zip(args) {
            if let Some(word) = known
                .get(&arg)
                .copied()
                .or_else(|| self.func.const_bits_of(arg))
            {
                env.insert(param, word);
            }
        }
        let mut steps = FOLLOW_STEPS;
        self.cold_from(block, env, &mut steps)
    }

    fn cold_from(&self, block: Block, env: HashMap<Value, u64>, steps: &mut usize) -> bool {
        if *steps == 0 {
            return false;
        }
        *steps -= 1;
        if self.cx.cold_blocks.contains(&block) {
            return true;
        }
        if self.func.blocks[block]
            .insts
            .iter()
            .any(|&inst| self.func.insts[inst].op.is_call())
        {
            return false;
        }
        let bits = |value: Value| {
            env.get(&value)
                .copied()
                .or_else(|| self.func.const_bits_of(value))
        };
        let into = |edge: &crate::runtime::codegen::opt::ir::inst::Edge| {
            let mut next = HashMap::new();
            for (&param, &arg) in self
                .func
                .params(edge.block)
                .iter()
                .zip(self.func.edge_args(edge))
            {
                if let Some(word) = bits(arg) {
                    next.insert(param, word);
                }
            }
            next
        };
        match &self.func.blocks[block].term {
            Some(Terminator::Deopt { .. }) | Some(Terminator::Unreachable) => true,
            Some(Terminator::Jump(edge)) => {
                let next = into(edge);
                self.cold_from(edge.block, next, steps)
            }
            Some(Terminator::Branch {
                cond,
                then,
                otherwise,
            }) => {
                let decided = match self.func.value_def(*cond) {
                    ValueDef::Inst(test) if self.func.insts[test].op == Op::EqBits => {
                        let operands = self.func.args(test);
                        match (bits(operands[0]), bits(operands[1])) {
                            (Some(a), Some(b)) => Some(a == b),
                            _ => None,
                        }
                    }
                    _ => None,
                };
                match decided {
                    Some(true) => self.cold_from(then.block, into(then), steps),
                    Some(false) => self.cold_from(otherwise.block, into(otherwise), steps),
                    None => {
                        let (a, b) = (into(then), into(otherwise));
                        self.cold_from(then.block, a, steps)
                            && self.cold_from(otherwise.block, b, steps)
                    }
                }
            }
            _ => false,
        }
    }

    /// Turns the compare `inst` (in `block`) and the tests before it into
    /// guards. Returns the block below the compare's guard and whether a
    /// guard on the exact length dominates it, or `None` when the compare has
    /// no frame to deopt with or its pc is blocked.
    #[allow(clippy::too_many_arguments)]
    fn guard_compare(
        &mut self,
        inst: Inst,
        flag: Value,
        block: Block,
        uses: &[Use],
        (load, index): (Inst, Value),
        obj: Value,
        field_count: u32,
    ) -> Option<(Block, bool)> {
        let frame = *self.cx.cond_frames.get(&flag)?;
        if self.frame_blocked(frame) {
            return None;
        }
        let size = i64::from(field_count) + 1;
        // The tests that guard the slot load, nearest first.
        let links = self.links_above(block_of(self.func, load)?, obj);
        let deopt_frame_of = |this: &Self, cond: Value| {
            this.cx
                .cond_frames
                .get(&cond)
                .copied()
                .filter(|&frame| !this.frame_blocked(frame))
        };
        let mut sized = false;
        for link in links {
            match link {
                Link::Size { block, len, least } => {
                    let Some(Terminator::Branch {
                        cond, otherwise, ..
                    }) = self.func.blocks[block].term.clone()
                    else {
                        break;
                    };
                    let args = self.func.edge_args(&otherwise).to_vec();
                    let Some(frame) = deopt_frame_of(self, cond) else {
                        break;
                    };
                    if least > size || !self.follow_to_cold(otherwise.block, &args, &HashMap::new())
                    {
                        break;
                    }
                    let n = self
                        .func
                        .push_inst(
                            block,
                            Op::Const(Constant::Int32(size as i32)),
                            &[],
                            Some(Type::Int32),
                            None,
                        )
                        .expect("a constant has a result");
                    let exact = self
                        .func
                        .push_inst(
                            block,
                            Op::CmpI32(Cmp::Eq),
                            &[len, n],
                            Some(Type::Bool),
                            None,
                        )
                        .expect("a compare has a result");
                    self.retarget_miss(block, Some(exact), frame);
                    sized = true;
                }
                Link::Tuple { block } => {
                    let Some(Terminator::Branch {
                        cond, otherwise, ..
                    }) = self.func.blocks[block].term.clone()
                    else {
                        break;
                    };
                    let args = self.func.edge_args(&otherwise).to_vec();
                    let Some(frame) = deopt_frame_of(self, cond) else {
                        break;
                    };
                    if !self.follow_to_cold(otherwise.block, &args, &HashMap::new()) {
                        break;
                    }
                    self.retarget_miss(block, None, frame);
                }
            }
        }

        // The compare: split its block after it and branch to a deopt.
        let position = self.func.blocks[block]
            .insts
            .iter()
            .position(|&i| i == inst)?;
        let rest: Vec<Inst> = self.func.blocks[block].insts.split_off(position + 1);
        let below = self.func.new_block();
        self.func.blocks[below].insts = rest;
        self.func.blocks[below].term = self.func.blocks[block].term.take();
        let fail = self.func.new_block();
        self.func.set_terminator(fail, Terminator::Deopt { frame });
        let then = self.func.edge(below, &[]);
        let otherwise = self.func.edge(fail, &[]);
        self.func.set_terminator(
            block,
            Terminator::Branch {
                cond: flag,
                then,
                otherwise,
            },
        );
        // Past the guard the compare is true.
        for &use_ in uses {
            match use_ {
                Use::Branch(at) => {
                    let at = if at == block { below } else { at };
                    if let Some(Terminator::Branch { cond, then, .. }) =
                        self.func.blocks[at].term.clone()
                        && cond == flag
                    {
                        self.func.set_terminator(at, Terminator::Jump(then));
                    }
                }
                Use::Inst(user) if self.func.insts[user].op == Op::BoolToValue => {
                    let data = &mut self.func.insts[user];
                    data.op = Op::Const(Constant::Bits(SchemeValue::VALUE_TRUE as u64));
                    data.args = EntityList::new();
                }
                _ => {}
            }
        }
        // The length is exact now, so the slot index is in bounds.
        if sized {
            self.drop_index_check(index, size);
        }
        Some((below, sized))
    }

    /// Replaces `check.index` of a constant below `size`, the exact length of
    /// its object, with the index itself.
    fn drop_index_check(&mut self, index: Value, size: i64) {
        let ValueDef::Inst(check) = self.func.value_def(index) else {
            return;
        };
        if self.func.insts[check].op != Op::CheckIndex {
            return;
        }
        let Some(k) = self.const_index(index).filter(|&k| (0..size).contains(&k)) else {
            return;
        };
        let data = &mut self.func.insts[check];
        data.op = Op::Const(Constant::Int32(k as i32));
        data.args = EntityList::new();
        data.frame = None;
    }

    /// Ends `block`'s branch with a deopt in place of its miss arm, and
    /// branches on `cond` instead of the old condition when given.
    fn retarget_miss(&mut self, block: Block, cond: Option<Value>, frame: FrameState) {
        let Some(Terminator::Branch {
            cond: old, then, ..
        }) = self.func.blocks[block].term.clone()
        else {
            return;
        };
        let fail = self.func.new_block();
        self.func.set_terminator(fail, Terminator::Deopt { frame });
        let otherwise = self.func.edge(fail, &[]);
        self.func.set_terminator(
            block,
            Terminator::Branch {
                cond: cond.unwrap_or(old),
                then,
                otherwise,
            },
        );
    }

    fn frame_blocked(&self, frame: FrameState) -> bool {
        (self.cx.blocked)(self.func.frames[frame].pc as usize)
    }

    /// The `tuple?` and length tests of `obj` that lead to `block`, nearest
    /// first: each is the branch of the single predecessor, whose then arm
    /// is the way on.
    fn links_above(&self, block: Block, obj: Value) -> Vec<Link> {
        let preds = self.func.predecessors();
        let mut links = Vec::new();
        let mut at = block;
        for _ in 0..3 {
            let [pred] = preds[at].as_slice() else {
                break;
            };
            let pred = *pred;
            let Some(Terminator::Branch {
                cond,
                then,
                otherwise,
            }) = &self.func.blocks[pred].term
            else {
                break;
            };
            if then.block != at || otherwise.block == at {
                break;
            }
            let ValueDef::Inst(test) = self.func.value_def(*cond) else {
                break;
            };
            let args = self.func.args(test);
            let link = match self.func.insts[test].op {
                Op::TestClass(ClassRef::TUPLE) if strip_checks(self.func, args[0]) == obj => {
                    Link::Tuple { block: pred }
                }
                Op::CmpI32(cmp) => {
                    let (a, b) = (
                        int_source(self.func, args[0]),
                        int_source(self.func, args[1]),
                    );
                    let length_of = |value: Value| {
                        let ValueDef::Inst(inst) = self.func.value_def(value) else {
                            return false;
                        };
                        self.func.insts[inst].op == Op::VectorLength
                            && strip_checks(self.func, self.func.args(inst)[0]) == obj
                    };
                    let constant = |value: Value| self.int_constant(value);
                    // The smallest length that passes.
                    let least = match cmp {
                        Cmp::Gt if length_of(a) => constant(b).map(|k| k + 1),
                        Cmp::Ge if length_of(a) => constant(b),
                        Cmp::Lt if length_of(b) => constant(a).map(|k| k + 1),
                        Cmp::Le if length_of(b) => constant(a),
                        _ => None,
                    };
                    let len = if length_of(a) { a } else { b };
                    match least {
                        Some(least) => Link::Size {
                            block: pred,
                            len,
                            least,
                        },
                        None => break,
                    }
                }
                _ => break,
            };
            links.push(link);
            at = pred;
        }
        links
    }

    /// The integer `value` is, for an int32 constant or a fixnum constant
    /// under its checks.
    fn int_constant(&self, value: Value) -> Option<i64> {
        fixnum_constant(self.func, value).map(i64::from)
    }

    /// Lowers the field accesses below the regions where an object is known
    /// to be a record of a descriptor.
    fn record_fields(&mut self, proven: &[Proven]) {
        let dom = self.func.dom_tree();
        let blocks: Vec<Block> = self.func.blocks.keys().collect();
        for block in blocks {
            if !dom.is_reachable(block) {
                continue;
            }
            let insts = self.func.blocks[block].insts.clone();
            for inst in insts {
                let op = self.func.insts[inst].op;
                if !matches!(op, Op::LoadElement | Op::StoreElement) {
                    continue;
                }
                let args = self.func.args(inst).to_vec();
                let tuple = args[0];
                if self.func.value_type(tuple) != Type::Heap(ClassRef::TUPLE) {
                    continue;
                }
                let obj = strip_checks(self.func, tuple);
                let Some(index) = self.const_index(args[1]) else {
                    continue;
                };
                let Some(&Proven { shape, sized, .. }) = proven
                    .iter()
                    .find(|p| p.obj == obj && dom.dominates(p.region, block))
                else {
                    continue;
                };
                let shape = &self.cx.shapes[&shape];
                if sized {
                    self.drop_index_check(args[1], i64::from(shape.field_count) + 1);
                }
                if index < 1 || index > i64::from(shape.field_count) {
                    continue;
                }
                let field = index as u32 + 1;
                match (op, shape.own_field_mutable(index)) {
                    (Op::LoadElement, Some(false)) => {
                        let region = fixed_region(self.func, tuple);
                        let data = &mut self.func.insts[inst];
                        data.op = Op::Load { field, region };
                        data.args = EntityList::from_slice(&[tuple], &mut self.func.pool);
                    }
                    (Op::StoreElement, Some(true)) => {
                        let data = &mut self.func.insts[inst];
                        data.op = Op::Store {
                            field,
                            region: MemoryRegion::Heap,
                        };
                        data.args = EntityList::from_slice(&[tuple, args[2]], &mut self.func.pool);
                    }
                    _ => {}
                }
            }
        }
    }
}

/// Whether the field at flat `tuple-ref` index `offset` of a record of `rtd`
/// is one `rtd` declares, and then whether it is mutable. An inherited field
/// gives `None`.
fn own_field_mutable(rtd: &Rtd<'_>, offset: i32) -> Option<bool> {
    let mut own = 0u32;
    let mut fields = rtd.fields;
    while fields.is_pair() {
        own += 1;
        fields = fields.cdr();
    }
    let inherited = rtd.field_count.saturating_sub(own);
    let index = u32::try_from(offset).ok()?.checked_sub(1 + inherited)?;
    let mut fields = rtd.fields;
    for _ in 0..index {
        if !fields.is_pair() {
            return None;
        }
        fields = fields.cdr();
    }
    // Each entry is `(mutable? . name)`.
    if !(fields.is_pair() && fields.car().is_pair()) {
        return None;
    }
    Some(fields.car().car() != SchemeValue::new(false))
}

/// A use of a value.
#[derive(Clone, Copy)]
enum Use {
    Inst(Inst),
    /// The condition of the block's branch.
    Branch(Block),
    /// An argument of the block's terminator edge with this index.
    Edge(Block, usize),
    /// Any other terminator operand.
    Other,
}

fn uses_of(func: &Func<'_>, value: Value) -> Vec<Use> {
    let mut uses = Vec::new();
    for block in func.blocks.keys() {
        let data = &func.blocks[block];
        for &inst in &data.insts {
            if func.args(inst).contains(&value) {
                uses.push(Use::Inst(inst));
            }
        }
        let Some(term) = &data.term else {
            continue;
        };
        if let Terminator::Branch { cond, .. } = term
            && *cond == value
        {
            uses.push(Use::Branch(block));
        }
        for (index, edge) in term.edges().iter().enumerate() {
            if func.edge_args(edge).contains(&value) {
                uses.push(Use::Edge(block, index));
            }
        }
        let other = match term {
            Terminator::Return(v) => *v == value,
            Terminator::ReturnMany { values } => values.contains(&value),
            Terminator::Switch { value: v, .. } => *v == value,
            Terminator::TailCall { callee, args, .. } => {
                *callee == value || args.as_slice(&func.pool).contains(&value)
            }
            _ => false,
        };
        if other {
            uses.push(Use::Other);
        }
    }
    uses
}

fn op_of(func: &Func<'_>, value: Value) -> Option<Op> {
    match func.value_def(value) {
        ValueDef::Inst(inst) => Some(func.insts[inst].op),
        ValueDef::Param { .. } => None,
    }
}

/// The raw int32 under a fixnum's checks and boxes.
fn int_source(func: &Func<'_>, mut value: Value) -> Value {
    for _ in 0..4 {
        let ValueDef::Inst(inst) = func.value_def(value) else {
            break;
        };
        match func.insts[inst].op {
            Op::CheckInt32 | Op::Unbox(Repr::Int32) | Op::Box(Repr::Int32) => {
                value = func.args(inst)[0];
            }
            _ => break,
        }
    }
    value
}

/// `value` without the class and code checks that return it.
fn strip_checks(func: &Func<'_>, mut value: Value) -> Value {
    while let ValueDef::Inst(inst) = func.value_def(value) {
        match func.insts[inst].op {
            Op::CheckClass(_) | Op::CheckCode(_) => value = func.args(inst)[0],
            _ => break,
        }
    }
    value
}

fn block_of(func: &Func<'_>, inst: Inst) -> Option<Block> {
    func.blocks
        .keys()
        .find(|&block| func.blocks[block].insts.contains(&inst))
}

/// Inserts an instruction before `before` in `block`.
fn insert_before(
    func: &mut Func<'_>,
    block: Block,
    before: Inst,
    op: Op,
    args: &[Value],
    ty: Type,
) -> Value {
    let value = func
        .push_inst(block, op, args, Some(ty), None)
        .expect("the operation has a result");
    let created = func.blocks[block]
        .insts
        .pop()
        .expect("push_inst appended the instruction");
    let insts = &mut func.blocks[block].insts;
    let position = insts
        .iter()
        .position(|&inst| inst == before)
        .unwrap_or(insts.len());
    insts.insert(position, created);
    value
}

/// The memory region of a fixed word of `obj`: [`MemoryRegion::Fixed`],
/// except for a tuple allocated in the function, whose words its
/// initializing stores write.
fn fixed_region(func: &Func<'_>, obj: Value) -> MemoryRegion {
    let mut value = obj;
    loop {
        let ValueDef::Inst(inst) = func.value_def(value) else {
            return MemoryRegion::Fixed;
        };
        match func.insts[inst].op {
            Op::AllocTuple => return MemoryRegion::Heap,
            Op::CheckClass(_) => value = func.args(inst)[0],
            _ => return MemoryRegion::Fixed,
        }
    }
}

/// The integer of an int32 constant or a fixnum constant.
fn fixnum_constant(func: &Func<'_>, value: Value) -> Option<i32> {
    match func.value_def(value) {
        ValueDef::Inst(inst) => match func.insts[inst].op {
            Op::Const(Constant::Bits(bits)) => SchemeValue::from_raw(bits).int32(),
            Op::Const(Constant::Int32(n)) => Some(n),
            _ => None,
        },
        ValueDef::Param { .. } => None,
    }
}

/// The blocks that a set of cold blocks covers, which is every reachable block
/// that a cold block dominates.
pub(super) fn cold_region(func: &Func<'_>, cold: &HashSet<Block>) -> HashSet<Block> {
    let dom = func.dom_tree();
    let mut region = HashSet::new();
    for block in func.blocks.keys() {
        if !dom.is_reachable(block) {
            continue;
        }
        if cold
            .iter()
            .any(|&c| dom.is_reachable(c) && dom.dominates(c, block))
        {
            region.insert(block);
        }
    }
    region
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::verify::verify;
    use crate::runtime::codegen::opt::passes::testutil::{
        branch, const_any, const_i32, frame, jump, push, ret,
    };

    /// A stand-in descriptor word: the tests never dereference it.
    const RTD: u64 = 0x7000;

    /// A record of two fields: slot 1 immutable, slot 2 mutable.
    fn shape() -> RecordShape {
        RecordShape {
            constant: Constant::Bits(RTD),
            field_count: 2,
            mutable: vec![None, Some(false), Some(true)],
        }
    }

    /// The blocks and values of an inline accessor of field `field`:
    ///
    /// ```text
    /// entry: branch tuple?(obj) -> sized, miss
    /// sized: branch len > field -> typed, miss
    /// typed: branch slot0 == rtd -> body, miss
    /// body:  <field access>
    /// miss:  slow path
    /// ```
    struct Accessor {
        entry: Block,
        sized: Block,
        typed: Block,
        body: Block,
        miss: Block,
        tuple: Value,
        rtd: Value,
        conds: [Value; 3],
        slot: Value,
    }

    fn accessor(func: &mut Func<'_>, field: i32) -> Accessor {
        let entry = func.entry;
        let obj = func.append_param(entry, Type::Any);
        let (sized, typed, body, miss) = (
            func.new_block(),
            func.new_block(),
            func.new_block(),
            func.new_block(),
        );
        let rtd = const_any(func, entry, RTD);
        let is_tuple = push(
            func,
            entry,
            Op::TestClass(ClassRef::TUPLE),
            &[obj],
            Type::Bool,
        );
        branch(func, entry, is_tuple, sized, &[], miss, &[]);

        let tuple = checked(
            func,
            sized,
            Op::CheckClass(ClassRef::TUPLE),
            &[obj],
            Type::Heap(ClassRef::TUPLE),
        );
        let len = checked(func, sized, Op::VectorLength, &[tuple], Type::Int32);
        let off = const_i32(func, sized, field);
        let big_enough = push(func, sized, Op::CmpI32(Cmp::Gt), &[len, off], Type::Bool);
        branch(func, sized, big_enough, typed, &[], miss, &[]);

        let zero = const_i32(func, typed, 0);
        let index = checked(func, typed, Op::CheckIndex, &[tuple, zero], Type::Int32);
        let slot = push(func, typed, Op::LoadElement, &[tuple, index], Type::Any);
        let same = push(func, typed, Op::EqBits, &[slot, rtd], Type::Bool);
        branch(func, typed, same, body, &[], miss, &[]);

        ret(func, miss, obj);
        Accessor {
            entry,
            sized,
            typed,
            body,
            miss,
            tuple,
            rtd,
            conds: [is_tuple, big_enough, same],
            slot,
        }
    }

    /// Pushes an instruction that needs a frame state.
    fn checked(func: &mut Func<'_>, block: Block, op: Op, args: &[Value], ty: Type) -> Value {
        let closure = func.params(func.entry)[0];
        let state = frame(func, closure);
        func.push_inst(block, op, args, Some(ty), Some(state))
            .expect("the operation has a result")
    }

    fn field_index(func: &mut Func<'_>, at: &Accessor, field: i32) -> (Value, Inst) {
        let k = const_i32(func, at.body, field);
        let index = checked(func, at.body, Op::CheckIndex, &[at.tuple, k], Type::Int32);
        let ValueDef::Inst(check) = func.value_def(index) else {
            unreachable!()
        };
        (index, check)
    }

    fn rewrite(func: &mut Func<'_>, at: &Accessor, cold: bool, blocked: &dyn Fn(usize) -> bool) {
        let closure = func.params(at.entry)[0];
        let mut cond_frames = HashMap::new();
        for cond in at.conds {
            let state = frame(func, closure);
            cond_frames.insert(cond, state);
        }
        let mut cold_blocks = HashSet::new();
        if cold {
            cold_blocks.insert(at.miss);
        }
        let mut shapes = HashMap::new();
        shapes.insert(at.rtd, shape());
        let cx = RecordCx {
            cond_frames: &cond_frames,
            cold_blocks: &cold_blocks,
            blocked,
            shapes: &shapes,
        };
        speculate_records(func, &cx);
        if let Err(errors) = verify(func) {
            panic!("invalid IR after the rewrite: {errors:?}");
        }
    }

    fn inst_of(func: &Func<'_>, value: Value) -> Inst {
        let ValueDef::Inst(inst) = func.value_def(value) else {
            panic!("{value} is a parameter");
        };
        inst
    }

    fn misses_deopt(func: &Func<'_>, block: Block) -> bool {
        let Some(Terminator::Branch { otherwise, .. }) = &func.blocks[block].term else {
            return false;
        };
        matches!(
            func.blocks[otherwise.block].term,
            Some(Terminator::Deopt { .. })
        )
    }

    /// With a cold miss, every test deopts, the length test is exact, the
    /// slot and the immutable field are fixed loads and no index check is
    /// left.
    #[test]
    fn cold_accessor_becomes_guards_and_fixed_loads() {
        let mut func: Func<'static> = Func::new();
        let at = accessor(&mut func, 1);
        let (index, check) = field_index(&mut func, &at, 1);
        let value = push(
            &mut func,
            at.body,
            Op::LoadElement,
            &[at.tuple, index],
            Type::Any,
        );
        ret(&mut func, at.body, value);
        rewrite(&mut func, &at, true, &|_| false);

        // tuple?, then len == 3, then the type compare: each misses to a deopt.
        assert!(misses_deopt(&func, at.entry));
        assert!(misses_deopt(&func, at.sized));
        assert!(misses_deopt(&func, at.typed));
        let Some(Terminator::Branch { cond, .. }) = &func.blocks[at.sized].term else {
            panic!("the length test is a branch");
        };
        let exact = inst_of(&func, *cond);
        assert_eq!(func.insts[exact].op, Op::CmpI32(Cmp::Eq));
        assert_eq!(fixnum_constant(&func, func.args(exact)[1]), Some(3));
        // Nothing reaches the slow path.
        assert!(func.predecessors()[at.miss].is_empty());

        let slot = inst_of(&func, at.slot);
        assert_eq!(
            func.insts[slot].op,
            Op::Load {
                field: 1,
                region: MemoryRegion::Fixed
            }
        );
        let load = inst_of(&func, value);
        assert_eq!(
            func.insts[load].op,
            Op::Load {
                field: 2,
                region: MemoryRegion::Fixed
            }
        );
        assert_eq!(func.insts[check].op, Op::Const(Constant::Int32(1)));
        assert!(
            func.insts
                .values()
                .all(|data| !matches!(data.op, Op::CheckIndex | Op::LoadElement)),
            "no indexed access is left"
        );
    }

    /// A mutable field is read with an ordinary load and written with a heap
    /// store, because a store writes no fixed word.
    #[test]
    fn mutable_field_store_is_a_heap_store() {
        let mut func: Func<'static> = Func::new();
        let at = accessor(&mut func, 2);
        let (index, _) = field_index(&mut func, &at, 2);
        let read = push(
            &mut func,
            at.body,
            Op::LoadElement,
            &[at.tuple, index],
            Type::Any,
        );
        func.push_inst(
            at.body,
            Op::StoreElement,
            &[at.tuple, index, read],
            None,
            None,
        );
        ret(&mut func, at.body, read);
        rewrite(&mut func, &at, true, &|_| false);

        assert_eq!(func.insts[inst_of(&func, read)].op, Op::LoadElement);
        let store = func
            .insts
            .values()
            .find(|data| matches!(data.op, Op::Store { .. }))
            .expect("the store is lowered");
        assert_eq!(
            store.op,
            Op::Store {
                field: 3,
                region: MemoryRegion::Heap
            }
        );
        assert_eq!(store.args.as_slice(&func.pool), &[at.tuple, read]);
    }

    /// A test whose miss is ordinary code keeps its branches, but the slot
    /// is still a fixed load and the then arm still knows the record.
    #[test]
    fn predicate_keeps_its_branches() {
        let mut func: Func<'static> = Func::new();
        let at = accessor(&mut func, 1);
        let (index, _) = field_index(&mut func, &at, 1);
        let value = push(
            &mut func,
            at.body,
            Op::LoadElement,
            &[at.tuple, index],
            Type::Any,
        );
        ret(&mut func, at.body, value);
        rewrite(&mut func, &at, false, &|_| false);

        for block in [at.entry, at.sized, at.typed] {
            assert!(!misses_deopt(&func, block));
        }
        assert!(!func.predecessors()[at.miss].is_empty());
        assert_eq!(
            func.insts[inst_of(&func, at.slot)].op,
            Op::Load {
                field: 1,
                region: MemoryRegion::Fixed
            }
        );
        assert_eq!(
            func.insts[inst_of(&func, value)].op,
            Op::Load {
                field: 2,
                region: MemoryRegion::Fixed
            }
        );
        assert!(
            func.blocks
                .values()
                .all(|data| !matches!(data.term, Some(Terminator::Deopt { .. }))),
            "no deopt guard"
        );
    }

    /// A pc where deopts were already too frequent gets no guard.
    #[test]
    fn blocked_compare_is_not_guarded() {
        let mut func: Func<'static> = Func::new();
        let at = accessor(&mut func, 1);
        let (index, _) = field_index(&mut func, &at, 1);
        let value = push(
            &mut func,
            at.body,
            Op::LoadElement,
            &[at.tuple, index],
            Type::Any,
        );
        ret(&mut func, at.body, value);
        rewrite(&mut func, &at, true, &|_| true);

        for block in [at.entry, at.sized, at.typed] {
            assert!(!misses_deopt(&func, block));
        }
    }

    /// The predicate inlined as a boolean, then tested by
    /// `(unless (is? v) (error ...))`. The boolean is `#f` on every miss and the
    /// join's test sends `#f` to the error, so the compare becomes a guard
    /// and the boolean `#t`.
    #[test]
    fn materialized_predicate_feeding_an_error_is_guarded() {
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let obj = func.append_param(entry, Type::Any);
        let (sized, typed, join, ok, error) = (
            func.new_block(),
            func.new_block(),
            func.new_block(),
            func.new_block(),
            func.new_block(),
        );
        let flag = func.append_param(join, Type::Any);
        let rtd = const_any(&mut func, entry, RTD);
        let no = const_any(&mut func, entry, SchemeValue::VALUE_FALSE as u64);
        let is_tuple = push(
            &mut func,
            entry,
            Op::TestClass(ClassRef::TUPLE),
            &[obj],
            Type::Bool,
        );
        branch(&mut func, entry, is_tuple, sized, &[], join, &[no]);

        let tuple = checked(
            &mut func,
            sized,
            Op::CheckClass(ClassRef::TUPLE),
            &[obj],
            Type::Heap(ClassRef::TUPLE),
        );
        let len = checked(&mut func, sized, Op::VectorLength, &[tuple], Type::Int32);
        let off = const_i32(&mut func, sized, 0);
        let big_enough = push(
            &mut func,
            sized,
            Op::CmpI32(Cmp::Gt),
            &[len, off],
            Type::Bool,
        );
        branch(&mut func, sized, big_enough, typed, &[], join, &[no]);

        let zero = const_i32(&mut func, typed, 0);
        let index = checked(
            &mut func,
            typed,
            Op::CheckIndex,
            &[tuple, zero],
            Type::Int32,
        );
        let slot = push(
            &mut func,
            typed,
            Op::LoadElement,
            &[tuple, index],
            Type::Any,
        );
        let same = push(&mut func, typed, Op::EqBits, &[slot, rtd], Type::Bool);
        let boxed = push(&mut func, typed, Op::BoolToValue, &[same], Type::Any);
        jump(&mut func, typed, join, &[boxed]);

        let is_false = push(&mut func, join, Op::EqBits, &[flag, no], Type::Bool);
        branch(&mut func, join, is_false, error, &[], ok, &[]);
        ret(&mut func, ok, obj);
        ret(&mut func, error, obj);

        let state = frame(&mut func, obj);
        let cond_frames: HashMap<Value, FrameState> = [is_tuple, big_enough, same]
            .into_iter()
            .map(|c| (c, state))
            .collect();
        let cold_blocks: HashSet<Block> = [error].into_iter().collect();
        let shapes: HashMap<Value, RecordShape> = [(rtd, shape())].into_iter().collect();
        let cx = RecordCx {
            cond_frames: &cond_frames,
            cold_blocks: &cold_blocks,
            blocked: &|_| false,
            shapes: &shapes,
        };
        speculate_records(&mut func, &cx);
        verify(&func).expect("valid IR");

        for block in [entry, sized, typed] {
            assert!(misses_deopt(&func, block), "{block} misses to a deopt");
        }
        assert_eq!(
            func.insts[inst_of(&func, boxed)].op,
            Op::Const(Constant::Bits(SchemeValue::VALUE_TRUE as u64))
        );
    }

    /// An inherited field (or one past the descriptor's own) is left alone.
    #[test]
    fn shape_reports_only_own_fields() {
        let shape = RecordShape {
            constant: Constant::Bits(RTD),
            field_count: 3,
            mutable: vec![None, None, Some(false), Some(true)],
        };
        assert_eq!(shape.own_field_mutable(0), None);
        assert_eq!(shape.own_field_mutable(1), None);
        assert_eq!(shape.own_field_mutable(2), Some(false));
        assert_eq!(shape.own_field_mutable(3), Some(true));
        assert_eq!(shape.own_field_mutable(4), None);
        assert_eq!(shape.own_field_mutable(-1), None);
    }
}
