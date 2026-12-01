//! Bounds-check elimination.

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::mem::offset_of;

use cranelift_entity::{EntityList, EntityRef, SecondaryMap};

use super::forward::{IndexKey, def_inst, index_key, object};
use super::licm::{entry_frame_in, entry_frame_of};
use super::loops::{Loop, find_loops, inst_blocks, int_const};
use super::{PassOutcome, Subst, range};
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{Block, DomTree, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{
    BitOp, Cmp, Edge, Inst, Op, Repr, ShiftKind, Terminator,
};
use crate::runtime::codegen::opt::ir::types::{ClassRef, Type};
use crate::runtime::objectmodel::Vector;
use crate::runtime::prims::def::Primitive;

/// The largest scale and offset a linear form keeps. Anything larger is read
/// as an opaque value, which keeps the `i128` arithmetic far from overflow.
const LIN_LIMIT: i128 = 1 << 48;

/// How far the walks follow definitions.
const DEPTH: usize = 12;

/// `scale * base + offset`, modulo `2^64`. A form without a base is the
/// constant `offset`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Lin {
    base: Option<Value>,
    scale: i128,
    offset: i128,
}

impl Lin {
    fn leaf(value: Value) -> Lin {
        Lin {
            base: Some(value),
            scale: 1,
            offset: 0,
        }
    }

    fn constant(n: i128) -> Lin {
        Lin {
            base: None,
            scale: 0,
            offset: n,
        }
    }

    /// `self + factor * other`, when both forms share a base.
    fn add(self, other: Lin, factor: i128) -> Option<Lin> {
        let base = match (self.base, other.base) {
            (Some(a), Some(b)) if a != b => return None,
            (a, b) => a.or(b),
        };
        let scale = self.scale + factor * other.scale;
        let offset = self.offset + factor * other.offset;
        Lin {
            base: if scale == 0 { None } else { base },
            scale,
            offset,
        }
        .bounded()
    }

    fn times(self, factor: i128) -> Option<Lin> {
        Lin {
            base: if factor == 0 { None } else { self.base },
            scale: self.scale * factor,
            offset: self.offset * factor,
        }
        .bounded()
    }

    fn bounded(self) -> Option<Lin> {
        (self.scale.abs() <= LIN_LIMIT && self.offset.abs() <= LIN_LIMIT).then_some(self)
    }
}

/// `floor(length(obj) / 2^shift)`, with `length(obj)` at most `max_len`.
#[derive(Clone, Copy, Debug)]
struct Scaled {
    obj: Value,
    shift: u32,
    max_len: i64,
    /// A class the length was read under, for the entry guard's own read.
    class: Option<ClassRef>,
}

impl Scaled {
    fn same(&self, other: &Scaled) -> bool {
        self.obj == other.obj && self.shift == other.shift
    }
}

/// The right-hand side of a `Below` fact.
#[derive(Clone, Copy, Debug)]
enum Bound {
    Scaled(Scaled),
    /// Any other value, by identity.
    Opaque(IndexKey),
}

/// Whether two bounds name the same number.
fn same_bound(a: &Bound, b: &Bound) -> bool {
    match (a, b) {
        (Bound::Scaled(a), Bound::Scaled(b)) => a.same(b),
        (Bound::Opaque(a), Bound::Opaque(b)) => a == b,
        _ => false,
    }
}

/// A fact that holds in the current block.
#[derive(Clone, Copy, Debug)]
enum Fact {
    /// `base + offset < bound`, as integers. Without a base, the constant
    /// `offset` is below the bound.
    Below {
        base: Option<Value>,
        offset: i128,
        bound: Bound,
    },
    /// The machine value of `lin` is in `[0, length(obj))`.
    Checked { lin: Lin, obj: Value },
}

/// A step of the walk over the dominator tree.
#[derive(Clone, Copy)]
enum Visit {
    Enter(Block),
    /// Leaves a block, dropping the facts it added.
    Exit(usize),
}

/// What a walk through block parameters found for one value.
enum Walk<T> {
    /// Only parameters already being visited: no information either way.
    Skip,
    Found(T),
    Fail,
}

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let mut work = func.blocks.len();
    let guarded = guard_loop_entry(func, &mut work);

    let range_analysis = range::analyze(func);
    let ctx = Ctx::new(func, &range_analysis, false);
    work += ctx.relations_work;

    let dom = func.dom_tree();
    let preds = func.predecessors();
    let mut children: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    for &block in dom.rpo() {
        if let Some(parent) = dom.idom(block) {
            children[parent].push(block);
        }
    }

    let mut facts: Vec<Fact> = Vec::new();

    let mut end_facts: SecondaryMap<Block, Option<Vec<Fact>>> = SecondaryMap::new();
    let mut rewrites: Vec<Inst> = Vec::new();
    let mut jumps: Vec<(Block, Edge)> = Vec::new();
    let mut stack = vec![Visit::Enter(func.entry)];
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                let mark = facts.len();
                if let Some(fact) = ctx.edge_fact(&preds, block) {
                    facts.push(fact);
                }
                let joined = ctx.param_facts(block, &end_facts, &dom);
                work += joined.len() + preds[block].len();
                facts.extend(joined);
                for &inst in &func.blocks[block].insts {
                    work += 1;
                    let op = func.insts[inst].op;
                    if !matches!(
                        op,
                        Op::CheckIndex | Op::CheckStringIndex | Op::CheckIndexRaw
                    ) {
                        continue;
                    }
                    let args = func.args(inst);
                    let (vector, index) = (args[0], args[1]);
                    let raw = op == Op::CheckIndexRaw;
                    let wanted = if raw { Type::Int64 } else { Type::Any };
                    if func.value_type(index) != wanted {
                        continue;
                    }
                    let obj = object(func, &ctx.subst, vector);
                    let lin = ctx.lin(index, block);
                    let proved = (!raw && range_analysis.bounds_proof(block, vector, index))
                        || ctx.proves_check(block, &facts, obj, index, lin, raw);
                    if proved {
                        rewrites.push(inst);
                    }
                    facts.push(Fact::Checked { lin, obj });
                }
                if let Some(Terminator::Branch {
                    cond,
                    then,
                    otherwise,
                }) = &func.blocks[block].term
                    && let Some(taken) = ctx.branch_truth(block, &facts, *cond)
                {
                    jumps.push((block, if taken { *then } else { *otherwise }));
                }
                end_facts[block] = Some(facts.clone());
                stack.push(Visit::Exit(mark));
                for &child in children[block].iter().rev() {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(mark) => facts.truncate(mark),
        }
    }
    drop(ctx);
    drop(range_analysis);

    let changed = guarded || !rewrites.is_empty() || !jumps.is_empty();
    for inst in rewrites.iter().copied() {
        let index = func.args(inst)[1];
        let data = &mut func.insts[inst];
        data.op = if data.op == Op::CheckIndexRaw {
            Op::Int64ToInt32
        } else {
            Op::Unbox(Repr::Int32)
        };
        data.args = EntityList::from_slice(&[index], &mut func.pool);
        data.frame = None;
    }
    for (block, edge) in jumps {
        func.set_terminator(block, Terminator::Jump(edge));
    }
    PassOutcome { changed, work }
}

/// The analyses one run of the pass reads.
struct Ctx<'f> {
    func: &'f Func<'f>,
    analysis: &'f range::Analysis<'f>,
    subst: Subst,
    /// For each reachable block, its reachable predecessors and the
    /// arguments of each edge into it.
    incoming: HashMap<Block, Vec<(Block, Vec<Value>)>>,
    inst_block: SecondaryMap<Inst, Option<Block>>,
    /// `q -> (i, s, d)`: parameter `q` is `s*i + d` modulo `2^64`, with `i` a
    /// parameter of the same block.
    relations: HashMap<Value, (Value, i128, i128)>,
    relations_work: usize,
    /// Whether the walks through block parameters ignore OSR edges, for the
    /// entry guards' expectations.
    skip_osr: bool,
    osr_blocks: HashSet<Block>,
    reach: RefCell<HashMap<(Block, Block), bool>>,
}

impl<'f> Ctx<'f> {
    fn new(func: &'f Func<'f>, analysis: &'f range::Analysis<'f>, skip_osr: bool) -> Self {
        let mut reachable: SecondaryMap<Block, bool> = SecondaryMap::new();
        for &block in analysis.rpo() {
            reachable[block] = true;
        }
        let mut incoming: HashMap<Block, Vec<(Block, Vec<Value>)>> = HashMap::new();
        for &pred in analysis.rpo() {
            let Some(term) = &func.blocks[pred].term else {
                continue;
            };
            for edge in term.edges() {
                if reachable[edge.block] {
                    incoming
                        .entry(edge.block)
                        .or_default()
                        .push((pred, func.edge_args(&edge).to_vec()));
                }
            }
        }
        let mut ctx = Ctx {
            func,
            analysis,
            subst: Subst::default(),
            incoming,
            inst_block: inst_blocks(func),
            relations: HashMap::new(),
            relations_work: 0,
            skip_osr,
            osr_blocks: func.osr.iter().map(|entry| entry.block).collect(),
            reach: RefCell::new(HashMap::new()),
        };
        ctx.solve_relations();
        ctx
    }

    fn range_of(&self, block: Block, value: Value) -> Option<(i64, i64)> {
        self.analysis.range_of(block, value)
    }

    /// The linear form of `value` in the context of `block`, whose range
    /// facts justify the forms that need a range.
    fn lin(&self, value: Value, block: Block) -> Lin {
        self.lin_at(value, block, 0)
    }

    fn lin_at(&self, value: Value, block: Block, depth: usize) -> Lin {
        let func = self.func;
        let value = self.subst.resolve(value);
        if let Some(n) = int_const(func, value) {
            return Lin::constant(n as i128);
        }
        if depth >= DEPTH {
            return self.leaf(value, depth);
        }
        let Some(inst) = def_inst(func, value) else {
            return self.leaf(value, depth);
        };
        let args = func.args(inst);
        let sub = |position: usize| self.lin_at(args[position], block, depth + 1);
        let fits32 = |lo: i128, hi: i128| lo >= i32::MIN as i128 && hi <= i32::MAX as i128;
        // A total i32 operation is exact when the operand ranges keep its
        // result in `i32`.
        let exact32 = |kind: fn(i128, i128) -> i128| {
            let (Some((alo, ahi)), Some((blo, bhi))) =
                (self.range_of(block, args[0]), self.range_of(block, args[1]))
            else {
                return false;
            };
            let corners = [
                kind(alo as i128, blo as i128),
                kind(alo as i128, bhi as i128),
                kind(ahi as i128, blo as i128),
                kind(ahi as i128, bhi as i128),
            ];
            fits32(
                *corners.iter().min().expect("four corners"),
                *corners.iter().max().expect("four corners"),
            )
        };
        let result = match func.insts[inst].op {
            // These keep the number.
            Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckBigIntFits64
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Int32ToInt64
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Int64)
            | Op::CheckBound { .. } => Some(sub(0)),
            // A passed check's index is in `[0, length)`, so its low word is
            // the number.
            Op::CheckIndex | Op::CheckIndexRaw | Op::CheckStringIndex => Some(sub(1)),
            Op::Int64ToInt32 => self
                .range_of(block, args[0])
                .filter(|&(lo, hi)| fits32(lo as i128, hi as i128))
                .map(|_| sub(0)),
            Op::AddI32Ovf | Op::AddI64Ovf | Op::AddI64 => sub(0).add(sub(1), 1),
            Op::AddI32 if exact32(|a, b| a + b) => sub(0).add(sub(1), 1),
            Op::SubI32Ovf | Op::SubI64Ovf | Op::SubI64 => sub(0).add(sub(1), -1),
            Op::SubI32 if exact32(|a, b| a - b) => sub(0).add(sub(1), -1),
            Op::MulI32Ovf | Op::MulI64Ovf | Op::MulI64 => {
                let (a, b) = (sub(0), sub(1));
                match (a.base, b.base) {
                    (_, None) => a.times(b.offset),
                    (None, _) => b.times(a.offset),
                    _ => None,
                }
            }
            Op::MulI32 if exact32(|a, b| a * b) => {
                let (a, b) = (sub(0), sub(1));
                match (a.base, b.base) {
                    (_, None) => a.times(b.offset),
                    (None, _) => b.times(a.offset),
                    _ => None,
                }
            }
            Op::ShlI32Ovf(n) if n < 32 => sub(0).times(1 << n),
            Op::ShiftI64(ShiftKind::Shl, n) if n < 63 => sub(0).times(1 << n),
            Op::ShiftI32(ShiftKind::Shl, n)
                if n < 31
                    && self
                        .range_of(block, args[0])
                        .is_some_and(|(lo, hi)| fits32((lo as i128) << n, (hi as i128) << n)) =>
            {
                sub(0).times(1 << n)
            }
            _ => None,
        };
        result.unwrap_or_else(|| self.leaf(value, depth))
    }

    /// `value` as its own base, or through the relation of a parameter.
    fn leaf(&self, value: Value, depth: usize) -> Lin {
        if depth < DEPTH
            && let Some(&(base, scale, offset)) = self.relations.get(&value)
        {
            let block = match self.func.value_def(base) {
                ValueDef::Param { block, .. } => block,
                ValueDef::Inst(_) => self.func.entry,
            };
            if let Some(lin) = self.lin_at(base, block, depth + 1).times(scale)
                && let Some(lin) = lin.add(Lin::constant(offset), 1)
            {
                return lin;
            }
        }
        Lin::leaf(value)
    }

    /// The machine value `value` is exactly `base + offset` for every value
    /// `base` takes at `block`.
    fn exact_offset(&self, block: Block, base: Value, offset: i128) -> bool {
        if offset == 0 {
            return true;
        }
        self.range_of(block, base).is_some_and(|(lo, hi)| {
            lo as i128 + offset >= i64::MIN as i128 && hi as i128 + offset <= i64::MAX as i128
        })
    }

    /// The fact the edge into `block` proves, when its only predecessor
    /// branches to it on `a < x` or `a <= x`.
    fn edge_fact(&self, preds: &SecondaryMap<Block, Vec<Block>>, block: Block) -> Option<Fact> {
        let [pred] = preds[block].as_slice() else {
            return None;
        };
        self.edge_fact_from(*pred, block)
    }

    /// The facts on the parameters of `block` that every edge into it
    /// supports: `p + c < bound` when each edge passes an argument the
    /// predecessor's facts (and the edge's own test) bound. A predecessor not
    /// walked yet, a back edge, makes the block get none.
    fn param_facts(
        &self,
        block: Block,
        end_facts: &SecondaryMap<Block, Option<Vec<Fact>>>,
        dom: &DomTree,
    ) -> Vec<Fact> {
        let func = self.func;
        let mut out = Vec::new();
        if block == func.entry {
            return out;
        }
        let Some(edges) = self.incoming.get(&block) else {
            return out;
        };
        let mut views: Vec<(Block, &[Value], Vec<Fact>)> = Vec::with_capacity(edges.len());
        for (pred, args) in edges {
            let Some(facts) = &end_facts[*pred] else {
                return out;
            };
            let mut facts = facts.clone();
            facts.extend(self.edge_fact_from(*pred, block));
            views.push((*pred, args.as_slice(), facts));
        }
        for (index, &param) in func.params(block).iter().enumerate() {
            if !matches!(
                func.value_type(param),
                Type::Int32 | Type::Int64 | Type::Any
            ) {
                continue;
            }
            // For each bound, the weakest offset every edge proves.
            let mut common: Option<Vec<(Bound, i128)>> = None;
            for (pred, args, facts) in &views {
                let Some(&arg) = args.get(index) else {
                    common = Some(Vec::new());
                    break;
                };
                let (base, offset) = self.unit_form(*pred, arg);
                // The strongest offset this edge proves for each bound.
                let mut here: Vec<(Bound, i128)> = Vec::new();
                for fact in facts {
                    let Fact::Below {
                        base: fact_base,
                        offset: c1,
                        bound,
                    } = *fact
                    else {
                        continue;
                    };
                    if fact_base != base {
                        continue;
                    }
                    // `arg = base + offset` and `base + c1 < bound`.
                    let shifted = c1 - offset;
                    match here.iter_mut().find(|(seen, _)| same_bound(seen, &bound)) {
                        Some((_, best)) => *best = (*best).max(shifted),
                        None => here.push((bound, shifted)),
                    }
                }
                common = Some(match common {
                    None => here,
                    Some(previous) => previous
                        .into_iter()
                        .filter_map(|(bound, c)| {
                            here.iter()
                                .find(|(seen, _)| same_bound(seen, &bound))
                                .map(|&(_, other)| (bound, c.min(other)))
                        })
                        .collect(),
                });
                if common.as_ref().is_some_and(Vec::is_empty) {
                    break;
                }
            }
            for (bound, offset) in common.unwrap_or_default() {
                // A fact names its bound's value by identity. A value defined
                // past `block` would be a later instance in the block's
                // dominated code, which the edges say nothing about.
                let named = match bound {
                    Bound::Scaled(scaled) => Some(scaled.obj),
                    Bound::Opaque(IndexKey::Value(value)) => Some(value),
                    Bound::Opaque(IndexKey::Num(_)) => None,
                };
                if let Some(value) = named
                    && !self.dominates_block(value, block, dom)
                {
                    continue;
                }
                if offset.abs() <= LIN_LIMIT {
                    out.push(Fact::Below {
                        base: Some(param),
                        offset,
                        bound,
                    });
                }
            }
        }
        out
    }

    /// Whether the definition of `value` is in a block that strictly
    /// dominates `block`, so every run of `block` sees the instance the
    /// predecessors saw.
    fn dominates_block(&self, value: Value, block: Block, dom: &DomTree) -> bool {
        let def = match self.func.value_def(value) {
            ValueDef::Param { block, .. } => Some(block),
            ValueDef::Inst(inst) => self.inst_block[inst],
        };
        def.is_some_and(|def| def != block && dom.dominates(def, block))
    }

    /// The fact the edge `pred -> block` proves when `pred` branches to
    /// `block` on `a < x` or `a <= x`.
    fn edge_fact_from(&self, pred: Block, block: Block) -> Option<Fact> {
        let func = self.func;
        let Some(Terminator::Branch {
            cond,
            then,
            otherwise,
        }) = &func.blocks[pred].term
        else {
            return None;
        };
        let positive = match (then.block == block, otherwise.block == block) {
            (true, false) => true,
            (false, true) => false,
            _ => return None,
        };
        let cond = def_inst(func, self.subst.resolve(*cond))?;
        let (Op::CmpI32(cmp) | Op::CmpI64(cmp)) = func.insts[cond].op else {
            return None;
        };
        let args = func.args(cond);
        // `lhs < rhs` (`strict`) or `lhs <= rhs` on the edge, after the
        // comparison is read with the edge's polarity.
        let (lhs, rhs, strict) = match (cmp, positive) {
            (Cmp::Lt, true) | (Cmp::Ge, false) => (args[0], args[1], true),
            (Cmp::Gt, true) | (Cmp::Le, false) => (args[1], args[0], true),
            (Cmp::Le, true) | (Cmp::Gt, false) => (args[0], args[1], false),
            (Cmp::Ge, true) | (Cmp::Lt, false) => (args[1], args[0], false),
            _ => return None,
        };
        let (base, offset) = self.unit_form(pred, lhs);
        let bound = match self.scaled(rhs) {
            Some(scaled) => Bound::Scaled(scaled),
            None => Bound::Opaque(index_key(func, &self.subst, rhs)),
        };
        Some(Fact::Below {
            base,
            // `a <= x` is `a - 1 < x`.
            offset: if strict { offset } else { offset - 1 },
            bound,
        })
    }

    /// `value` as `base + offset` with the sum exact at `block`, as the
    /// constant `offset` (no base), or as itself.
    fn unit_form(&self, block: Block, value: Value) -> (Option<Value>, i128) {
        let lin = self.lin(value, block);
        match lin.base {
            None => (None, lin.offset),
            Some(base) if lin.scale == 1 && self.exact_offset(block, base, lin.offset) => {
                (Some(base), lin.offset)
            }
            _ => (Some(canon_value(self.func, &self.subst, value)), 0),
        }
    }

    /// Whether the constant index `c` is in bounds of `length(obj)`: a fact
    /// `c1 < floor(length / 2^k)` gives `length >= 2^k * (c1 + 1)`, and a
    /// passed check of a constant `c' >= c` gives `length > c'`.
    fn proves_constant(&self, facts: &[Fact], obj: Value, c: i128) -> bool {
        if c < 0 {
            return false;
        }
        facts.iter().any(|fact| match *fact {
            Fact::Checked { lin, obj: seen } => {
                seen == obj && lin.base.is_none() && c <= lin.offset
            }
            Fact::Below {
                base: None,
                offset: c1,
                bound: Bound::Scaled(bound),
            } => bound.obj == obj && bound.shift < 62 && c < (1i128 << bound.shift) * (1 + c1),
            Fact::Below { .. } => false,
        })
    }

    /// Whether the facts prove a check of `index` (with form `lin`) against
    /// `length(obj)`.
    fn proves_check(
        &self,
        block: Block,
        facts: &[Fact],
        obj: Value,
        index: Value,
        lin: Lin,
        raw: bool,
    ) -> bool {
        // A tagged index must be a known fixnum.
        if !raw && !self.analysis.proves_fixnum(block, index) {
            return false;
        }
        let (s, c) = (lin.scale, lin.offset);
        let Some(base) = lin.base else {
            return self.proves_constant(facts, obj, c);
        };
        if s <= 0 {
            return false;
        }
        let index_range = self.range_of(block, index);
        let base_range = self.range_of(block, base);

        let mut lower = index_range.is_some_and(|(lo, _)| lo >= 0);
        let mut upper = false;
        for fact in facts.iter().rev() {
            match *fact {
                Fact::Checked {
                    lin: seen,
                    obj: seen_obj,
                } => {
                    if seen.base != lin.base || seen.scale != s {
                        continue;
                    }
                    // `index = seen + d` exactly, since the checked value is in
                    // `[0, length)` with `length < 2^63`, and `d` is small.
                    let d = c - seen.offset;
                    if d >= 0 {
                        lower = true;
                    }
                    if d <= 0 && seen_obj == obj {
                        upper = true;
                    }
                }
                Fact::Below {
                    base: fact_base,
                    offset: c1,
                    bound: Bound::Scaled(bound),
                } => {
                    if fact_base != Some(base) || bound.obj != obj || bound.shift >= 62 {
                        continue;
                    }
                    let step = 1i128 << bound.shift;
                    if s > step || c >= s * (1 + c1) {
                        continue;
                    }
                    // The fact bounds `base` from above; its range bounds it
                    // from below. Together they keep `s*base + c` inside
                    // `i64`, so the machine index is that number.
                    let Some((lo, hi)) = base_range else {
                        continue;
                    };
                    let top = (bound.max_len >> bound.shift) as i128 - 1 - c1;
                    let hi = (hi as i128).min(top);
                    let (low_value, high_value) = (s * lo as i128 + c, s * hi + c);
                    if low_value < i64::MIN as i128 || high_value > i64::MAX as i128 {
                        continue;
                    }
                    upper = true;
                    if low_value >= 0 {
                        lower = true;
                    }
                }
                Fact::Below { .. } => {}
            }
            if lower && upper {
                return true;
            }
        }
        lower && upper
    }

    /// Whether a branch on `cond` at the end of `block` is decided by the
    /// facts.
    fn branch_truth(&self, block: Block, facts: &[Fact], cond: Value) -> Option<bool> {
        let func = self.func;
        let inst = def_inst(func, self.subst.resolve(cond))?;
        let (Op::CmpI32(cmp) | Op::CmpI64(cmp)) = func.insts[inst].op else {
            return None;
        };
        let args = func.args(inst);
        // `a < x` is true, or `a >= x` false, when a fact proves `a < x`.
        let (a, x, truth) = match cmp {
            Cmp::Lt => (args[0], args[1], true),
            Cmp::Ge => (args[0], args[1], false),
            Cmp::Gt => (args[1], args[0], true),
            Cmp::Le => (args[1], args[0], false),
            _ => return None,
        };
        let (base, offset) = self.unit_form(block, a);
        let wanted = self.scaled(x);
        let key = index_key(func, &self.subst, x);
        let proved = facts.iter().any(|fact| {
            let Fact::Below {
                base: fact_base,
                offset: c1,
                bound,
            } = *fact
            else {
                return false;
            };
            // `base + offset <= base + c1 < bound <= x`.
            if fact_base != base || offset > c1 {
                return false;
            }
            match (bound, wanted) {
                (Bound::Scaled(have), Some(want)) => {
                    have.obj == want.obj && have.shift >= want.shift
                }
                (Bound::Opaque(have), _) => have == key,
                _ => false,
            }
        });
        proved.then_some(truth)
    }

    /// The scaled length `value` holds, if it holds one.
    fn scaled(&self, value: Value) -> Option<Scaled> {
        let mut visiting = HashSet::new();
        match self.scaled_at(value, 0, &mut visiting) {
            Walk::Found(scaled) => Some(scaled),
            _ => None,
        }
    }

    fn scaled_at(&self, value: Value, depth: usize, visiting: &mut HashSet<Value>) -> Walk<Scaled> {
        let func = self.func;
        let value = self.subst.resolve(value);
        if depth >= DEPTH {
            return Walk::Fail;
        }
        let inst = match func.value_def(value) {
            ValueDef::Param { block, index } => {
                return self.scaled_param(value, block, index as usize, depth, visiting);
            }
            ValueDef::Inst(inst) => inst,
        };
        let args = func.args(inst);
        let found = |scaled: Option<Scaled>| match scaled {
            Some(scaled) => Walk::Found(scaled),
            None => Walk::Fail,
        };
        let shifted = |found: Walk<Scaled>, by: u32| match found {
            Walk::Found(scaled) if scaled.shift + by < 62 => Walk::Found(Scaled {
                shift: scaled.shift + by,
                ..scaled
            }),
            Walk::Found(_) => Walk::Fail,
            other => other,
        };
        match func.insts[inst].op {
            Op::VectorLength => found(Some(Scaled {
                obj: object(func, &self.subst, args[0]),
                shift: 0,
                max_len: i32::MAX as i64,
                class: class_of(func, args[0], 0),
            })),
            Op::Load { field, .. }
                if field == (crate::runtime::sabi::STRING_LENGTH / 8) as u32
                    && func.value_type(args[0]) == Type::Heap(ClassRef::STRING) =>
            {
                found(Some(Scaled {
                    obj: object(func, &self.subst, args[0]),
                    shift: 0,
                    max_len: i32::MAX as i64,
                    class: Some(ClassRef::STRING),
                }))
            }
            Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckBigIntFits64
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Int32ToInt64
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Int64) => self.scaled_at(args[0], depth + 1, visiting),
            // A scaled length is non-negative and at most `i32::MAX`, so the
            // low word is the number.
            Op::Int64ToInt32 => match self.scaled_at(args[0], depth + 1, visiting) {
                Walk::Found(scaled) if scaled.max_len <= i32::MAX as i64 => Walk::Found(scaled),
                Walk::Found(_) => Walk::Fail,
                other => other,
            },
            // Both shifts floor a non-negative number.
            Op::ShiftI64(ShiftKind::Sar | ShiftKind::Shr, n)
            | Op::ShiftI32(ShiftKind::Sar | ShiftKind::Shr, n) => {
                let source = floor_source(func, args[0], n).unwrap_or(args[0]);
                shifted(self.scaled_at(source, depth + 1, visiting), u32::from(n))
            }
            // A quotient of a non-negative number by `2^n` is its floor.
            Op::QuotI32 | Op::QuotI64 => match int_const(func, args[1]) {
                Some(d) if d >= 2 && (d as u64).is_power_of_two() => shifted(
                    self.scaled_at(args[0], depth + 1, visiting),
                    d.trailing_zeros(),
                ),
                _ => Walk::Fail,
            },
            // TODO: make CPS simply emit string-length primitives
            Op::CallPrim { prim, .. } => match Primitive::from_id(prim.index() as u16) {
                Some(Primitive::UsizeToValue) => self.scaled_at(args[0], depth + 1, visiting),
                Some(Primitive::Refptr) => {
                    let offset = index_key(func, &self.subst, args[1]);
                    let length_offset = IndexKey::Num(offset_of!(Vector, length) as i32);
                    let string_offset = IndexKey::Num(crate::runtime::sabi::STRING_LENGTH as i32);
                    found(
                        (offset == length_offset || offset == string_offset).then(|| Scaled {
                            obj: object(func, &self.subst, args[0]),
                            shift: 0,
                            max_len: i32::MAX as i64,
                            class: None,
                        }),
                    )
                }
                _ => Walk::Fail,
            },
            _ => Walk::Fail,
        }
    }

    /// A block parameter holds a scaled length when every edge into its
    /// block passes the same one (or the parameter itself). The object must
    /// not be redefined while the block runs again, so its definition must
    /// not be reachable from the block.
    fn scaled_param(
        &self,
        value: Value,
        block: Block,
        index: usize,
        depth: usize,
        visiting: &mut HashSet<Value>,
    ) -> Walk<Scaled> {
        // An entry parameter is an input of the function.
        if block == self.func.entry || !self.incoming.contains_key(&block) {
            return Walk::Fail;
        }
        if !visiting.insert(value) {
            return Walk::Skip;
        }
        let mut result: Option<Scaled> = None;
        let mut failed = false;
        for (pred, args) in self.incoming.get(&block).map(Vec::as_slice).unwrap_or(&[]) {
            if self.skip_osr && self.osr_blocks.contains(pred) {
                continue;
            }
            let Some(&arg) = args.get(index) else {
                failed = true;
                break;
            };
            if self.subst.resolve(arg) == value {
                continue;
            }
            match self.scaled_at(arg, depth + 1, visiting) {
                Walk::Skip => {}
                Walk::Fail => {
                    failed = true;
                    break;
                }
                Walk::Found(scaled) => match &mut result {
                    None => result = Some(scaled),
                    Some(previous) if previous.same(&scaled) => {
                        previous.class = previous.class.or(scaled.class);
                        previous.max_len = previous.max_len.max(scaled.max_len);
                    }
                    Some(_) => {
                        failed = true;
                        break;
                    }
                },
            }
        }
        visiting.remove(&value);
        if failed {
            return Walk::Fail;
        }
        match result {
            None => Walk::Skip,
            Some(scaled) => {
                let def = match self.func.value_def(scaled.obj) {
                    ValueDef::Param { block, .. } => Some(block),
                    ValueDef::Inst(inst) => self.inst_block[inst],
                };
                match def {
                    Some(def) if !self.reaches(block, def) => Walk::Found(scaled),
                    _ => Walk::Fail,
                }
            }
        }
    }

    /// Whether some path of at least one edge leads from `from` to `to`.
    fn reaches(&self, from: Block, to: Block) -> bool {
        if let Some(&known) = self.reach.borrow().get(&(from, to)) {
            return known;
        }
        let mut seen: HashSet<Block> = HashSet::new();
        let mut stack: Vec<Block> = Vec::new();
        let successors = |block: Block| -> Vec<Block> {
            self.func.blocks[block]
                .term
                .as_ref()
                .map(|term| term.edges().iter().map(|edge| edge.block).collect())
                .unwrap_or_default()
        };
        stack.extend(successors(from));
        let mut found = false;
        while let Some(block) = stack.pop() {
            if block == to {
                found = true;
                break;
            }
            if seen.insert(block) {
                stack.extend(successors(block));
            }
        }
        self.reach.borrow_mut().insert((from, to), found);
        found
    }

    /// Finds the parameter pairs `q = s*i + d` that every edge into their
    /// block maintains
    fn solve_relations(&mut self) {
        let func = self.func;
        let numeric = |value: Value| {
            matches!(
                func.value_type(value),
                Type::Int32 | Type::Int64 | Type::Any
            )
        };
        let blocks: Vec<Block> = self.analysis.rpo().to_vec();
        let mut work = 0;
        // Candidates come from one edge whose two arguments share a base,
        // such as the seed edge strength reduction adds. Reading sources
        // through the candidates found so far lets a candidate in an
        // unrolled copy come from its sibling.
        for _ in 0..3 {
            let mut added = false;
            for &block in &blocks {
                let params = func.params(block);
                if params.len() < 2 || params.len() > 24 {
                    continue;
                }
                let Some(edges) = self.incoming.get(&block) else {
                    continue;
                };
                for (qi, &q) in params.iter().enumerate() {
                    // The derived values strength reduction adds are raw
                    // `Int64` parameters.
                    if self.relations.contains_key(&q) || func.value_type(q) != Type::Int64 {
                        continue;
                    }
                    for (ii, &i) in params.iter().enumerate() {
                        if ii == qi || !numeric(i) {
                            continue;
                        }
                        // One edge whose two arguments share a base names the
                        // pair. So do a constant start on one edge and a step
                        // of both on another: `q0 = s*i0 + d`, and `q += s*b`
                        // while `i += b`.
                        let mut start: Option<(i128, i128)> = None;
                        let mut step: Option<(i128, i128)> = None;
                        let mut candidate: Option<(i128, i128)> = None;
                        for (pred, args) in edges {
                            work += 1;
                            let (Some(&aq), Some(&ai)) = (args.get(qi), args.get(ii)) else {
                                continue;
                            };
                            let (lq, li) = (self.lin(aq, *pred), self.lin(ai, *pred));
                            if lq.base.is_none() && li.base.is_none() {
                                start = Some((lq.offset, li.offset));
                            } else if lq.base == Some(q)
                                && li.base == Some(i)
                                && lq.scale == 1
                                && li.scale == 1
                                && li.offset != 0
                                && lq.offset % li.offset == 0
                            {
                                step = Some((lq.offset, li.offset));
                            } else if lq.base.is_some() && lq.base == li.base && li.scale == 1 {
                                candidate = Some((lq.scale, lq.offset - lq.scale * li.offset));
                                break;
                            }
                        }
                        if candidate.is_none()
                            && let (Some((q0, i0)), Some((a, b))) = (start, step)
                        {
                            let s = a / b;
                            candidate = Some((s, q0 - s * i0));
                        }
                        let Some((s, d)) = candidate else {
                            continue;
                        };
                        // `s == 1` pairs are kept one way round, so the
                        // relations never read each other in a cycle.
                        if s < 1 || (s == 1 && qi < ii) || s > LIN_LIMIT || d.abs() > LIN_LIMIT {
                            continue;
                        }
                        self.relations.insert(q, (i, s, d));
                        added = true;
                        break;
                    }
                }
            }
            // Drop the candidates some edge breaks until the rest hold.
            loop {
                let mut broken: Vec<Value> = Vec::new();
                for (&q, &(i, s, d)) in &self.relations {
                    let (ValueDef::Param { block, index: qi }, ValueDef::Param { index: ii, .. }) =
                        (func.value_def(q), func.value_def(i))
                    else {
                        broken.push(q);
                        continue;
                    };
                    for (pred, args) in self.incoming.get(&block).map(Vec::as_slice).unwrap_or(&[])
                    {
                        work += 1;
                        let (Some(&aq), Some(&ai)) = (args.get(qi as usize), args.get(ii as usize))
                        else {
                            broken.push(q);
                            break;
                        };
                        let (lq, li) = (self.lin(aq, *pred), self.lin(ai, *pred));
                        let holds = Lin {
                            base: li.base,
                            scale: li.scale,
                            offset: li.offset,
                        }
                        .times(s)
                        .and_then(|scaled| scaled.add(Lin::constant(d), 1))
                        .is_some_and(|expected| {
                            expected.offset == lq.offset
                                && expected.scale == lq.scale
                                && (expected.base == lq.base || expected.scale == 0)
                        });
                        if !holds {
                            broken.push(q);
                            break;
                        }
                    }
                }
                if broken.is_empty() {
                    break;
                }
                for q in broken {
                    self.relations.remove(&q);
                }
            }
            if !added {
                break;
            }
        }
        self.relations_work = work;
    }
}

/// `value` through the guards and boxes that keep its number.
fn canon_value(func: &Func, subst: &Subst, value: Value) -> Value {
    let mut value = subst.resolve(value);
    for _ in 0..DEPTH {
        let Some(inst) = def_inst(func, value) else {
            break;
        };
        match func.insts[inst].op {
            Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckBigIntFits64
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Int32ToInt64
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Int64) => value = subst.resolve(func.args(inst)[0]),
            _ => break,
        }
    }
    value
}

/// `x` when `value` is `x - (x & (2^j - 1))` with `j <= shift`. The bits it
/// clears are the ones a shift by `shift` drops.
fn floor_source(func: &Func, value: Value, shift: u8) -> Option<Value> {
    let inst = def_inst(func, value)?;
    if !matches!(func.insts[inst].op, Op::SubI64 | Op::SubI32) {
        return None;
    }
    let &[x, low] = func.args(inst) else {
        return None;
    };
    let masked = def_inst(func, low)?;
    if !matches!(
        func.insts[masked].op,
        Op::BitI64(BitOp::And) | Op::BitI32(BitOp::And)
    ) {
        return None;
    }
    let mask_args = func.args(masked);
    let mask = if mask_args[0] == x {
        int_const(func, mask_args[1])?
    } else if mask_args[1] == x {
        int_const(func, mask_args[0])?
    } else {
        return None;
    };
    let bits = (mask as u64).wrapping_add(1);
    (mask >= 0 && bits.is_power_of_two() && bits.trailing_zeros() <= u32::from(shift)).then_some(x)
}

/// A class `value` was checked to have, looking through block parameters.
fn class_of(func: &Func, value: Value, depth: usize) -> Option<ClassRef> {
    if let Type::Heap(class) = func.value_type(value) {
        return Some(class);
    }
    if depth >= 4 {
        return None;
    }
    match func.value_def(value) {
        ValueDef::Inst(inst) => match func.insts[inst].op {
            Op::CheckClass(class) => Some(class),
            _ => None,
        },
        ValueDef::Param { block, index } => {
            for (_, data) in func.blocks.iter() {
                let Some(term) = &data.term else {
                    continue;
                };
                for edge in term.edges() {
                    if edge.block != block {
                        continue;
                    }
                    if let Some(&arg) = func.edge_args(&edge).get(index as usize)
                        && arg != value
                        && let Some(class) = class_of(func, arg, depth + 1)
                    {
                        return Some(class);
                    }
                }
            }
            None
        }
    }
}

/// A guard planned at a loop's entry.
enum EntryGuard {
    /// The entry value of header parameter `index` must be in
    /// `[0, i32::MAX)`.
    NonNegative { index: usize },
    /// The invariant `bound` must equal `floor(length(checked) / 2^shift)`,
    /// and the loop reads that instead.
    Length {
        bound: Value,
        checked: Value,
        shift: u32,
    },
}

/// Adds the guards of one loop entry, as the module docs describe. Returns
/// whether it changed the function.
fn guard_loop_entry(func: &mut Func, work: &mut usize) -> bool {
    if func.osr.is_empty() {
        return false;
    }
    let dom = func.dom_tree();
    let mut loops = find_loops(func, &dom);
    loops.sort_by_key(|lp| lp.blocks.len());
    // Only a loop that checks an index or tests one in its body gains
    // anything.
    loops.retain(|lp| {
        lp.blocks.iter().any(|&block| {
            func.blocks[block].insts.iter().any(|&inst| {
                matches!(
                    func.insts[inst].op,
                    Op::CheckIndex | Op::CheckIndexRaw | Op::CheckStringIndex
                ) || (block != lp.header
                    && matches!(func.insts[inst].op, Op::CmpI32(_) | Op::CmpI64(_)))
            })
        })
    });
    if loops.is_empty() {
        return false;
    }
    *work += 4 * (func.insts.len() + func.blocks.len());
    let plan = {
        let actual = range::analyze(func);
        let expected = range::analyze_without_osr(func);
        let real = Ctx::new(func, &actual, false);
        let normal = Ctx::new(func, &expected, true);
        *work += real.relations_work + normal.relations_work;
        loops.iter().enumerate().find_map(|(position, lp)| {
            *work += lp.blocks.len();
            plan_entry(func, lp, &dom, &actual, &expected, &real, &normal)
                .map(|(pre, guards)| (position, pre, guards))
        })
    };
    let Some((position, pre, guards)) = plan else {
        return false;
    };
    apply_entry(func, &loops[position], pre, guards)
}

/// The guards one loop's entry needs, and its preheader.
fn plan_entry(
    func: &Func,
    lp: &Loop,
    dom: &DomTree,
    actual: &range::Analysis<'_>,
    expected: &range::Analysis<'_>,
    real: &Ctx<'_>,
    normal: &Ctx<'_>,
) -> Option<(Block, Vec<EntryGuard>)> {
    let header = lp.header;
    // One entering block, a jump, and no OSR edge straight into the header.
    // That block is the preheader, and every entry passes it.
    let mut entering: Vec<Block> = Vec::new();
    for &pred in dom.rpo() {
        if lp.member[pred] {
            continue;
        }
        let Some(term) = &func.blocks[pred].term else {
            continue;
        };
        if term.edges().iter().any(|edge| edge.block == header) {
            entering.push(pred);
        }
    }
    let [pre] = entering.as_slice() else {
        return None;
    };
    let pre = *pre;
    if real.osr_blocks.contains(&pre) {
        return None;
    }
    let Some(Terminator::Jump(entry_edge)) = &func.blocks[pre].term else {
        return None;
    };
    let entry_args = func.edge_args(entry_edge).to_vec();

    // The header's exit test: `a < x` (or `x > a`) keeps looping.
    let Some(Terminator::Branch {
        cond,
        then,
        otherwise,
    }) = &func.blocks[header].term
    else {
        return None;
    };
    let cond_inst = def_inst(func, *cond)?;
    let (Op::CmpI32(cmp) | Op::CmpI64(cmp)) = func.insts[cond_inst].op else {
        return None;
    };
    let args = func.args(cond_inst);
    let stay_then = lp.member[then.block] && !lp.member[otherwise.block];
    let stay_else = lp.member[otherwise.block] && !lp.member[then.block];
    let (counter, bound) = match (cmp, stay_then, stay_else) {
        (Cmp::Lt, true, false) | (Cmp::Ge, false, true) => (args[0], args[1]),
        (Cmp::Gt, true, false) | (Cmp::Le, false, true) => (args[1], args[0]),
        _ => return None,
    };
    let mut guards = Vec::new();
    let counter = canon_value(func, &real.subst, counter);
    if let ValueDef::Param { block, index } = func.value_def(counter)
        && block == header
        && expected
            .range_of(header, counter)
            .is_some_and(|(lo, _)| lo >= 0)
        && let Some(&start) = entry_args.get(index as usize)
        && matches!(
            func.value_type(start),
            Type::Any | Type::Int32 | Type::Int64
        )
        && !actual.range_of(pre, start).is_some_and(|(lo, _)| lo >= 0)
        && expected
            .range_of(pre, start)
            .is_some_and(|(lo, hi)| lo >= 0 && hi < i32::MAX as i64)
    {
        guards.push(EntryGuard::NonNegative {
            index: index as usize,
        });
    }

    // The bound: invariant in the loop, a scaled length on the normal entry
    // only, and an object whose checked value the preheader can read.
    let inst_block = &real.inst_block;
    let outside = |value: Value| match func.value_def(value) {
        ValueDef::Param { block, .. } => !lp.member[block],
        ValueDef::Inst(inst) => inst_block[inst].is_some_and(|block| !lp.member[block]),
    };
    let def_dominates = |value: Value, at: Block| match func.value_def(value) {
        ValueDef::Param { block, .. } => dom.dominates(block, at),
        ValueDef::Inst(inst) => inst_block[inst].is_some_and(|block| dom.dominates(block, at)),
    };
    if outside(bound)
        && matches!(
            func.value_type(bound),
            Type::Any | Type::Int32 | Type::Int64
        )
        && real.scaled(bound).is_none()
        && let Some(scaled) = normal.scaled(bound)
        && scaled.shift < 31
        && let Some(checked) = checked_object(func, &real.subst, scaled.obj, |value| {
            def_dominates(value, pre)
        })
    {
        guards.push(EntryGuard::Length {
            bound,
            checked,
            shift: scaled.shift,
        });
    }
    (!guards.is_empty()).then_some((pre, guards))
}

fn checked_object(
    func: &Func,
    subst: &Subst,
    obj: Value,
    readable: impl Fn(Value) -> bool,
) -> Option<Value> {
    for (_, data) in func.blocks.iter() {
        for &inst in &data.insts {
            if !matches!(
                func.insts[inst].op,
                Op::VectorLength | Op::CheckIndex | Op::CheckIndexRaw
            ) {
                continue;
            }
            let vector = func.args(inst)[0];
            if object(func, subst, vector) == obj && readable(vector) {
                return Some(vector);
            }
        }
    }
    None
}

/// Emits `guards` in the preheader `pre` of `lp`.
fn apply_entry(func: &mut Func, lp: &Loop, pre: Block, guards: Vec<EntryGuard>) -> bool {
    let Some(entry) = entry_frame_of(func, lp) else {
        return false;
    };
    if func.spec_blocked.contains(&func.frames[entry].pc) {
        return false;
    }
    let Some(Terminator::Jump(edge)) = func.blocks[pre].term.clone() else {
        return false;
    };
    let mut entry_args = func.edge_args(&edge).to_vec();
    let frame = entry_frame_in(func, lp, pre, &entry_args, entry);
    let mut replace: Vec<(Value, Value)> = Vec::new();
    for guard in guards {
        match guard {
            EntryGuard::NonNegative { index } => {
                let start = entry_args[index];
                if let Some(guarded) = guard_non_negative(func, pre, start, frame) {
                    entry_args[index] = guarded;
                }
            }
            EntryGuard::Length {
                bound,
                checked,
                shift,
            } => {
                if let Some(recomputed) = guard_length(func, pre, bound, checked, shift, frame) {
                    replace.push((bound, recomputed));
                }
            }
        }
    }
    let edge = func.edge(lp.header, &entry_args);
    func.set_terminator(pre, Terminator::Jump(edge));
    // The loop reads the recomputed bound. Frame states keep the original,
    // which is equal.
    for (from, to) in replace {
        for &block in &lp.blocks {
            for inst in func.blocks[block].insts.clone() {
                let args = func.args(inst).to_vec();
                if args.contains(&from) {
                    let args: Vec<Value> = args
                        .into_iter()
                        .map(|arg| if arg == from { to } else { arg })
                        .collect();
                    func.insts[inst].args = EntityList::from_slice(&args, &mut func.pool);
                }
            }
            let Some(mut term) = func.blocks[block].term.take() else {
                continue;
            };
            if let Terminator::Branch { cond, .. } = &mut term
                && *cond == from
            {
                *cond = to;
            }
            for edge in term.edges_mut() {
                let args = func.edge_args(edge).to_vec();
                if args.contains(&from) {
                    let args: Vec<Value> = args
                        .into_iter()
                        .map(|arg| if arg == from { to } else { arg })
                        .collect();
                    edge.args = EntityList::from_slice(&args, &mut func.pool);
                }
            }
            func.blocks[block].term = Some(term);
        }
    }
    true
}

/// `start` guarded to `[0, i32::MAX)`, in the type of `start`.
fn guard_non_negative(
    func: &mut Func,
    pre: Block,
    start: Value,
    frame: FrameState,
) -> Option<Value> {
    let bound = Op::CheckBound {
        len: i32::MAX as u32,
        raw: false,
    };
    let push = |func: &mut Func, op: Op, args: &[Value], ty: Type, frame: Option<FrameState>| {
        func.push_inst(pre, op, args, Some(ty), frame)
            .expect("the operation has a result")
    };
    Some(match func.value_type(start) {
        Type::Any => {
            let raw = push(func, bound, &[start], Type::Int32, Some(frame));
            push(func, Op::Box(Repr::Int32), &[raw], Type::Any, None)
        }
        Type::Int32 => {
            let tagged = push(func, Op::Box(Repr::Int32), &[start], Type::Any, None);
            push(func, bound, &[tagged], Type::Int32, Some(frame))
        }
        Type::Int64 => {
            let raw = push(
                func,
                Op::CheckBound {
                    len: i32::MAX as u32,
                    raw: true,
                },
                &[start],
                Type::Int32,
                Some(frame),
            );
            let tagged = push(func, Op::Box(Repr::Int32), &[raw], Type::Any, None);
            push(func, Op::Unbox(Repr::Int64), &[tagged], Type::Int64, None)
        }
        _ => return None,
    })
}

/// Guards `bound == floor(length(checked) / 2^shift)` and returns the
/// recomputed length in the type of `bound`. The equality is a bounds check
/// of the difference against a length of one.
fn guard_length(
    func: &mut Func,
    pre: Block,
    bound: Value,
    checked: Value,
    shift: u32,
    frame: FrameState,
) -> Option<Value> {
    let push = |func: &mut Func, op: Op, args: &[Value], ty: Type, frame: Option<FrameState>| {
        func.push_inst(pre, op, args, Some(ty), frame)
            .expect("the operation has a result")
    };
    let ty = func.value_type(bound);
    if !matches!(ty, Type::Any | Type::Int32 | Type::Int64) {
        return None;
    }
    let length = push(func, Op::VectorLength, &[checked], Type::Int32, Some(frame));
    let scaled = if shift > 0 {
        push(
            func,
            Op::ShiftI32(ShiftKind::Sar, shift as u8),
            &[length],
            Type::Int32,
            None,
        )
    } else {
        length
    };
    let tagged = push(func, Op::Box(Repr::Int32), &[scaled], Type::Any, None);
    let wide = push(func, Op::Unbox(Repr::Int64), &[tagged], Type::Int64, None);
    let actual = match ty {
        Type::Int64 => bound,
        Type::Int32 => {
            let boxed = push(func, Op::Box(Repr::Int32), &[bound], Type::Any, None);
            push(func, Op::Unbox(Repr::Int64), &[boxed], Type::Int64, None)
        }
        _ => push(func, Op::CheckInt64, &[bound], Type::Int64, Some(frame)),
    };
    let difference = push(func, Op::SubI64, &[actual, wide], Type::Int64, None);
    push(
        func,
        Op::CheckBound { len: 1, raw: true },
        &[difference],
        Type::Int32,
        Some(frame),
    );
    Some(match ty {
        Type::Int64 => wide,
        Type::Int32 => scaled,
        _ => tagged,
    })
}
