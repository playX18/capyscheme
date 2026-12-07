//! Functions: blocks with parameters, the instruction and value arenas, and
//! dominators.

use crate::runtime::codegen::opt::{HashMap, HashSet};
use std::cell::{Cell, RefCell};
use std::ops::{Index, IndexMut};
use std::rc::Rc;

use cranelift_entity::{EntityList, EntityRef, ListPool, PrimaryMap, SecondaryMap, entity_impl};

use crate::runtime::codegen::opt::ir::inst::Constant;
use crate::runtime::objectmodel::Value as SchemeValue;

use super::frame_state::{FrameState, FrameStateData};
use super::inst::{Edge, Inst, InstData, Op, Terminator};
use super::types::{CodeRef, CodeSource, Type};

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Block(u32);
entity_impl!(Block, "block");

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Value(u32);
entity_impl!(Value, "v");

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ValueDef {
    Param { block: Block, index: u32 },
    Inst(Inst),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ValueData {
    pub ty: Type,
    pub def: ValueDef,
}

#[derive(Clone, Debug, Default)]
pub struct BlockData {
    pub params: EntityList<Value>,
    pub insts: Vec<Inst>,
    pub term: Option<Terminator>,
}

/// An OSR entry: a loop header that the entry block can transfer into from
/// a running baseline frame.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OsrEntry {
    pub block: Block,
    pub header: Block,
    pub pc: u32,
    /// The bytecode register of each parameter of `block`, in order.
    pub regs: Vec<u32>,
    /// The selector value that enters this block. Selector 0 is the normal
    /// entry.
    pub selector: u32,
}

/// The variadic entry of a procedure starting with `enter_rest`: extra arguments
/// go into a vector in pseudo register `reg`, carried by every join and frame
/// state. A deopt copies its elements back to `r[base..]`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RestInfo {
    pub required: u32,
    pub cnt: u32,
    pub base: u32,
    /// The pseudo register of the rest vector. In scalar mode it is the first
    /// of the `scalars` extra-argument registers.
    pub reg: u32,
    /// Scalar mode: the first `n` extras live in `reg..reg + n` (`undefined` past
    /// the count); `reg + n` holds the rest vector or empty-list marker, read only
    /// by deopt. `None`: vector mode, `reg` holds every extra.
    pub scalars: Option<u32>,
}

impl RestInfo {
    pub fn width(&self) -> u32 {
        self.scalars.map_or(1, |n| n + 1)
    }
}

/// One entry of a multi-entry `case-lambda`, entered from the function's entry
/// `Switch`. `block`'s parameters are the registers live at the clause entry,
/// plus the shared rest-vector pseudo register for a variadic clause.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CaseClause {
    /// The selector the entry sets to enter this clause (the table row).
    pub selector: u32,
    /// The clause's arity range: `min == max` for a fixed clause, `max` is
    /// `u32::MAX` for a variadic one.
    pub min: u32,
    pub max: u32,
    pub start: u32,
    /// The pc one past the clause: the next clause's start, or the code end.
    pub end: u32,
    pub block: Block,
    /// The frame registers loaded into the block's parameters, in order.
    /// The rest-vector pseudo register is not part of this list.
    pub regs: Vec<u32>,
    /// Set for a variadic clause: its rest count/base and required count.
    pub rest: Option<RestInfo>,
}

pub struct Func<'gc> {
    /// `name at file:line:col` of the root procedure, for dumps and logs.
    pub label: String,
    pub entry: Block,
    pub blocks: PrimaryMap<Block, BlockData>,
    pub insts: PrimaryMap<Inst, InstData>,
    pub values: PrimaryMap<Value, ValueData>,
    pub frames: PrimaryMap<FrameState, FrameStateData>,
    /// The code blocks the IR names. `CodeRef(0)` is always the root.
    pub codes: PrimaryMap<CodeRef, CodeSource<'gc>>,
    pub pool: ListPool<Value>,
    pub entry_regs: Vec<u32>,
    /// The OSR entries, in selector order. Empty when no loop can be
    /// entered from a baseline frame.
    pub osr: Vec<OsrEntry>,
    /// The entry's selector parameter, present exactly when `osr` is not
    /// empty. It is the last parameter of the entry block.
    pub entry_selector: Option<Value>,
    /// Set for a variadic procedure.
    pub rest: Option<RestInfo>,
    /// The clauses of a multi-entry `case-lambda`.
    /// Empty for an ordinary procedure.
    pub case_clauses: Vec<CaseClause>,
    pub rest_reg: Option<u32>,
    pub heap_constants: Vec<crate::runtime::objectmodel::Value<'gc>>,
    /// The globals whose values this function folded.
    pub deps: Vec<GlobalDep<'gc>>,
    /// Class descriptors whose layout an inline instance allocation assumed;
    /// redefining one invalidates the unit.
    pub class_deps: Vec<ClassDep<'gc>>,
    pub generic_deps: Vec<GenericDep<'gc>>,
    pub generic_cold: bool,
    pub checks_invalid: bool,
    pub osr_checks: HashSet<Inst>,
    pub cell_checks: HashMap<Inst, crate::runtime::objectmodel::Value<'gc>>,
    pub versioned: HashSet<Block>,
    pub unswitched: HashSet<Block>,
    pub peeled: HashSet<Block>,
    pub unrolled: HashSet<Block>,
    pub spec_blocked: HashSet<u32>,
    /// The pc of the bytecode a guard checks, when its frame resumes earlier
    /// (`passes::fsa`). Exit profiles key on it.
    pub guard_pc: HashMap<Inst, u32>,
    /// Allocations with no other reference before an OSR entry, computed on the
    /// builder's output (`passes::osralias`). Passes never add to it.
    pub osr_unaliased: HashSet<Inst>,
    /// The builder's cold blocks, the ones that call an error or slow-path
    /// procedure. Read by the inliner to size a callee by its hot path; not
    /// kept up to date by the passes.
    pub cold_blocks: HashSet<Block>,
    /// The profiled branches, by the block each ends. A pass that retargets or swaps the
    /// arms of a branch leaves its hint stale, which [`Func::block_frequencies`] ignores.
    pub branch_hints: HashMap<Block, BranchHint>,
    dom_cache: RefCell<Option<DomCache>>,
    dom_scratch: Cell<Vec<u32>>,
}

/// How a profiled conditional branch split: the chance of `then`, which `otherwise` takes
/// the rest of.
#[derive(Clone, Copy, Debug)]
pub struct BranchHint {
    pub then: Block,
    pub otherwise: Block,
    pub then_prob: f32,
}

struct DomCache {
    sig: Vec<u32>,
    tree: Rc<DomTree>,
}

/// A variable whose value the function folded into constants
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GlobalDep<'gc> {
    pub variable: crate::runtime::objectmodel::Value<'gc>,
    /// The value folded, rooted until the install.
    pub value: crate::runtime::objectmodel::Value<'gc>,
}

#[derive(Clone, Copy, Debug)]
pub struct GenericDep<'gc> {
    pub generic: crate::runtime::objectmodel::Value<'gc>,
    pub epoch: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ClassDep<'gc> {
    pub class: crate::runtime::objectmodel::Value<'gc>,
    pub id: u32,
    /// Its layout stamp at build time, or, for a subtree dependency, its
    /// subclass stamp.
    pub stamp: u32,
    pub kind: ClassDepKind,
}

/// What a [`ClassDep`] assumed, and so which of the class's watchpoint sets
/// the installed unit registers with.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ClassDepKind {
    /// The descriptor stays the current one for its id, with this layout.
    /// The unit registers with the redefinition set.
    Layout,
    /// The unit knows every descendant of the class, so it registers with
    /// the subclass set.
    Subtree,
    /// The stock method alone answers slot operation `op` (`OP_REF`/`OP_SET`) for
    /// instances. No stamp, so the installer re-decides under the current set.
    Protocol(usize),
    /// The class's custom protocol methods stay as they are. `stamp` is its protocol
    /// generation, and the unit registers with the slot protocol set.
    Target,
    /// A record type whose records keep their layout; a migration fires its
    /// watchpoint set. `id` and `stamp` are unused.
    Record,
}

impl<'gc> Func<'gc> {
    /// Whether a watchpoint can break an assumption while a frame is live, so live
    /// frames must be evicted when the unit is invalidated.
    pub fn may_invalidate(&self) -> bool {
        !self.deps.is_empty() || !self.class_deps.is_empty() || !self.generic_deps.is_empty()
    }

    /// Whether the unit relies on the layout of a record type that may be
    /// migrated.
    pub fn depends_on_records(&self) -> bool {
        self.class_deps
            .iter()
            .any(|dep| dep.kind == ClassDepKind::Record)
    }

    pub fn heap_constant(&mut self, value: crate::runtime::objectmodel::Value<'gc>) -> u32 {
        let index = match self.heap_constants.iter().position(|&b| b == value) {
            Some(index) => index,
            None => {
                self.heap_constants.push(value);
                self.heap_constants.len() - 1
            }
        };
        index as u32 + 1
    }

    pub fn clause_at(&self, pc: u32) -> Option<usize> {
        self.case_clauses
            .iter()
            .position(|clause| pc >= clause.start && pc < clause.end)
    }

    pub fn new() -> Self {
        let mut blocks = PrimaryMap::new();
        let entry = blocks.push(BlockData::default());
        let mut codes = PrimaryMap::new();
        codes.push(CodeSource::Root);
        Self {
            label: "<unknown procedure>".to_string(),
            entry,
            blocks,
            insts: PrimaryMap::new(),
            values: PrimaryMap::new(),
            frames: PrimaryMap::new(),
            codes,
            pool: ListPool::new(),
            entry_regs: Vec::new(),
            osr: Vec::new(),
            entry_selector: None,
            rest: None,
            case_clauses: Vec::new(),
            rest_reg: None,
            heap_constants: Vec::new(),
            deps: Vec::new(),
            class_deps: Vec::new(),
            generic_deps: Vec::new(),
            generic_cold: false,
            checks_invalid: false,
            osr_checks: HashSet::default(),
            cell_checks: HashMap::default(),
            versioned: HashSet::default(),
            unswitched: HashSet::default(),
            peeled: HashSet::default(),
            unrolled: HashSet::default(),
            spec_blocked: HashSet::default(),
            guard_pc: HashMap::default(),
            osr_unaliased: HashSet::default(),
            cold_blocks: HashSet::default(),
            branch_hints: HashMap::default(),
            dom_cache: RefCell::new(None),
            dom_scratch: Cell::new(Vec::new()),
        }
    }

    pub fn new_block(&mut self) -> Block {
        self.blocks.push(BlockData::default())
    }

    pub fn append_param(&mut self, block: Block, ty: Type) -> Value {
        let index = self.blocks[block].params.len(&self.pool) as u32;
        let value = self.values.push(ValueData {
            ty,
            def: ValueDef::Param { block, index },
        });
        self.blocks[block].params.push(value, &mut self.pool);
        value
    }

    /// Appends an instruction to `block`. Returns its result when `result`
    /// is given, which must agree with [`Op::has_result`].
    pub fn push_inst(
        &mut self,
        block: Block,
        op: Op,
        args: &[Value],
        result: Option<Type>,
        frame: Option<FrameState>,
    ) -> Option<Value> {
        let inst = self.insts.next_key();
        let args = EntityList::from_slice(args, &mut self.pool);
        let result = result.map(|ty| {
            self.values.push(ValueData {
                ty,
                def: ValueDef::Inst(inst),
            })
        });
        let pushed = self.insts.push(InstData {
            op,
            args,
            result,
            frame,
        });
        debug_assert_eq!(pushed, inst);
        self.blocks[block].insts.push(inst);
        result
    }

    pub fn push_i64(&mut self, block: Block, n: i64) -> Value {
        self.push_inst(
            block,
            Op::Const(Constant::Int64(n)),
            &[],
            Some(Type::Int64),
            None,
        )
        .unwrap()
    }

    /// [`push_inst`](Self::push_inst) without a frame, for an operation with a result.
    pub fn push_value(&mut self, block: Block, op: Op, args: &[Value], ty: Type) -> Value {
        self.push_inst(block, op, args, Some(ty), None)
            .expect("the operation has a result")
    }

    /// A dummy argument for an edge whose value is never read.
    pub fn push_placeholder(&mut self, block: Block) -> Value {
        self.push_value(block, Op::Const(Constant::Bits(0)), &[], Type::Any)
    }

    /// Pushes an instruction in front of `before`, which must be in `block`.
    pub fn insert_before(
        &mut self,
        block: Block,
        before: Inst,
        op: Op,
        args: &[Value],
        ty: Type,
    ) -> Value {
        let value = self.push_value(block, op, args, ty);
        let insts = &mut self.blocks[block].insts;
        let new = insts.pop().expect("the instruction was just pushed");
        let at = insts.iter().position(|&inst| inst == before);
        insts.insert(at.expect("`before` is in the block"), new);
        value
    }

    pub fn block_of(&self, inst: Inst) -> Option<Block> {
        self.blocks
            .keys()
            .find(|&block| self.blocks[block].insts.contains(&inst))
    }

    /// Runs `f` on `block`'s terminator while the function stays borrowable.
    pub fn edit_term(&mut self, block: Block, f: impl FnOnce(&mut Self, &mut Terminator)) {
        if let Some(mut term) = self.blocks[block].term.take() {
            f(self, &mut term);
            self.blocks[block].term = Some(term);
        }
    }

    pub fn set_terminator(&mut self, block: Block, term: Terminator) {
        self.blocks[block].term = Some(term);
    }

    pub fn edge(&mut self, target: Block, args: &[Value]) -> Edge {
        Edge {
            block: target,
            args: EntityList::from_slice(args, &mut self.pool),
        }
    }

    pub fn push_frame(&mut self, frame: FrameStateData) -> FrameState {
        self.frames.push(frame)
    }

    pub fn args(&self, inst: Inst) -> &[Value] {
        self.insts[inst].args.as_slice(&self.pool)
    }

    pub fn params(&self, block: Block) -> &[Value] {
        self.blocks[block].params.as_slice(&self.pool)
    }

    pub fn edge_args(&self, edge: &Edge) -> &[Value] {
        edge.args.as_slice(&self.pool)
    }

    pub fn value_type(&self, value: Value) -> Type {
        self.values[value].ty
    }

    pub fn value_def(&self, value: Value) -> ValueDef {
        self.values[value].def
    }

    /// Every value a terminator reads, including edge arguments.
    pub fn terminator_uses(&self, term: &Terminator) -> Vec<Value> {
        let mut uses = match term {
            Terminator::Branch { cond, .. } => vec![*cond],
            Terminator::Switch { value, .. } => vec![*value],
            Terminator::Return(value) => vec![*value],
            Terminator::ReturnMany { values, .. } => values.clone(),
            Terminator::TailCall { callee, args, .. } => {
                let mut uses = vec![*callee];
                uses.extend_from_slice(args.as_slice(&self.pool));
                uses
            }
            Terminator::Jump(_) | Terminator::Deopt { .. } | Terminator::Unreachable => vec![],
        };
        for edge in term.edges() {
            uses.extend_from_slice(self.edge_args(&edge));
        }
        uses
    }

    pub fn successors(&self, block: Block) -> Vec<Block> {
        match &self.blocks[block].term {
            Some(term) => term.edges().into_iter().map(|e| e.block).collect(),
            None => vec![],
        }
    }

    pub fn predecessors(&self) -> SecondaryMap<Block, Vec<Block>> {
        let mut preds: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
        for block in self.blocks.keys() {
            for succ in self.successors(block) {
                preds[succ].push(block);
            }
        }
        preds
    }

    /// Blocks reachable from the entry, in reverse postorder.
    pub fn reverse_postorder(&self) -> Vec<Block> {
        let mut visited: SecondaryMap<Block, bool> = SecondaryMap::new();
        reverse_postorder(
            self.entry,
            |block| self.successors(block).into_iter().rev(),
            |block| !std::mem::replace(&mut visited[block], true),
        )
    }

    /// The CFG as a flat list of ids. Dominators depend on nothing else.
    fn cfg_signature(&self, out: &mut Vec<u32>) {
        out.clear();
        out.push(self.entry.index() as u32);
        for (block, data) in self.blocks.iter() {
            out.push(block.index() as u32);
            match &data.term {
                None => out.push(u32::MAX),
                Some(term) => {
                    let edges = term.edges();
                    out.push(edges.len() as u32);
                    out.extend(edges.iter().map(|edge| edge.block.index() as u32));
                }
            }
        }
    }

    /// The dominator tree, cached while the CFG signature is unchanged. Staleness is
    /// detected by comparing signatures, never by a flag, so passes may edit freely.
    pub fn dom_tree(&self) -> Rc<DomTree> {
        let mut sig = self.dom_scratch.take();
        self.cfg_signature(&mut sig);
        let cached = self
            .dom_cache
            .borrow()
            .as_ref()
            .filter(|cache| cache.sig == sig)
            .map(|cache| cache.tree.clone());
        if let Some(tree) = cached {
            self.dom_scratch.set(sig);
            return tree;
        }
        let tree = Rc::new(self.compute_dom_tree());
        let stale = self.dom_cache.replace(Some(DomCache {
            sig,
            tree: tree.clone(),
        }));
        if let Some(stale) = stale {
            self.dom_scratch.set(stale.sig);
        }
        tree
    }

    /// Computes dominators with the Cooper–Harvey–Kennedy iterative algorithm.
    fn compute_dom_tree(&self) -> DomTree {
        let rpo = self.reverse_postorder();
        let mut rpo_num: SecondaryMap<Block, u32> = SecondaryMap::with_default(UNREACHABLE);
        for (num, &block) in rpo.iter().enumerate() {
            rpo_num[block] = num as u32;
        }

        let preds = self.predecessors();
        let mut idom: SecondaryMap<Block, Option<Block>> = SecondaryMap::new();
        idom[self.entry] = Some(self.entry);
        immediate_dominators(
            rpo.iter().skip(1).copied(),
            &preds,
            |block| rpo_num[block],
            &mut idom,
        );
        idom[self.entry] = None;

        DomTree { idom, rpo_num, rpo }
    }

    pub fn const_bits_of(&self, value: Value) -> Option<u64> {
        match self.value_def(value) {
            ValueDef::Inst(inst) => match self.insts[inst].op {
                Op::Const(Constant::Bits(bits)) => Some(bits),
                _ => None,
            },
            _ => None,
        }
    }

    pub fn fixnum_constant(&self, value: Value) -> Option<i32> {
        match self.value_def(value) {
            ValueDef::Inst(inst) => match self.insts[inst].op {
                Op::Const(Constant::Bits(bits)) => SchemeValue::from_raw(bits).int32(),
                Op::Const(Constant::Int32(n)) => Some(n),
                _ => None,
            },
            ValueDef::Param { .. } => None,
        }
    }

    pub fn retarget(&mut self, block: Block, from: Block, to: Block) {
        if let Some(term) = &mut self.blocks[block].term {
            for edge in term.edges_mut() {
                if edge.block == from {
                    edge.block = to;
                }
            }
        }
    }
}

impl Default for Func<'_> {
    fn default() -> Self {
        Self::new()
    }
}

const UNREACHABLE: u32 = u32::MAX;

/// The nodes reachable from `entry`, in reverse postorder. `visit` marks a
/// node and returns whether it was new.
pub(crate) fn reverse_postorder<N: Copy, I: Iterator<Item = N>>(
    entry: N,
    mut succs: impl FnMut(N) -> I,
    mut visit: impl FnMut(N) -> bool,
) -> Vec<N> {
    visit(entry);
    let mut post = Vec::new();
    let mut stack = vec![(entry, succs(entry))];
    while let Some((node, rest)) = stack.last_mut() {
        match rest.find(|&next| visit(next)) {
            Some(next) => stack.push((next, succs(next))),
            None => {
                post.push(*node);
                stack.pop();
            }
        }
    }
    post.reverse();
    post
}

/// The Cooper–Harvey–Kennedy iteration. `order` is the reverse postorder
/// without the entry, `num` a node's position in it, and `idom` has the entry
/// as its own dominator.
pub(crate) fn immediate_dominators<N, K, P, D>(
    order: impl Iterator<Item = N> + Clone,
    preds: &P,
    num: impl Fn(N) -> K,
    idom: &mut D,
) where
    N: Copy + PartialEq,
    K: PartialOrd,
    P: Index<N, Output = Vec<N>>,
    D: IndexMut<N, Output = Option<N>>,
{
    let mut changed = true;
    while changed {
        changed = false;
        for node in order.clone() {
            // Only processed predecessors take part. Unreachable ones never
            // get an `idom`.
            let mut new_idom = None;
            for &pred in &preds[node] {
                if idom[pred].is_none() {
                    continue;
                }
                new_idom = Some(match new_idom {
                    None => pred,
                    Some(mut b) => {
                        let mut a = pred;
                        while a != b {
                            while num(a) > num(b) {
                                a = idom[a].expect("processed block has an immediate dominator");
                            }
                            while num(b) > num(a) {
                                b = idom[b].expect("processed block has an immediate dominator");
                            }
                        }
                        a
                    }
                });
            }
            if new_idom != idom[node] {
                idom[node] = new_idom;
                changed = true;
            }
        }
    }
}

pub struct DomTree {
    /// `None` for the entry and for unreachable blocks.
    idom: SecondaryMap<Block, Option<Block>>,
    /// Reverse postorder number, or `UNREACHABLE`.
    rpo_num: SecondaryMap<Block, u32>,
    rpo: Vec<Block>,
}

impl DomTree {
    pub fn is_reachable(&self, block: Block) -> bool {
        self.rpo_num[block] != UNREACHABLE
    }

    pub fn idom(&self, block: Block) -> Option<Block> {
        self.idom[block]
    }

    pub fn rpo(&self) -> &[Block] {
        &self.rpo
    }

    /// Whether `a` dominates `b`. A block dominates itself. Unreachable
    /// blocks dominate nothing and are dominated by nothing.
    pub fn dominates(&self, a: Block, b: Block) -> bool {
        if !self.is_reachable(a) || !self.is_reachable(b) {
            return false;
        }
        let a_num = self.rpo_num[a];
        let mut cur = b;
        loop {
            if cur == a {
                return true;
            }
            // A dominator comes before what it dominates in reverse postorder.
            if self.rpo_num[cur] <= a_num {
                return false;
            }
            match self.idom[cur] {
                Some(parent) => cur = parent,
                None => return false,
            }
        }
    }
}
