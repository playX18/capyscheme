//! Store-to-load forwarding within extended basic blocks, and barrier elision.
//! A write drops all entries of its region (two values may name one object); a
//! call or safepoint drops all. Barriers are dropped for objects allocated in
//! the same block with no call, safepoint or allocation between (still young,
//! default nursery semantics).

use crate::runtime::codegen::opt::{HashMap, HashSet};

use cranelift_entity::SecondaryMap;

use super::{PassOutcome, Subst, replace_uses, writes_existing};
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{
    Constant, EffectFlags, Inst, MemoryRanges, MemoryRegion, Op, Repr,
};
use crate::runtime::codegen::opt::ir::types::Type;
use crate::runtime::codegen::opt::lir::VRepr;
use crate::runtime::objectmodel::Value as SchemeValue;

/// An index into a vector, as a value both `CheckIndex` and the constant it
/// was built from agree on.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) enum IndexKey {
    Num(i32),
    /// Any other value, by identity.
    Value(Value),
}

/// The object `value` refers to, looking through class checks and block
/// parameters that carry one object.
pub(super) fn object(func: &Func, subst: &Subst, value: Value) -> Value {
    ObjectWalk::default().object_at(func, subst, value, 0)
}

/// [`object`] with the incoming edge table built once by the caller.
pub(super) fn object_with(func: &Func, subst: &Subst, incoming: &Incoming, value: Value) -> Value {
    ObjectWalk {
        shared: Some(incoming),
        ..ObjectWalk::default()
    }
    .object_at(func, subst, value, 0)
}

/// For each block, the arguments of every edge into it, from every block of the function. It is
/// valid while no edge changes.
pub(super) struct Incoming(HashMap<Block, Vec<Vec<Value>>>);

impl Incoming {
    pub(super) fn build(func: &Func) -> Self {
        let mut incoming: HashMap<Block, Vec<Vec<Value>>> = HashMap::default();
        for (_, data) in func.blocks.iter() {
            let Some(term) = &data.term else {
                continue;
            };
            for edge in term.edges() {
                incoming
                    .entry(edge.block)
                    .or_default()
                    .push(func.edge_args(&edge).to_vec());
            }
        }
        Incoming(incoming)
    }

    fn of(&self, block: Block) -> &[Vec<Value>] {
        self.0.get(&block).map(Vec::as_slice).unwrap_or(&[])
    }
}

#[derive(Default)]
struct ObjectWalk<'a> {
    shared: Option<&'a Incoming>,
    incoming: Option<Incoming>,
    memo: HashMap<(Value, usize), Value>,
}

impl ObjectWalk<'_> {
    fn object_at(&mut self, func: &Func, subst: &Subst, value: Value, depth: usize) -> Value {
        let value = subst.resolve(value);
        if depth >= 8 {
            return value;
        }
        if let Some(&known) = self.memo.get(&(value, depth)) {
            return known;
        }
        let object = self.walk(func, subst, value, depth);
        self.memo.insert((value, depth), object);
        object
    }

    fn walk(&mut self, func: &Func, subst: &Subst, value: Value, depth: usize) -> Value {
        if let Some(inst) = def_inst(func, value) {
            return match func.insts[inst].op {
                Op::CheckClass(_) | Op::CheckBytevector => {
                    self.object_at(func, subst, func.args(inst)[0], depth + 1)
                }
                _ => value,
            };
        }
        let ValueDef::Param { block, index } = func.value_def(value) else {
            return value;
        };
        let index = index as usize;
        let incoming = match self.shared {
            Some(shared) => shared,
            None => self.incoming.get_or_insert_with(|| Incoming::build(func)),
        };
        let mut args = Vec::new();
        for edge_args in incoming.of(block) {
            let Some(&arg) = edge_args.get(index) else {
                return value;
            };
            args.push(arg);
        }
        let mut unique: Option<Value> = None;
        for arg in args {
            let arg = subst.resolve(arg);
            // A self reference (a loop back edge) is the parameter's own
            // value; it adds no information.
            if arg == value {
                continue;
            }
            let resolved = self.object_at(func, subst, arg, depth + 1);
            match unique {
                None => unique = Some(resolved),
                Some(previous) if previous == resolved => {}
                Some(_) => return value,
            }
        }
        unique.unwrap_or(value)
    }
}

/// The index that `value` names. An `Int32` and the tagged fixnum it was
/// unboxed or checked from name the same index.
pub(super) fn index_key(func: &Func, subst: &Subst, value: Value) -> IndexKey {
    let value = subst.resolve(value);
    if let Some(inst) = def_inst(func, value) {
        let args = func.args(inst);
        match func.insts[inst].op {
            Op::Const(Constant::Int32(n)) => return IndexKey::Num(n),
            Op::Const(Constant::Int64(n)) if i32::try_from(n).is_ok() => {
                return IndexKey::Num(n as i32);
            }
            Op::Const(Constant::Bits(bits)) => {
                if let Some(n) = SchemeValue::from_raw(bits).int32() {
                    return IndexKey::Num(n);
                }
            }
            Op::CheckIndex => return index_key(func, subst, args[1]),
            Op::CheckInt32
            | Op::CheckInt64
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Int64) => {
                return index_key(func, subst, args[0]);
            }
            _ => {}
        }
    }
    IndexKey::Value(value)
}

pub(super) fn def_inst(func: &Func, value: Value) -> Option<Inst> {
    match func.value_def(value) {
        ValueDef::Inst(inst) => Some(inst),
        ValueDef::Param { .. } => None,
    }
}

/// A memory word. Field slots name their word by object and word index, so a
/// constant-index element and a field at the same word are one slot; the
/// region only says which writes may clobber it.
#[derive(Clone, Copy, Debug)]
pub(super) enum Slot {
    Field {
        obj: Value,
        field: u32,
        region: MemoryRegion,
    },
    Free {
        closure: Value,
        index: u32,
    },
    Cell {
        cell: Value,
    },
    Element {
        vector: Value,
        index: IndexKey,
        region: MemoryRegion,
    },
}

impl PartialEq for Slot {
    fn eq(&self, other: &Self) -> bool {
        match (*self, *other) {
            (
                Slot::Field { obj, field, .. },
                Slot::Field {
                    obj: o, field: f, ..
                },
            ) => obj == o && field == f,
            (
                Slot::Free { closure, index },
                Slot::Free {
                    closure: c,
                    index: i,
                },
            ) => closure == c && index == i,
            (Slot::Cell { cell }, Slot::Cell { cell: c }) => cell == c,
            (
                Slot::Element {
                    vector,
                    index,
                    region,
                },
                Slot::Element {
                    vector: v,
                    index: i,
                    region: r,
                },
            ) => vector == v && index == i && region == r,
            _ => false,
        }
    }
}

impl Eq for Slot {}

impl std::hash::Hash for Slot {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        std::mem::discriminant(self).hash(state);
        match *self {
            Slot::Field { obj, field, .. } => (obj, field).hash(state),
            Slot::Free { closure, index } => (closure, index).hash(state),
            Slot::Cell { cell } => cell.hash(state),
            Slot::Element {
                vector,
                index,
                region,
            } => (vector, index, region).hash(state),
        }
    }
}

impl Slot {
    pub(super) fn region(self) -> MemoryRegion {
        match self {
            Slot::Field { region, .. } | Slot::Element { region, .. } => region,
            Slot::Free { .. } => MemoryRegion::ClosureFree,
            Slot::Cell { .. } => MemoryRegion::Variables,
        }
    }
}

/// The slot an instruction reads or writes, with the stored value for a
/// store (`None` for a load).
pub(super) fn access(func: &Func, subst: &Subst, inst: Inst) -> Option<(Slot, Option<Value>)> {
    let data = &func.insts[inst];
    let args = func.args(inst);
    let obj = |v| object(func, subst, v);
    let slot = match data.op {
        Op::Load { field, region } => (
            Slot::Field {
                obj: obj(args[0]),
                field,
                region,
            },
            None,
        ),
        Op::Store { field, region } => (
            Slot::Field {
                obj: obj(args[0]),
                field,
                region,
            },
            Some(args[1]),
        ),
        Op::LoadFree { index } => (
            Slot::Free {
                closure: obj(args[0]),
                index,
            },
            None,
        ),
        Op::StoreFree { index } => (
            Slot::Free {
                closure: obj(args[0]),
                index,
            },
            Some(args[1]),
        ),
        Op::LoadCell => (Slot::Cell { cell: obj(args[0]) }, None),
        Op::StoreCell => (Slot::Cell { cell: obj(args[0]) }, Some(args[1])),
        Op::LoadElement => (
            Slot::Element {
                vector: obj(args[0]),
                index: index_key(func, subst, args[1]),
                region: MemoryRegion::VectorElements,
            },
            None,
        ),
        Op::StoreElement => (
            Slot::Element {
                vector: obj(args[0]),
                index: index_key(func, subst, args[1]),
                region: MemoryRegion::VectorElements,
            },
            Some(args[2]),
        ),

        Op::LoadBytevectorU8 => (
            Slot::Element {
                vector: obj(args[0]),
                index: index_key(func, subst, args[1]),
                region: MemoryRegion::Bytevector,
            },
            None,
        ),
        Op::StoreBytevectorU8 => (
            Slot::Element {
                vector: obj(args[0]),
                index: index_key(func, subst, args[1]),
                region: MemoryRegion::Bytevector,
            },
            Some(args[2]),
        ),
        _ => return None,
    };
    let slot = match slot {
        (
            Slot::Element {
                vector,
                index: IndexKey::Num(n),
                region: MemoryRegion::VectorElements,
            },
            stored,
        ) if n >= 0 => (
            Slot::Field {
                obj: vector,
                field: n as u32 + 1,
                region: MemoryRegion::VectorElements,
            },
            stored,
        ),
        other => other,
    };
    Some(slot)
}

fn elide_barriers(func: &Func, dead: &mut HashSet<Inst>) -> usize {
    let mut work = 0;
    for (_, data) in func.blocks.iter() {
        let mut fresh: Vec<Value> = Vec::new();
        for &inst in &data.insts {
            work += 1;
            let op = func.insts[inst].op;
            if op.is_alloc() {
                fresh.clear();
                if let Some(result) = func.insts[inst].result {
                    fresh.push(result);
                }
            } else if op.is_call() || op.effects().flags.contains(EffectFlags::ALLOCATES) {
                fresh.clear();
            } else if op == Op::WriteBarrier {
                let obj = object(func, &Subst::default(), func.args(inst)[0]);
                if fresh.contains(&obj) {
                    dead.insert(inst);
                }
            }
        }
    }
    work
}

/// A change to the slot table, undone when its block is left: the slot's
/// value before the change, or `None` if it had none.
#[derive(Clone, Copy)]
struct Undo {
    slot: Slot,
    before: Option<Value>,
}

#[derive(Clone, Copy)]
enum Visit {
    Enter(Block),
    Exit(Block),
}

fn forward_loads(func: &Func, subst: &mut Subst, dead: &mut HashSet<Inst>) -> usize {
    let reach = func.reverse_postorder();

    // A block whose only incoming edge comes from `source` continues the chain
    // of `source`, as in gvn. Every other reachable block starts a chain.
    let mut incoming: SecondaryMap<Block, u32> = SecondaryMap::new();
    let mut source: SecondaryMap<Block, Option<Block>> = SecondaryMap::new();
    for &block in &reach {
        if let Some(term) = &func.blocks[block].term {
            for edge in term.edges() {
                incoming[edge.block] += 1;
                source[edge.block] = Some(block);
            }
        }
    }
    let mut children: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    let mut roots = Vec::new();
    for &block in &reach {
        match source[block] {
            Some(parent) if block != func.entry && incoming[block] == 1 && parent != block => {
                children[parent].push(block);
            }
            _ => roots.push(block),
        }
    }

    let mut avail: HashMap<Slot, Value> = HashMap::default();
    let mut undo: Vec<Undo> = Vec::new();
    let mut marks: SecondaryMap<Block, usize> = SecondaryMap::new();
    let mut work = 0;
    // Global search state (see `find_global`).
    let dom = func.dom_tree();
    let preds = func.predecessors();
    let mut global = Global {
        tails: SecondaryMap::new(),
        writes: SecondaryMap::new(),
        chain_end: SecondaryMap::new(),
        chain_root: SecondaryMap::new(),
    };
    for &block in &reach {
        let mut writes = MemoryRanges::NONE;
        for &inst in &func.blocks[block].insts {
            writes = writes.union(writes_existing(func.insts[inst].op));
        }
        global.writes[block] = writes;
    }
    let mut stack: Vec<Visit> = roots.iter().rev().map(|&b| Visit::Enter(b)).collect();
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                marks[block] = undo.len();
                // The chain continues its parent's, or starts here.
                let (root, mut so_far) = match source[block] {
                    Some(parent) if children[parent].contains(&block) => (
                        global.chain_root[parent].unwrap_or(parent),
                        global.chain_end[parent],
                    ),
                    _ => (block, MemoryRanges::NONE),
                };
                global.chain_root[block] = Some(root);
                for &inst in &func.blocks[block].insts {
                    work += 1;
                    let op = func.insts[inst].op;
                    let accessed = access(func, subst, inst);
                    let writes = writes_existing(op);
                    if !writes.is_empty() {
                        kill(&mut avail, &mut undo, writes);
                        so_far = so_far.union(writes);
                    }
                    let Some((slot, stored)) = accessed else {
                        continue;
                    };
                    match stored {
                        Some(value) => {
                            let value = subst.resolve(value);
                            if func.value_type(value) == Type::Bool {
                                continue;
                            }
                            insert(&mut avail, &mut undo, slot, value);
                        }
                        None => {
                            let Some(result) = func.insts[inst].result else {
                                continue;
                            };
                            let found = match avail.get(&slot) {
                                Some(&prev) => Some(prev),
                                None if !so_far.overlaps(MemoryRanges::region(slot.region())) => {
                                    find_global(&global, &dom, &preds, root, slot, &mut work)
                                }
                                None => None,
                            };
                            match found {
                                Some(prev) if usable(func, prev, result) => {
                                    subst.add(result, prev);
                                    dead.insert(inst);
                                }
                                _ => insert(&mut avail, &mut undo, slot, result),
                            }
                        }
                    }
                }
                global.chain_end[block] = so_far;
                global.tails[block] = avail.iter().map(|(slot, value)| (*slot, *value)).collect();
                stack.push(Visit::Exit(block));
                for &child in &children[block] {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(block) => {
                while undo.len() > marks[block] {
                    let entry = undo.pop().expect("the log is longer than the mark");
                    match entry.before {
                        Some(value) => {
                            avail.insert(entry.slot, value);
                        }
                        None => {
                            avail.remove(&entry.slot);
                        }
                    }
                }
            }
        }
    }
    work + func.blocks.len()
}

/// What the search for a load in another block knows about each block.
struct Global {
    tails: SecondaryMap<Block, Vec<(Slot, Value)>>,
    writes: SecondaryMap<Block, MemoryRanges>,
    /// What the chain of single-predecessor blocks down to and including each
    /// block has written.
    chain_end: SecondaryMap<Block, MemoryRanges>,
    chain_root: SecondaryMap<Block, Option<Block>>,
}

/// A value of `slot` available at `root` on every path, with no write to its
/// region between: WebKit's `GlobalCSEPhase::findReplacement` backwards search
/// (`DFGCSEPhase.cpp`).
fn find_global(
    global: &Global,
    dom: &crate::runtime::codegen::opt::ir::func::DomTree,
    preds: &SecondaryMap<Block, Vec<Block>>,
    root: Block,
    slot: Slot,
    work: &mut usize,
) -> Option<Value> {
    let region = MemoryRanges::region(slot.region());
    let mut seen: HashSet<Block> = HashSet::default();
    let mut worklist: Vec<Block> = Vec::new();
    for &pred in &preds[root] {
        if seen.insert(pred) {
            worklist.push(pred);
        }
    }
    let mut found: Option<Value> = None;
    while let Some(block) = worklist.pop() {
        *work += 1;
        if block != root
            && dom.dominates(block, root)
            && let Some(&(_, value)) = global.tails[block].iter().find(|(s, _)| *s == slot)
        {
            match found {
                None => found = Some(value),
                // Two dominating definitions cannot both lie on the
                // search; the nearer one was found first on this path.
                Some(previous) if previous == value => {}
                Some(_) => return None,
            }
            continue;
        }
        if global.writes[block].overlaps(region) {
            return None;
        }
        for &pred in &preds[block] {
            if seen.insert(pred) {
                worklist.push(pred);
            }
        }
    }
    found
}

/// Whether the value `prev` can stand for a load's `result`.
pub(super) fn usable(func: &Func, prev: Value, result: Value) -> bool {
    let (from, to) = (func.value_type(prev), func.value_type(result));

    from != Type::Bool && from.is_subtype_of(to) && VRepr::of_type(from) == VRepr::of_type(to)
}

fn kill(avail: &mut HashMap<Slot, Value>, undo: &mut Vec<Undo>, writes: MemoryRanges) {
    let victims: Vec<Slot> = avail
        .keys()
        .copied()
        .filter(|slot| writes.overlaps(MemoryRanges::region(slot.region())))
        .collect();
    for slot in victims {
        let before = avail.remove(&slot);
        undo.push(Undo { slot, before });
    }
}

fn insert(avail: &mut HashMap<Slot, Value>, undo: &mut Vec<Undo>, slot: Slot, value: Value) {
    let before = avail.insert(slot, value);
    undo.push(Undo { slot, before });
}

pub(crate) fn run(func: &mut Func) -> PassOutcome {
    let mut subst = Subst::default();
    let mut dead: HashSet<Inst> = HashSet::default();
    let mut work = elide_barriers(func, &mut dead);
    work += forward_loads(func, &mut subst, &mut dead);

    if dead.is_empty() {
        return PassOutcome {
            changed: false,
            work,
        };
    }
    for (_, data) in func.blocks.iter_mut() {
        data.insts.retain(|inst| !dead.contains(inst));
    }
    replace_uses(func, &subst);
    PassOutcome {
        changed: true,
        work,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::verify::verify;
    use crate::runtime::codegen::opt::passes::testutil::{
        block, branch, const_any, const_bool, jump, placed, push, ret,
    };
    use crate::runtime::objectmodel::Value as SchemeValue;

    /// `x = load.cell c; if (flag) {A} else {B}; y = load.cell c`, where the
    /// else arm runs `arm` first. Returns the function and both loads.
    fn diamond(arm: Option<Op>) -> (Func<'static>, Inst, Inst) {
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let cell = func.append_param(entry, Type::Any);
        let flag = const_bool(&mut func, entry, true);
        let first = push(&mut func, entry, Op::LoadCell, &[cell], Type::Any);
        let left = block(&mut func);
        let right = block(&mut func);
        let join = block(&mut func);
        branch(&mut func, entry, flag, left, &[], right, &[]);
        jump(&mut func, left, join, &[]);
        if let Some(op) = arm {
            let value = const_any(&mut func, right, SchemeValue::from_i32(7).bits());
            func.push_inst(right, op, &[cell, value], None, None);
        }
        jump(&mut func, right, join, &[]);
        let second = push(&mut func, join, Op::LoadCell, &[cell], Type::Any);
        ret(&mut func, join, second);
        let def = |value| match func.value_def(value) {
            ValueDef::Inst(inst) => inst,
            ValueDef::Param { .. } => unreachable!("a load"),
        };
        let (a, b) = (def(first), def(second));
        (func, a, b)
    }

    #[test]
    fn load_after_a_diamond_reuses_the_dominating_load() {
        let (mut func, first, second) = diamond(None);
        verify(&func).expect("the test function is valid");
        assert!(run(&mut func).changed);
        assert!(placed(&func, first));
        assert!(!placed(&func, second), "the join's load is redundant");
        verify(&func).expect("the forwarded function is valid");
    }

    /// `x = load.element v i; if (flag) {A} else {B}; y = load.element v i`,
    /// where the else arm runs `arm` (an element or a cell store) first.
    fn element_diamond(arm: Option<Op>) -> (Func<'static>, Inst, Inst) {
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let vector = func.append_param(entry, Type::Any);
        let index = func.append_param(entry, Type::Int32);
        let flag = const_bool(&mut func, entry, true);
        let first = push(
            &mut func,
            entry,
            Op::LoadElement,
            &[vector, index],
            Type::Any,
        );
        let left = block(&mut func);
        let right = block(&mut func);
        let join = block(&mut func);
        branch(&mut func, entry, flag, left, &[], right, &[]);
        jump(&mut func, left, join, &[]);
        if let Some(op) = arm {
            let value = const_any(&mut func, right, SchemeValue::from_i32(7).bits());
            match op {
                Op::StoreElement => func.push_inst(right, op, &[vector, index, value], None, None),
                _ => func.push_inst(right, op, &[vector, value], None, None),
            };
        }
        jump(&mut func, right, join, &[]);
        let second = push(
            &mut func,
            join,
            Op::LoadElement,
            &[vector, index],
            Type::Any,
        );
        ret(&mut func, join, second);
        let def = |value| match func.value_def(value) {
            ValueDef::Inst(inst) => inst,
            ValueDef::Param { .. } => unreachable!("a load"),
        };
        let (a, b) = (def(first), def(second));
        (func, a, b)
    }

    #[test]
    fn element_load_after_a_diamond_reuses_the_dominating_load() {
        let (mut func, first, second) = element_diamond(None);
        verify(&func).expect("the test function is valid");
        assert!(run(&mut func).changed);
        assert!(placed(&func, first));
        assert!(!placed(&func, second), "the join's load is redundant");
        verify(&func).expect("the forwarded function is valid");
    }

    #[test]
    fn an_element_store_on_one_arm_keeps_the_later_element_load() {
        let (mut func, _, second) = element_diamond(Some(Op::StoreElement));
        run(&mut func);
        assert!(placed(&func, second), "an arm wrote the heap");
        verify(&func).expect("the function is valid");
    }

    #[test]
    fn a_store_on_one_arm_keeps_the_later_load() {
        let (mut func, _, second) = diamond(Some(Op::StoreCell));
        run(&mut func);
        assert!(placed(&func, second), "an arm wrote the cell");
        verify(&func).expect("the function is valid");
    }
}
