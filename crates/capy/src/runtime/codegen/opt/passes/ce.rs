//! Conditional elimination on stamps.
//!
//! A forward fixpoint gives every tagged value a stamp, joining the
//! arguments of a block parameter's edges after narrowing each by the branch
//! the edge leaves (so a parameter fed `'()` on one edge and a pair on
//! another is a list). A walk of the dominator tree then narrows the stamps
//! of tested values on each arm of a branch, the taken arm and the other one
//! alike, and after each check. With those stamps it folds type tests and
//! `eq?` tests to constants, and drops or unboxes the checks they prove.
//!
//! Facts are kept on a value's root: the value before any class or code
//! check, so an alias and the object it checks share them.

use crate::runtime::codegen::opt::HashMap;

use cranelift_entity::{EntityList, SecondaryMap};

use super::typeprop::passed_on_edges;
use super::{PassOutcome, Subst, join, replace_uses};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Constant, Inst, Op, RematKind, Repr, Terminator};
use crate::runtime::codegen::opt::ir::stamp::{Kinds, Stamp};
use crate::runtime::codegen::opt::ir::types::{ClassRef, CodeRef};

/// What a test instruction asks of its operand.
#[derive(Clone, Copy)]
enum Pred {
    /// The operand is of a kind in `accept`. Every value of a kind in `sure`
    /// passes.
    Kinds {
        accept: Kinds,
        sure: Kinds,
    },
    Class(ClassRef),
    Code(CodeRef),
    /// The operand is the constant with these (singleton) kinds.
    Is(Kinds),
}

impl Pred {
    fn eval(self, stamp: Stamp) -> Option<bool> {
        if stamp.is_bottom() {
            return None;
        }
        match self {
            Pred::Kinds { accept, sure } => {
                if stamp.kinds.is_subset(sure) {
                    Some(true)
                } else if !stamp.kinds.overlaps(accept) {
                    Some(false)
                } else {
                    None
                }
            }
            Pred::Class(class) => {
                if stamp.proves_class(class) {
                    Some(true)
                } else if stamp.excludes_class(class) {
                    Some(false)
                } else {
                    None
                }
            }
            Pred::Code(code) => {
                if stamp.code == Some(code) {
                    Some(true)
                } else if !stamp.kinds.overlaps(Kinds::CLOSURE) {
                    Some(false)
                } else {
                    None
                }
            }
            Pred::Is(kinds) => {
                if stamp.kinds == kinds {
                    Some(true)
                } else if !stamp.kinds.overlaps(kinds) {
                    Some(false)
                } else {
                    None
                }
            }
        }
    }

    /// The operand's stamp where the test answered `outcome`.
    fn refine(self, stamp: Stamp, outcome: bool) -> Stamp {
        match (self, outcome) {
            (Pred::Kinds { accept, .. }, true) => stamp.meet(Stamp::kinds(accept)),
            (Pred::Kinds { sure, .. }, false) => stamp.without(sure),
            (Pred::Class(class), true) => stamp.meet(Stamp::class(class)),
            (Pred::Class(class), false) => {
                if Kinds::class_is_kind(class) || stamp.class == Some(class) {
                    stamp.without(Kinds::of_class(class))
                } else {
                    stamp
                }
            }
            (Pred::Code(code), true) => stamp.meet(Stamp::code(code)),
            (Pred::Code(_), false) => stamp,
            (Pred::Is(kinds), true) => stamp.meet(Stamp::kinds(kinds)),
            (Pred::Is(kinds), false) => stamp.without(kinds),
        }
    }
}

/// The value a test examines and what it asks, for a test the stamps can
/// answer. `eq?` against a constant `'()`, `#t` or `#f` counts.
fn test_of(func: &Func, inst: Inst) -> Option<(Value, Pred)> {
    let args = func.args(inst);
    let pred = match func.insts[inst].op {
        Op::TestInt32 | Op::TestInt64 => Pred::Kinds {
            accept: Kinds::FIXNUM,
            sure: Kinds::FIXNUM,
        },
        Op::TestDouble => Pred::Kinds {
            accept: Kinds::FLONUM,
            sure: Kinds::FLONUM,
        },
        Op::TestChar => Pred::Kinds {
            accept: Kinds::CHAR,
            sure: Kinds::CHAR,
        },
        Op::TestBoolean => Pred::Kinds {
            accept: Kinds::BOOLEAN,
            sure: Kinds::BOOLEAN,
        },
        Op::TestHeap => Pred::Kinds {
            accept: Kinds::HEAP,
            sure: Kinds::HEAP,
        },
        Op::TestNumber => Pred::Kinds {
            accept: Kinds::NUMBER,
            sure: Kinds::SURE_NUMBER,
        },
        Op::TestPair => Pred::Class(ClassRef::PAIR),
        Op::TestClass(class) => Pred::Class(class),
        Op::TestCode(code) => Pred::Code(code),
        Op::EqBits => {
            let (&a, &b) = (args.first()?, args.get(1)?);
            if !tagged(func, a) || !tagged(func, b) {
                return None;
            }
            let singleton = |v: Value| {
                func.const_bits_of(v)
                    .map(Kinds::of_bits)
                    .filter(|kinds| kinds.is_singleton())
            };
            return match (singleton(a), singleton(b)) {
                (_, Some(kinds)) => Some((a, Pred::Is(kinds))),
                (Some(kinds), None) => Some((b, Pred::Is(kinds))),
                (None, None) => None,
            };
        }
        _ => return None,
    };
    Some((*args.first()?, pred))
}

fn tagged(func: &Func, value: Value) -> bool {
    func.value_type(value).is_tagged()
}

/// `value` before any class or code check.
fn root(func: &Func, mut value: Value) -> Value {
    for _ in 0..16 {
        let ValueDef::Inst(inst) = func.value_def(value) else {
            break;
        };
        match func.insts[inst].op {
            Op::CheckClass(_) | Op::CheckCode(_) | Op::CheckBytevector => {
                value = func.args(inst)[0];
            }
            _ => break,
        }
    }
    value
}

/// The stamp an instruction's result has, given its operands' stamps.
fn transfer(func: &Func, inst: Inst, stamps: &SecondaryMap<Value, Stamp>) -> Stamp {
    let data = &func.insts[inst];
    let Some(result) = data.result else {
        return Stamp::TOP;
    };
    let ty = func.value_type(result);
    if !ty.is_tagged() {
        return Stamp::TOP;
    }
    let arg = |index: usize| stamps[func.args(inst)[index]];
    let stamp = match data.op {
        Op::Const(Constant::Bits(bits)) => Stamp::kinds(Kinds::of_bits(bits)),
        Op::AllocPair => Stamp::class(ClassRef::PAIR),
        Op::AllocClosure(code) => Stamp::code(code),
        Op::AllocVector | Op::AllocVectorFill => Stamp::class(ClassRef::VECTOR),
        Op::AllocTuple => Stamp::class(ClassRef::TUPLE),
        Op::AllocEnv => Stamp::class(ClassRef::ENV_RECORD),
        Op::AllocInstance { .. } => Stamp::kinds(Kinds::OTHER_HEAP),
        Op::AllocRational => Stamp::class(ClassRef::RATIONAL),
        Op::Box(Repr::Int32) => Stamp::kinds(Kinds::FIXNUM),
        Op::Box(Repr::Double) => Stamp::kinds(Kinds::FLONUM),
        Op::Box(Repr::Int64) | Op::BoxU64 => Stamp::kinds(Kinds::FIXNUM.union(Kinds::BIGINT)),
        Op::BoolToValue => Stamp::kinds(Kinds::BOOLEAN),
        Op::CharFromCode | Op::StringRef => Stamp::kinds(Kinds::CHAR),
        Op::CheckClass(class) => arg(0).meet(Stamp::class(class)),
        Op::CheckCode(code) => arg(0).meet(Stamp::code(code)),
        Op::CheckBytevector => arg(0).meet(Stamp::kinds(Kinds::BYTEVECTOR)),
        Op::Remat(kind) => match kind {
            RematKind::Pair => Stamp::class(ClassRef::PAIR),
            RematKind::Closure { code, .. } => Stamp::code(code),
            RematKind::Env { .. } => Stamp::class(ClassRef::ENV_RECORD),
            RematKind::Vector { .. } => Stamp::class(ClassRef::VECTOR),
            RematKind::Tuple { .. } => Stamp::class(ClassRef::TUPLE),
            RematKind::Instance { .. } => Stamp::kinds(Kinds::OTHER_HEAP),
            RematKind::Variable => Stamp::class(ClassRef::VARIABLE),
            RematKind::U64 => Stamp::kinds(Kinds::FIXNUM.union(Kinds::BIGINT)),
        },
        _ => Stamp::TOP,
    };
    stamp.meet(Stamp::of_type(ty))
}

/// The test a branch makes and the value it examines, if the stamps can
/// answer it.
fn branch_test(func: &Func, block: Block) -> Option<(Value, Pred, Block, Block)> {
    let Some(Terminator::Branch {
        cond,
        then,
        otherwise,
    }) = &func.blocks[block].term
    else {
        return None;
    };
    let ValueDef::Inst(test) = func.value_def(*cond) else {
        return None;
    };
    let (value, pred) = test_of(func, test)?;
    Some((value, pred, then.block, otherwise.block))
}

/// The stamp of every value, valid wherever the value is defined.
/// The argument stamps of each edge into a block, by source block and edge
/// position, each narrowed by the branch the edge leaves.
type EdgeStamps = SecondaryMap<Block, HashMap<(Block, usize), Vec<Stamp>>>;

/// The stamp of every value, valid wherever the value is defined, and the
/// stamps of the edges when the fixpoint was reached.
fn infer(func: &Func, rpo: &[Block]) -> (SecondaryMap<Value, Stamp>, Option<EdgeStamps>, usize) {
    let mut stamps: SecondaryMap<Value, Stamp> = SecondaryMap::with_default(Stamp::TOP);
    // Parameters start empty and grow, so a loop parameter takes the stamp
    // its entry gives it unless the back edge widens it.
    for &block in rpo {
        for &param in func.params(block) {
            if !tagged(func, param) {
                continue;
            }
            stamps[param] = if block == func.entry {
                Stamp::of_type(func.value_type(param))
            } else {
                Stamp::BOTTOM
            };
        }
    }
    let mut work = 0;
    let mut converged = false;
    // The argument stamps of each edge, by target block and then source
    // block and edge position. An edge not yet visited (a back edge on the
    // first round) contributes nothing until it is.
    let mut incoming: EdgeStamps = SecondaryMap::new();
    for _round in 0..MAX_ROUNDS {
        let mut changed = false;
        for &block in rpo {
            if block != func.entry {
                for (index, &param) in func.params(block).iter().enumerate() {
                    if !tagged(func, param) {
                        continue;
                    }
                    let mut stamp = Stamp::BOTTOM;
                    for args in incoming[block].values() {
                        stamp = stamp.join(args[index]);
                    }
                    let stamp = stamp.meet(Stamp::of_type(func.value_type(param)));
                    if stamp != stamps[param] {
                        stamps[param] = stamp;
                        changed = true;
                    }
                }
            }
            for &inst in &func.blocks[block].insts {
                work += 1;
                let Some(result) = func.insts[inst].result else {
                    continue;
                };
                let stamp = transfer(func, inst, &stamps);
                if stamp != stamps[result] {
                    stamps[result] = stamp;
                    changed = true;
                }
            }
            let test = branch_test(func, block);
            let Some(term) = &func.blocks[block].term else {
                continue;
            };
            let edges = term.edges();
            for (position, edge) in edges.iter().enumerate() {
                let tested = test.map(|(value, pred, ..)| (root(func, value), pred, position == 0));
                let args = func
                    .edge_args(edge)
                    .iter()
                    .map(|&arg| {
                        let stamp = stamps[arg];
                        match tested {
                            Some((tested, pred, outcome)) if root(func, arg) == tested => {
                                pred.refine(stamp, outcome)
                            }
                            _ => stamp,
                        }
                    })
                    .collect();
                let previous = incoming[edge.block].insert((block, position), args);
                if previous.as_ref() != incoming[edge.block].get(&(block, position)) {
                    changed = true;
                }
            }
        }
        if !changed {
            converged = true;
            break;
        }
    }
    if !converged {
        // Parameters may still be too narrow: give each its static type's
        // stamp and recompute the results from that.
        for &block in rpo {
            for &param in func.params(block) {
                if tagged(func, param) {
                    stamps[param] = Stamp::of_type(func.value_type(param));
                }
            }
            for &inst in &func.blocks[block].insts {
                if let Some(result) = func.insts[inst].result {
                    stamps[result] = Stamp::TOP;
                }
            }
        }
        for &block in rpo {
            for &inst in &func.blocks[block].insts {
                if let Some(result) = func.insts[inst].result {
                    stamps[result] = transfer(func, inst, &stamps);
                }
            }
        }
    }
    (stamps, converged.then_some(incoming), work)
}

/// Rounds of [`infer`] before it gives up on narrow parameter stamps. Kinds
/// only grow, so a function converges in about as many rounds as its loops
/// nest deep.
const MAX_ROUNDS: usize = 32;

#[derive(Clone, Copy)]
enum Visit {
    Enter(Block),
    Exit(Block),
}

struct Walk {
    stamps: SecondaryMap<Value, Stamp>,
    /// Narrowed stamps of roots on the current dominator path.
    known: HashMap<Value, Stamp>,
    undo: Vec<(Value, Option<Stamp>)>,
    subst: Subst,
    dead: Vec<Inst>,
    passed: SecondaryMap<Value, bool>,
    changed: bool,
}

impl Walk {
    fn stamp(&self, func: &Func, value: Value) -> Stamp {
        let own = self.stamps[value];
        match self.known.get(&root(func, value)) {
            Some(&known) => own.meet(known),
            None => own,
        }
    }

    fn learn(&mut self, func: &Func, value: Value, stamp: Stamp) {
        let root = root(func, value);
        let current = self.known.get(&root).copied();
        let narrowed = current.unwrap_or(self.stamps[root]).meet(stamp);
        if current != Some(narrowed) {
            self.undo.push((root, current));
            self.known.insert(root, narrowed);
        }
    }

    fn fold(&mut self, func: &mut Func, inst: Inst, outcome: bool) {
        let data = &mut func.insts[inst];
        data.op = Op::Const(Constant::Bits(u64::from(outcome)));
        data.args = EntityList::new();
        data.frame = None;
        self.changed = true;
    }

    fn remove(&mut self, inst: Inst, result: Value, replacement: Value) {
        self.subst.add(result, replacement);
        self.dead.push(inst);
        self.changed = true;
    }

    fn process(&mut self, func: &mut Func, inst: Inst) {
        let op = func.insts[inst].op;
        let Some(result) = func.insts[inst].result else {
            return;
        };
        let args: Vec<Value> = func
            .args(inst)
            .iter()
            .map(|&v| self.subst.resolve(v))
            .collect();
        if let Some((value, pred)) = test_of(func, inst) {
            let value = self.subst.resolve(value);
            if let Some(outcome) = pred.eval(self.stamp(func, value)) {
                self.fold(func, inst, outcome);
            }
            return;
        }
        match op {
            Op::CheckClass(class) => {
                let source = args[0];
                if self.stamp(func, source).proves_class(class) && !self.passed[result] {
                    return self.remove(inst, result, source);
                }
                self.learn(func, source, Stamp::class(class));
            }
            Op::CheckCode(code) => {
                let source = args[0];
                if self.stamp(func, source).code == Some(code) && !self.passed[result] {
                    return self.remove(inst, result, source);
                }
                self.learn(func, source, Stamp::code(code));
            }
            Op::CheckBytevector => {
                let source = args[0];
                let stamp = self.stamp(func, source);
                if !stamp.is_bottom()
                    && stamp.kinds.is_subset(Kinds::BYTEVECTOR)
                    && !self.passed[result]
                {
                    return self.remove(inst, result, source);
                }
                self.learn(func, source, Stamp::kinds(Kinds::BYTEVECTOR));
            }
            Op::CheckInt32 | Op::CheckInt64 | Op::CheckDouble => {
                let (kinds, repr) = match op {
                    Op::CheckInt32 => (Kinds::FIXNUM, Repr::Int32),
                    Op::CheckInt64 => (Kinds::FIXNUM, Repr::Int64),
                    _ => (Kinds::FLONUM, Repr::Double),
                };
                let source = args[0];
                let stamp = self.stamp(func, source);
                if !stamp.is_bottom() && stamp.kinds.is_subset(kinds) {
                    let data = &mut func.insts[inst];
                    data.op = Op::Unbox(repr);
                    data.frame = None;
                    self.changed = true;
                }
                self.learn(func, source, Stamp::kinds(kinds));
            }
            Op::CheckChar => {
                self.learn(func, args[0], Stamp::kinds(Kinds::CHAR));
            }
            _ => {}
        }
    }
}

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let dom = func.dom_tree();
    let rpo = dom.rpo().to_vec();
    let (stamps, edge_stamps, mut work) = infer(func, &rpo);

    // How many reachable edges enter each block: an arm narrows a value only
    // when its branch is the one way in.
    let mut entries: SecondaryMap<Block, u32> = SecondaryMap::new();
    for &block in &rpo {
        if let Some(term) = &func.blocks[block].term {
            for edge in term.edges() {
                entries[edge.block] += 1;
            }
        }
    }
    let mut arm: SecondaryMap<Block, Option<(Value, Pred, bool)>> = SecondaryMap::new();
    for &block in &rpo {
        let Some((value, pred, then, otherwise)) = branch_test(func, block) else {
            continue;
        };
        if then == otherwise {
            continue;
        }
        for (target, outcome) in [(then, true), (otherwise, false)] {
            if entries[target] == 1 && target != func.entry {
                arm[target] = Some((value, pred, outcome));
            }
        }
    }
    let mut children: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    for &block in &rpo {
        if let Some(parent) = dom.idom(block) {
            children[parent].push(block);
        }
    }

    let mut walk = Walk {
        stamps,
        known: HashMap::default(),
        undo: Vec::new(),
        subst: Subst::default(),
        dead: Vec::new(),
        passed: passed_on_edges(func),
        changed: false,
    };
    let mut marks: SecondaryMap<Block, usize> = SecondaryMap::new();
    let mut stack = vec![Visit::Enter(func.entry)];
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                marks[block] = walk.undo.len();
                if let Some((value, pred, outcome)) = arm[block] {
                    let value = walk.subst.resolve(value);
                    let narrowed = pred.refine(walk.stamp(func, value), outcome);
                    walk.learn(func, value, narrowed);
                }
                let insts = func.blocks[block].insts.clone();
                work += insts.len();
                for inst in insts {
                    walk.process(func, inst);
                }
                stack.push(Visit::Exit(block));
                for &child in &children[block] {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(block) => {
                while walk.undo.len() > marks[block] {
                    let (root, before) = walk.undo.pop().expect("above the mark");
                    match before {
                        Some(stamp) => walk.known.insert(root, stamp),
                        None => walk.known.remove(&root),
                    };
                }
            }
        }
    }

    if !walk.dead.is_empty() {
        let dead: crate::runtime::codegen::opt::HashSet<Inst> = walk.dead.iter().copied().collect();
        for (_, data) in func.blocks.iter_mut() {
            data.insts.retain(|inst| !dead.contains(inst));
        }
    }
    replace_uses(func, &walk.subst);
    // Joins are copied once the walk has nothing left to fold, so the edge
    // stamps still describe the function.
    if !walk.changed
        && opt().join_dup
        && let Some(edge_stamps) = edge_stamps
    {
        let joins = join::candidates(func, &dom);
        work += func.insts.len();
        let copied = join::duplicate(func, &joins, |func, join, source, position| {
            join::constant_condition(func, join, source, position)
                || branch_test(func, join).is_some_and(|(value, pred, ..)| {
                    join::param_index(func, join, root(func, value)).is_some_and(|index| {
                        edge_stamps[join]
                            .get(&(source, position))
                            .is_some_and(|args| pred.eval(args[index]).is_some())
                    })
                })
        });
        if copied {
            log::debug!(target: crate::heap::logging::JIT_LOG_TARGET, " ce: copied joins");
        }
        walk.changed |= copied;
    }
    PassOutcome {
        changed: walk.changed,
        work,
    }
}
