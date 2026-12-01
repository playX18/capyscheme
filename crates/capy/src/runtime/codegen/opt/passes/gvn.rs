//! # Global Value Numbering
//!
//! ## Pure values
//!
//! An instruction in [`numbered`] computes its result from its
//! operands alone. A dominating instruction with the same operation and
//! operands already computed it, and SSA values never change, so its result
//! replaces this one. The guards in the list (overflow, char, length) are
//! numbered too. A dominating guard on the same operands either passed, so
//! this one passes, or deopted before anything here ran. The checks that
//! typeprop already dedupes (`CheckInt32`, `CheckDouble`, `CheckClass`,
//! `CheckCode`, `CheckIndex`) are left to it. Immediate constants are
//! numbered too. Lowering rebuilds each one in the block that uses it, so
//! sharing one does not lengthen a live range.
//!
//! Constant operands are compared by their constant, not by the instruction
//! that made them, so `eq.bits x rtd` matches another `eq.bits x rtd` whose
//! `rtd` is a second copy of the same table constant.
//!
//! ## Known branches
//!
//! A block whose only incoming edge is an arm of a branch
//! knows the branch condition. A branch on the same condition in a block
//! that block dominates takes the known arm. A `check.class` that passed
//! decides a later `test.class` of the same object and class the same way.
//!
//! ## Loads
//!
//! A load ([`is_load`]) reuses an earlier load of the same operation
//! and operands when nothing in between may write its region. The scope is an
//! extended basic block. A block whose only incoming edge comes from block
//! `p` inherits the loads of the end of `p`. Every path to such a block passes
//! through `p`, so the path between the two loads is unique and its writes can
//! be checked exactly. A block with several predecessors starts with no loads.
//!
//! Inside a scope, an instruction that clobbers memory drops
//! the loads whose region it overlaps. A call clobbers every region; a
//! safepoint clobbers none. Allocations are never merged, and neither
//! are instructions with other effects.

use std::collections::{HashMap, HashSet};

use cranelift_entity::SecondaryMap;

use super::{PassOutcome, Subst, is_load, replace_uses, writes_existing};
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Constant, Inst, MemoryRanges, Op, Repr, Terminator};
use crate::runtime::codegen::opt::ir::types::{ClassRef, Type};

/// A pure operation and its operands, after replacements.
type PureKey = (Op, Vec<Value>);

/// A load and its operands, after replacements.
type LoadKey = (Op, Vec<Value>);

/// A step of a walk over a tree of blocks.
#[derive(Clone, Copy)]
enum Visit {
    Enter(Block),
    Exit(Block),
}

/// Whether `op` computes a value from its operands alone.
fn numbered(op: Op) -> bool {
    matches!(
        op,
        Op::Const(
            Constant::Int32(_) | Constant::Int64(_) | Constant::Bits(_) | Constant::Double(_)
        )
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Double)
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Unbox(Repr::Int128)
            | Op::Int64ToInt32
            | Op::Int32ToInt64
            | Op::Int32ToDouble
            // `Box(Repr::Int64)` allocates a one-limb bignum for a value
            // wider than i32, so it stays out of value numbering. The total
            // i64 ops are pure and can be numbered.
            | Op::AddI64
            | Op::SubI64
            | Op::MulI64
            | Op::AddI32
            | Op::SubI32
            | Op::MulI32
            | Op::BitI32(_)
            | Op::BitI64(_)
            | Op::ShiftI32(..)
            | Op::ShiftI32Var(_)
            | Op::ShiftI64(..)
            | Op::ShlI32Ovf(_)
            | Op::ShlI32OvfVar
            | Op::CharFromCode
            | Op::CmpI64(_)
            | Op::TestInt64
            | Op::TestFitsI32
            | Op::Int64ToDouble
            | Op::FloorF64
            | Op::CeilingF64
            | Op::TruncateF64
            | Op::AddF64
            | Op::SubF64
            | Op::MulF64
            | Op::DivF64
            | Op::MinF64
            | Op::MaxF64
            | Op::AbsF64
            | Op::CmpI32(_)
            | Op::CmpF64(_)
            | Op::EqBits
            | Op::TestInt32
            | Op::TestPair
            | Op::TestChar
            | Op::TestBoolean
            | Op::TestNumber
            | Op::TestClass(_)
            | Op::TestHeap
            | Op::BoolToValue
            | Op::AddI32Ovf
            | Op::SubI32Ovf
            | Op::MulI32Ovf
            | Op::QuotI32
            | Op::RemI32
            | Op::ModI32
            | Op::CheckChar
            | Op::VectorLength
            | Op::Select
            | Op::CheckBound { .. }
    )
}

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let mut subst = Subst::default();
    let mut dead: HashSet<Inst> = HashSet::new();
    let mut work = number_pure(func, &mut subst, &mut dead);
    work += number_loads(func, &mut subst, &mut dead);

    if !dead.is_empty() {
        for (_, data) in func.blocks.iter_mut() {
            data.insts.retain(|inst| !dead.contains(inst));
        }
        replace_uses(func, &subst);
    }
    let folded = fold_known_branches(func);
    PassOutcome {
        changed: !dead.is_empty() || folded,
        work,
    }
}

/// Replaces a branch on a condition that a dominating branch already decided
/// with a jump to the decided arm.
fn fold_known_branches(func: &mut Func) -> bool {
    let dom = func.dom_tree();
    let reach = func.reverse_postorder();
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
    for &block in dom.rpo() {
        if let Some(parent) = dom.idom(block) {
            children[parent].push(block);
        }
    }
    // What the edge into `block` says about a condition, when it is the only one.
    let learned = |func: &Func, block: Block| -> Option<(Value, bool)> {
        if block == func.entry || incoming[block] != 1 {
            return None;
        }
        let parent = source[block]?;
        match func.blocks[parent].term.as_ref()? {
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } if then.block != otherwise.block => {
                if then.block == block {
                    Some((*cond, true))
                } else if otherwise.block == block {
                    Some((*cond, false))
                } else {
                    None
                }
            }
            _ => None,
        }
    };
    let mut known: HashMap<Value, bool> = HashMap::new();
    let mut rewrites: Vec<(Block, Terminator)> = Vec::new();
    let mut stack = vec![Visit::Enter(func.entry)];
    let mut pushed: SecondaryMap<Block, Option<Value>> = SecondaryMap::new();
    // The (class, object) pairs a dominating `check.class` proved, with the
    // log that takes them back when the walk leaves a block.
    let same = Subst::default();
    let mut checked: HashSet<(ClassRef, Value)> = HashSet::new();
    let mut checked_log: Vec<(ClassRef, Value)> = Vec::new();
    let mut checked_marks: SecondaryMap<Block, usize> = SecondaryMap::new();
    // Whether `cond` is a class test that a dominating check decided.
    let proven = |checked: &HashSet<(ClassRef, Value)>, cond: Value| -> bool {
        let ValueDef::Inst(def) = func.value_def(cond) else {
            return false;
        };
        let class = match func.insts[def].op {
            Op::TestClass(class) => class,
            Op::TestPair => ClassRef::PAIR,
            _ => return false,
        };
        checked.contains(&(class, checked_object(func, &same, func.args(def)[0])))
    };
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                checked_marks[block] = checked_log.len();
                // The branch runs after every check of its block.
                for &inst in &func.blocks[block].insts {
                    if let Op::CheckClass(class) = func.insts[inst].op {
                        let fact = (class, checked_object(func, &same, func.args(inst)[0]));
                        if checked.insert(fact) {
                            checked_log.push(fact);
                        }
                    }
                }
                if let Some((cond, value)) = learned(func, block) {
                    // A dominator's fact wins. A contradicting edge comes from an arm that is
                    // already decided the other way, so this block is dead. Overwriting would
                    // leak past this block's exit, because only fresh entries are undone.
                    if let std::collections::hash_map::Entry::Vacant(slot) = known.entry(cond) {
                        slot.insert(value);
                        pushed[block] = Some(cond);
                    }
                }
                if let Some(Terminator::Branch {
                    cond,
                    then,
                    otherwise,
                }) = &func.blocks[block].term
                    && let Some(taken) = known
                        .get(cond)
                        .copied()
                        .or_else(|| proven(&checked, *cond).then_some(true))
                {
                    let edge = if taken { *then } else { *otherwise };
                    rewrites.push((block, Terminator::Jump(edge)));
                }
                stack.push(Visit::Exit(block));
                for &child in &children[block] {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(block) => {
                if let Some(cond) = pushed[block].take() {
                    known.remove(&cond);
                }
                for fact in checked_log.drain(checked_marks[block]..) {
                    checked.remove(&fact);
                }
            }
        }
    }
    let any = !rewrites.is_empty();
    for (block, term) in rewrites {
        func.set_terminator(block, term);
    }
    any
}

/// The object `value` names, looking through the checks that return their
/// operand.
fn checked_object(func: &Func, subst: &Subst, value: Value) -> Value {
    let mut value = subst.resolve(value);
    while let ValueDef::Inst(def) = func.value_def(value) {
        match func.insts[def].op {
            Op::CheckClass(_) | Op::CheckCode(_) | Op::CheckBytevector => {
                value = subst.resolve(func.args(def)[0])
            }
            _ => break,
        }
    }
    value
}

/// What `inst` may write in an existing object. A store into an object that
/// cannot be a tuple writes no fixed word.
pub(super) fn existing_writes(func: &Func, inst: Inst) -> MemoryRanges {
    let op = func.insts[inst].op;
    let writes = writes_existing(op);
    if !writes.overlaps(MemoryRanges::FIXED) {
        return writes;
    }
    let object = func
        .args(inst)
        .first()
        .map_or(Type::Any, |&v| func.value_type(v));
    if op.store_writes_fixed(object) {
        writes
    } else {
        writes.without(MemoryRanges::FIXED)
    }
}

/// Whether some instruction of `func` may write a fixed word.
fn writes_fixed_words(func: &Func) -> bool {
    func.blocks.iter().any(|(_, data)| {
        data.insts
            .iter()
            .any(|&inst| existing_writes(func, inst).overlaps(MemoryRanges::FIXED))
    })
}

/// Dominator-scoped numbering of [`numbered`] instructions, and of fixed loads
/// when nothing in `func` writes a fixed word.
fn number_pure(func: &Func, subst: &mut Subst, dead: &mut HashSet<Inst>) -> usize {
    let dom = func.dom_tree();
    let fixed = !writes_fixed_words(func);
    let mut children: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
    for &block in dom.rpo() {
        if let Some(parent) = dom.idom(block) {
            children[parent].push(block);
        }
    }

    let mut avail: HashMap<PureKey, Value> = HashMap::new();
    let mut added: SecondaryMap<Block, Vec<PureKey>> = SecondaryMap::new();
    // The first value seen for each constant. It only names the constant in
    // keys, so it need not dominate the instructions that use it.
    let mut constants: HashMap<Constant, Value> = HashMap::new();
    let mut work = 0;
    let mut stack = vec![Visit::Enter(func.entry)];
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                for &inst in &func.blocks[block].insts {
                    work += 1;
                    let data = &func.insts[inst];
                    let fixed_load = fixed && data.op.is_fixed_load();
                    let (Some(result), true) = (data.result, numbered(data.op) || fixed_load)
                    else {
                        continue;
                    };
                    let args: Vec<Value> = if fixed_load {
                        vec![checked_object(func, subst, func.args(inst)[0])]
                    } else {
                        func.args(inst)
                            .iter()
                            .map(|&v| {
                                let v = subst.resolve(v);
                                match func.value_def(v) {
                                    ValueDef::Inst(def) => match func.insts[def].op {
                                        Op::Const(constant) => {
                                            *constants.entry(constant).or_insert(v)
                                        }
                                        _ => v,
                                    },
                                    ValueDef::Param { .. } => v,
                                }
                            })
                            .collect()
                    };
                    let key = (data.op, args);
                    match avail.get(&key) {
                        Some(&prev) => {
                            subst.add(result, prev);
                            dead.insert(inst);
                        }
                        None => {
                            avail.insert(key.clone(), result);
                            added[block].push(key);
                        }
                    }
                }
                stack.push(Visit::Exit(block));
                for &child in &children[block] {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(block) => {
                for key in added[block].drain(..) {
                    avail.remove(&key);
                }
            }
        }
    }
    // The scan for fixed stores visits every instruction once more.
    work + func.blocks.len() + func.insts.len()
}

/// A change to the load table, undone when its block is left.
enum Undo {
    /// A load was added, so undoing removes it.
    Insert(LoadKey),
    /// A load was dropped by a clobber, so undoing puts it back.
    Restore(LoadKey, Value, MemoryRanges),
}

/// Extended-basic-block numbering of loads.
fn number_loads(func: &Func, subst: &mut Subst, dead: &mut HashSet<Inst>) -> usize {
    let reach = func.reverse_postorder();

    // Incoming edges from reachable blocks, and the block of the last one.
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
    // A block with one incoming edge, not the entry, continues the chain of
    // its predecessor. Every other reachable block starts a new chain.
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

    let mut avail: HashMap<LoadKey, (Value, MemoryRanges)> = HashMap::new();
    let mut undo: Vec<Undo> = Vec::new();
    let mut marks: SecondaryMap<Block, usize> = SecondaryMap::new();
    let mut work = 0;
    let mut stack: Vec<Visit> = roots.iter().rev().map(|&b| Visit::Enter(b)).collect();
    while let Some(visit) = stack.pop() {
        match visit {
            Visit::Enter(block) => {
                marks[block] = undo.len();
                for &inst in &func.blocks[block].insts {
                    work += 1;
                    if dead.contains(&inst) {
                        continue;
                    }
                    let data = &func.insts[inst];
                    let op = data.op;
                    if is_load(op) {
                        let Some(result) = data.result else { continue };
                        let args: Vec<Value> =
                            func.args(inst).iter().map(|&v| subst.resolve(v)).collect();
                        let key = (op, args);
                        match avail.get(&key) {
                            Some(&(prev, _)) => {
                                subst.add(result, prev);
                                dead.insert(inst);
                            }
                            None => {
                                avail.insert(key.clone(), (result, op.effects().reads));
                                undo.push(Undo::Insert(key));
                            }
                        }
                        continue;
                    }
                    // Allocations write only fresh objects, so they do not
                    // invalidate loads of objects that already exist.
                    let writes = existing_writes(func, inst);
                    if writes.is_empty() {
                        continue;
                    }
                    let victims: Vec<LoadKey> = avail
                        .iter()
                        .filter(|(_, (_, reads))| reads.overlaps(writes))
                        .map(|(key, _)| key.clone())
                        .collect();
                    for key in victims {
                        if let Some((value, reads)) = avail.remove(&key) {
                            undo.push(Undo::Restore(key, value, reads));
                        }
                    }
                }
                stack.push(Visit::Exit(block));
                for &child in &children[block] {
                    stack.push(Visit::Enter(child));
                }
            }
            Visit::Exit(block) => {
                while undo.len() > marks[block] {
                    match undo.pop().expect("the log is longer than the mark") {
                        Undo::Insert(key) => {
                            avail.remove(&key);
                        }
                        Undo::Restore(key, value, reads) => {
                            avail.insert(key, (value, reads));
                        }
                    }
                }
            }
        }
    }
    work + func.blocks.len()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::inst::Terminator;
    use crate::runtime::codegen::opt::ir::types::Type;
    use crate::runtime::codegen::opt::ir::verify::verify;
    use crate::runtime::codegen::opt::passes::testutil::{block, branch, const_any, push, ret};
    use crate::runtime::objectmodel::Value as SchemeValue;

    /// The arm a block's terminator was folded to, when it became a jump.
    fn jump_target(func: &Func<'_>, block: Block) -> Option<Block> {
        match func.blocks[block].term.as_ref()? {
            Terminator::Jump(edge) => Some(edge.block),
            _ => None,
        }
    }

    /// The shape that miscompiled `pretty-print.scm`'s printer loop:
    ///
    /// ```text
    /// entry: c = (x == K); branch c -> done else outer
    /// outer: branch f1 -> inner else far
    /// inner: c' = (x == K); branch c' -> yes else no     ; must fold to `no`
    /// far:   branch f2 -> dead_head else exit
    /// dead_head: c'' = (x == K); branch c'' -> dead else live
    /// ```
    ///
    /// `dead_head` is reached only on the false arm of `c`, so its then-arm
    /// `dead` is unreachable, yet its edge says `c` is true. That fact used to
    /// overwrite the dominating `c == false` without being undone, and then
    /// leaked into `inner`, folding it to `yes`.
    ///
    /// `inner_first` picks whether `inner` is created before `far`, which
    /// decides the order the dominator tree visits them in.
    fn leaking_fact(inner_first: bool) -> (Func<'static>, Block, Block, Block) {
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let x = func.append_param(entry, Type::Any);
        let f1 = func.append_param(entry, Type::Bool);
        let f2 = func.append_param(entry, Type::Bool);
        let key = SchemeValue::from_i32(6).bits();

        let (done, outer) = (block(&mut func), block(&mut func));
        let (inner, far) = if inner_first {
            let inner = block(&mut func);
            (inner, block(&mut func))
        } else {
            let far = block(&mut func);
            (block(&mut func), far)
        };
        let (yes, no) = (block(&mut func), block(&mut func));
        let (dead_head, exit) = (block(&mut func), block(&mut func));
        let (dead, live) = (block(&mut func), block(&mut func));

        let k = const_any(&mut func, entry, key);
        let c = push(&mut func, entry, Op::EqBits, &[x, k], Type::Bool);
        branch(&mut func, entry, c, done, &[], outer, &[]);
        branch(&mut func, outer, f1, inner, &[], far, &[]);

        let k = const_any(&mut func, inner, key);
        let c = push(&mut func, inner, Op::EqBits, &[x, k], Type::Bool);
        branch(&mut func, inner, c, yes, &[], no, &[]);

        branch(&mut func, far, f2, dead_head, &[], exit, &[]);
        let k = const_any(&mut func, dead_head, key);
        let c = push(&mut func, dead_head, Op::EqBits, &[x, k], Type::Bool);
        branch(&mut func, dead_head, c, dead, &[], live, &[]);

        for leaf in [done, yes, no, exit, dead, live] {
            ret(&mut func, leaf, x);
        }
        (func, inner, yes, no)
    }

    #[test]
    fn a_dead_arm_does_not_leak_its_fact_into_later_blocks() {
        for inner_first in [true, false] {
            let (mut func, inner, yes, no) = leaking_fact(inner_first);
            verify(&func).expect("the test function is valid");
            assert!(run(&mut func).changed);
            assert_ne!(
                jump_target(&func, inner),
                Some(yes),
                "`x == K` is false on every path to `inner` (inner_first = {inner_first})"
            );
            assert_eq!(jump_target(&func, inner), Some(no));
            verify(&func).expect("the folded function is valid");
        }
    }

    #[test]
    fn duplicate_raw_int_conversions_number_together() {
        use crate::runtime::codegen::opt::ir::inst::Repr;
        use crate::runtime::codegen::opt::passes::testutil::const_i32;
        // Two identical pure raw-int conversions of the same operand must
        // collapse to one. The second is dead and its uses forward.
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let tagged = const_any(&mut func, entry, SchemeValue::from_i32(7).bits());
        let raw = const_i32(&mut func, entry, 7);
        let a = push(
            &mut func,
            entry,
            Op::Unbox(Repr::Int64),
            &[tagged],
            Type::Int64,
        );
        let b = push(
            &mut func,
            entry,
            Op::Unbox(Repr::Int64),
            &[tagged],
            Type::Int64,
        );
        let c = push(&mut func, entry, Op::Int64ToInt32, &[a], Type::Int32);
        let d = push(&mut func, entry, Op::Int64ToInt32, &[a], Type::Int32);
        let e = push(&mut func, entry, Op::Int32ToDouble, &[raw], Type::Double);
        let f = push(&mut func, entry, Op::Int32ToDouble, &[raw], Type::Double);
        ret(&mut func, entry, tagged);
        // Keep the first of each pair live through a frame-less use so DCE
        // cannot hide a missed numbering.
        let _ = (b, c, d, e, f);
        verify(&func).expect("the test function is valid");
        assert!(run(&mut func).changed);
        let unboxes = func.blocks[entry]
            .insts
            .iter()
            .filter(|inst| matches!(func.insts[**inst].op, Op::Unbox(Repr::Int64)))
            .count();
        let truncs = func.blocks[entry]
            .insts
            .iter()
            .filter(|inst| matches!(func.insts[**inst].op, Op::Int64ToInt32))
            .count();
        let cvts = func.blocks[entry]
            .insts
            .iter()
            .filter(|inst| matches!(func.insts[**inst].op, Op::Int32ToDouble))
            .count();
        assert_eq!(unboxes, 1, "duplicate Unbox(Int64) collapses");
        assert_eq!(truncs, 1, "duplicate Int64ToInt32 collapses");
        assert_eq!(cvts, 1, "duplicate Int32ToDouble collapses");
        verify(&func).expect("the numbered function is valid");
    }

    #[test]
    fn a_branch_on_a_condition_known_by_a_dominator_folds() {
        // entry: branch c -> a else b; a: branch c -> y else n  (c is true in a)
        let mut func: Func<'static> = Func::new();
        let entry = func.entry;
        let x = func.append_param(entry, Type::Any);
        let (a, b, yes, no) = (
            block(&mut func),
            block(&mut func),
            block(&mut func),
            block(&mut func),
        );
        let k = const_any(&mut func, entry, SchemeValue::from_i32(6).bits());
        let c = push(&mut func, entry, Op::EqBits, &[x, k], Type::Bool);
        branch(&mut func, entry, c, a, &[], b, &[]);
        branch(&mut func, a, c, yes, &[], no, &[]);
        for leaf in [b, yes, no] {
            ret(&mut func, leaf, x);
        }
        verify(&func).expect("the test function is valid");
        assert!(run(&mut func).changed);
        assert_eq!(jump_target(&func, a), Some(yes));
        verify(&func).expect("the folded function is valid");
    }
}
