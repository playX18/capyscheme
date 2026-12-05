//! Loop-carried read elimination: a slot an innermost loop stores every
//! iteration reaches its reads through a header parameter, not memory.
//! The store stays.

use super::forward::{Slot, access, usable};
use super::loops::{Loop, ensure_preheader, find_loops, loop_defined};
use super::{PassOutcome, Subst, replace_uses, writes_existing};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::func::{Block, DomTree, Func, Value};
use crate::runtime::codegen::opt::ir::inst::{Constant, Inst, MemoryRanges, Op, Terminator};
use crate::runtime::codegen::opt::ir::types::{ClassRef, Type};
use crate::runtime::codegen::opt::{HashMap, HashSet};
use crate::runtime::objectmodel::Value as SchemeValue;

#[derive(Clone, Copy)]
struct Access {
    inst: Inst,
    block: Block,
    slot: Slot,
    stored: Option<Value>,
}

/// How the preheader reads the slot's value on loop entry.
#[derive(Clone, Copy)]
pub(super) enum Entry {
    /// The root is an object: load from it.
    Load,
    /// The load sits behind a class test; another class passes `#f`, which the
    /// loop's own check deopts on before any read.
    Tested(ClassRef),
}

/// A slot of one loop to carry: the last store of an iteration, the loads it
/// replaces and how the entry value is read from `root`.
struct Plan {
    store: Access,
    /// Each load with whether it reads the value the iteration started with.
    loads: Vec<(Access, bool)>,
    root: Value,
    entry: Entry,
    ty: Type,
}

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let mut work = func.insts.len() + func.blocks.len();
    let unchanged = |work| PassOutcome {
        changed: false,
        work,
    };
    if !opt().carry {
        return unchanged(work);
    }
    let dom = func.dom_tree();
    let loops = find_loops(func, &dom);
    for lp in &loops {
        let innermost = !loops
            .iter()
            .any(|other| other.header != lp.header && lp.member[other.header]);
        if !innermost {
            continue;
        }
        work += lp
            .blocks
            .iter()
            .map(|&b| func.blocks[b].insts.len())
            .sum::<usize>();
        if let Some(plan) = plan(func, &dom, lp) {
            log::debug!(
                target: crate::heap::logging::JIT_LOG_TARGET,
                " carry: {} loads of {:?} in the loop at {}",
                plan.loads.len(),
                plan.store.slot,
                lp.header
            );
            apply(func, lp, plan);
            return PassOutcome {
                changed: true,
                work,
            };
        }
    }
    unchanged(work)
}

fn plan(func: &Func, dom: &DomTree, lp: &Loop) -> Option<Plan> {
    let none = Subst::default();
    let mut accesses = Vec::new();
    let mut writes = MemoryRanges::NONE;
    for &block in &lp.blocks {
        for &inst in &func.blocks[block].insts {
            match access(func, &none, inst) {
                Some((slot, stored)) => accesses.push(Access {
                    inst,
                    block,
                    slot,
                    stored,
                }),
                None => writes = writes.union(writes_existing(func.insts[inst].op)),
            }
        }
    }
    let latches: Vec<Block> = lp
        .blocks
        .iter()
        .copied()
        .filter(|&block| func.successors(block).contains(&lp.header))
        .collect();
    let inside = loop_defined(func, lp);
    let defined_inside = |value: Value| inside.contains(&value);
    let mut reach: HashMap<Block, HashSet<Block>> = HashMap::default();
    for &block in &lp.blocks {
        let mut seen: HashSet<Block> = HashSet::default();
        let mut work: Vec<Block> = func.successors(block).to_vec();
        while let Some(next) = work.pop() {
            if next == lp.header || !lp.member[next] || !seen.insert(next) {
                continue;
            }
            work.extend(func.successors(next).iter().copied());
        }
        reach.insert(block, seen);
    }
    let follows = |a: &Access, b: &Access| {
        (a.block == b.block && position(func, a) < position(func, b))
            || reach[&a.block].contains(&b.block)
    };
    let mut seen: HashSet<Slot> = HashSet::default();
    for candidate in accesses.iter().filter(|a| a.stored.is_some()) {
        let slot = candidate.slot;
        if !seen.insert(slot) || matches!(slot, Slot::Element { .. }) {
            continue;
        }
        let region = MemoryRanges::region(slot.region());
        let alone = !writes.overlaps(region)
            && accesses.iter().all(|other| {
                other.stored.is_none()
                    || other.slot == slot
                    || !MemoryRanges::region(other.slot.region()).overlaps(region)
            });
        if !alone {
            continue;
        }
        // An unrolled body stores once per copy, some on one arm only. The
        // last store reaches every latch with no other store after it.
        let stores: Vec<&Access> = accesses
            .iter()
            .filter(|a| a.stored.is_some() && a.slot == slot)
            .collect();
        let Some(&last) = stores.iter().find(|&&s| {
            latches.iter().all(|&latch| dom.dominates(s.block, latch))
                && stores.iter().all(|&o| !follows(s, o))
        }) else {
            continue;
        };
        let stored = last.stored.expect("a store");
        let result = |load: &Access| func.insts[load.inst].result.expect("a load has a result");
        // A load no store reaches sees the value the iteration started with;
        // one the last store dominates sees that store.
        let entering = |load: &Access| stores.iter().all(|&s| !follows(s, load));
        let leaving = |load: &Access| {
            if load.block == last.block {
                position(func, last) < position(func, load)
            } else {
                dom.dominates(last.block, load.block)
            }
        };
        let loads: Vec<&Access> = accesses
            .iter()
            .filter(|a| a.stored.is_none() && a.slot == slot)
            .collect();
        let Some(&head) = loads.iter().find(|&&load| entering(load)) else {
            continue;
        };
        let Some((root, entry)) = entry(func, slot, &defined_inside)
            .or_else(|| checked_base(func, slot, &accesses, &defined_inside))
            .or_else(|| dominating_base(func, dom, lp, slot))
        else {
            continue;
        };
        let ty = func.value_type(result(head));
        if matches!(entry, Entry::Tested(_)) && ty != Type::Any {
            continue;
        }
        if !usable(func, stored, result(head)) {
            continue;
        }
        let loads: Vec<(Access, bool)> = loads
            .into_iter()
            .filter_map(|&load| {
                if entering(&load) && func.value_type(result(&load)) == ty {
                    Some((load, true))
                } else if leaving(&load) && usable(func, stored, result(&load)) {
                    Some((load, false))
                } else {
                    None
                }
            })
            .collect();
        return Some(Plan {
            store: *last,
            loads,
            root,
            entry,
            ty,
        });
    }
    None
}

/// An object an access of the slot reads through that is checked before the
/// loop: a class check of the root, and for an element its index check, so a
/// preheader load through it is safe.
fn checked_base(
    func: &Func,
    slot: Slot,
    accesses: &[Access],
    inside: &dyn Fn(Value) -> bool,
) -> Option<(Value, Entry)> {
    if !matches!(slot, Slot::Field { .. }) {
        return None;
    }
    accesses.iter().filter(|a| a.slot == slot).find_map(|a| {
        let args = func.args(a.inst);
        let base = args[0];
        let typed = matches!(
            func.value_type(base),
            Type::Heap(_) | Type::Vector | Type::Pair
        );
        let checked = match func.insts[a.inst].op {
            Op::Load { .. } | Op::Store { .. } => true,
            Op::LoadElement | Op::StoreElement => !inside(args[1]),
            _ => false,
        };
        (typed && checked && !inside(base)).then_some((base, Entry::Load))
    })
}

/// The object of an access to the slot that runs on every path into the loop, as
/// in a peeled first iteration: reading the slot again before the loop is safe.
pub(super) fn dominating_base(
    func: &Func,
    dom: &DomTree,
    lp: &Loop,
    slot: Slot,
) -> Option<(Value, Entry)> {
    let none = Subst::default();
    func.blocks
        .keys()
        .filter(|&b| !lp.member[b] && dom.is_reachable(b) && dom.dominates(b, lp.header))
        .find_map(|b| {
            func.blocks[b].insts.iter().find_map(|&inst| {
                let accesses = matches!(
                    func.insts[inst].op,
                    Op::Load { .. } | Op::Store { .. } | Op::LoadElement | Op::StoreElement
                );
                (accesses && access(func, &none, inst).is_some_and(|(s, _)| s == slot))
                    .then(|| (func.args(inst)[0], Entry::Load))
            })
        })
}

/// The object the slot is in, defined before the loop, and how to read it there.
fn entry(func: &Func, slot: Slot, inside: &dyn Fn(Value) -> bool) -> Option<(Value, Entry)> {
    let root = match slot {
        Slot::Field { obj, .. } => obj,
        Slot::Free { closure, .. } => closure,
        Slot::Cell { cell } => cell,
        Slot::Element { .. } => return None,
    };
    if inside(root) {
        return None;
    }
    let ty = func.value_type(root);
    let object = match slot {
        // A free variable's index is in bounds only for one code block.
        Slot::Free { .. } => matches!(ty, Type::Closure(Some(_))),
        _ => matches!(
            ty,
            Type::Heap(_) | Type::Closure(_) | Type::Vector | Type::Cell | Type::Pair
        ),
    };
    if object {
        Some((root, Entry::Load))
    } else if matches!(slot, Slot::Cell { .. }) {
        Some((root, Entry::Tested(ClassRef::VARIABLE)))
    } else {
        None
    }
}

fn position(func: &Func, access: &Access) -> usize {
    func.blocks[access.block]
        .insts
        .iter()
        .position(|&inst| inst == access.inst)
        .expect("the access is in its block")
}

/// Carries the slot: the preheader reads it, each back edge passes the
/// stored value.
fn apply(func: &mut Func, lp: &Loop, plan: Plan) {
    let (pre, _) = ensure_preheader(func, lp).expect("a reachable loop has an entry");
    let op = match plan.store.slot {
        Slot::Field { field, region, .. } => Op::Load { field, region },
        Slot::Free { index, .. } => Op::LoadFree { index },
        Slot::Cell { .. } => Op::LoadCell,
        Slot::Element { .. } => unreachable!("elements are not carried"),
    };
    let Some(Terminator::Jump(edge)) = func.blocks[pre].term.clone() else {
        unreachable!("a preheader jumps to the header")
    };
    let entry_args: Vec<Value> = func.edge_args(&edge).to_vec();
    let entering = match plan.entry {
        Entry::Load => {
            let init = func
                .push_inst(pre, op, &[plan.root], Some(plan.ty), None)
                .expect("a load has a result");
            let mut args = entry_args;
            args.push(init);
            let edge = func.edge(lp.header, &args);
            func.set_terminator(pre, Terminator::Jump(edge));
            pre
        }
        Entry::Tested(class) => {
            let load = func.new_block();
            let join = func.new_block();
            let value = func.append_param(join, plan.ty);
            let test = func
                .push_inst(
                    pre,
                    Op::TestClass(class),
                    &[plan.root],
                    Some(Type::Bool),
                    None,
                )
                .expect("a test has a result");
            let none = func
                .push_inst(
                    pre,
                    Op::Const(Constant::Bits(SchemeValue::VALUE_FALSE as u64)),
                    &[],
                    Some(Type::Any),
                    None,
                )
                .expect("a constant has a result");
            let then = func.edge(load, &[]);
            let otherwise = func.edge(join, &[none]);
            func.set_terminator(
                pre,
                Terminator::Branch {
                    cond: test,
                    then,
                    otherwise,
                },
            );
            let init = func
                .push_inst(load, op, &[plan.root], Some(plan.ty), None)
                .expect("a load has a result");
            let edge = func.edge(join, &[init]);
            func.set_terminator(load, Terminator::Jump(edge));
            let mut args = entry_args;
            args.push(value);
            let edge = func.edge(lp.header, &args);
            func.set_terminator(join, Terminator::Jump(edge));
            join
        }
    };
    let carried = func.append_param(lp.header, plan.ty);
    let stored = plan.store.stored.expect("a store");
    let back: Vec<Block> = func
        .blocks
        .keys()
        .filter(|&block| block != entering && func.successors(block).contains(&lp.header))
        .collect();
    for pred in back {
        func.edit_term(pred, |func, term| {
            term.for_each_edge_mut(|edge| {
                if edge.block == lp.header {
                    edge.args.push(stored, &mut func.pool);
                }
                true
            });
        });
    }
    let mut subst = Subst::default();
    let mut dead: HashSet<Inst> = HashSet::default();
    for &(load, entering) in &plan.loads {
        let result = func.insts[load.inst].result.expect("a load has a result");
        subst.add(result, if entering { carried } else { stored });
        dead.insert(load.inst);
    }
    for &block in &lp.blocks {
        func.blocks[block].insts.retain(|inst| !dead.contains(inst));
    }
    replace_uses(func, &subst);
}
