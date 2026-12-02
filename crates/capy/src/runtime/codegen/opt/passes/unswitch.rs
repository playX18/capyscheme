//! Loop unswitching: a branch on a loop-invariant condition is tested once on
//! the preheader, which enters one of two clones with the branch folded. The
//! test cannot fail, so effects are unchanged. The original loop stays, named
//! only by OSR entries. Each loop is split once, bounding growth to 3x.

use std::collections::{HashMap, HashSet};

use super::PassOutcome;
use super::lcssa::form_lcssa;
use super::loops::{Loop, ensure_preheader, find_loops, inst_blocks};
use super::version::{clone_loop, invariant, preheader_value};
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value, ValueDef};
use crate::runtime::codegen::opt::ir::inst::{Op, Terminator};

/// The largest loop, in instructions, that one run will triplicate.
const MAX_LOOP_INSTS: usize = 64;

pub(super) fn run(func: &mut Func) -> PassOutcome {
    if !opt().unswitch {
        return PassOutcome::default();
    }

    let dom = func.dom_tree();
    let mut loops = find_loops(func, &dom);
    loops.sort_by_key(|lp| lp.blocks.len());
    let mut work = func.blocks.len();
    for lp in &loops {
        work += lp.blocks.len();
        if func.unswitched.contains(&lp.header) {
            continue;
        }
        let Some((block, cond)) = plan(func, lp) else {
            continue;
        };
        if !form_lcssa(func, lp) {
            continue;
        }
        if !apply(func, lp, block, cond) {
            continue;
        }
        return PassOutcome {
            changed: true,
            work: work + func.insts.len(),
        };
    }
    PassOutcome {
        changed: false,
        work,
    }
}

/// A loop block that ends in a branch on a loop-invariant condition, with
/// that condition.
fn plan(func: &Func, lp: &Loop) -> Option<(Block, Value)> {
    let size: usize = lp
        .blocks
        .iter()
        .map(|&block| func.blocks[block].insts.len())
        .sum();
    if size > MAX_LOOP_INSTS {
        return None;
    }
    let inst_block = inst_blocks(func);
    for &block in &lp.blocks {
        let Some(Terminator::Branch {
            cond,
            then,
            otherwise,
        }) = &func.blocks[block].term
        else {
            continue;
        };
        if then.block == otherwise.block {
            continue;
        }
        // A constant condition is the business of `simplify`.
        if let ValueDef::Inst(def) = func.value_def(*cond)
            && matches!(func.insts[def].op, Op::Const(_))
        {
            continue;
        }
        if invariant(func, lp, &inst_block, *cond) {
            return Some((block, *cond));
        }
    }
    None
}

/// Splits `lp` on the branch that ends `block`. Returns whether it did.
fn apply(func: &mut Func, lp: &Loop, block: Block, cond: Value) -> bool {
    let header = lp.header;
    let header_params: Vec<Value> = func.params(header).to_vec();
    let Some((pre, entry_args)) = ensure_preheader(func, lp) else {
        return false;
    };
    let inst_block = inst_blocks(func);
    let mut consts: HashMap<Value, Value> = HashMap::new();
    let cond_pre = preheader_value(
        func,
        pre,
        lp,
        &header_params,
        &entry_args,
        &inst_block,
        &mut consts,
        cond,
    );

    let none = HashSet::new();
    let taken = clone_loop(func, lp, &none, &none, &HashMap::from([(block, true)]));
    let skipped = clone_loop(func, lp, &none, &none, &HashMap::from([(block, false)]));
    let then = func.edge(taken.blocks[&header], &entry_args);
    let otherwise = func.edge(skipped.blocks[&header], &entry_args);
    func.set_terminator(
        pre,
        Terminator::Branch {
            cond: cond_pre,
            then,
            otherwise,
        },
    );
    func.unswitched.insert(header);
    func.unswitched.insert(taken.blocks[&header]);
    func.unswitched.insert(skipped.blocks[&header]);
    true
}
