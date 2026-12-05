//! Poll elimination.
//!
//! Loop copies (peel, unroll, version) duplicate the header's poll. A block's
//! poll goes when its innermost loop's header also polls, unless the block lies
//! on a cycle that avoids that header. Runs after the passes that copy loops.

use crate::runtime::codegen::opt::HashSet;

use super::PassOutcome;
use super::loops::{Loop, find_loops};
use crate::runtime::codegen::opt::ir::func::{Block, Func};
use crate::runtime::codegen::opt::ir::inst::{Inst, Op};

pub(super) fn run(func: &mut Func) -> PassOutcome {
    let dom = func.dom_tree();
    let loops = find_loops(func, &dom);
    let mut work = func.blocks.len();
    let mut dead: HashSet<Inst> = HashSet::default();
    for (block, data) in func.blocks.iter() {
        let polls: Vec<Inst> = data
            .insts
            .iter()
            .copied()
            .filter(|&inst| func.insts[inst].op == Op::Safepoint)
            .collect();
        let Some(&first) = polls.first() else {
            continue;
        };
        // A second poll in a block adds nothing to the first.
        dead.extend(&polls[1..]);
        let Some(lp) = innermost(&loops, block) else {
            continue;
        };
        if lp.header == block || !polls_in(func, lp.header) {
            continue;
        }
        work += lp.blocks.len();
        if !on_cycle_avoiding(func, lp, block) {
            dead.insert(first);
        }
    }
    if dead.is_empty() {
        return PassOutcome {
            changed: false,
            work,
        };
    }
    for (_, data) in func.blocks.iter_mut() {
        data.insts.retain(|inst| !dead.contains(inst));
    }
    PassOutcome {
        changed: true,
        work,
    }
}

fn innermost(loops: &[Loop], block: Block) -> Option<&Loop> {
    loops
        .iter()
        .filter(|lp| lp.member[block])
        .min_by_key(|lp| lp.blocks.len())
}

fn polls_in(func: &Func, block: Block) -> bool {
    func.blocks[block]
        .insts
        .iter()
        .any(|&inst| func.insts[inst].op == Op::Safepoint)
}

/// Whether `block` reaches itself inside `lp` without passing its header: a
/// nested loop, or an irreducible cycle the natural loops do not see.
fn on_cycle_avoiding(func: &Func, lp: &Loop, block: Block) -> bool {
    let mut seen: HashSet<Block> = HashSet::default();
    let mut stack = func.successors(block);
    while let Some(next) = stack.pop() {
        if next == block {
            return true;
        }
        if next == lp.header || !lp.member[next] || !seen.insert(next) {
            continue;
        }
        stack.extend(func.successors(next));
    }
    false
}
