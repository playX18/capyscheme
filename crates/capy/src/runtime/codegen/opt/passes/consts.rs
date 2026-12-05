//! Constant placement.
//!
//! Every constant lives at the front of the entry block, one per distinct
//! constant and type, so it dominates every use and frames may name it anywhere.
//! Lowering places each one near its uses again (`lir::schedule`).

use crate::runtime::codegen::opt::HashMap;
use std::collections::hash_map::Entry;

use super::{Subst, replace_uses};
use crate::runtime::codegen::opt::ir::func::{Block, Func};
use crate::runtime::codegen::opt::ir::inst::Op;

/// Moves every constant of `func` to the front of its entry block and merges
/// equal ones. Returns whether anything moved or merged.
pub(crate) fn place(func: &mut Func) -> bool {
    let entry = func.entry;
    let mut first = HashMap::default();
    let mut subst = Subst::default();
    let mut placed = Vec::new();
    let mut changed = false;
    // The entry block goes first, so its constants are the ones kept.
    let order: Vec<Block> = std::iter::once(entry)
        .chain(func.blocks.keys().filter(|&block| block != entry))
        .collect();
    for block in order {
        let insts = std::mem::take(&mut func.blocks[block].insts);
        let mut kept = Vec::with_capacity(insts.len());
        let mut seen_other = false;
        for inst in insts {
            let data = &func.insts[inst];
            let (Op::Const(constant), Some(result)) = (data.op, data.result) else {
                seen_other = true;
                kept.push(inst);
                continue;
            };
            match first.entry((constant, func.value_type(result))) {
                Entry::Occupied(canonical) => {
                    subst.add(result, *canonical.get());
                    changed = true;
                }
                Entry::Vacant(slot) => {
                    slot.insert(result);
                    placed.push(inst);
                    changed |= block != entry || seen_other;
                }
            }
        }
        func.blocks[block].insts = kept;
    }
    placed.append(&mut func.blocks[entry].insts);
    func.blocks[entry].insts = placed;
    replace_uses(func, &subst);
    changed
}
