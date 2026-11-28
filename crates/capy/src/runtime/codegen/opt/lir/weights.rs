//! Static block weights, shared by block layout and register allocation.
//!
//! Tier 2 has no runtime profile, so the weights are purely structural: a
//! natural-loop body counts more than straight-line code, and each enclosing
//! loop adds to it, so an inner loop body outranks an outer one.

use cranelift_entity::SecondaryMap;

use super::*;

/// The successors of `block`, without duplicates.
pub(crate) fn successors(func: &LirFunc, block: LBlock) -> Vec<LBlock> {
    let Some(term) = &func.blocks[block].term else {
        return Vec::new();
    };
    let mut out: Vec<LBlock> = Vec::new();
    match term {
        LirTerm::Jump(edge) => out.push(edge.block),
        LirTerm::Branch {
            then, otherwise, ..
        } => {
            out.push(then.block);
            if otherwise.block != then.block {
                out.push(otherwise.block);
            }
        }
        LirTerm::Switch { cases, default, .. } => {
            // The default is the likely exit of a dispatch loop, so it is
            // considered before the individual cases.
            out.push(default.block);
            for (_, edge) in cases {
                if !out.contains(&edge.block) {
                    out.push(edge.block);
                }
            }
        }
        LirTerm::Return { .. }
        | LirTerm::ReturnMany { .. }
        | LirTerm::TailCall { .. }
        | LirTerm::Deopt { .. }
        | LirTerm::Unreachable => {}
    }
    out
}

/// Static block weights: a natural-loop body counts more than straight-line
/// code, and the entry is always hot.
pub(crate) fn block_weights(func: &LirFunc) -> SecondaryMap<LBlock, u64> {
    let mut loops: SecondaryMap<LBlock, u64> = SecondaryMap::with_default(0);
    let mut state: SecondaryMap<LBlock, u8> = SecondaryMap::with_default(0);
    let mut back_edges: Vec<(LBlock, LBlock)> = Vec::new();
    // Iterative DFS: an edge to a block still on the stack is a back edge.
    let mut stack: Vec<(LBlock, usize, Vec<LBlock>)> =
        vec![(func.entry, 0, successors(func, func.entry))];
    state[func.entry] = 1;
    while !stack.is_empty() {
        let top = stack.len() - 1;
        let (block, index, len) = {
            let frame = &mut stack[top];
            (frame.0, frame.1, frame.2.len())
        };
        if index == len {
            state[block] = 2;
            stack.pop();
            continue;
        }
        let successor = {
            let frame = &mut stack[top];
            frame.1 += 1;
            frame.2[index]
        };
        match state[successor] {
            0 => {
                state[successor] = 1;
                stack.push((successor, 0, successors(func, successor)));
            }
            1 => back_edges.push((block, successor)),
            _ => {}
        }
    }
    if !back_edges.is_empty() {
        let mut preds: SecondaryMap<LBlock, Vec<LBlock>> = SecondaryMap::new();
        for block in func.blocks.keys() {
            if state[block] == 0 {
                continue;
            }
            for succ in successors(func, block) {
                preds[succ].push(block);
            }
        }
        // A block counts once for each loop it is in, inner loops included:
        // the natural loop of a header is every block that reaches one of
        // its back edges without passing the header. The DFS path alone
        // misses the blocks of an inner loop body when the outer back edge
        // is found, so nested bodies would weigh no more than their outer
        // loop. The walk never passes the entry, which an OSR entry reaches
        // loop headers from.
        let mut headers: Vec<LBlock> = back_edges.iter().map(|&(_, h)| h).collect();
        headers.sort_unstable();
        headers.dedup();
        for header in headers {
            let mut member: SecondaryMap<LBlock, bool> = SecondaryMap::with_default(false);
            member[header] = true;
            let mut work: Vec<LBlock> = back_edges
                .iter()
                .filter(|&&(_, h)| h == header)
                .map(|&(latch, _)| latch)
                .collect();
            while let Some(block) = work.pop() {
                if member[block] || block == func.entry {
                    continue;
                }
                member[block] = true;
                work.extend(preds[block].iter().copied());
            }
            for block in func.blocks.keys() {
                if member[block] {
                    loops[block] += 1;
                }
            }
        }
    }
    let mut weights: SecondaryMap<LBlock, u64> = SecondaryMap::with_default(1);
    for block in func.blocks.keys() {
        let entry = u64::from(block == func.entry) * 8;
        weights[block] = 1 + 8 * loops[block] + entry;
    }
    weights
}

#[cfg(test)]
mod tests {
    use cranelift_entity::EntityRef;

    use super::*;
    use crate::runtime::codegen::opt::ir::func::Block;

    fn jump(func: &mut LirFunc, from: LBlock, to: LBlock) {
        func.blocks[from].term = Some(LirTerm::Jump(LEdge {
            block: to,
            args: Vec::new(),
        }));
    }

    fn branch(func: &mut LirFunc, from: LBlock, cond: VReg, then: LBlock, otherwise: LBlock) {
        func.blocks[from].term = Some(LirTerm::Branch {
            cond,
            then: LEdge {
                block: then,
                args: Vec::new(),
            },
            otherwise: LEdge {
                block: otherwise,
                args: Vec::new(),
            },
        });
    }

    /// An inner loop's body weighs more than the outer loop around it, also
    /// when the inner header's exit test is the only inner block on the way
    /// to the outer back edge.
    #[test]
    fn inner_loop_body_outweighs_its_outer_loop() {
        let source = Block::new(0);
        let mut func = LirFunc::new(source);
        let cond = func.new_vreg(VRepr::RawInt, None);
        let entry = func.entry;
        let outer = func.new_block(source);
        let inner = func.new_block(source);
        let body = func.new_block(source);
        let latch = func.new_block(source);
        let exit = func.new_block(source);
        jump(&mut func, entry, outer);
        branch(&mut func, outer, cond, inner, exit);
        branch(&mut func, inner, cond, body, latch);
        jump(&mut func, body, inner);
        jump(&mut func, latch, outer);
        func.blocks[exit].term = Some(LirTerm::Unreachable);

        let weights = block_weights(&func);
        assert_eq!(weights[exit], 1);
        assert_eq!(weights[outer], weights[latch]);
        assert_eq!(weights[inner], weights[body]);
        assert!(weights[body] > weights[latch], "{weights:?}");
        assert!(weights[latch] > weights[exit]);
    }
}
