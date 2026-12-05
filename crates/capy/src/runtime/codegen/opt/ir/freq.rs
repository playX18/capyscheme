//! Block frequencies from branch profiles.

use cranelift_entity::SecondaryMap;

use super::func::{Block, Func};
use super::inst::Terminator;
use crate::runtime::codegen::opt::HashMap;

impl Func<'_> {
    /// How often each reachable block runs relative to the entry, at most 1. Back edges are
    /// ignored, so loops are not scaled here. A branch with no hint sends its whole
    /// frequency down both arms, so an unprofiled function has frequency 1 everywhere.
    pub fn block_frequencies(&self) -> HashMap<Block, f32> {
        let order = self.reverse_postorder();
        let mut position: SecondaryMap<Block, u32> = SecondaryMap::with_default(u32::MAX);
        for (index, &block) in order.iter().enumerate() {
            position[block] = index as u32;
        }
        let mut freq: HashMap<Block, f32> = HashMap::default();
        let mut incoming: SecondaryMap<Block, f32> = SecondaryMap::with_default(0.0);
        for &block in &order {
            let here = if block == self.entry {
                1.0
            } else if incoming[block] > 0.0 {
                incoming[block].min(1.0)
            } else {
                1.0
            };
            freq.insert(block, here);
            let Some(term) = &self.blocks[block].term else {
                continue;
            };
            for edge in term.edges() {
                if position[edge.block] > position[block] {
                    incoming[edge.block] += here * self.edge_probability(block, term, edge.block);
                }
            }
        }
        freq
    }

    fn edge_probability(&self, block: Block, term: &Terminator, to: Block) -> f32 {
        let (
            Terminator::Branch {
                then, otherwise, ..
            },
            Some(hint),
        ) = (term, self.branch_hints.get(&block))
        else {
            return 1.0;
        };
        if then.block == otherwise.block {
            return 1.0;
        }
        let prob = |target: Block| {
            if target == hint.then {
                Some(hint.then_prob)
            } else if target == hint.otherwise {
                Some(1.0 - hint.then_prob)
            } else {
                None
            }
        };
        match (prob(then.block), prob(otherwise.block)) {
            (Some(_), Some(_)) => prob(to).unwrap_or(1.0),
            _ => 1.0,
        }
    }
}
