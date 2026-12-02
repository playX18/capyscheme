//! `eager` GC trigger: every evaluation requests a cycle unless one is already
//! active. Useful for stress testing GC paths and for minimizing heap growth.

use super::{HeapSnapshot, HeuristicState};

impl HeuristicState {
    pub(super) fn eager_should_start(&mut self, snapshot: HeapSnapshot) -> bool {
        self.accept_trigger(format_args!("eager policy"), Some(snapshot));
        true
    }
}
