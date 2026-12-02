//! Scheme-visible primitives (the `#[scheme]` surface), grouped by data domain. Engine
//! services called directly by interpreters and compiled code are in [`crate::runtime::vm`];
//! the internal primitive ABI is in [`crate::runtime::prims`].

pub mod arith;
pub mod debug;
pub mod eval;
#[cfg(feature = "bootstrap")]
pub mod expand;
pub mod format;
pub mod gc;
pub mod hash;
pub mod list;
pub mod persistent_map;
pub mod persistent_set;
pub mod random;
pub mod strings;
pub mod vector;
