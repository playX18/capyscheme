//! Source code parsing and reader for Scheme expressions.

use bitflags::bitflags;

pub mod error;

// Only the bootstrap build needs the Rust reader (tree-sitter) and number parser (`num` crate).
#[cfg(feature = "bootstrap")]
pub mod num;
#[cfg(feature = "bootstrap")]
pub mod reader;

bitflags! {
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub struct Directives: u16 {
        const R6RS = 1 << 1;
        const R7RS = 1 << 2;
    }
}
