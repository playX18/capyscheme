//! The bootstrap compiler used by stage-0 (feature `bootstrap`): [`tree`] holds the Rust
//! expander's Tree IL, [`direct`] emits a FASL program from it, and `bootstrap::compile_file`
//! compiles a boot file. Later stages compile through `pkgs/core/src/core/compiler`.

mod bootstrap;
pub(crate) mod direct;
pub mod tree;

pub use bootstrap::compile_file;
