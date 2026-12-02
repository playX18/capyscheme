//! Interpreters. [`rust_interp`] (`CAPY_ENGINE=rust`) and `template_interp` (templates
//! shared with the baseline JIT, in [`codegen`](crate::runtime::codegen)) share frames
//! ([`frame`]), the stack ([`stack`]), slow paths and control core ([`slow`]), [`markers`],
//! inline-cache fills ([`ic`]), metadata [`profile`]s and [`runtime_procs`].

pub mod frame {
    pub use crate::runtime::frame::call_frame::*;
}
pub mod markers {
    pub use crate::runtime::frame::markers::*;
}
pub mod profile;
pub mod runtime_procs;
pub mod rust_interp;
pub mod slow;
pub mod stack;
#[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
pub mod template_interp;
