//! Machine-level LIR of the Tier 2 optimizer.

// `entity_impl!` expands to `std::u32::MAX`.
#![allow(deprecated)]

pub mod lower;
pub mod schedule;
pub(crate) mod weights;

use std::fmt::{self, Display, Formatter};

use cranelift_entity::PrimaryMap;

use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::Value;
use crate::runtime::codegen::opt::ir::inst::{
    BitOp, BvElem, Cmp, Constant, ReturnValues, ShiftKind, SwitchDensity,
};
use crate::runtime::codegen::opt::ir::types::Type;

mod block;
mod func;
mod inst;
mod print;
mod types;

pub use crate::runtime::code::GuardKind;
pub use block::*;
pub use func::*;
pub use inst::*;
pub use types::*;
