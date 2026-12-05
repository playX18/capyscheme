//! The SSA IR of the Tier 2 optimizer: a CFG of blocks whose parameters stand in
//! for phi nodes. Every call and every instruction that can deopt names a
//! [`FrameState`](frame_state::FrameState) for the frames it must rebuild.

// cranelift-entity's `entity_impl!` expands to `std::u32::MAX`.
#![allow(deprecated)]

pub mod frame_state;
pub mod freq;
pub mod func;
pub mod inst;
pub mod print;
pub mod stamp;
pub mod types;
pub mod verify;
