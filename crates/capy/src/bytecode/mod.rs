//! Bytecode encoding ([`def`], [`operand`]) and validation ([`verify`]). Runtime concerns live in
//! [`interp`](crate::runtime::interp) and [`prims`](crate::runtime::prims).

pub mod def;
pub mod disasm;
pub mod operand;
pub mod verify;
