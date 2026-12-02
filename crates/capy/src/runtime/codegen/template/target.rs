//! Where a bytecode pc becomes a jump target.

use crate::runtime::codegen::import::ImportKey;
use onlineasm::{Label, onlineasm};

use super::super::emission::Emission;
use super::super::masm::Masm;
use super::{
    Condition, Operand, emit_branch_register_immediate, emit_branch_register_register, holds,
    mirror, tmp,
};

#[derive(Clone, Copy, Debug)]
pub(crate) enum Target {
    Label(Label),
    /// The origin image's code for a bytecode pc, imported by key and resolved at stub load.
    Origin(usize),
    /// A label bound to a lazy edge: reaching it may materialize code.
    Edge(Label),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Placement {
    /// At the end of the code, so fast paths fall through (a procedure body).
    Deferred,
    /// Where the template emits them (a stub).
    Inline,
}

/// How a compiled context resolves bytecode pcs.
pub(crate) trait Targets {
    /// The target of the instruction at bytecode offset `pc`, always a landing pc.
    fn target(&mut self, em: &mut Emission, masm: &mut Masm, pc: usize) -> Target;
    /// Whether `next` may emit nothing because the next instruction's
    /// target binds right after this template.
    fn falls_through(&self) -> bool {
        false
    }
    fn placement(&self) -> Placement;
}

/// Jumps to `target`. An absolute target goes through `T0`, which is dead at every exit.
pub(crate) fn emit_jump_to(masm: &mut Masm, target: Target) {
    match target {
        Target::Label(label) | Target::Edge(label) => {
            onlineasm!(*masm.assembler(); jmp {label};);
        }
        Target::Origin(pc) => {
            masm.load_import(tmp::T0, ImportKey::Origin(pc as u32));
            onlineasm!(*masm.assembler();
                jmp {tmp::T0};
            );
        }
    }
}

pub(crate) fn emit_branch_to(
    masm: &mut Masm,
    cond: Condition,
    a: Operand,
    b: Operand,
    taken: Label,
) -> bool {
    let (cond, a, b) = match (a, b) {
        (Operand::Immediate(a), Operand::Register(b)) => {
            (mirror(cond), Operand::Register(b), Operand::Immediate(a))
        }
        other => (cond, other.0, other.1),
    };
    match (a, b) {
        (Operand::Register(a), Operand::Register(b)) => {
            emit_branch_register_register(masm, cond, a, b, taken)
        }
        (Operand::Register(a), Operand::Immediate(b)) => {
            emit_branch_register_immediate(masm, cond, a, b, taken)
        }
        (Operand::Immediate(a), Operand::Immediate(b)) => {
            if !holds(cond, a, b) {
                return false;
            }
            onlineasm!(*masm.assembler(); jmp {taken};);
        }
        (Operand::Immediate(_), Operand::Register(_)) => unreachable!("mirrored above"),
    }
    true
}
