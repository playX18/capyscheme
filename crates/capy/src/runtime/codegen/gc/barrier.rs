use mmtk::BarrierSelector;
use mmtk::plan::regional_cards;
use onlineasm::{Label, VReg, onlineasm};
use smallvec::ToSmallVec;

use super::GcCodegen;
use crate::runtime::codegen::import::{ImportKey, RuntimeSym};
use crate::runtime::codegen::masm::{Masm, RuntimeExtern};
use crate::runtime::codegen::template::{
    OpArg, OpContinue, OpResult, OpTarget, OperationCall, TemplateContext,
};

/// A barrier whose check is emitted, waiting for its slow block.
#[must_use = "emit the slow block with `GcCodegen::emit_store_barrier_slow`"]
pub struct PendingBarrier {
    slow: Label,
    join: Label,
    obj: VReg,
    preserve: smallvec::SmallVec<[VReg; 8]>,
}

impl GcCodegen {
    /// Barrier before a store into `obj`; only `obj` and `preserve` survive the slow path
    /// among caller-saved registers. Clobbers `t`, `t2`. `None` for `NoBarrier` and card marking.
    pub fn emit_store_barrier(
        &self,
        masm: &mut Masm,
        obj: VReg,
        t: VReg,
        t2: VReg,
        preserve: &[VReg],
    ) -> Option<PendingBarrier> {
        match self.info.barrier {
            BarrierSelector::NoBarrier => return None,
            BarrierSelector::CardMarkingBarrier => {
                self.emit_card_mark(masm, obj, t, t2);
                return None;
            }
            _ => {}
        }
        let (slow, join) = (masm.label(), masm.label());
        self.emit_unlogged_check(masm, obj, t, t2, slow);
        masm.bind(join);
        let mut preserve = preserve.to_smallvec();
        preserve.push(obj);
        Some(PendingBarrier {
            slow,
            join,
            obj,
            preserve,
        })
    }

    pub fn emit_store_barrier_slow<C: TemplateContext>(
        &self,
        masm: &mut Masm,
        context: &mut C,
        pending: Option<PendingBarrier>,
    ) {
        let Some(pending) = pending else {
            return;
        };
        context.call_operation(
            masm,
            pending.slow,
            OperationCall {
                target: OpTarget::Runtime(RuntimeExtern::LogObject),
                args: smallvec::smallvec![OpArg::Reg(pending.obj)],
                preserve: pending.preserve,
                result: OpResult::None,
                checks_error: false,
                cont: OpContinue::Join(pending.join),
            },
        );
    }

    /// Dirty the card of `obj`. Clobbers `t` and `t2`. No safepoint may lie
    /// between this and the store it covers.
    fn emit_card_mark(&self, masm: &mut Masm, obj: VReg, t: VReg, t2: VReg) {
        let card = masm.assembler().mem(t, 0);
        masm.load_import(t2, ImportKey::Runtime(RuntimeSym::CardTableBase));
        onlineasm!(*masm.assembler();
            move {t}, {obj};
            urshiftp {t}, {regional_cards::LOG_BYTES_IN_CARD as i64};
            addp {t}, {t}, {t2};
            move {t2}, {regional_cards::CARD_DIRTY as i64};
            storeb {card}, {t2};
        );
    }

    /// Jump to `slow` when `obj`'s unlog bit is set. The card-marking barrier
    /// dirties the card of `obj` instead and never jumps.
    pub fn emit_unlogged_check(&self, masm: &mut Masm, obj: VReg, t: VReg, t2: VReg, slow: Label) {
        match self.info.barrier {
            BarrierSelector::NoBarrier => {}
            BarrierSelector::CardMarkingBarrier => self.emit_card_mark(masm, obj, t, t2),
            BarrierSelector::ObjectBarrier | BarrierSelector::SATBBarrier => {
                let byte = masm.assembler().mem(t, 0);
                masm.load_import(t2, ImportKey::Runtime(RuntimeSym::UnlogBase));
                onlineasm!(*masm.assembler();
                    move {t}, {obj};
                    urshiftp {t}, 6;
                    addp {t}, {t}, {t2};
                    loadb {t2}, {byte};
                    move {t}, {obj};
                    urshiftp {t}, 3;
                    andp {t}, {t}, 7;
                    urshiftp {t2}, {t};
                    btpnz {t2}, 1, {slow};
                );
            }
            BarrierSelector::FieldBarrier => unreachable!("no supported plan uses a field barrier"),
        }
    }
}
