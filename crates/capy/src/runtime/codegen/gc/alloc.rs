//! Allocation: the inline fast path (LAB bump or free list), and `capy_op_alloc` when it
//! fails.

use std::mem::offset_of;

use mmtk::util::alloc::free_list_allocator::free_list_size_class;
use onlineasm::{Label, VReg, onlineasm};

use super::{GcCodegen, InlineAlloc, alloc_stats};
use crate::heap::lab::{FREE_LIST_WINDOWS, FreeListWindow, MAX_WINDOW_CELL_BYTES};
use crate::heap::mm::MemoryManager;
use crate::runtime::codegen::import::{ImportKey, RuntimeSym};
use crate::runtime::codegen::masm::{Masm, RuntimeExtern};
use crate::runtime::codegen::template::{
    OpArg, OpContinue, OpResult, OpTarget, OperationCall, TemplateContext,
};
use crate::runtime::sabi::{self, regs};

#[derive(Clone, Copy)]
pub enum AllocSize {
    Bytes(usize),
    /// `count` must be in a register that survives the allocation on both paths.
    Words {
        count: VReg,
        base: usize,
    },
}

/// An allocation whose fast path is emitted, waiting for its slow block.
#[must_use = "emit the slow block with `GcCodegen::emit_alloc_slow`"]
pub struct PendingAlloc {
    slow: Label,
    join: Label,
    size: AllocSize,
    header_word: u64,
    obj: VReg,
}

impl PendingAlloc {
    /// For an emitter that writes its own slow block.
    pub fn labels(&self) -> (Label, Label) {
        (self.slow, self.join)
    }
}

impl GcCodegen {
    /// Allocates into `obj`, binding the join of both paths with `count` intact. Clobbers
    /// `end` and `limit` on the fast path, other caller-saved registers on the slow path.
    pub fn emit_alloc(
        &self,
        masm: &mut Masm,
        size: AllocSize,
        header_word: u64,
        obj: VReg,
        end: VReg,
        limit: VReg,
    ) -> PendingAlloc {
        let (slow, join) = (masm.label(), masm.label());
        match (self.info.inline_alloc, size) {
            (InlineAlloc::Bump, _) => {
                self.emit_bump(masm, size, header_word, obj, end, limit, slow);
            }
            // The size class must be known here, so variable sizes call the runtime.
            (InlineAlloc::FreeList, AllocSize::Bytes(bytes)) => {
                self.emit_free_list(masm, bytes, header_word, obj, end, limit, slow);
            }
            _ => onlineasm!(*masm.assembler(); jmp {slow};),
        }
        masm.bind(join);
        PendingAlloc {
            slow,
            join,
            size,
            header_word,
            obj,
        }
    }

    /// The slow block of [`GcCodegen::emit_alloc`]: call `capy_op_alloc`
    /// and rejoin. Emit it after the template's fast path.
    pub fn emit_alloc_slow<C: TemplateContext>(
        &self,
        masm: &mut Masm,
        context: &mut C,
        pending: PendingAlloc,
    ) {
        let (size, preserve) = match pending.size {
            AllocSize::Bytes(bytes) => (OpArg::Imm(bytes as i64), smallvec::smallvec![]),
            AllocSize::Words { count, base } => (
                OpArg::Scaled {
                    reg: count,
                    shift: 3,
                    add: base as i64,
                },
                smallvec::smallvec![count],
            ),
        };
        context.call_operation(
            masm,
            pending.slow,
            OperationCall {
                target: OpTarget::Runtime(RuntimeExtern::Alloc),
                args: smallvec::smallvec![OpArg::Imm(pending.header_word as i64), size],
                preserve,
                result: OpResult::Reg(pending.obj),
                checks_error: false,
                cont: OpContinue::Join(pending.join),
            },
        );
    }

    /// Bump-allocate from the LAB and store the header: `obj` gets the
    /// object reference. Jumps to `slow` with nothing changed when the LAB
    /// is full or the object belongs in the large object space.
    #[allow(clippy::too_many_arguments)]
    fn emit_bump(
        &self,
        masm: &mut Masm,
        size: AllocSize,
        header_word: u64,
        obj: VReg,
        end: VReg,
        limit: VReg,
        slow: Label,
    ) {
        let tc = regs::TC;
        let eap = masm.assembler().mem(tc, sabi::TC_EAP as i32);
        // Mirrors the runtime, which sends large allocations to the large object space.
        if let AllocSize::Bytes(bytes) = size
            && bytes >= self.info.los_threshold
        {
            onlineasm!(*masm.assembler(); jmp {slow};);
            return;
        }
        if let AllocSize::Words { count, base } = size {
            onlineasm!(*masm.assembler();
                move {end}, {count};
                lshiftq {end}, 3;
                addp {end}, {end}, {base as i64};
                bpaeq {end}, {self.info.los_threshold as i64}, {slow};
            );
        }

        #[cfg(target_arch = "x86_64")]
        let ap = masm.assembler().mem(tc, sabi::TC_AP as i32);
        #[cfg(target_arch = "x86_64")]
        onlineasm!(*masm.assembler(); loadp {obj}, {ap};);
        #[cfg(target_arch = "aarch64")]
        onlineasm!(*masm.assembler(); move {obj}, {regs::AP};);
        match size {
            AllocSize::Bytes(bytes) => {
                onlineasm!(*masm.assembler(); addp {end}, {obj}, {bytes as i64};);
            }
            AllocSize::Words { .. } => {
                onlineasm!(*masm.assembler(); addp {end}, {obj}, {end};);
            }
        }
        onlineasm!(*masm.assembler();
            loadp {limit}, {eap};
            bpa {end}, {limit}, {slow};
        );
        #[cfg(target_arch = "x86_64")]
        onlineasm!(*masm.assembler(); storep {ap}, {end};);
        #[cfg(target_arch = "aarch64")]
        onlineasm!(*masm.assembler(); move {regs::AP}, {end};);
        let header = masm.assembler().mem(obj, 0);
        onlineasm!(*masm.assembler();
            move {end}, {header_word as i64};
            storeq {header}, {end};
            addp {obj}, {obj}, {sabi::OBJECT_HEADER_BYTES as i64};
        );
        self.emit_vo_bit(masm, obj, end, limit);
        self.emit_count_fast_alloc(masm, end, limit);
    }

    #[allow(clippy::too_many_arguments)]
    fn emit_free_list(
        &self,
        masm: &mut Masm,
        bytes: usize,
        header_word: u64,
        obj: VReg,
        end: VReg,
        limit: VReg,
        slow: Label,
    ) {
        let bytes = bytes.next_multiple_of(8);
        let class = (bytes < self.info.los_threshold && bytes <= MAX_WINDOW_CELL_BYTES)
            .then(|| free_list_size_class::<MemoryManager>(bytes, 8))
            .filter(|&(bin, cell)| bin < FREE_LIST_WINDOWS && cell <= MAX_WINDOW_CELL_BYTES);
        let Some((bin, cell)) = class else {
            onlineasm!(*masm.assembler(); jmp {slow};);
            return;
        };
        let (refill, single, install, take) =
            (masm.label(), masm.label(), masm.label(), masm.label());

        let window = sabi::TC_FREE_LISTS + bin * size_of::<FreeListWindow>();
        let mut field = |offset: usize| masm.assembler().mem(regs::TC, (window + offset) as i32);
        let cursor = field(offset_of!(FreeListWindow, cursor));
        let bound = field(offset_of!(FreeListWindow, limit));
        let next = field(offset_of!(FreeListWindow, next));
        let mark_bits = field(offset_of!(FreeListWindow, mark_bits));
        // The header of an interval of free cells.
        let link = masm.assembler().mem(obj, 0);
        let link_end = masm.assembler().mem(obj, 8);
        onlineasm!(*masm.assembler();
            loadp {obj}, {cursor};
            addp {end}, {obj}, {cell as i64};
            loadp {limit}, {bound};
            bpa {end}, {limit}, {refill};
            storep {cursor}, {end};
            jmp {take};
        );

        // Bit 0 of the first word marks a one-cell interval, which has no end word.
        masm.bind(refill);
        onlineasm!(*masm.assembler();
            loadp {obj}, {next};
            btqz {obj}, {slow};
            loadp {end}, {link};
            btpnz {end}, 1, {single};
            storep {next}, {end};
            loadp {end}, {link_end};
            jmp {install};
        );
        masm.bind(single);
        onlineasm!(*masm.assembler();
            subp {end}, {end}, 1;
            storep {next}, {end};
            addp {end}, {obj}, {cell as i64};
        );
        masm.bind(install);
        onlineasm!(*masm.assembler();
            storep {bound}, {end};
            addp {end}, {obj}, {cell as i64};
            storep {cursor}, {end};
        );

        masm.bind(take);
        onlineasm!(*masm.assembler(); move {end}, 0;);
        for offset in (8..cell).step_by(8) {
            let word = masm.assembler().mem(obj, offset as i32);
            onlineasm!(*masm.assembler(); storeq {word}, {end};);
        }
        let header = masm.assembler().mem(obj, 0);
        onlineasm!(*masm.assembler();
            move {end}, {header_word as i64};
            storeq {header}, {end};
            addp {obj}, {obj}, {sabi::OBJECT_HEADER_BYTES as i64};
        );

        // Only this thread allocates in the block, and the collector only runs while it is
        // stopped, so the bits can be set without an atomic.
        let unmarked = masm.label();
        let log_region = MemoryManager::mark_bit_spec().log_bytes_in_region;
        let byte = masm.assembler().mem(limit, 0);
        onlineasm!(*masm.assembler();
            loadp {limit}, {mark_bits};
            btpz {limit}, {unmarked};
            move {end}, {obj};
            urshiftp {end}, {(log_region + 3) as i64};
            addp {limit}, {limit}, {end};
            urshiftp {obj}, {log_region as i64};
            andp {obj}, 7;
            move {end}, 1;
            lshiftp {end}, {obj};
            loadb {obj}, {byte};
            orp {obj}, {end};
            storeb {byte}, {obj};
            // `obj` again: the cell ends at the cursor.
            loadp {obj}, {cursor};
            subp {obj}, {obj}, {(cell - sabi::OBJECT_HEADER_BYTES) as i64};
        );
        masm.bind(unmarked);
        self.emit_vo_bit(masm, obj, end, limit);
        self.emit_count_fast_alloc(masm, end, limit);
    }

    /// Set the valid-object bit of the new object `obj`, which the runtime does in
    /// `post_alloc` for the objects it allocates. Clobbers `t` and `t2`, `obj` survives.
    ///
    /// One bit covers 8 bytes. Only this thread allocates among the 64 bytes that share
    /// the byte, and the collector only runs while it is stopped, so no atomic is needed.
    fn emit_vo_bit(&self, masm: &mut Masm, obj: VReg, t: VReg, t2: VReg) {
        let scratch = masm.assembler().mem(regs::TC, sabi::TC_GC_SCRATCH as i32);
        let byte = masm.assembler().mem(t, 0);
        onlineasm!(*masm.assembler();
            storep {scratch}, {obj};
            move {t}, {obj};
            urshiftp {t}, 6;
        );
        masm.load_import(t2, ImportKey::Runtime(RuntimeSym::VoBitBase));
        onlineasm!(*masm.assembler();
            addp {t}, {t}, {t2};
            urshiftp {obj}, 3;
            andp {obj}, 7;
            move {t2}, 1;
            lshiftp {t2}, {obj};
            loadb {obj}, {byte};
            orp {obj}, {t2};
            storeb {byte}, {obj};
            loadp {obj}, {scratch};
        );
    }

    fn emit_count_fast_alloc(&self, masm: &mut Masm, t: VReg, t2: VReg) {
        if alloc_stats() {
            let counter = masm.assembler().mem(t, 0);
            masm.load_import(t, ImportKey::Runtime(RuntimeSym::FastAllocs));
            onlineasm!(*masm.assembler();
                loadq {t2}, {counter};
                addq {t2}, {t2}, 1;
                storeq {counter}, {t2};
            );
        }
    }

    /// Store `value` into the `count` slots at `at`. Clobbers `at` and
    /// `count`, `value` survives.
    pub fn emit_fill(&self, masm: &mut Masm, at: VReg, count: VReg, value: VReg) {
        let (top, done) = (masm.label(), masm.label());
        let slot = masm.assembler().mem(at, 0);
        masm.bind(top);
        onlineasm!(*masm.assembler();
            btqz {count}, {done};
            storeq {slot}, {value};
            addp {at}, {at}, 8;
            subq {count}, {count}, 1;
            jmp {top};
        );
        masm.bind(done);
    }
}
