//! Lazy edges: how generated code reaches a [`Lazy`](super::Lazy). An indirect edge
//! jumps through the cell's [`target`](super::CellHeader::target) data word, so
//! repatching never rewrites code. A direct edge is a patch-aligned jump to such a
//! thunk, rewritten once by an atomic 4-byte store; a thread that read the old
//! jump still lands at `cell.target`.

use mmtk::util::Address;
use onlineasm::asmkit::Span;
use onlineasm::{Label, PatchHandle, VReg, onlineasm};

use super::super::addr::CodeOffset;
use super::super::import::ImportKey;
use super::super::masm::{Masm, RuntimeExtern};
use super::super::template::{SiteOperand, emit_site_slow_call, tmp};
use super::{CellHeader, CellState};
use crate::runtime::code_memory::code_memory;
use crate::runtime::interp::stack::Ip;
use crate::runtime::sabi::regs;

/// How an edge reaches its cell's target.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(u8)]
pub(crate) enum EdgeKind {
    /// `move SITE_TMP, cell; jmp [SITE_TMP]`: retargeted any number of
    /// times (arithmetic sites, inline caches, side exits).
    Indirect = 0,
    /// A patch-aligned direct jump to a local thunk, resolved once: the jump is rewritten to the
    /// new code when it is reachable.
    Direct = 1,
}

pub(crate) const SITE_TMP: VReg = tmp::T3;

pub(crate) fn emit_indirect_edge(masm: &mut Masm, cell: usize) {
    // The jump reads the cell's first word.
    masm.load_import(SITE_TMP, ImportKey::Cell(cell as u32));
    let slot = masm.assembler().mem(SITE_TMP, 0);
    onlineasm!(*masm.assembler(); jmp {slot};);
}

pub(crate) fn emit_indirect_edge_to(masm: &mut Masm, cell: usize) {
    emit_indirect_edge(masm, cell);
}

/// The direct jump of a [`Direct`](EdgeKind::Direct) edge: patch-aligned, to
/// the edge's `thunk`. Returns the handle that locates the word to rewrite in
/// the finished image ([`UnloadedStub::jump_offset`](super::builder::UnloadedStub::jump_offset)).
pub(crate) fn emit_direct_jump(masm: &mut Masm, thunk: Label) -> PatchHandle {
    masm.align_patchable_jump();
    onlineasm!(*masm.assembler(); #[patch = jump] jmp {thunk};);
    jump
}

/// The span of the image holding a direct edge's jump, kept in its cell.
pub(crate) struct DirectSpan(pub(crate) Span);

/// Where the direct jump of an edge lives: its image's span and the offset
/// of the word to rewrite.
#[derive(Clone, Copy)]
pub(crate) struct DirectSite {
    pub(crate) span: Span,
    pub(crate) at: CodeOffset,
}

/// What to do with a direct jump when its edge gets code.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum DirectPatch {
    /// Store this word at the jump: it now goes straight to the code.
    Patch(u32),
    /// Leave the jump alone: execution keeps going through the thunk, which
    /// reads `cell.target` and is always correct, only slower.
    Thunk(&'static str),
}

/// Decides whether a resolved direct edge's jump is rewritten or stays on its
/// thunk. Only `Full` code is patched: `Specialized` code is later retargeted via
/// `cell.target`. The word must be 4-byte aligned; out of range is not an error.
pub(crate) fn direct_patch_policy(
    state: CellState,
    field_addr: Address,
    target: Address,
) -> DirectPatch {
    if state != CellState::Full {
        return DirectPatch::Thunk("not terminal");
    }
    if !field_addr.is_aligned_to(4) {
        return DirectPatch::Thunk("jump field unaligned");
    }
    match encode_jump(field_addr, target) {
        Some(word) => DirectPatch::Patch(word),
        None => DirectPatch::Thunk("out of range"),
    }
}

#[cfg(target_arch = "aarch64")]
pub(crate) fn encode_jump(field_addr: Address, target: Address) -> Option<u32> {
    const B: u32 = 0x1400_0000;
    let delta = target.as_usize() as i128 - field_addr.as_usize() as i128;
    // imm26 counts instructions: +-2^25 of them, +-128 MB.
    if delta % 4 != 0 || !(-(1i128 << 27)..(1i128 << 27)).contains(&delta) {
        return None;
    }
    Some(B | ((delta >> 2) as u32 & 0x03ff_ffff))
}

#[cfg(not(target_arch = "aarch64"))]
pub(crate) fn encode_jump(field_addr: Address, target: Address) -> Option<u32> {
    let delta = target.as_usize() as i128 - (field_addr.as_usize() as i128 + 4);
    i32::try_from(delta).ok().map(|rel| rel as u32)
}

/// A direct cell resolved to `entry`, with `cell.target` already written. Rewrite
/// the jump when [`direct_patch_policy`] allows; otherwise it keeps its thunk.
pub(crate) fn resolve_direct(header: &CellHeader, to: CellState, entry: Address) {
    if header.kind() != EdgeKind::Direct {
        return;
    }
    let Some(site) = header.direct_site() else {
        return;
    };
    let mut span = site.span;
    let field_addr = Address::from_ptr(span.rx()) + site.at;
    match direct_patch_policy(to, field_addr, entry) {
        DirectPatch::Patch(word) => {
            let patched = code_memory().patch_live_u32(&mut span, site.at.get(), word);
            if let Err(err) = patched {
                log::warn!(
                    target: crate::heap::logging::JIT_LOG_TARGET,
                    "{}: direct jump stays on its thunk: {err}",
                    header.name()
                );
            } else {
                log::info!(
                    target: crate::heap::logging::JIT_LOG_TARGET,
                    "{}: pc={} direct jump {field_addr} -> {entry}",
                    header.name(),
                    header.pc()
                );
            }
        }
        DirectPatch::Thunk(reason) => {
            log::info!(
                target: crate::heap::logging::JIT_LOG_TARGET,
                "{}: pc={} direct jump stays on its thunk ({reason})",
                header.name(),
                header.pc()
            );
        }
    }
}

/// A hit block: stage `ip` and leave through [`capy_lazy_hit`](super::capy_lazy_hit),
/// passing the cell in the second C argument. Terminal: calls and jumps where
/// the hit says.
pub(crate) fn emit_hit_block(masm: &mut Masm, ip: Ip, cell: SiteOperand) {
    masm.load_ip(regs::PC, ip as usize);
    let hit = masm.declare_rust_fn(RuntimeExtern::LazyHit);
    emit_site_slow_call(masm, hit, cell);
}

#[cfg(test)]
mod encode_jump_tests {
    use super::*;

    fn at(addr: usize) -> Address {
        // SAFETY: the address is only compared and encoded, never dereferenced.
        unsafe { Address::from_usize(addr) }
    }

    #[test]
    fn a_jump_within_range_encodes() {
        assert!(encode_jump(at(0x1000_0000), at(0x1000_0100)).is_some());
        assert!(
            encode_jump(at(0x1000_0100), at(0x1000_0000)).is_some(),
            "backwards too"
        );
    }

    #[test]
    fn a_jump_past_the_range_does_not_encode() {
        // Beyond 2 GiB on x86-64 and beyond 128 MiB on aarch64: both reject 4 GiB.
        assert!(encode_jump(at(0x1000_0000), at(0x1000_0000 + (4usize << 30))).is_none());
        assert!(encode_jump(at(0x2_0000_0000), at(0x1000)).is_none());
    }

    #[cfg(target_arch = "aarch64")]
    #[test]
    fn aarch64_jumps_must_be_word_aligned_and_within_128_mib() {
        assert!(encode_jump(at(0x1000_0000), at(0x1000_0002)).is_none());
        assert!(encode_jump(at(0x1000_0000), at(0x1000_0000 + (128 << 20))).is_none());
        assert!(encode_jump(at(0x1000_0000), at(0x1000_0000 + (128 << 20) - 4)).is_some());
    }
}
