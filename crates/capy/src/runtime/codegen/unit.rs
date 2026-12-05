//! Machine code images for JIT: [`CodeUnit`]
use std::sync::atomic::AtomicU32;
use std::sync::atomic::Ordering::{Acquire, Relaxed};

use super::addr::{BytecodePc, CodeOffset};
use super::cache::{self, Partition};
use super::image::LoadedImage;
use super::install::Generation;
use super::jit::registry::{DataRange, InstructionRange, LIVE_UNITS, ResumeTable};
use super::opt::deopt::metadata::DeoptDest;
use super::opt::lir::GuardKind;
use super::opt::regalloc::{DeoptLoc, RematDesc};
use super::stubs::CallIcStub;
use crate::heap::Gc;
use crate::runtime::interp::stack::{Ip, Slot};
use crate::runtime::objectmodel::{CodeBlock, CodeImage};
use crate::runtime::sabi;
use mmtk::util::Address;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) enum Tier {
    Baseline,
    /// Lazy basic block versioning: blocks compiled on first execution,
    /// specialized on what the code has seen.
    Lbbv,
    /// SSA to machine code, with deoptimization.
    Optimizing,
    /// A recorded hot path with side exits.
    Trace,
}

impl Tier {
    pub(crate) fn name(self) -> &'static str {
        match self {
            Tier::Baseline => "baseline",
            Tier::Lbbv => "lbbv",
            Tier::Optimizing => "optimizing",
            Tier::Trace => "trace",
        }
    }

    pub(crate) fn implemented(self) -> bool {
        matches!(self, Tier::Baseline | Tier::Optimizing)
    }
}

/// A machine-code offset and the LIR instruction emitted there, with the IR values of its
/// registers. Kept only under `CAPY_OPT_ANNOTATE`, for `%jit-disassembly`.
#[derive(Clone, Debug)]
pub(crate) struct Annotation {
    pub(crate) offset: usize,
    pub(crate) text: String,
}

pub(crate) struct Listing {
    pub(crate) ranges: Vec<InstructionRange>,
    pub(crate) data: Vec<DataRange>,
    pub(crate) slows_start: usize,
    pub(crate) code_end: usize,
    /// Image offset where the code starts, past the owner word.
    pub(crate) code_start: usize,
    /// LIR/IR comments sorted by machine-code offset; empty unless `CAPY_OPT_ANNOTATE` is set.
    pub(crate) annotations: Vec<Annotation>,
}

/// What a [`CodeImage`] owns natively, dropped when the collector finds the image dead.
#[allow(clippy::large_enum_variant)]
pub(crate) enum PublishedCode {
    Unit(CodeUnit),
    Stub(CallIcStub),
}

/// A deopt point: where the exit's frame values are and the bytecode frames to rebuild.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct DeoptPoint {
    pub(crate) pc: u32,
    /// The bytecode whose check failed, in the innermost frame's code. Equal to
    /// `pc` unless the frame resumes before the guard and re-runs up to it.
    pub(crate) guard_pc: u32,
    /// Where each frame value lives at the exit, in the order of
    /// `Func::frame_values`.
    pub(crate) locs: Vec<DeoptLoc>,
    /// Where each value of `locs` is written in the rebuilt frames, in the
    /// same order.
    pub(crate) targets: Vec<DeoptDest>,
    /// The objects a `DeoptLoc::Materialize` in `locs`.
    pub(crate) remat: Vec<RematDesc>,
    /// The frames to rebuild, outermost first.
    pub(crate) frames: Vec<DeoptFrame>,
    /// Set when the exit resumes at a multiple-value return point.
    pub(crate) returned: Option<ReturnedExit>,
    /// The check that failed. Diagnostics only (`CAPY_JIT_STATS=1`).
    pub(crate) guard: GuardKind,
    /// Set when the exit is inside an inlined body.
    pub(crate) inlined: Option<InlinedSite>,
}

/// Where an inlined exit's guard is
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct InlinedSite {
    pub(crate) call_pc: u32,
    /// The code block containing the guard
    pub(crate) code: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct DeoptFrame {
    pub(crate) pc: u32,
    /// The caller's call base register: the frame starts at caller `fp + 8 * base`.
    /// Zero for the outermost frame.
    pub(crate) base: u32,
}

/// How an exit into a multiple-value entry returns values.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct ReturnedExit {
    pub(crate) base: u32,
    /// The pc of the call's return point in the innermost frame's code block.
    pub(crate) point: u32,
    /// The value count when known at build time. `None` takes it from `AC` and moves the values
    /// from the callee frame (`callee_words` above the optimized fp) down to `r[base + 2..]`.
    pub(crate) count: Option<u32>,
    pub(crate) callee_words: u32,
}

/// A watchpoint assumption: the unit folded `value` as the content of `variable`, so a
/// write invalidates it. The install registers it, and the owner then keeps both alive.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Dependency<'gc> {
    pub(crate) variable: crate::runtime::objectmodel::Value<'gc>,
    pub(crate) value: crate::runtime::objectmodel::Value<'gc>,
}

/// A class descriptor an optimized unit assumed was the class table's current
/// descriptor with the recorded layout.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ClassDependency<'gc> {
    pub(crate) class: crate::runtime::objectmodel::Value<'gc>,
    pub(crate) id: u32,
    pub(crate) stamp: u32,
    pub(crate) kind: super::opt::ir::func::ClassDepKind,
}

/// Generic dependency.
#[derive(Clone, Copy, Debug)]
pub(crate) struct GenericDependency<'gc> {
    pub(crate) generic: crate::runtime::objectmodel::Value<'gc>,
    pub(crate) epoch: u32,
}

pub(crate) struct OptInfo {
    pub(crate) deopt: Vec<DeoptPoint>,
    /// The deepest inlined reconstruction, in words. The prologue checks it
    /// beyond the frame.
    pub(crate) max_deopt_extent: u32,
    /// Words the prologue checks (frame plus `max_deopt_extent`). OSR runs in the baseline
    /// frame, so the runtime checks this room before entering.
    pub(crate) frame_words: u32,
    /// Loop headers with an OSR entry, as (bytecode pc, code offset of its prologue).
    pub(crate) osr: Vec<(BytecodePc, CodeOffset)>,
    /// The reference slot of each `Func::codes` entry.
    pub(crate) code_slots: Vec<u32>,
    pub(crate) invalid: Box<AtomicU32>,
    /// Cold generic flag.
    pub(crate) generic_cold: bool,
    pub(crate) entry_jump: CodeOffset,
    pub(crate) reheal: CodeOffset,
    /// Per Scheme call site, (return address offset, shadow offset), sorted by the first.
    /// Invalidation swaps in the shadow address, which deopts at the return point.
    /// Empty when the unit has no dependency to break.
    pub(crate) lazy_returns: Box<[(u32, u32)]>,
    /// The frames at each frame call's return address, sorted by offset.
    pub(crate) return_sites: Box<[ReturnSite]>,
}

#[derive(Clone, Debug)]
pub(crate) struct ReturnSite {
    /// The return address, as an offset from the image's base.
    pub(crate) offset: u32,
    /// The frames, innermost first; the last is the unit's physical frame, the rest inlined.
    pub(crate) frames: Box<[ReturnFrame]>,
}

/// One bytecode frame of a [`ReturnSite`].
#[derive(Clone, Copy, Debug)]
pub(crate) struct ReturnFrame {
    pub(crate) code_slot: u32,
    pub(crate) pc: u32,
}

impl OptInfo {
    pub(crate) fn frames_at(&self, base: Address, ra: usize) -> Option<&[ReturnFrame]> {
        let offset = u32::try_from(ra.checked_sub(base.as_usize())?).ok()?;
        let index = self
            .return_sites
            .binary_search_by_key(&offset, |site| site.offset)
            .ok()?;
        Some(&self.return_sites[index].frames)
    }

    pub(crate) fn shadow_for(&self, base: Address, ra: usize) -> Option<usize> {
        let offset = u32::try_from(ra.checked_sub(base.as_usize())?).ok()?;
        let index = self
            .lazy_returns
            .binary_search_by_key(&offset, |&(ra, _)| ra)
            .ok()?;
        Some(base.as_usize() + self.lazy_returns[index].1 as usize)
    }

    pub(crate) fn is_shadow(&self, base: Address, ra: usize) -> bool {
        let Some(offset) = ra
            .checked_sub(base.as_usize())
            .and_then(|o| u32::try_from(o).ok())
        else {
            return false;
        };
        self.lazy_returns
            .iter()
            .any(|&(_, shadow)| shadow == offset)
    }
}

pub(crate) struct CodeUnit {
    pub(crate) tier: Tier,
    pub(crate) image: LoadedImage,
    pub(crate) entry: Address,
    /// Bytes of machine code, counted in `LIVE_CODE_BYTES`.
    pub(crate) bytes: usize,
    pub(crate) resume: ResumeTable,
    pub(crate) id: usize,
    pub(crate) constant_pointer: Address,
    /// The install generation that published this unit. A late invalidation
    /// of an older unit must not touch a newer block state.
    pub(crate) generation: Generation,
    pub(crate) listing: Listing,
    /// Tier 2 metadata, `None` for baseline units.
    pub(crate) opt: Option<OptInfo>,
}

impl CodeUnit {
    /// Counts the unit and its code in the live totals until it is dropped.
    pub(crate) fn new(
        tier: Tier,
        image: LoadedImage,
        entry: Address,
        resume: ResumeTable,
        id: usize,
        constant_pointer: Address,
        listing: Listing,
    ) -> Self {
        let bytes = image.code_size();
        let partition = match tier {
            Tier::Baseline => Partition::Baseline,
            Tier::Lbbv | Tier::Optimizing | Tier::Trace => Partition::Optimizing,
        };
        cache::charge(partition, bytes);
        LIVE_UNITS.fetch_add(1, Relaxed);
        Self {
            tier,
            image,
            entry,
            bytes,
            resume,
            id,
            constant_pointer,
            generation: 0,
            listing,
            opt: None,
        }
    }

    /// The unit `code_block` runs, if compiled. The block keeps it alive.
    pub(crate) fn of<'gc>(code_block: &CodeBlock<'gc>) -> Option<&'gc CodeUnit> {
        code_block.machine.load(Acquire)?.as_gc_ref().unit()
    }

    pub(crate) fn of_image<'gc>(owner: Gc<'gc, CodeImage<'gc>>) -> Option<&'gc CodeUnit> {
        owner.as_gc_ref().unit()
    }

    pub(crate) fn cells(&self) -> &super::lazy::CellArena {
        self.resume.cells()
    }
}

impl Drop for CodeUnit {
    fn drop(&mut self) {
        log::info!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            "release #{} ({} bytes, {} stubs)",
            self.id,
            self.bytes,
            self.cells().extra_count()
        );

        crate::runtime::profile::maps::remove_jit(self.image.base().as_usize() as u64);
        for extra in self.cells().take_extra() {
            cache::release(Partition::Lazy, extra.bytes);
        }
        let partition = match self.tier {
            Tier::Baseline => Partition::Baseline,
            Tier::Lbbv | Tier::Optimizing | Tier::Trace => Partition::Optimizing,
        };
        cache::release(partition, self.bytes);
        LIVE_UNITS.fetch_sub(1, Relaxed);
    }
}

/// The owner slot of the compiled code containing `ra`, found through `toplink`.
/// # Safety
/// `ra` is a return address in compiled code.
pub(crate) unsafe fn owner_cell<'gc>(ra: Ip) -> Slot<'gc> {
    // SAFETY: the caller guarantees `ra` is in compiled code, whose image starts with the slot.
    unsafe {
        let toplink_at = ra.offset(sabi::COMPACT_RETURN_ADDRESS_TOPLINK_DISP);
        let chunk = toplink_at.sub(sabi::entry_offset(ra));
        *(chunk as *const Slot)
    }
}
