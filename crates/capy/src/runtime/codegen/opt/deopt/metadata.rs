//! Deopt metadata, and the save area `deopt_common` builds on the native stack
//! (8-byte words, word 0 at sp; `G` = `gprs.len()`; temporaries are unread):
//!
//! | 0: SFP | 1+i: GPR i | 1+G: SAVE_TEMPS | 1+G+SAVE_TEMPS+j: FPR j (f64 bits) |

use std::sync::OnceLock;

use crate::runtime::codegen::opt::emit;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::Func;
use crate::runtime::codegen::opt::regalloc::{Loc, PhysReg, RegFile, slot_word};

/// Words `deopt_common` reserves between the GPRs and the FPRs.
pub(crate) const SAVE_TEMPS: usize = 8;

/// Where a value of a deopt exit is written when the frame is rebuilt.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DeoptDest {
    Closure {
        frame: u32,
    },
    Register {
        frame: u32,
        reg: u32,
    },
    /// The rest vector of a variadic procedure: its elements go to the rest
    /// area `r[base..]` of frame `frame`.
    RestArea {
        frame: u32,
        base: u32,
    },
    /// Extra argument `index` of a scalar-mode variadic procedure: it goes to
    /// `r[base + index]` of frame `frame` when `index` is below the count in
    /// register `cnt`.
    RestScalar {
        frame: u32,
        base: u32,
        index: u32,
        cnt: u32,
    },
    /// The vector of the extras from index `from` on: element `i` goes to
    /// `r[base + from + i]` of frame `frame`.
    RestTail {
        frame: u32,
        base: u32,
        from: u32,
        cnt: u32,
    },
    /// The object of the pending store that the next value completes.
    StoreObject,
    /// The value of a pending store into word `word` of the last `StoreObject`.
    StoreWord {
        word: u32,
    },
}

/// Destinations of the values of `frame`, in [`Func::frame_values`] order:
/// innermost frame first, closure before registers. Frame 0 is the outermost.
pub(crate) fn deopt_dests(func: &Func<'_>, frame: FrameState) -> Vec<DeoptDest> {
    let mut chain = Vec::new();
    let mut cur = Some(frame);
    while let Some(fs) = cur {
        chain.push(fs);
        cur = func.frames[fs].parent;
    }
    let count = chain.len() as u32;
    let mut dests = Vec::new();
    for (depth, &fs) in chain.iter().enumerate() {
        let index = count - 1 - depth as u32;
        let data = &func.frames[fs];
        dests.push(DeoptDest::Closure { frame: index });
        // A case-lambda frame's rest area is that clause's; the frame's pc
        // names it.
        let rest = data.rest;
        dests.extend(data.registers.iter().map(|&(reg, _)| match rest {
            Some(rest) => match rest.scalars {
                None if rest.reg == reg => DeoptDest::RestArea {
                    frame: index,
                    base: rest.base,
                },
                Some(n) if reg >= rest.reg && reg < rest.reg + n => DeoptDest::RestScalar {
                    frame: index,
                    base: rest.base,
                    index: reg - rest.reg,
                    cnt: rest.cnt,
                },
                Some(n) if reg == rest.reg + n => DeoptDest::RestTail {
                    frame: index,
                    base: rest.base,
                    from: n,
                    cnt: rest.cnt,
                },
                _ => DeoptDest::Register { frame: index, reg },
            },
            None => DeoptDest::Register { frame: index, reg },
        }));
    }
    for store in &func.frames[frame].stores {
        dests.extend([
            DeoptDest::StoreObject,
            DeoptDest::StoreWord { word: store.word },
        ]);
    }
    dests
}

pub(crate) fn regfile() -> &'static RegFile {
    static REGS: OnceLock<RegFile> = OnceLock::new();
    REGS.get_or_init(|| emit::register_file().0)
}

/// A read-only view of the save area that `deopt_common` built.
#[derive(Clone, Copy)]
pub(crate) struct SaveArea {
    words: *const u64,
}

impl SaveArea {
    /// # Safety
    /// `words` is the save area of a live `deopt_common` call, laid out as above.
    pub(crate) unsafe fn new(words: *const u64) -> Self {
        Self { words }
    }

    fn word(self, index: usize) -> u64 {
        // SAFETY: the layout keeps every index in the save area.
        unsafe { *self.words.add(index) }
    }

    pub(crate) fn sfp(self) -> u64 {
        self.word(0)
    }

    pub(crate) fn gpr(self, reg: PhysReg) -> Option<u64> {
        let regs = regfile();
        let index = regs.gprs.iter().position(|&r| r == reg)?;
        Some(self.word(1 + index))
    }

    pub(crate) fn fpr(self, reg: PhysReg) -> Option<u64> {
        let regs = regfile();
        let index = regs.fprs.iter().position(|&r| r == reg)?;
        Some(self.word(1 + regs.gprs.len() + SAVE_TEMPS + index))
    }
}

/// Which register file a [`Loc::Reg`] names, for a raw read.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum DeoptRegClass {
    Gpr,
    Fpr,
}

/// The raw word of `loc`; spill slot `s` is word `frame_size + s` of `fp`.
/// # Safety
/// `fp` is the optimized frame, and `save` the save area of its exit.
pub(crate) unsafe fn raw_at(
    loc: Loc,
    class: DeoptRegClass,
    save: SaveArea,
    fp: *const u64,
    frame_size: usize,
) -> Option<u64> {
    match loc {
        Loc::Reg(reg) => match class {
            DeoptRegClass::Gpr => save.gpr(reg),
            DeoptRegClass::Fpr => save.fpr(reg),
        },
        // SAFETY: a spill or home slot is inside the optimized frame.
        Loc::Slot(slot) => Some(unsafe { *fp.add(slot_word(slot, frame_size as u32) as usize) }),
    }
}
