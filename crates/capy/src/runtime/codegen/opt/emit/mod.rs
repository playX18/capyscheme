//! LIR to machine code for Tier 2.
//! A [`LirFunc`] with its [`Allocation`] to one onlineasm image. Frame: `fp[0]`
//! return address, `fp[1]` closure, register `r` at `fp[r]`, spill slot `s` at
//! `fp[frame_size + s]` (or a parameter's own word, a home slot). Callee frames
//! start at `fp[frame_words]`. Constants load through the owner import.

#[cfg(target_arch = "aarch64")]
mod aarch64;
mod slots;
#[cfg(target_arch = "x86_64")]
mod x64;
#[cfg(target_arch = "aarch64")]
use aarch64 as arch;
#[cfg(target_arch = "x86_64")]
use x64 as arch;

use crate::runtime::codegen::opt::HashMap;

use cranelift_entity::EntityRef;

use super::ir::inst::{BitOp, ShiftKind};

use onlineasm::{Label, VReg as MReg, onlineasm};

use crate::heap::object::builtin_class_ids;
use crate::runtime::codegen::gc::alloc::AllocSize;
use crate::runtime::codegen::gc::{GcCodegen, header_word};
use crate::runtime::codegen::import::{ImportKey, RuntimeSym, Section};
use crate::runtime::codegen::jit::entry::emit_enter_callee;
use crate::runtime::codegen::masm::{
    HeaderTarget, Livemask, Masm, RuntimeExtern, TOPLINK_TO_IMAGE_START, ValuesError,
};
use crate::runtime::codegen::operation::{
    ERROR_REG, OpArg, OpContinue, OpResult, OpTarget, OperationCall, emit_operation_call,
};
use crate::runtime::codegen::reloc::Reloc;
use crate::runtime::codegen::stubs;
use crate::runtime::codegen::template::tmp;
use crate::runtime::sabi;
use crate::runtime::sabi::regs::{self, AC, CP, RV, SFP, TC};

use super::deopt::exits::stress_deopt_due;
use super::deopt::metadata::SAVE_TEMPS;
use super::ir::frame_state::FrameState;
use super::ir::func::{CaseClause, RestInfo};
use super::ir::inst::{Cmp, Constant, HelperRef, PrimRef, ReturnValues, SwitchDensity};
use super::ir::types::{ClassRef, CodeRef};
use super::lir::{
    AllocLayout, CallTarget, DeoptExit, FloatOp, IntOp, LBlock, LEdge, LirFunc, LirInst, LirTerm,
    NumberStoreKind, RegClass, ReturnedKind, Role, SafePoint, Test, VReg, VRepr, WideShiftOp,
};
use super::regalloc::{Allocation, Loc, Move, PhysReg, RegFile, Scratch};

/// Runtime helpers by [`HelperRef`] index, in [`Helper`] order. Each returns
/// `(value, status)`; a nonzero status deopts.
const HELPERS: &[RuntimeExtern] = &[
    RuntimeExtern::OptRuntimeProc,
    RuntimeExtern::OptSwitchSymbol,
    RuntimeExtern::OptGetSlot,
    RuntimeExtern::OptPutSlot,
    RuntimeExtern::OptCollectRest,
    RuntimeExtern::OptRestList,
    RuntimeExtern::OptVariableSet,
    RuntimeExtern::OptArith,
    RuntimeExtern::OptLength,
    RuntimeExtern::OptReduceRational128,
    RuntimeExtern::OptGenericSlotGet,
    RuntimeExtern::OptGenericSlotPut,
    RuntimeExtern::OptGenericMethod,
    RuntimeExtern::OptStringSet,
    RuntimeExtern::OptValuesRest,
    RuntimeExtern::OptListRef,
    RuntimeExtern::OptListHead,
    RuntimeExtern::OptStringEq,
    RuntimeExtern::OptStringAppend,
    RuntimeExtern::OptSubstring,
    RuntimeExtern::OptListToVector,
    RuntimeExtern::OptVectorToList,
    RuntimeExtern::OptCharWhitespace,
];

/// `(loop, switch)` alignment bytes from `CAPY_OPT_ALIGN`: comma-separated
/// `loopNN`/`switchNN`; counts below 4 are ignored, empty disables.
fn block_alignment() -> (u32, u32) {
    let mut loop_align = 0;
    let mut switch_align = 0;
    let Some(raw) = crate::utils::flags::opt_align() else {
        return (loop_align, switch_align);
    };
    for entry in raw
        .split(',')
        .map(str::trim)
        .filter(|entry| !entry.is_empty())
    {
        let split = entry
            .find(|c: char| !c.is_ascii_alphabetic())
            .unwrap_or(entry.len());
        let (kind, amount) = entry.split_at(split);
        let Ok(amount) = amount.trim().parse::<u32>() else {
            continue;
        };
        match kind.trim() {
            "loop" => loop_align = amount,
            "switch" => switch_align = amount,
            _ => {}
        }
    }
    (loop_align, switch_align)
}

pub(crate) struct Input<'a> {
    pub(crate) func: &'a LirFunc,
    pub(crate) alloc: &'a Allocation,
    pub(crate) regs: &'a RegFile,
    pub(crate) scratch: Scratch,
    /// The bytecode register of each entry parameter, in parameter order. A
    /// selector parameter, when there is one, follows them.
    pub(crate) entry_regs: &'a [u32],
    pub(crate) frame_size: u32,
    pub(crate) argc: u32,
    /// Words the prologue checks beyond the frame: the deepest deopt
    /// reconstruction.
    pub(crate) deopt_extent: u32,
    /// The baseline entry, which takes over on an arity or overflow mismatch.
    pub(crate) baseline_entry: usize,
    /// The address of the unit's invalid word.
    pub(crate) invalid_word: usize,
    /// The address of constant `index` of the root's non-moving buffer.
    pub(crate) constant_slot: &'a dyn Fn(u32) -> usize,
    /// The number of constant-table slots: `Constant::Table` and the code
    /// slots name reference slots `1..=constants`.
    pub(crate) constants: u32,
    /// The table slot of each code block's `CodeBlock` pointer, by
    /// [`CodeRef`] index. `Test::Code` and `AllocLayout::Closure` read it.
    pub(crate) code_slots: &'a [u32],
    /// OSR selector values; each gets a prologue setting the entry's selector
    /// parameter. Empty means no selector parameter.
    pub(crate) osr: &'a [u32],
    /// The variadic entry, if the procedure takes a rest argument.
    pub(crate) rest: Option<RestInfo>,
    /// The clauses of a multi-entry `case-lambda`, in table order.
    pub(crate) case_clauses: &'a [CaseClause],
    /// The shared rest-vector pseudo register of a case-lambda's variadic
    /// clauses.
    pub(crate) rest_reg: Option<u32>,
    /// Whether the entry block ends with a selector parameter (OSR or a
    /// case-lambda clause dispatch).
    pub(crate) has_selector: bool,
    /// Record a label before each LIR instruction, so the unit can annotate
    /// its machine code with LIR/IR text (`CAPY_OPT_ANNOTATE`).
    pub(crate) annotate: bool,
}

/// The emitted image, not yet linked. The assembler stays with the caller
/// (see [`emit`]) so it can be reused for the next compilation.
pub(crate) struct Emitted {
    pub(crate) entry: Label,
    /// The prologue of each OSR entry, as its selector value and label.
    pub(crate) osr: Vec<(u32, Label)>,
    /// The owner word at the image's start, which the owner patches at publish
    /// (the stack walker reads it through the return points' toplink).
    pub(crate) owner: Label,
    /// Words in the frame: bytecode frame plus spill slots.
    pub(crate) frame_words: u32,
    /// Patches the installer applies after load: AArch64 label addresses,
    /// and on both targets the words of dense switch tables.
    pub(crate) relocs: Vec<Reloc>,
    /// The optimizer's own data islands: the start label and byte length of
    /// each dense switch table. The registry prints them as words, never
    /// as instructions.
    pub(crate) data: Vec<(Label, usize)>,
    /// A label before each LIR instruction with its global index, in block order.
    pub(crate) annotations: Vec<(Label, u32)>,
    /// Where the code of a frame state starts, and `None` where the code that
    /// follows no longer belongs to one, for native debuggers.
    pub(crate) positions: Vec<(Label, Option<FrameState>)>,
    /// Each frame call's return address and its shadow return address.
    pub(crate) lazy_returns: Vec<(Label, Label)>,
    /// Each return address of a frame call, shadow ones included, with the
    /// state of the frames suspended there, for backtraces.
    pub(crate) return_sites: Vec<(Label, FrameState)>,
}

/// The register file of this host, for the allocator.
pub(crate) fn register_file() -> (RegFile, Scratch) {
    arch::reg_file()
}

/// Emits `input` as one image into `masm`
pub(crate) fn emit(masm: &mut Masm, input: Input<'_>) -> Result<Emitted, String> {
    masm.set_near_imports(true);
    let result = emit_image(masm, input);
    masm.set_near_imports(false);
    result
}

fn emit_image(masm: &mut Masm, input: Input<'_>) -> Result<Emitted, String> {
    let mut emitter = Emitter::new(input, masm);
    emitter.prologue()?;
    emitter.blocks()?;
    if crate::utils::flags::jit_gdb() || crate::runtime::codegen::recorder::on() {
        let label = emitter.masm.label();
        emitter.masm.bind(label);
        emitter.positions.push((label, None));
    }
    emitter.deferred()?;
    emitter.deopt_common()?;
    let frame_words = emitter.frame_words;
    let relocs = std::mem::take(&mut emitter.relocs);
    let data = std::mem::take(&mut emitter.data);
    let osr = std::mem::take(&mut emitter.osr);
    let annotations = std::mem::take(&mut emitter.annotations);
    let lazy_returns = std::mem::take(&mut emitter.lazy_returns);
    let return_sites = std::mem::take(&mut emitter.return_sites);
    let positions = std::mem::take(&mut emitter.positions);
    let entry = emitter.entry;
    let owner = emitter.owner;
    Ok(Emitted {
        entry,
        osr,
        owner,
        frame_words,
        relocs,
        data,
        annotations,
        positions,
        lazy_returns,
        return_sites,
    })
}

/// The byte size of a deferred allocation.
#[derive(Clone, Copy, Debug)]
enum AllocDeferred {
    /// A compile-time byte count.
    Bytes(usize),
    /// `base + 8 * count`, with `count` in a register that survives both
    /// allocation paths.
    Words { count: MReg, base: usize },
}

#[derive(Clone, Debug)]
enum SlowSaves {
    /// Every `slow_clobbers` register.
    All,
    Live {
        gprs: Vec<MReg>,
        fprs: Vec<MReg>,
    },
}

/// How [`Deferred::BoxBigInt`] reads its word: the sign-magnitude of a
/// signed i64, or the magnitude of a value whose sign is known.
#[derive(Clone, Copy, PartialEq, Eq)]
enum LimbMask {
    /// A signed i64: the sign is its top bit.
    Sign,
    /// A non-negative value whose magnitude is the word.
    Zero,
    /// A negative value whose magnitude is the word negated (`2^64 - w`).
    Ones,
}

enum Deferred {
    /// A deopt exit: `move SITE_TMP, id; jmp deopt_common`.
    Exit { exit: DeoptExit, label: Label },
    /// Multiple-value return of a forwarded return point (count in `AC`, callee
    /// frame at `SFP`): pops it, keeps the count and deopts to the entry.
    Returned {
        exit: DeoptExit,
        label: Label,
        /// The callee frame's offset from this frame's fp, in bytes.
        callee: i32,
    },

    Taken {
        label: Label,
        join: Label,
        wrong: Label,
        count: u32,
        rest: bool,
    },
    /// The shadow return point: the site's return header copy then the `Returned`
    /// exit. Lazy deopt writes its address over a frame's return address.
    LazyReturn {
        exit: DeoptExit,
        shadow: Label,
        target: HeaderTarget,
        livemask: Livemask,
        callee: i32,
    },
    /// The allocation slow path. It returns to `join`.
    Alloc {
        slow: Label,
        join: Label,
        obj: MReg,
        size: AllocDeferred,
        header: u64,
        saves: SlowSaves,
    },
    /// `Box(Repr::Int64)` out of the fixnum range: allocate a one-limb `BIGINT`.
    BoxBigInt {
        wide: Label,
        done: Label,
        obj: MReg,
        /// The destination's spill slot, when it is spilled.
        slot: Option<u32>,
        /// Where the overflowing i64 lives on entry to the block.
        src: BoxSrc,
        /// How the word becomes the sign and magnitude.
        mask: LimbMask,
        bytes: usize,
        header: u64,
        saves: SlowSaves,
    },
    /// Two-limb `Box(Repr::Int128)`: allocate a `BIGINT`, saving both limbs on the
    /// native stack across the non-collecting slow path.
    BoxInt128Two {
        wide: Label,
        done: Label,
        obj: MReg,
        slot: Option<u32>,
        lo: BoxSrc,
        hi: BoxSrc,
        bytes: usize,
        header: u64,
        saves: SlowSaves,
    },
    /// The barrier slow path, logging `obj`. `preserve` names temporaries live
    /// after the barrier that the call would clobber.
    Barrier {
        slow: Label,
        join: Label,
        obj: MReg,
        preserve: &'static [MReg],
    },
    /// The yieldpoint poll. Its frame's return address is `ra`, whose header
    /// carries the livemask.
    Poll {
        slow: Label,
        join: Label,
        ra: Label,
        livemask: Livemask,
        /// The GPRs the poll keeps across the yield, with their frame slots.
        /// The slow path stores them before the call and reloads them after.
        saves: Vec<(MReg, u32)>,
        /// The lazy deopt exit, taken after the yield when the unit has been
        /// invalidated meanwhile.
        lazy: Option<Label>,
    },
    /// A dense switch jump table: one 8-byte target address per key, from
    /// `min` up. Link patches each word with its block's loaded address.
    SwitchTable { label: Label, targets: Vec<Label> },
}

/// Where the overflowing i64 of an out-of-line `Box(Repr::Int64)` lives when
/// the fixnum range check fails.
#[derive(Clone, Copy)]
enum BoxSrc {
    /// A pool register with the raw value.
    Reg(MReg),
    /// A spill slot holding the raw value.
    Slot(u32),
}

/// A physical location, as a move endpoint.
#[derive(Clone, Copy, PartialEq, Eq)]
enum End {
    G(MReg),
    F(MReg),
    M(u32),
}

/// Where an instruction writes a result.
#[derive(Clone, Copy)]
struct Target {
    reg: MReg,
    /// The slot to store `reg` into afterwards, if the value is spilled.
    slot: Option<u32>,
    class: RegClass,
}

/// A value produced only to feed the block's branch, folded into the branch
/// itself. The position is where the producing instruction reads its operands.
#[derive(Clone, Copy)]
enum Fused {
    /// `cmp lhs, rhs`, then a conditional branch.
    Cmp(Cmp, VReg, VReg, u32),
    /// `test src`, then a conditional branch.
    Test(Test, VReg, u32),
}

/// The right operand of a binary instruction.
#[derive(Clone, Copy)]
enum Rhs {
    Reg(MReg),
    Imm(i64),
}

struct Emitter<'a> {
    func: &'a LirFunc,
    alloc: &'a Allocation,
    regs: &'a RegFile,
    scratch: Scratch,
    entry_regs: &'a [u32],
    frame_size: u32,
    argc: u32,
    deopt_extent: u32,
    baseline_entry: usize,
    invalid_word: usize,
    constant_slot: &'a dyn Fn(u32) -> usize,

    masm: &'a mut Masm,
    gc: GcCodegen,
    frame_words: u32,
    entry: Label,
    owner: Label,
    deopt_common: Label,
    blocks: HashMap<LBlock, Label>,
    exits: HashMap<u32, Label>,
    deferred: Vec<Deferred>,
    relocs: Vec<Reloc>,
    constants: u32,
    /// Dense switch tables: `(start label, byte length)`.
    data: Vec<(Label, usize)>,
    code_slots: &'a [u32],
    g: u32,
    /// The guards emitted so far, which `CAPY_OPT_STRESS_DEOPT` counts.
    guards: u64,
    /// The block emitted after the current one, so a jump to it falls through.
    next_block: Option<LBlock>,
    /// A compare or tag test folded into the block's branch.
    fused: Option<Fused>,
    /// How many operands name each register, to find single-use flags.
    use_counts: HashMap<VReg, u32>,
    /// Raw integer constants that every user encodes as an immediate.
    immediates: HashMap<VReg, i64>,
    /// The spilled vreg that `T0` still holds after the previous instruction,
    /// if that instruction left it there. It becomes [`t0_holds`](Self::t0_holds)
    /// for the next instruction when nothing is emitted in between.
    t0_pending: Option<VReg>,
    /// The spilled vreg that `T0` holds on entry to the current instruction,
    /// so its reload can be skipped. See [`Emitter::read_held`].
    t0_holds: Option<VReg>,
    /// The selector value and prologue label of each OSR entry.
    osr: Vec<(u32, Label)>,
    /// Whether the entry block ends with a selector parameter.
    has_selector: bool,
    /// The variadic entry: the glue accepts any argument count of at least
    /// `required`, and collects the extras into the rest vector first.
    rest: Option<RestInfo>,
    /// The clauses of a multi-entry `case-lambda`, in table order.
    case_clauses: &'a [CaseClause],
    /// The shared rest-vector pseudo register of a case-lambda's variadic
    /// clauses.
    rest_reg: Option<u32>,
    /// Whether to bind a label before each LIR instruction for listing
    /// annotations.
    annotate: bool,
    /// A label bound before each LIR instruction, with its global index.
    positions: Vec<(Label, Option<FrameState>)>,
    annotations: Vec<(Label, u32)>,
    /// Each frame call's return address and its shadow return address.
    lazy_returns: Vec<(Label, Label)>,
    /// See [`Emitted::return_sites`].
    return_sites: Vec<(Label, FrameState)>,
}

const T0: MReg = tmp::T0;
const T1: MReg = tmp::T1;
const T2: MReg = tmp::T2;
const T3: MReg = tmp::T3;

impl<'a> Emitter<'a> {
    fn new(input: Input<'a>, masm: &'a mut Masm) -> Self {
        let frame_words = input.frame_size + input.alloc.spill_slots;
        masm.reset();
        // The image starts with the owner word, as baseline images do, so return
        // points' toplinks reach it.
        let owner = masm.import_inline(ImportKey::Owner);
        let entry = masm.label();
        let deopt_common = masm.label();
        let osr = input
            .osr
            .iter()
            .map(|&selector| (selector, masm.label()))
            .collect();
        Self {
            func: input.func,
            alloc: input.alloc,
            regs: input.regs,
            scratch: input.scratch,
            entry_regs: input.entry_regs,
            frame_size: input.frame_size,
            argc: input.argc,
            deopt_extent: input.deopt_extent,
            baseline_entry: input.baseline_entry,
            invalid_word: input.invalid_word,
            constant_slot: input.constant_slot,
            masm,
            gc: GcCodegen::new(),
            frame_words,
            entry,
            owner,
            deopt_common,
            blocks: HashMap::default(),
            exits: HashMap::default(),
            deferred: Vec::new(),
            relocs: Vec::new(),
            constants: input.constants,
            data: Vec::new(),
            code_slots: input.code_slots,
            g: 0,
            guards: 0,
            next_block: None,
            fused: None,
            use_counts: HashMap::default(),
            immediates: HashMap::default(),
            t0_pending: None,
            t0_holds: None,
            osr,
            has_selector: input.has_selector,
            rest: input.rest,
            case_clauses: input.case_clauses,
            rest_reg: input.rest_reg,
            annotate: input.annotate,
            annotations: Vec::new(),
            positions: Vec::new(),
            lazy_returns: Vec::new(),
            return_sites: Vec::new(),
        }
    }

    /// Binds a label tied to LIR instruction `g`, when annotating.
    fn mark(&mut self) {
        if self.annotate {
            let label = self.masm.label();
            self.masm.bind(label);
            self.annotations.push((label, self.g));
        }
    }

    /// Note that the code from here on belongs to `frame`, for native
    /// debuggers.
    fn position(&mut self, frame: Option<FrameState>) {
        if let Some(frame) = frame
            && (crate::utils::flags::jit_gdb() || crate::runtime::codegen::recorder::on())
        {
            let label = self.masm.label();
            self.masm.bind(label);
            self.positions.push((label, Some(frame)));
        }
    }

    fn asm(&mut self) -> &mut onlineasm::Assembler {
        self.masm.assembler()
    }

    fn use_pos(&self) -> u32 {
        super::regalloc::pos::early(self.g)
    }

    fn def_pos(&self) -> u32 {
        super::regalloc::pos::late(self.g)
    }

    fn gpr_of(&self, p: PhysReg) -> Result<MReg, String> {
        if p == self.scratch.gpr {
            return Ok(T2);
        }
        arch::vreg(p).ok_or_else(|| format!("{p} has no onlineasm name"))
    }

    fn fpr_of(&self, p: PhysReg) -> Result<MReg, String> {
        arch::vreg(p).ok_or_else(|| format!("{p} has no onlineasm name"))
    }

    /// The temporary for a spilled FPR operand or result.
    fn fpr_temp(&self) -> MReg {
        arch::FPR_TEMP
    }

    /// `dst = &target`, one `adr`: labels are within its 1 MiB reach. A larger
    /// function fails at `finish` and stays in baseline.
    fn label_addr(&mut self, dst: MReg, target: Label) {
        self.masm.assembler().label_address_near(dst, target);
    }

    /// Loads constant-table slot `slot` into `dst`. The table lives in the code
    /// image reached through the owner word, so GC updates to it are seen.
    fn load_constant(&mut self, dst: MReg, tmp: MReg, slot: u32) -> Result<(), String> {
        if slot == 0 || slot > self.constants {
            return Err(format!("constant table slot {slot} is missing"));
        }
        self.masm.load_import(tmp, ImportKey::Owner);
        let offset = crate::runtime::objectmodel::CodeImage::ref_offset(slot as usize);
        let at = self.masm.assembler().mem(tmp, offset as i32);
        onlineasm!(*self.asm(); loadq {dst}, {at};);
        Ok(())
    }

    /// `dst = bits` from a shared PC-relative constant island.
    fn const_pool_load(&mut self, dst: MReg, bits: u64) {
        let label = self.masm.embed_u64(bits);
        self.data.push((label, 8));
        let at = self.masm.assembler().mem_label(label);
        onlineasm!(*self.asm(); loadq {dst}, {at};);
    }

    fn code_slot(&self, code: CodeRef) -> Result<u32, String> {
        self.code_slots
            .get(code.index())
            .copied()
            .ok_or_else(|| format!("{code} has no code-block slot in the constant table"))
    }

    fn slot_disp(&self, slot: u32) -> i32 {
        (8 * super::regalloc::slot_word(slot, self.frame_size)) as i32
    }

    /// Whether `slot` is the home of the entry parameter that arrives in
    /// frame word `word`: the entry load of that parameter is then a no-op.
    fn is_home_of(slot: u32, word: u32) -> bool {
        super::regalloc::home_word(slot) == Some(word)
    }

    fn slot_mem(&mut self, slot: u32) -> onlineasm::Mem {
        let disp = self.slot_disp(slot);
        self.masm.assembler().mem(SFP, disp)
    }

    fn loc(&self, v: VReg, pos: u32) -> Result<Loc, String> {
        self.alloc
            .loc_at(v, pos)
            .ok_or_else(|| format!("{v} has no location at {pos}"))
    }

    /// The register a use reads: its own register, or `tmp` loaded from its
    /// slot.
    fn read(&mut self, v: VReg, tmp: MReg) -> Result<MReg, String> {
        let class = self.func.class(v);
        match self.loc(v, self.use_pos())? {
            Loc::Reg(p) => match class {
                RegClass::Gpr => self.gpr_of(p),
                RegClass::Fpr => self.fpr_of(p),
            },
            Loc::Slot(s) => {
                let mem = self.slot_mem(s);
                match class {
                    RegClass::Gpr => onlineasm!(*self.asm(); loadq {tmp}, {mem};),
                    RegClass::Fpr => onlineasm!(*self.asm(); loadd {tmp}, {mem};),
                }
                Ok(tmp)
            }
        }
    }

    fn read_held(&mut self, v: VReg, tmp: MReg) -> Result<MReg, String> {
        if tmp == T0
            && self.t0_holds == Some(v)
            && matches!(self.loc(v, self.use_pos())?, Loc::Slot(_))
        {
            return Ok(T0);
        }
        self.read(v, tmp)
    }

    fn set_cp_from_closure_arg(&mut self, args: &[VReg], callee_frame: i32) -> Result<(), String> {
        let Some(&callee) = args.first() else {
            return Ok(());
        };
        let cp = self.gpr_of(arch::CP)?;
        if let Loc::Slot(s) = self.loc(callee, self.use_pos())?
            && super::regalloc::home_word(s).is_some()
        {
            let mem = self.masm.assembler().mem(SFP, callee_frame + 8);
            onlineasm!(*self.asm(); loadq {cp}, {mem};);
            return Ok(());
        }
        let from = self.read(callee, cp)?;
        if from != cp {
            self.mov(cp, from);
        }
        Ok(())
    }

    /// The register a result is written to; [`Emitter::commit`] stores a
    /// temporary to its slot.
    fn write(&mut self, v: VReg) -> Result<Target, String> {
        let class = self.func.class(v);
        let temp = match class {
            RegClass::Gpr => T2,
            RegClass::Fpr => self.fpr_temp(),
        };
        match self.loc(v, self.def_pos())? {
            Loc::Reg(p) => {
                let reg = match class {
                    RegClass::Gpr => self.gpr_of(p)?,
                    RegClass::Fpr => self.fpr_of(p)?,
                };
                Ok(Target {
                    reg,
                    slot: None,
                    class,
                })
            }
            Loc::Slot(s) => Ok(Target {
                reg: temp,
                slot: Some(s),
                class,
            }),
        }
    }

    fn commit(&mut self, t: Target) {
        if let Some(s) = t.slot {
            let mem = self.slot_mem(s);
            match t.class {
                RegClass::Gpr => onlineasm!(*self.asm(); storeq {mem}, {t.reg};),
                RegClass::Fpr => onlineasm!(*self.asm(); stored {mem}, {t.reg};),
            }
        }
    }

    fn block_label(&mut self, b: LBlock) -> Label {
        if let Some(&label) = self.blocks.get(&b) {
            return label;
        }
        let label = self.masm.label();
        self.blocks.insert(b, label);
        label
    }

    /// Boxes `T1:T0` into `dst` as a fixnum or a one- or two-limb `BIGINT`. The
    /// allocations are deferred LAB bumps whose slow path does not collect.
    fn box_int128_t0_t1(&mut self, dst: VReg) -> Result<(), String> {
        let t = self.write(dst)?;
        let wide_check = self.masm.label();
        let one = self.masm.label();
        let positive = self.masm.label();
        let negative = self.masm.label();
        let two = self.masm.label();
        let done = self.masm.label();
        onlineasm!(*self.asm();
            sxi2q {T3}, {T0};
            bqneq {T3}, {T0}, {wide_check};
            rshiftq {T3}, 63;
            bqneq {T3}, {T1}, {wide_check};
        );
        self.masm.box_int32(t.reg, T0);
        self.commit(t);
        onlineasm!(*self.asm(); jmp {done};);
        self.masm.bind(wide_check);
        // One limb suffices when the high limb is zero or all ones with a nonzero low
        // limb, so the two-limb object always has a nonzero high limb.
        onlineasm!(*self.asm();
            move {T3}, {T0};
            rshiftq {T3}, 63;
            bqeq {T3}, {T1}, {one};
            bqeq {T1}, 0, {positive};
            bqneq {T1}, {-1i64}, {two};
            bqeq {T0}, 0, {two};
            jmp {negative};
        );
        let saves = self.slow_saves(dst, &[])?;
        for (wide, mask) in [
            (one, LimbMask::Sign),
            (positive, LimbMask::Zero),
            (negative, LimbMask::Ones),
        ] {
            self.deferred.push(Deferred::BoxBigInt {
                wide,
                done,
                obj: t.reg,
                slot: t.slot,
                src: BoxSrc::Reg(T0),
                mask,
                bytes: sabi::OBJECT_HEADER_BYTES + 16,
                header: header_word(builtin_class_ids::BIGINT),
                saves: saves.clone(),
            });
        }
        self.deferred.push(Deferred::BoxInt128Two {
            wide: two,
            done,
            obj: t.reg,
            slot: t.slot,
            lo: BoxSrc::Reg(T0),
            hi: BoxSrc::Reg(T1),
            bytes: sabi::OBJECT_HEADER_BYTES + 24,
            header: header_word(builtin_class_ids::BIGINT),
            saves,
        });
        self.masm.bind(done);
        Ok(())
    }

    fn exit_label(&mut self, exit: DeoptExit) -> Label {
        let point = self.alloc.exit_point[exit];
        if let Some(&label) = self.exits.get(&point) {
            return label;
        }
        let label = self.masm.label();
        self.exits.insert(point, label);
        self.deferred.push(Deferred::Exit { exit, label });
        label
    }

    /// Counts a guard for `CAPY_OPT_STRESS_DEOPT`. On the n-th, jumps to `fail`
    /// and returns true; the caller then emits nothing else.
    fn stress_guard(&mut self, fail: Label) -> bool {
        let due = stress_deopt_due(self.guards);
        self.guards += 1;
        if due {
            onlineasm!(*self.asm(); jmp {fail};);
        }
        due
    }

    /// The live mask of safepoint `sp` in header form: bit `i` for `fp[i + 1]`, the
    /// closure always live. Returns the header word or an embedded mask block.
    fn livemask(&mut self, sp: SafePoint) -> Result<Livemask, String> {
        let data = &self.func.safepoints[sp];
        let mask = data
            .livemask
            .as_ref()
            .ok_or_else(|| format!("{sp} has no livemask"))?;
        let mut bits = vec![1u64];
        for s in 0..self.alloc.spill_slots {
            let set = mask
                .words
                .get(s as usize / 64)
                .is_some_and(|w| (w >> (s % 64)) & 1 == 1);
            if !set {
                continue;
            }
            let bit = (self.frame_size + s - 1) as usize;
            if bits.len() <= bit / 64 {
                bits.resize(bit / 64 + 1, 0);
            }
            bits[bit / 64] |= 1 << (bit % 64);
        }

        for &w in &mask.homes {
            let bit = (w - 1) as usize;
            if bits.len() <= bit / 64 {
                bits.resize(bit / 64 + 1, 0);
            }
            bits[bit / 64] |= 1 << (bit % 64);
        }
        let length = bits
            .iter()
            .enumerate()
            .rev()
            .find(|(_, w)| **w != 0)
            .map_or(0, |(i, w)| i * 64 + 64 - w.leading_zeros() as usize);
        if length < 63 {
            return Ok(Livemask::Word(sabi::livemask_fixnum(bits[0] as usize)));
        }
        let mut words = vec![bits.len() as u64];
        words.extend_from_slice(&bits);
        Ok(self.masm.embed_mask(&words))
    }

    fn rp_header(&mut self, ra: Label, target: HeaderTarget, livemask: Livemask) {
        let bytes = (8 * self.frame_words) as isize;
        self.masm
            .emit_rp_header_at(ra, target, livemask, TOPLINK_TO_IMAGE_START, bytes);
    }

    fn sequence(&mut self, moves: &[Move], consts: &[Constant]) -> Result<(), String> {
        for m in moves {
            if let Some(u) = m.untag {
                // A reload of an untagged int: read the tagged source and
                // sign-extend its 32-bit payload, as `UntagInt` and
                // `UntagInt64` do.
                let Loc::Reg(p) = m.dst else {
                    return Err("an untag is rebuilt into a slot".to_string());
                };
                let reg = self.gpr_of(p)?;
                match u.from {
                    Loc::Slot(s) => {
                        let mem = self.slot_mem(s);
                        onlineasm!(*self.asm(); loadq {reg}, {mem};);
                        self.masm.unbox_int32(reg, reg);
                    }
                    Loc::Reg(q) => {
                        let from = self.gpr_of(q)?;
                        self.masm.unbox_int32(reg, from);
                    }
                }
            } else if let Some(k) = m.konst {
                // A reload of a constant: rebuild it from its immediate.
                let Loc::Reg(p) = m.dst else {
                    return Err("a constant is rebuilt into a slot".to_string());
                };
                let reg = self.gpr_of(p)?;
                let bits = match consts[k.index as usize] {
                    Constant::Int32(v) => v as i64,
                    Constant::Int64(v) => v,
                    Constant::Bits(b) => b as i64,
                    _ => return Err("an unsupported constant is rebuilt".to_string()),
                };
                if i32::try_from(bits).is_ok() {
                    onlineasm!(*self.asm(); move {reg}, {bits};);
                } else {
                    self.const_pool_load(reg, bits as u64);
                }
            } else if m.src != m.dst {
                self.move_loc(m.src, m.dst)?;
            }
        }
        Ok(())
    }

    fn endpoint(&self, loc: Loc) -> Result<End, String> {
        Ok(match loc {
            Loc::Slot(s) => End::M(s),
            Loc::Reg(p) if p == self.scratch.gpr => End::G(T2),
            Loc::Reg(p) if p == self.scratch.fpr => End::G(T3),
            Loc::Reg(p) if p.0 >= arch::FPR_BASE => End::F(self.fpr_of(p)?),
            Loc::Reg(p) => End::G(self.gpr_of(p)?),
        })
    }

    fn mov(&mut self, dst: MReg, src: MReg) {
        if dst != src {
            onlineasm!(*self.asm(); move {dst}, {src};);
        }
    }

    fn move_loc(&mut self, src: Loc, dst: Loc) -> Result<(), String> {
        let (s, d) = (self.endpoint(src)?, self.endpoint(dst)?);
        self.move_end(d, s)
    }

    fn move_end(&mut self, dst: End, src: End) -> Result<(), String> {
        match (dst, src) {
            (End::G(d), End::G(s)) => {
                if d != s {
                    onlineasm!(*self.asm(); move {d}, {s};);
                }
            }
            (End::F(d), End::F(s)) => {
                if d != s {
                    onlineasm!(*self.asm(); moved {d}, {s};);
                }
            }
            (End::G(d), End::F(s)) => onlineasm!(*self.asm(); fd2q {d}, {s};),
            (End::F(d), End::G(s)) => onlineasm!(*self.asm(); fq2d {d}, {s};),
            (End::G(d), End::M(s)) => {
                let mem = self.slot_mem(s);
                onlineasm!(*self.asm(); loadq {d}, {mem};);
            }
            (End::F(d), End::M(s)) => {
                let mem = self.slot_mem(s);
                onlineasm!(*self.asm(); loadd {d}, {mem};);
            }
            (End::M(d), End::G(s)) => {
                let mem = self.slot_mem(d);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            (End::M(d), End::F(s)) => {
                let mem = self.slot_mem(d);
                onlineasm!(*self.asm(); stored {mem}, {s};);
            }
            (End::M(d), End::M(s)) => {
                if d != s {
                    // Raw bits, so one GPR temp serves both classes.
                    let from = self.slot_mem(s);
                    onlineasm!(*self.asm(); loadq {T1}, {from};);
                    let to = self.slot_mem(d);
                    onlineasm!(*self.asm(); storeq {to}, {T1};);
                }
            }
        }
        Ok(())
    }

    /// The normal entry plus one per OSR entry. OSR runs in the existing baseline
    /// frame, skipping the arity check; the runtime checks room before transfer,
    /// so its own check traps.
    fn prologue(&mut self) -> Result<(), String> {
        let entry = self.entry;
        let arity_fail = self.masm.label();
        let argc = self.argc as i64;
        self.masm.bind(entry);
        if !self.case_clauses.is_empty() {
            self.case_prologue(arity_fail)?;
        } else {
            if let Some(rest) = self.rest {
                let required = rest.required as i64;
                onlineasm!(*self.asm(); bqb {AC}, {required}, {arity_fail};);
            } else {
                onlineasm!(*self.asm(); bqneq {AC}, {argc}, {arity_fail};);
            }
            self.enter_block(0, arity_fail, true)?;
        }

        self.masm.bind(arity_fail);
        let block_at = self
            .masm
            .assembler()
            .mem(CP, sabi::CLOSURE_CODE_BLOCK as i32);
        let entry_at = self
            .masm
            .assembler()
            .mem(T0, sabi::CODE_BLOCK_ENTRYPOINT as i32);
        onlineasm!(*self.asm();
            loadq {T0}, {block_at};
            loadp {regs::PC}, {entry_at};
            move {regs::CONSTANT_POINTER}, {regs::PC};
        );
        let md_at = self.masm.assembler().mem(regs::CONSTANT_POINTER, -8);
        onlineasm!(*self.asm(); loadp {regs::MD}, {md_at};);
        self.masm.load_import(T0, ImportKey::BaselineEntry);
        onlineasm!(*self.asm(); jmp {T0};);

        for (selector, label) in self.osr.clone() {
            self.masm.bind(label);
            let room = self.masm.label();
            self.enter_block(selector, room, false)?;
            self.masm.bind(room);
            onlineasm!(*self.asm(); break;);
        }
        Ok(())
    }

    /// Multi-entry `case-lambda`: per-clause arity test, room check, rest collection
    /// and parameter loads. The entry selector is the clause row index, which the
    /// entry block's `Switch` dispatches on.
    fn case_prologue(&mut self, fail: Label) -> Result<(), String> {
        let clauses = self.case_clauses.to_vec();
        let mut entrances = Vec::with_capacity(clauses.len());
        for clause in &clauses {
            let next = self.masm.label();
            if clause.min > 0 {
                let min = clause.min as i64;
                onlineasm!(*self.asm(); bqb {AC}, {min}, {next};);
            }
            if clause.max < u32::MAX {
                let max = clause.max as i64;
                onlineasm!(*self.asm(); bqa {AC}, {max}, {next};);
            }
            let entrance = self.masm.label();
            onlineasm!(*self.asm(); jmp {entrance};);
            self.masm.bind(next);
            entrances.push(entrance);
        }
        onlineasm!(*self.asm(); jmp {fail};);

        let frame_regs = self.entry_regs.len() - usize::from(self.rest_reg.is_some());
        for (index, clause) in clauses.iter().enumerate() {
            self.masm.bind(entrances[index]);
            let total = (self.frame_words + self.deopt_extent) as i64;
            if let Some(rest) = clause.rest {
                let required = rest.required as i64;
                onlineasm!(*self.asm();
                    subp {T0}, {AC}, {required};
                    addp {T0}, {T0}, {total};
                );
                self.masm.check_frame_limit(T0, T1, T2, fail);
            } else {
                self.masm.check_frame_limit_const_at(
                    8 * total as i32,
                    T1,
                    T2,
                    fail,
                    crate::runtime::sabi::TC_ESP,
                );
            }
            // Only past the baseline fallback may r1 become the clause closure (its free
            // variables differ); baseline's `enter_case` needs the group closure there.
            {
                let clo_at = self.masm.assembler().mem(SFP, 8);
                let free = (sabi::CLOSURE_FREE + 8 * index) as i32;
                onlineasm!(*self.asm();
                    loadq {T1}, {clo_at};
                );
                let slot = self.masm.assembler().mem(T1, free);
                onlineasm!(*self.asm();
                    loadq {T2}, {slot};
                    storeq {clo_at}, {T2};
                );
            }
            // A fixed clause leaves a dummy in the shared rest parameter.
            if let Some(rest) = clause.rest {
                self.collect_rest(rest)?;
            } else {
                let empty = crate::runtime::objectmodel::Value::null().bits() as i64;
                onlineasm!(*self.asm(); move {T0}, {empty};);
            }
            // Load the union of the clauses' frame registers.
            let params = self.func.blocks[self.func.entry].params.clone();
            let base = super::regalloc::pos::pre(self.alloc.base[self.func.entry]);
            for (i, &reg) in self.entry_regs[..frame_regs].iter().enumerate() {
                let from = self.masm.assembler().mem(SFP, 8 * reg as i32);
                match self.loc(params[i], base)? {
                    Loc::Reg(q) => {
                        let to = self.gpr_of(q)?;
                        onlineasm!(*self.asm(); loadq {to}, {from};);
                    }
                    Loc::Slot(s) => {
                        onlineasm!(*self.asm(); loadq {T1}, {from};);
                        let to = self.slot_mem(s);
                        onlineasm!(*self.asm(); storeq {to}, {T1};);
                    }
                }
            }
            let mut next_param = frame_regs;
            if let Some(rest_reg) = self.rest_reg {
                let slot = params
                    .get(next_param)
                    .copied()
                    .ok_or("the entry has no rest vector parameter")?;
                match self.loc(slot, base)? {
                    Loc::Reg(q) => {
                        let to = self.gpr_of(q)?;
                        self.mov(to, T0);
                    }
                    Loc::Slot(s) => {
                        let to = self.slot_mem(s);
                        onlineasm!(*self.asm(); storeq {to}, {T0};);
                    }
                }
                let _ = rest_reg;
                next_param += 1;
            }
            let selector = *params
                .get(next_param)
                .ok_or("the entry has no selector parameter")?;
            let value = index as i64;
            match self.loc(selector, base)? {
                Loc::Reg(q) => {
                    let to = self.gpr_of(q)?;
                    onlineasm!(*self.asm(); move {to}, {value};);
                }
                Loc::Slot(s) => {
                    onlineasm!(*self.asm(); move {T0}, {value};);
                    let to = self.slot_mem(s);
                    onlineasm!(*self.asm(); storeq {to}, {T0};);
                }
            }
            let target = self.block_label(self.func.entry);
            onlineasm!(*self.asm(); jmp {target};);
        }
        Ok(())
    }

    fn enter_block(&mut self, selector: u32, fail: Label, count_entry: bool) -> Result<(), String> {
        let entry_block = self.func.entry;
        let total = (self.frame_words + self.deopt_extent) as i64;
        if let Some(rest) = self.rest {
            let required = rest.required as i64;
            onlineasm!(*self.asm(); subp {T0}, {AC}, {required}; addp {T0}, {T0}, {total};);
        }

        let limit = if count_entry {
            crate::runtime::sabi::TC_ESP
        } else {
            crate::runtime::sabi::TC_REAL_ESP
        };
        if self.rest.is_some() {
            self.masm.check_frame_limit_at(T0, T1, T2, fail, limit);
        } else {
            self.masm
                .check_frame_limit_const_at(8 * total as i32, T1, T2, fail, limit);
        }
        if count_entry && crate::utils::flags::jit_stats() {
            self.masm
                .load_import(T0, ImportKey::Runtime(RuntimeSym::OptEntries));
            let at = self.masm.assembler().mem(T0, 0);
            onlineasm!(*self.asm(); loadq {T1}, {at}; addq {T1}, {T1}, 1; storeq {at}, {T1};);
        }
        let params = self.func.blocks[entry_block].params.clone();
        let regs = self.entry_regs.len();
        let expected = regs + usize::from(self.has_selector);
        if params.len() != expected {
            return Err("entry parameters and their bytecode registers differ".to_string());
        }
        let base = super::regalloc::pos::pre(self.alloc.base[entry_block]);

        let mut rest_param = None;
        let mut cnt_param = None;

        if let Some(rest) = self.rest {
            let vector_reg = match rest.scalars {
                Some(n) => {
                    self.collect_rest_scalar(rest, n);
                    rest.reg + n
                }
                None => {
                    self.collect_rest(rest)?;
                    rest.reg
                }
            };

            rest_param = self.entry_regs.iter().position(|&reg| reg == vector_reg);

            if rest.scalars.is_some() {
                // Move the count before other parameter loads, which may use `T0`/`T1`.
                cnt_param = self.entry_regs.iter().position(|&reg| reg == rest.cnt);
            }

            let Some(index) = rest_param else {
                return Err("the entry has no rest vector parameter".to_string());
            };

            match self.loc(params[index], base)? {
                Loc::Reg(q) => {
                    let to = self.gpr_of(q)?;
                    self.mov(to, T0);
                }
                Loc::Slot(s) => {
                    let to = self.slot_mem(s);
                    onlineasm!(*self.asm(); storeq {to}, {T0};);
                }
            }

            if let Some(index) = cnt_param {
                match self.loc(params[index], base)? {
                    Loc::Reg(q) => {
                        let to = self.gpr_of(q)?;
                        self.mov(to, T1);
                    }
                    Loc::Slot(s) => {
                        let to = self.slot_mem(s);
                        onlineasm!(*self.asm(); storeq {to}, {T1};);
                    }
                }
            }
        }

        let closure_param = (count_entry && self.rest.is_none())
            .then(|| self.entry_regs.iter().position(|&reg| reg == 1))
            .flatten();

        if let Some(i) = closure_param {
            match self.loc(params[i], base)? {
                Loc::Reg(q) if q == arch::CP => {}
                Loc::Reg(q) => {
                    let to = self.gpr_of(q)?;
                    self.mov(to, CP);
                }
                Loc::Slot(s) if Self::is_home_of(s, 1) => {}
                Loc::Slot(s) => {
                    let to = self.slot_mem(s);
                    onlineasm!(*self.asm(); storeq {to}, {CP};);
                }
            }
        }
        for (i, &p) in params[..regs].iter().enumerate() {
            if rest_param == Some(i) || closure_param == Some(i) || cnt_param == Some(i) {
                continue;
            }
            let reg = self.entry_regs[i];

            let from = match self.rest {
                Some(rest)
                    if rest
                        .scalars
                        .is_some_and(|n| reg >= rest.reg && reg < rest.reg + n) =>
                {
                    let slot = 2 + rest.required + (reg - rest.reg);
                    self.masm.assembler().mem(SFP, 8 * slot as i32)
                }
                _ => self.masm.assembler().mem(SFP, 8 * reg as i32),
            };
            match self.loc(p, base)? {
                Loc::Reg(q) => {
                    let to = self.gpr_of(q)?;
                    onlineasm!(*self.asm(); loadq {to}, {from};);
                }
                Loc::Slot(s) if Self::is_home_of(s, reg) => {}
                Loc::Slot(s) => {
                    onlineasm!(*self.asm(); loadq {T0}, {from};);
                    let to = self.slot_mem(s);
                    onlineasm!(*self.asm(); storeq {to}, {T0};);
                }
            }
        }
        if self.has_selector {
            let value = selector as i64;
            match self.loc(params[regs], base)? {
                Loc::Reg(q) => {
                    let to = self.gpr_of(q)?;
                    onlineasm!(*self.asm(); move {to}, {value};);
                }
                Loc::Slot(s) => {
                    onlineasm!(*self.asm(); move {T0}, {value};);
                    let to = self.slot_mem(s);
                    onlineasm!(*self.asm(); storeq {to}, {T0};);
                }
            }
        }
        let target = self.block_label(entry_block);
        onlineasm!(*self.asm(); jmp {target};);
        Ok(())
    }

    fn collect_rest(&mut self, rest: RestInfo) -> Result<(), String> {
        let required = rest.required as i64;

        let (slow, done) = (self.masm.label(), self.masm.label());

        onlineasm!(*self.asm(); bqneq {AC}, {required}, {slow};);
        let empty = crate::runtime::objectmodel::Value::null().bits() as i64;
        onlineasm!(*self.asm(); move {T0}, {empty};);
        onlineasm!(*self.asm(); move {T2}, 0;);
        self.masm.box_int32(T2, T2);
        let cnt_at = self.masm.assembler().mem(SFP, 8 * rest.cnt as i32);
        onlineasm!(*self.asm(); storeq {cnt_at}, {T2};);
        onlineasm!(*self.asm(); jmp {done};);
        self.masm.bind(slow);

        self.collect_rest_inline(rest);
        self.masm.bind(done);

        Ok(())
    }

    fn collect_rest_scalar(&mut self, rest: RestInfo, n: u32) {
        let required = rest.required as i64;
        let first = 8 * (2 + rest.required) as i64;
        let undefined = crate::runtime::objectmodel::Value::undefined().bits() as i64;
        onlineasm!(*self.asm();
            subp {T3}, {AC}, {required};
            move {T1}, {undefined};
        );
        for i in 0..n {
            let filled = self.masm.label();
            let at = self
                .masm
                .assembler()
                .mem(SFP, (first + 8 * i64::from(i)) as i32);
            onlineasm!(*self.asm();
                bqaeq {T3}, {i64::from(i) + 1}, {filled};
                storeq {at}, {T1};
            );
            self.masm.bind(filled);
        }
        let (big, done) = (self.masm.label(), self.masm.label());
        onlineasm!(*self.asm(); bqa {T3}, {i64::from(n)}, {big};);
        let empty = crate::runtime::objectmodel::Value::null().bits() as i64;
        self.masm.box_int32(T1, T3);
        onlineasm!(*self.asm();
            move {T0}, {empty};
            jmp {done};
        );
        self.masm.bind(big);
        self.collect_rest_tail(rest, n, false);
        self.masm.bind(done);
    }

    fn collect_rest_inline(&mut self, rest: RestInfo) {
        self.collect_rest_tail(rest, 0, true);
    }

    fn collect_rest_tail(&mut self, rest: RestInfo, skip: u32, store_count: bool) {
        let required = rest.required as i64 + i64::from(skip);
        let first = 8 * (2 + rest.required + skip) as i64;
        onlineasm!(*self.asm(); subp {T3}, {AC}, {required};);
        let header = header_word(ClassRef::VECTOR.class_id());
        let base = sabi::OBJECT_HEADER_BYTES + sabi::VECTOR_SIZE;
        let pending = self.gc.emit_alloc(
            self.masm,
            AllocSize::Words { count: T3, base },
            header,
            T0,
            T1,
            T2,
        );
        let (slow, join) = pending.labels();
        self.deferred.push(Deferred::Alloc {
            slow,
            join,
            obj: T0,
            size: AllocDeferred::Words { count: T3, base },
            header,
            saves: SlowSaves::All,
        });
        let length_at = self.masm.assembler().mem(T0, sabi::VECTOR_LENGTH as i32);
        onlineasm!(*self.asm(); storeq {length_at}, {T3};);
        let (top, done) = (self.masm.label(), self.masm.label());
        let from = self.masm.assembler().mem(AC, 0);
        let to = self.masm.assembler().mem(T2, 0);
        onlineasm!(*self.asm();
            addp {AC}, {SFP}, {first};
            addp {T2}, {T0}, {sabi::VECTOR_DATA as i64};
        );
        self.masm.bind(top);
        onlineasm!(*self.asm();
            btqz {T3}, {done};
            loadq {T1}, {from};
            storeq {to}, {T1};
            addp {AC}, {AC}, 8;
            addp {T2}, {T2}, 8;
            subq {T3}, {T3}, 1;
            jmp {top};
        );
        self.masm.bind(done);
        // `r[cnt]` last: it may share a slot with an extra the loop reads.
        onlineasm!(*self.asm(); loadq {T1}, {length_at};);
        if skip != 0 {
            onlineasm!(*self.asm(); addp {T1}, {T1}, {i64::from(skip)};);
        }
        self.masm.box_int32(T1, T1);
        if store_count {
            let cnt_at = self.masm.assembler().mem(SFP, 8 * rest.cnt as i32);
            onlineasm!(*self.asm(); storeq {cnt_at}, {T1};);
        }
    }

    fn blocks(&mut self) -> Result<(), String> {
        let func = self.func;
        let alloc = self.alloc;
        for data in func.blocks.values() {
            for inst in &data.insts {
                for op in inst
                    .operands(func)
                    .into_iter()
                    .filter(|o| o.role == Role::Use)
                {
                    *self.use_counts.entry(op.vreg).or_default() += 1;
                }
            }
            if let Some(term) = &data.term {
                for op in term
                    .operands(func)
                    .into_iter()
                    .filter(|o| o.role == Role::Use)
                {
                    *self.use_counts.entry(op.vreg).or_default() += 1;
                }
            }
        }
        self.find_immediates();
        // Placement of loop headers and indirect-branch targets affects throughput, and
        // the best boundary depends on the microarchitecture, hence tunable.
        let (loop_align, switch_align) = block_alignment();
        let position: HashMap<LBlock, usize> = alloc
            .order
            .iter()
            .enumerate()
            .map(|(i, &block)| (block, i))
            .collect();
        let mut switch_targets: crate::runtime::codegen::opt::HashSet<LBlock> =
            crate::runtime::codegen::opt::HashSet::default();
        let mut loop_headers: crate::runtime::codegen::opt::HashSet<LBlock> =
            crate::runtime::codegen::opt::HashSet::default();
        for (block, data) in func.blocks.iter() {
            let Some(term) = &data.term else {
                continue;
            };
            if let LirTerm::Switch { cases, default, .. } = term {
                switch_targets.insert(default.block);
                for (_, edge) in cases {
                    switch_targets.insert(edge.block);
                }
            }
            let Some(&here) = position.get(&block) else {
                continue;
            };
            for edge in term.edges() {
                if position
                    .get(&edge.block)
                    .is_some_and(|&there| there <= here)
                {
                    loop_headers.insert(edge.block);
                }
            }
        }
        for (i, &b) in alloc.order.iter().enumerate() {
            self.next_block = alloc.order.get(i + 1).copied();
            let label = self.block_label(b);
            if loop_headers.contains(&b) && loop_align >= 4 {
                self.masm.align(loop_align);
            } else if switch_targets.contains(&b) && switch_align >= 4 {
                self.masm.align(switch_align);
            }
            self.masm.bind(label);
            self.t0_pending = None;
            self.t0_holds = None;
            let data = &func.blocks[b];
            let n = data.insts.len();
            // A compare only feeding this branch folds into it if no move intervenes.
            self.fused = None;
            if let (Some(last), Some(LirTerm::Branch { cond, .. })) =
                (data.insts.last(), data.term.as_ref())
                && alloc.moves_before(b, n as u32).is_empty()
                && self.use_counts.get(cond).copied() == Some(1)
            {
                let at = alloc.index(b, n as u32 - 1);
                self.fused = match last {
                    LirInst::IntCmp { cmp, dst, lhs, rhs }
                        if dst == cond && func.class(*lhs) == RegClass::Gpr =>
                    {
                        Some(Fused::Cmp(*cmp, *lhs, *rhs, at))
                    }
                    LirInst::TestTag { dst, src, test }
                        if dst == cond && func.class(*src) == RegClass::Gpr =>
                    {
                        Some(Fused::Test(*test, *src, at))
                    }
                    _ => None,
                };
            }
            for (k, inst) in data.insts.iter().enumerate() {
                self.g = alloc.index(b, k as u32);
                self.mark();
                self.position(
                    inst.safepoint()
                        .map(|at| self.func.safepoints[at].frame)
                        .or_else(|| inst.deopt_exit().map(|exit| self.func.exits[exit].frame)),
                );
                let carried = self.t0_pending.take();
                let moves = alloc.moves_before(b, k as u32);
                self.sequence(moves, &alloc.consts)?;
                if self.fused.is_some() && k + 1 == n {
                    continue;
                }
                self.t0_holds = if moves.is_empty() { carried } else { None };
                self.inst(inst)?;
                self.t0_holds = None;
            }
            self.t0_pending = None;
            self.g = alloc.index(b, n as u32);
            self.mark();
            let term = data
                .term
                .as_ref()
                .ok_or_else(|| format!("{b} has no terminator"))?;
            if let LirTerm::Deopt { exit, .. } = term {
                self.position(Some(self.func.exits[*exit].frame));
            }
            self.sequence(alloc.moves_before(b, n as u32), &alloc.consts)?;
            self.term(term)?;
        }
        Ok(())
    }

    fn immediate_slot(inst: &LirInst) -> Option<VReg> {
        match inst {
            LirInst::Int64Wrapping {
                op: IntOp::Add | IntOp::Sub,
                rhs,
                ..
            }
            | LirInst::IntArith {
                op: IntOp::Add | IntOp::Sub,
                rhs,
                ..
            }
            | LirInst::Int64Arith {
                op: IntOp::Add | IntOp::Sub,
                rhs,
                ..
            }
            | LirInst::IntCmp { rhs, .. }
            | LirInst::GuardCmp { rhs, .. } => Some(*rhs),
            _ => None,
        }
    }

    fn find_immediates(&mut self) {
        let func = self.func;
        let mut defs: HashMap<VReg, u32> = HashMap::default();
        let mut candidates: HashMap<VReg, i64> = HashMap::default();
        for data in func.blocks.values() {
            for &p in &data.params {
                *defs.entry(p).or_default() += 1;
            }
            for inst in &data.insts {
                if let LirInst::Const { dst, value } = inst {
                    let value = match *value {
                        Constant::Int32(i) => Some(i64::from(i)),
                        Constant::Int64(i) => Some(i),
                        _ => None,
                    };
                    if let Some(value) = value
                        && func.class(*dst) == RegClass::Gpr
                        && matches!(
                            func.repr(*dst),
                            VRepr::RawInt | VRepr::RawInt64 | VRepr::RawBits
                        )
                        && arch::fits_immediate(value)
                    {
                        candidates.insert(*dst, value);
                    }
                }
                for op in inst.operands(func) {
                    if op.role == Role::Def {
                        *defs.entry(op.vreg).or_default() += 1;
                    }
                }
            }
            if let Some(term) = &data.term {
                for op in term.operands(func) {
                    if op.role == Role::Def {
                        *defs.entry(op.vreg).or_default() += 1;
                    }
                }
            }
        }
        candidates.retain(|v, _| defs.get(v).copied() == Some(1));
        let mut folded: HashMap<VReg, u32> = HashMap::default();
        for data in func.blocks.values() {
            for inst in &data.insts {
                if let Some(v) = Self::immediate_slot(inst)
                    && candidates.contains_key(&v)
                {
                    *folded.entry(v).or_default() += 1;
                }
            }
        }
        self.immediates = candidates
            .into_iter()
            .filter(|(v, _)| {
                let folded = folded.get(v).copied().unwrap_or(0);
                folded > 0 && self.use_counts.get(v).copied() == Some(folded)
            })
            .collect();
    }

    fn read_rhs(&mut self, v: VReg, tmp: MReg) -> Result<Rhs, String> {
        match self.immediates.get(&v) {
            Some(&i) => Ok(Rhs::Imm(i)),
            None => Ok(Rhs::Reg(self.read(v, tmp)?)),
        }
    }

    /// Both operands spilled: the right one goes in a second caller-saved FPR
    /// outside the pool (`%xmm8` on x86-64, `v6` on AArch64).
    fn spilled_float_arith(&mut self, op: FloatOp, acc: MReg, lhs: u32, rhs: u32) {
        let (ml, mr) = (self.slot_mem(lhs), self.slot_mem(rhs));
        #[cfg(target_arch = "x86_64")]
        {
            onlineasm!(*self.asm(); loadd {acc}, {ml}; loadd %xmm8, {mr};);
            match op {
                FloatOp::Add => onlineasm!(*self.asm(); addd {acc}, {acc}, %xmm8;),
                FloatOp::Sub => onlineasm!(*self.asm(); subd {acc}, {acc}, %xmm8;),
                FloatOp::Mul => onlineasm!(*self.asm(); muld {acc}, {acc}, %xmm8;),
                FloatOp::Div => onlineasm!(*self.asm(); divd {acc}, {acc}, %xmm8;),
                FloatOp::Min | FloatOp::Max => {
                    unreachable!("min/max are only selected on aarch64")
                }
            }
        }
        #[cfg(target_arch = "aarch64")]
        {
            let t2 = onlineasm::regs::v6;
            onlineasm!(*self.asm(); loadd {acc}, {ml}; loadd {t2}, {mr};);
            match op {
                FloatOp::Add => onlineasm!(*self.asm(); addd {acc}, {acc}, {t2};),
                FloatOp::Sub => onlineasm!(*self.asm(); subd {acc}, {acc}, {t2};),
                FloatOp::Mul => onlineasm!(*self.asm(); muld {acc}, {acc}, {t2};),
                FloatOp::Div => onlineasm!(*self.asm(); divd {acc}, {acc}, {t2};),
                FloatOp::Min => onlineasm!(*self.asm(); dmin {acc}, {acc}, {t2};),
                FloatOp::Max => onlineasm!(*self.asm(); dmax {acc}, {acc}, {t2};),
            }
        }
    }

    /// `d = lhs cmp rhs` with both operands spilled.
    fn spilled_float_cmp(&mut self, cmp: Cmp, d: MReg, acc: MReg, lhs: u32, rhs: u32) {
        let (ml, mr) = (self.slot_mem(lhs), self.slot_mem(rhs));
        #[cfg(target_arch = "x86_64")]
        {
            onlineasm!(*self.asm(); loadd {acc}, {ml}; loadd %xmm8, {mr};);
            match cmp {
                Cmp::Eq => onlineasm!(*self.asm(); cdeq {d}, {acc}, %xmm8;),
                Cmp::Ne => onlineasm!(*self.asm(); cdnequn {d}, {acc}, %xmm8;),
                Cmp::Lt => onlineasm!(*self.asm(); cdlt {d}, {acc}, %xmm8;),
                Cmp::Le => onlineasm!(*self.asm(); cdlteq {d}, {acc}, %xmm8;),
                Cmp::Gt => onlineasm!(*self.asm(); cdgt {d}, {acc}, %xmm8;),
                Cmp::Ge => onlineasm!(*self.asm(); cdgteq {d}, {acc}, %xmm8;),
            }
        }
        #[cfg(target_arch = "aarch64")]
        {
            let t2 = onlineasm::regs::v6;
            onlineasm!(*self.asm(); loadd {acc}, {ml}; loadd {t2}, {mr};);
            match cmp {
                Cmp::Eq => onlineasm!(*self.asm(); cdeq {d}, {acc}, {t2};),
                Cmp::Ne => onlineasm!(*self.asm(); cdnequn {d}, {acc}, {t2};),
                Cmp::Lt => onlineasm!(*self.asm(); cdlt {d}, {acc}, {t2};),
                Cmp::Le => onlineasm!(*self.asm(); cdlteq {d}, {acc}, {t2};),
                Cmp::Gt => onlineasm!(*self.asm(); cdgt {d}, {acc}, {t2};),
                Cmp::Ge => onlineasm!(*self.asm(); cdgteq {d}, {acc}, {t2};),
            }
        }
    }

    fn inst(&mut self, inst: &LirInst) -> Result<(), String> {
        match inst {
            LirInst::Move { dst, src } => {
                let s = self.loc(*src, self.use_pos())?;
                let d = self.loc(*dst, self.def_pos())?;
                self.move_loc(s, d)?;
            }
            LirInst::Const { dst, .. } if self.immediates.contains_key(dst) => {}
            LirInst::Const { dst, value } => {
                let t = self.write(*dst)?;
                match *value {
                    Constant::Int32(i) => {
                        let v = i as i64;
                        onlineasm!(*self.asm(); move {t.reg}, {v};);
                    }
                    Constant::Int64(i) => {
                        // A word that needs more than one `movz`/`movabs`
                        // chunk is smaller as one PC-relative island load.
                        if i32::try_from(i).is_ok() {
                            onlineasm!(*self.asm(); move {t.reg}, {i};);
                        } else {
                            self.const_pool_load(t.reg, i as u64);
                        }
                    }
                    Constant::Bits(bits) => {
                        if i32::try_from(bits as i64).is_ok() {
                            let v = bits as i64;
                            onlineasm!(*self.asm(); move {t.reg}, {v};);
                        } else {
                            self.const_pool_load(t.reg, bits);
                        }
                    }
                    Constant::Double(bits) => {
                        self.const_pool_load(T0, bits);
                        onlineasm!(*self.asm(); fq2d {t.reg}, {T0};);
                    }
                    Constant::Pool { code, index } => {
                        if code != CodeRef::new(0) {
                            return Err("a constant of an inlined code block is not supported yet"
                                .to_string());
                        }
                        self.masm.load_import(
                            T0,
                            ImportKey::Block(0, Section::Bytecode, -8 * (3 + index as i32)),
                        );
                        let mem = self.masm.assembler().mem(T0, 0);
                        onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                    }
                    Constant::Block {
                        code,
                        section,
                        offset,
                    } => {
                        self.masm.load_import(
                            t.reg,
                            ImportKey::Block(code.index() as u32, section, offset),
                        );
                    }
                    Constant::Table(index) => {
                        self.load_constant(t.reg, T0, index)?;
                    }
                }
                self.commit(t);
            }
            LirInst::TagInt { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                self.masm.box_int32(t.reg, s);
                self.commit(t);
            }
            LirInst::UntagInt { dst, src } => {
                let s = self.read_held(*src, T0)?;
                let t = self.write(*dst)?;
                self.masm.unbox_int32(t.reg, s);
                self.commit(t);
            }
            LirInst::BoolToValue { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                self.masm.bool_to_value(t.reg, s);
                self.commit(t);
            }
            LirInst::UntagChar { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                let d = t.reg;
                self.mov(d, s);
                onlineasm!(*self.asm();
                    urshiftq {d}, 16;
                    andq {d}, {d}, 0xffffffff;
                );
                self.commit(t);
            }
            LirInst::Guard { test, src, exit } => {
                let fail = self.exit_label(*exit);
                if !self.stress_guard(fail) {
                    match src {
                        Some(v) => {
                            let s = self.read(*v, T0)?;
                            self.branch_unless(*test, s, fail)?;
                            // Guard tests leave the operand alone, so a following untag can reuse `T0`.
                            if s == T0 {
                                self.t0_pending = Some(*v);
                            }
                        }
                        None => self.branch_invalid(fail),
                    }
                }
            }
            LirInst::GuardIndex {
                index,
                length,
                exit,
            } => {
                let fail = self.exit_label(*exit);
                if !self.stress_guard(fail) {
                    let i = self.read(*index, T0)?;
                    let n = self.read(*length, T1)?;
                    // A negative index is huge unsigned, so one comparison rejects it too.
                    onlineasm!(*self.asm(); bqaeq {i}, {n}, {fail};);
                }
            }
            LirInst::GuardCmp {
                cmp,
                lhs,
                rhs,
                exit,
            } => {
                let fail = self.exit_label(*exit);
                if !self.stress_guard(fail) {
                    let l = self.read(*lhs, T0)?;
                    let r = self.read_rhs(*rhs, T1)?;
                    self.cmp_branch_rhs(cmp.negated(), l, r, fail);
                }
            }
            LirInst::TestTag { dst, src, test } => {
                let s = self.read(*src, T0)?;
                let skip = self.masm.label();
                onlineasm!(*self.asm(); move {T3}, 0;);
                self.branch_unless(*test, s, skip)?;
                onlineasm!(*self.asm(); move {T3}, 1;);
                self.masm.bind(skip);
                let t = self.write(*dst)?;
                self.mov(t.reg, T3);
                self.commit(t);
            }
            LirInst::IntArith {
                op,
                dst,
                lhs,
                rhs,
                exit,
            } => {
                // Operate on a copy: the exit's frame needs the operands after overflow.
                let l = self.read(*lhs, T0)?;
                let rhs_loc = self.read_rhs(*rhs, T1)?;
                let fail = self.exit_label(*exit);
                self.mov(T2, l);
                if let Rhs::Imm(i) = rhs_loc {
                    match op {
                        IntOp::Add => onlineasm!(*self.asm(); baddio {T2}, {T2}, {i}, {fail};),
                        _ => onlineasm!(*self.asm(); bsubio {T2}, {T2}, {i}, {fail};),
                    }
                    onlineasm!(*self.asm(); sxi2q {T2}, {T2};);
                    let t = self.write(*dst)?;
                    self.mov(t.reg, T2);
                    self.commit(t);
                    return Ok(());
                }
                let Rhs::Reg(r) = rhs_loc else {
                    unreachable!("the immediate form returned above");
                };
                match op {
                    IntOp::Add => onlineasm!(*self.asm(); baddio {T2}, {T2}, {r}, {fail};),
                    IntOp::Sub => onlineasm!(*self.asm(); bsubio {T2}, {T2}, {r}, {fail};),
                    IntOp::Mul => onlineasm!(*self.asm(); bmulio {T2}, {T2}, {r}, {fail};),
                    IntOp::Quot | IntOp::Rem => {
                        onlineasm!(*self.asm(); bqeq {r}, 0, {fail};);
                        if *op == IntOp::Quot {
                            let ok = self.masm.label();
                            onlineasm!(*self.asm();
                                bqneq {T2}, {i32::MIN as i64}, {ok};
                                bqeq {r}, {-1i64}, {fail};
                            );
                            self.masm.bind(ok);
                            onlineasm!(*self.asm(); divis {T2}, {T2}, {r};);
                        } else {
                            onlineasm!(*self.asm(); remis {T2}, {T2}, {r};);
                        }
                    }
                    IntOp::Mod => {
                        let negative = self.masm.label();
                        let adjust = self.masm.label();
                        let done = self.masm.label();
                        onlineasm!(*self.asm(); bqeq {r}, 0, {fail};);
                        onlineasm!(*self.asm(); remis {T2}, {T2}, {r};);
                        onlineasm!(*self.asm(); sxi2q {T2}, {T2}; move {T0}, 0;);
                        onlineasm!(*self.asm();
                            bqeq {T2}, {T0}, {done};
                            bilt {T2}, {T0}, {negative};
                            bilt {r}, {T0}, {adjust};
                            jmp {done};
                        );
                        self.masm.bind(negative);
                        onlineasm!(*self.asm(); bilt {r}, {T0}, {done};);
                        self.masm.bind(adjust);
                        onlineasm!(*self.asm(); addi {T2}, {T2}, {r};);
                        self.masm.bind(done);
                    }
                }
                onlineasm!(*self.asm(); sxi2q {T2}, {T2};);
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::Int64Wrapping { op, dst, lhs, rhs } => {
                let l = self.read(*lhs, T0)?;
                let r = self.read_rhs(*rhs, T1)?;
                let t = self.write(*dst)?;
                match (op, r) {
                    (IntOp::Add, Rhs::Imm(i)) | (IntOp::Sub, Rhs::Imm(i)) => {
                        let add = (*op == IntOp::Add) == (i >= 0);
                        let magnitude = i.abs();
                        if magnitude == 0 {
                            self.mov(t.reg, l);
                        } else if add {
                            onlineasm!(*self.asm(); addq {t.reg}, {l}, {magnitude};);
                        } else {
                            onlineasm!(*self.asm(); subq {t.reg}, {l}, {magnitude};);
                        }
                    }
                    (IntOp::Add, Rhs::Reg(r)) => {
                        onlineasm!(*self.asm(); addq {t.reg}, {l}, {r};)
                    }
                    (IntOp::Sub, Rhs::Reg(r)) => {
                        onlineasm!(*self.asm(); subq {t.reg}, {l}, {r};)
                    }
                    (_, Rhs::Reg(r)) => onlineasm!(*self.asm(); mulq {t.reg}, {l}, {r};),
                    (_, Rhs::Imm(_)) => unreachable!("only an add or a subtract folds"),
                }
                self.commit(t);
            }
            LirInst::Int32Wrapping { op, dst, lhs, rhs } => {
                let l = self.read(*lhs, T0)?;
                let r = self.read(*rhs, T1)?;
                match op {
                    IntOp::Add => onlineasm!(*self.asm(); addi {T2}, {l}, {r};),
                    IntOp::Sub => onlineasm!(*self.asm(); subi {T2}, {l}, {r};),
                    _ => onlineasm!(*self.asm(); muli {T2}, {l}, {r};),
                }
                onlineasm!(*self.asm(); sxi2q {T2}, {T2};);
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::Bitwise {
                op, dst, lhs, rhs, ..
            } => {
                let l = self.read(*lhs, T0)?;
                let r = self.read(*rhs, T1)?;
                let t = self.write(*dst)?;
                match op {
                    BitOp::And => onlineasm!(*self.asm(); andq {t.reg}, {l}, {r};),
                    BitOp::Or => onlineasm!(*self.asm(); orq {t.reg}, {l}, {r};),
                    BitOp::Xor => onlineasm!(*self.asm(); xorq {t.reg}, {l}, {r};),
                }
                self.commit(t);
            }
            LirInst::ShiftImm {
                op,
                wide,
                amount,
                dst,
                src,
            } => {
                let s = self.read(*src, T0)?;
                let n = i64::from(*amount);
                self.mov(T2, s);
                match (op, wide) {
                    (ShiftKind::Shl, true) => onlineasm!(*self.asm(); lshiftq {T2}, {n};),
                    (ShiftKind::Sar, true) => onlineasm!(*self.asm(); rshiftq {T2}, {n};),
                    (ShiftKind::Shr, true) => onlineasm!(*self.asm(); urshiftq {T2}, {n};),
                    (ShiftKind::Rotr, true) => onlineasm!(*self.asm(); rrotateq {T2}, {n};),
                    (ShiftKind::Shl, false) => {
                        onlineasm!(*self.asm(); lshifti {T2}, {n}; sxi2q {T2}, {T2};)
                    }
                    (ShiftKind::Sar, false) => {
                        onlineasm!(*self.asm(); rshifti {T2}, {n}; sxi2q {T2}, {T2};)
                    }
                    (ShiftKind::Shr, false) => {
                        onlineasm!(*self.asm(); urshifti {T2}, {n}; sxi2q {T2}, {T2};)
                    }
                    (ShiftKind::Rotr, false) => {
                        onlineasm!(*self.asm(); rrotatei {T2}, {n}; sxi2q {T2}, {T2};)
                    }
                }
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::ShlOvf {
                amount,
                dst,
                src,
                exit,
            } => {
                // A shift below 32 cannot overflow the word; it fits int32 iff sign-extending
                // the low word gives it back.
                let s = self.read(*src, T0)?;
                let fail = self.exit_label(*exit);
                let n = i64::from(*amount);
                self.mov(T2, s);
                onlineasm!(*self.asm();
                    lshiftq {T2}, {n};
                    sxi2q {T3}, {T2};
                    bqneq {T3}, {T2}, {fail};
                );
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::ShiftReg {
                op,
                dst,
                src,
                count,
            } => {
                // The 32-bit forms read the low five count bits, like `wrapping_shr`. The count
                // goes to `cl` on x86-64; T2 is not `rcx`.
                let s = self.read(*src, T0)?;
                let c = self.read(*count, T1)?;
                self.mov(T2, s);
                match op {
                    ShiftKind::Shl => onlineasm!(*self.asm(); lshifti {T2}, {c};),
                    ShiftKind::Sar => onlineasm!(*self.asm(); rshifti {T2}, {c};),
                    ShiftKind::Shr => onlineasm!(*self.asm(); urshifti {T2}, {c};),
                    ShiftKind::Rotr => onlineasm!(*self.asm(); rrotatei {T2}, {c};),
                }
                onlineasm!(*self.asm(); sxi2q {T2}, {T2};);
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::ShlOvfReg {
                dst,
                src,
                count,
                exit,
            } => {
                // The unsigned `0..32` test also rejects negatives; the result fits int32 iff
                // sign-extending the low word gives it back.
                let s = self.read(*src, T0)?;
                let c = self.read(*count, T1)?;
                let fail = self.exit_label(*exit);
                self.mov(T2, s);
                onlineasm!(*self.asm();
                    bqaeq {c}, 32, {fail};
                    lshiftq {T2}, {c};
                    sxi2q {T3}, {T2};
                    bqneq {T3}, {T2}, {fail};
                );
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::TagChar { dst, src } => {
                let s = self.read(*src, T0)?;
                self.mov(T2, s);
                onlineasm!(*self.asm();
                    lshiftq {T2}, 16;
                    orq {T2}, {T2}, {crate::runtime::objectmodel::Value::CHAR_TAG};
                );
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::LoadBytes {
                elem,
                dst,
                base,
                index,
            } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                match (elem.bytes, elem.signed, elem.big_endian) {
                    (1, false, _) => onlineasm!(*self.asm(); loadb {T2}, {mem};),
                    (1, true, _) => onlineasm!(*self.asm(); loadbsq {T2}, {mem};),
                    (2, false, false) => onlineasm!(*self.asm(); loadh {T2}, {mem};),
                    (2, true, false) => onlineasm!(*self.asm(); loadhsq {T2}, {mem};),
                    (2, false, true) => onlineasm!(*self.asm();
                        loadh {T2}, {mem};
                        bswapi {T2}, {T2};
                        urshifti {T2}, 16;
                    ),
                    (2, true, true) => onlineasm!(*self.asm();
                        loadh {T2}, {mem};
                        bswapi {T2}, {T2};
                        rshifti {T2}, 16;
                        sxi2q {T2}, {T2};
                    ),
                    (8, _, false) => onlineasm!(*self.asm(); loadq {T2}, {mem};),
                    (8, _, true) => onlineasm!(*self.asm(); loadq {T2}, {mem}; bswapq {T2}, {T2};),
                    (_, false, false) => onlineasm!(*self.asm(); loadi {T2}, {mem};),
                    (_, true, false) => onlineasm!(*self.asm(); loadis {T2}, {mem};),
                    (_, false, true) => onlineasm!(*self.asm();
                        loadi {T2}, {mem};
                        bswapi {T2}, {T2};
                    ),
                    (_, true, true) => onlineasm!(*self.asm();
                        loadi {T2}, {mem};
                        bswapi {T2}, {T2};
                        sxi2q {T2}, {T2};
                    ),
                }
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::LoadFloat {
                single,
                dst,
                base,
                index,
            } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                let t = self.write(*dst)?;
                if *single {
                    onlineasm!(*self.asm(); loadf {t.reg}, {mem}; cf2d {t.reg}, {t.reg};);
                } else {
                    onlineasm!(*self.asm(); loadd {t.reg}, {mem};);
                }
                self.commit(t);
            }
            LirInst::Int64Arith {
                op,
                dst,
                lhs,
                rhs,
                exit,
            } => {
                let l = self.read(*lhs, T0)?;
                let rhs_loc = self.read_rhs(*rhs, T1)?;
                let fail = self.exit_label(*exit);
                self.mov(T2, l);
                if let Rhs::Imm(i) = rhs_loc {
                    match op {
                        IntOp::Add => onlineasm!(*self.asm(); baddqo {T2}, {T2}, {i}, {fail};),
                        _ => onlineasm!(*self.asm(); bsubqo {T2}, {T2}, {i}, {fail};),
                    }
                    let t = self.write(*dst)?;
                    self.mov(t.reg, T2);
                    self.commit(t);
                    return Ok(());
                }
                let Rhs::Reg(r) = rhs_loc else {
                    unreachable!("the immediate form returned above");
                };
                match op {
                    IntOp::Add => onlineasm!(*self.asm(); baddqo {T2}, {T2}, {r}, {fail};),
                    IntOp::Sub => onlineasm!(*self.asm(); bsubqo {T2}, {T2}, {r}, {fail};),
                    IntOp::Mul => onlineasm!(*self.asm(); bmulqo {T2}, {T2}, {r}, {fail};),
                    IntOp::Quot => {
                        let ok = self.masm.label();
                        onlineasm!(*self.asm(); bqeq {r}, 0, {fail};);
                        onlineasm!(*self.asm(); move {T0}, {i64::MIN};);
                        onlineasm!(*self.asm();
                            bqneq {T2}, {T0}, {ok};
                            bqeq {r}, {-1i64}, {fail};
                        );
                        self.masm.bind(ok);
                        onlineasm!(*self.asm(); divqs {T2}, {T2}, {r};);
                    }
                    IntOp::Rem => {
                        onlineasm!(*self.asm(); bqeq {r}, 0, {fail};);
                        onlineasm!(*self.asm(); remqs {T2}, {T2}, {r};);
                    }
                    IntOp::Mod => {
                        let negative = self.masm.label();
                        let adjust = self.masm.label();
                        let done = self.masm.label();
                        onlineasm!(*self.asm(); bqeq {r}, 0, {fail};);
                        onlineasm!(*self.asm(); remqs {T2}, {T2}, {r}; move {T0}, 0;);
                        onlineasm!(*self.asm();
                            bqeq {T2}, {T0}, {done};
                            bqlt {T2}, {T0}, {negative};
                            bqlt {r}, {T0}, {adjust};
                            jmp {done};
                        );
                        self.masm.bind(negative);
                        onlineasm!(*self.asm(); bqlt {r}, {T0}, {done};);
                        self.masm.bind(adjust);
                        onlineasm!(*self.asm(); addq {T2}, {T2}, {r};);
                        self.masm.bind(done);
                    }
                }
                let t = self.write(*dst)?;
                self.mov(t.reg, T2);
                self.commit(t);
            }
            LirInst::BoxInt64 { dst, src } => {
                // Fixnum in the hot path, else a cold block allocates a one-limb BigInt.
                let s = self.read(*src, T1)?;
                let src_loc = self.loc(*src, self.use_pos())?;
                let src = match src_loc {
                    Loc::Reg(p) => BoxSrc::Reg(self.gpr_of(p)?),
                    Loc::Slot(slot) => BoxSrc::Slot(slot),
                };
                let t = self.write(*dst)?;
                let wide = self.masm.label();
                let done = self.masm.label();

                onlineasm!(*self.asm(); sxi2q {T2}, {s}; bqneq {T2}, {s}, {wide};);
                onlineasm!(*self.asm(); orq {t.reg}, {T2}, {regs::NUMBER_TAG};);
                self.commit(t);
                self.masm.bind(done);
                self.deferred.push(Deferred::BoxBigInt {
                    wide,
                    done,
                    obj: t.reg,
                    slot: t.slot,
                    src,
                    mask: LimbMask::Sign,
                    bytes: sabi::OBJECT_HEADER_BYTES + 16,
                    header: header_word(builtin_class_ids::BIGINT),
                    saves: self.slow_saves(*dst, &[])?,
                });
            }
            LirInst::UnboxBigInt64 {
                dst,
                obj,
                exit,
                unsigned: true,
            } => {
                // Unsigned lane: a non-negative fixnum or at-most-one-limb BIGINT.
                let fail = self.exit_label(*exit);
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                let d = t.reg;
                if !self.stress_guard(fail) {
                    let bigint = self.masm.label();
                    let done = self.masm.label();
                    self.branch_unless(Test::Fixnum, o, bigint)?;
                    onlineasm!(*self.asm(); sxi2q {d}, {o}; bqlt {d}, 0, {fail}; jmp {done};);
                    self.masm.bind(bigint);
                    self.branch_unless(Test::Class(ClassRef::BIGINT), o, fail)?;
                    let temps = [T0, T1, T2, T3];
                    let w = *temps.iter().find(|&&r| r != o).expect("a scratch register");
                    let c = *temps
                        .iter()
                        .find(|&&r| r != o && r != w && r != d)
                        .or_else(|| temps.iter().find(|&&r| r != o && r != w))
                        .expect("a second scratch register");
                    let word_at = self.masm.assembler().mem(o, 0);
                    let limb_at = self.masm.assembler().mem(o, 8);
                    let zero = self.masm.label();
                    let have = self.masm.label();
                    // count in the low 32 bits, `negative` at bit 32.
                    onlineasm!(*self.asm();
                        loadq {w}, {word_at};
                        andq {c}, {w}, 0xffffffff;
                        bqa {c}, 1, {fail};
                        urshiftq {w}, 32;
                        andq {w}, {w}, 1;
                        bqneq {w}, 0, {fail};
                        bqeq {c}, 0, {zero};
                        loadq {c}, {limb_at};
                        jmp {have};
                    );
                    self.masm.bind(zero);
                    onlineasm!(*self.asm(); move {c}, 0;);
                    self.masm.bind(have);
                    self.mov(d, c);
                    self.masm.bind(done);
                }
                self.commit(t);
            }
            LirInst::UnboxBigInt64 {
                dst,
                obj,
                exit,
                unsigned: false,
            } => {
                // A non-fixnum must be a one-limb BIGINT. Failures deopt before the bytecode
                // instruction.
                let fail = self.exit_label(*exit);
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                let d = t.reg;
                if !self.stress_guard(fail) {
                    let bigint = self.masm.label();
                    let done = self.masm.label();
                    self.branch_unless(Test::Fixnum, o, bigint)?;
                    onlineasm!(*self.asm(); sxi2q {d}, {o};);
                    onlineasm!(*self.asm(); jmp {done};);
                    self.masm.bind(bigint);
                    self.branch_unless(Test::Class(ClassRef::BIGINT), o, fail)?;
                    // Scratch must be neither the object (needed for the limb load) nor dst.
                    let temps = [T0, T1, T2, T3];
                    let w = *temps.iter().find(|&&r| r != o).expect("a scratch register");
                    let c = *temps
                        .iter()
                        .find(|&&r| r != o && r != w && r != d)
                        .or_else(|| temps.iter().find(|&&r| r != o && r != w))
                        .expect("a second scratch register");
                    let m = *temps
                        .iter()
                        .find(|&&r| r != w && r != c)
                        .expect("a third scratch register");

                    let word_at = self.masm.assembler().mem(o, 0);
                    onlineasm!(*self.asm(); loadq {w}, {word_at};);
                    onlineasm!(*self.asm(); andq {c}, {w}, 0xffffffff;);
                    onlineasm!(*self.asm(); bqa {c}, 1, {fail};);
                    let zero = self.masm.label();
                    let have = self.masm.label();
                    onlineasm!(*self.asm(); bqeq {c}, 0, {zero};);
                    let limb_at = self.masm.assembler().mem(o, 8);
                    onlineasm!(*self.asm(); loadq {c}, {limb_at};);
                    onlineasm!(*self.asm(); jmp {have};);
                    self.masm.bind(zero);
                    onlineasm!(*self.asm(); move {c}, 0;);
                    self.masm.bind(have);
                    onlineasm!(*self.asm();
                        move {m}, {w};
                        urshiftq {m}, 32;
                        andq {m}, {m}, 1;
                        negq {m};
                        xorq {c}, {c}, {m};
                        subq {c}, {c}, {m};
                    );
                    // Reject magnitudes that wrap, for `try_as_i64` semantics.
                    let nonnegative = self.masm.label();
                    let valid = self.masm.label();
                    onlineasm!(*self.asm(); bqeq {m}, 0, {nonnegative};);
                    onlineasm!(*self.asm(); bqgt {c}, 0, {fail}; jmp {valid};);
                    self.masm.bind(nonnegative);
                    onlineasm!(*self.asm(); bqlt {c}, 0, {fail};);
                    self.masm.bind(valid);
                    self.mov(d, c);
                    self.masm.bind(done);
                }
                self.commit(t);
            }
            LirInst::UntagInt64 { dst, src } => {
                let s = self.read_held(*src, T0)?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); sxi2q {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::TruncateI64ToI32 { dst, src } => {
                // int32 ops ignore the top half.
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                self.mov(t.reg, s);
                self.commit(t);
            }
            LirInst::SignExtendI32 { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); sxi2q {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::Int64ToDouble { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); ci2d {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::FloorF64 { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); floord {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::CeilingF64 { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); ceild {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::TruncateF64 { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); truncated {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::SqrtF64 { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); sqrtd {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::AbsF64 { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                onlineasm!(*self.asm(); absd {t.reg}, {s};);
                self.commit(t);
            }
            LirInst::Select { dst, cond, a, b } => {
                let c = self.read(*cond, T0)?;
                let x = self.read(*a, T1)?;
                let y = self.read(*b, T3)?;
                let t = self.write(*dst)?;
                // The result register may belong to a dying operand; then select in T2.
                let r = if t.reg == c || t.reg == x { T2 } else { t.reg };
                if r != y {
                    self.mov(r, y);
                }
                onlineasm!(*self.asm(); cmov {r}, {x}, {c};);
                if r != t.reg {
                    self.mov(t.reg, r);
                }
                self.commit(t);
            }
            LirInst::IntCmp { cmp, dst, lhs, rhs } => {
                let l = self.read(*lhs, T0)?;
                let r = self.read_rhs(*rhs, T1)?;
                let t = self.write(*dst)?;
                let d = t.reg;
                match r {
                    Rhs::Reg(r) => match cmp {
                        Cmp::Eq => onlineasm!(*self.asm(); cqeq {d}, {l}, {r};),
                        Cmp::Ne => onlineasm!(*self.asm(); cqneq {d}, {l}, {r};),
                        Cmp::Lt => onlineasm!(*self.asm(); cqlt {d}, {l}, {r};),
                        Cmp::Le => onlineasm!(*self.asm(); cqlteq {d}, {l}, {r};),
                        Cmp::Gt => onlineasm!(*self.asm(); cqgt {d}, {l}, {r};),
                        Cmp::Ge => onlineasm!(*self.asm(); cqgteq {d}, {l}, {r};),
                    },
                    Rhs::Imm(i) => match cmp {
                        Cmp::Eq => onlineasm!(*self.asm(); cqeq {d}, {l}, {i};),
                        Cmp::Ne => onlineasm!(*self.asm(); cqneq {d}, {l}, {i};),
                        Cmp::Lt => onlineasm!(*self.asm(); cqlt {d}, {l}, {i};),
                        Cmp::Le => onlineasm!(*self.asm(); cqlteq {d}, {l}, {i};),
                        Cmp::Gt => onlineasm!(*self.asm(); cqgt {d}, {l}, {i};),
                        Cmp::Ge => onlineasm!(*self.asm(); cqgteq {d}, {l}, {i};),
                    },
                }
                self.commit(t);
            }
            LirInst::FloatArith { op, dst, lhs, rhs } => {
                let tmp = self.fpr_temp();
                let acc = match (
                    self.loc(*lhs, self.use_pos())?,
                    self.loc(*rhs, self.use_pos())?,
                ) {
                    (Loc::Slot(l), Loc::Slot(r)) => {
                        self.spilled_float_arith(*op, tmp, l, r);
                        tmp
                    }
                    (lhs_loc, rhs_loc) => {
                        let (acc, from_slot) = match lhs_loc {
                            Loc::Reg(p) => (self.fpr_of(p)?, None),
                            Loc::Slot(s) => (tmp, Some(s)),
                        };
                        if let Some(s) = from_slot {
                            let mem = self.slot_mem(s);
                            onlineasm!(*self.asm(); loadd {acc}, {mem};);
                        }
                        let r = match rhs_loc {
                            Loc::Reg(p) => self.fpr_of(p)?,
                            Loc::Slot(s) => {
                                let mem = self.slot_mem(s);
                                onlineasm!(*self.asm(); loadd {tmp}, {mem};);
                                tmp
                            }
                        };
                        match op {
                            FloatOp::Add => onlineasm!(*self.asm(); addd {acc}, {acc}, {r};),
                            FloatOp::Sub => onlineasm!(*self.asm(); subd {acc}, {acc}, {r};),
                            FloatOp::Mul => onlineasm!(*self.asm(); muld {acc}, {acc}, {r};),
                            FloatOp::Div => onlineasm!(*self.asm(); divd {acc}, {acc}, {r};),
                            FloatOp::Min => onlineasm!(*self.asm(); dmin {acc}, {acc}, {r};),
                            FloatOp::Max => onlineasm!(*self.asm(); dmax {acc}, {acc}, {r};),
                        }
                        acc
                    }
                };
                match self.loc(*dst, self.def_pos())? {
                    Loc::Reg(p) => {
                        let d = self.fpr_of(p)?;
                        if d != acc {
                            onlineasm!(*self.asm(); moved {d}, {acc};);
                        }
                    }
                    Loc::Slot(s) => {
                        let mem = self.slot_mem(s);
                        onlineasm!(*self.asm(); stored {mem}, {acc};);
                    }
                }
            }
            LirInst::FloatCmp { cmp, dst, lhs, rhs } => {
                let tmp = self.fpr_temp();
                let t = self.write(*dst)?;
                let d = t.reg;
                match (
                    self.loc(*lhs, self.use_pos())?,
                    self.loc(*rhs, self.use_pos())?,
                ) {
                    (Loc::Slot(l), Loc::Slot(r)) => self.spilled_float_cmp(*cmp, d, tmp, l, r),
                    (lhs_loc, rhs_loc) => {
                        let l = match lhs_loc {
                            Loc::Reg(p) => self.fpr_of(p)?,
                            Loc::Slot(s) => {
                                let mem = self.slot_mem(s);
                                onlineasm!(*self.asm(); loadd {tmp}, {mem};);
                                tmp
                            }
                        };
                        let r = match rhs_loc {
                            Loc::Reg(p) => self.fpr_of(p)?,
                            Loc::Slot(s) => {
                                let mem = self.slot_mem(s);
                                onlineasm!(*self.asm(); loadd {tmp}, {mem};);
                                tmp
                            }
                        };
                        match cmp {
                            Cmp::Eq => onlineasm!(*self.asm(); cdeq {d}, {l}, {r};),
                            Cmp::Ne => onlineasm!(*self.asm(); cdnequn {d}, {l}, {r};),
                            Cmp::Lt => onlineasm!(*self.asm(); cdlt {d}, {l}, {r};),
                            Cmp::Le => onlineasm!(*self.asm(); cdlteq {d}, {l}, {r};),
                            Cmp::Gt => onlineasm!(*self.asm(); cdgt {d}, {l}, {r};),
                            Cmp::Ge => onlineasm!(*self.asm(); cdgteq {d}, {l}, {r};),
                        }
                    }
                }
                self.commit(t);
            }
            LirInst::LoadFlonum { dst, obj } => {
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                self.masm.unbox_double_fpr(t.reg, o, T1);
                self.commit(t);
            }
            LirInst::IntToDouble { dst, src } => {
                let s = self.read(*src, T0)?;
                let t = self.write(*dst)?;
                self.masm.int32_to_double_fpr(t.reg, s);
                self.commit(t);
            }
            LirInst::StoreFlonum { obj, src } => {
                let o = self.read(*obj, T0)?;
                let s = self.read(*src, self.fpr_temp())?;
                let mem = self.masm.assembler().mem(o, 0);
                onlineasm!(*self.asm(); stored {mem}, {s};);
            }
            LirInst::BoxDouble { dst, src } => {
                let s = self.read(*src, self.fpr_temp())?;
                let t = self.write(*dst)?;
                self.masm.box_double_fpr(t.reg, s);
                self.commit(t);
            }
            LirInst::Alloc { dst, layout } => self.alloc(*dst, *layout)?,
            LirInst::AllocVectorFill {
                dst,
                size,
                fill,
                exit,
            } => self.alloc_vector_fill(*dst, *size, *fill, *exit)?,
            LirInst::Load { dst, base, offset } => {
                let b = self.read(*base, T0)?;
                let t = self.write(*dst)?;
                let mem = self.masm.assembler().mem(b, *offset);
                onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::Store { base, offset, src } => {
                let b = self.read(*base, T0)?;
                let s = self.read(*src, T1)?;
                let mem = self.masm.assembler().mem(b, *offset);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            LirInst::LoadField { dst, obj, field } => {
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                let mem = self.masm.assembler().mem(o, 8 * *field as i32);
                onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::StoreField { obj, field, src } => {
                let o = self.read(*obj, T0)?;
                let s = self.read(*src, T1)?;
                let mem = self.masm.assembler().mem(o, 8 * *field as i32);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            LirInst::StoreNumberTagged {
                obj,
                offset,
                src,
                kind,
                exit,
            } => {
                // Tag 0 is a fixnum payload, 2 a one-limb BigInt pointer; else deopt. No barrier:
                // the object is fresh with no safepoint since allocation. `kind` carries proofs
                // that skip tests.
                let o = self.read(*obj, T0)?;
                let s = self.read(*src, T3)?;
                let fail = self.exit_label(*exit);
                if self.stress_guard(fail) {
                    // Count the guard anyway to keep stress ordinals stable.
                } else {
                    match kind {
                        NumberStoreKind::Fixnum => {
                            onlineasm!(*self.asm(); move {T1}, 0;);
                            let tag_at = self.masm.assembler().mem(o, *offset as i32);
                            onlineasm!(*self.asm(); storeq {tag_at}, {T1};);
                            onlineasm!(*self.asm(); sxi2q {T1}, {s};);
                            let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                            onlineasm!(*self.asm(); storeq {payload_at}, {T1};);
                        }
                        NumberStoreKind::Number => {
                            let wide = self.masm.label();
                            let done = self.masm.label();
                            self.masm.branch_if_not_fixnum(s, T1, wide);
                            onlineasm!(*self.asm(); move {T1}, 0;);
                            let tag_at = self.masm.assembler().mem(o, *offset as i32);
                            onlineasm!(*self.asm(); storeq {tag_at}, {T1};);
                            onlineasm!(*self.asm(); sxi2q {T1}, {s};);
                            let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                            onlineasm!(*self.asm(); storeq {payload_at}, {T1}; jmp {done};);
                            self.masm.bind(wide);
                            onlineasm!(*self.asm(); move {T1}, 2;);
                            let tag_at = self.masm.assembler().mem(o, *offset as i32);
                            onlineasm!(*self.asm(); storeq {tag_at}, {T1};);
                            let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                            onlineasm!(*self.asm(); storeq {payload_at}, {s};);
                            self.masm.bind(done);
                        }
                        NumberStoreKind::Any => {
                            let wide = self.masm.label();
                            let done = self.masm.label();
                            self.masm.branch_if_not_fixnum(s, T1, wide);
                            onlineasm!(*self.asm(); move {T1}, 0;);
                            let tag_at = self.masm.assembler().mem(o, *offset as i32);
                            onlineasm!(*self.asm(); storeq {tag_at}, {T1};);
                            onlineasm!(*self.asm(); sxi2q {T1}, {s};);
                            let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                            onlineasm!(*self.asm(); storeq {payload_at}, {T1}; jmp {done};);
                            self.masm.bind(wide);
                            self.branch_unless(Test::Class(ClassRef::BIGINT), s, fail)?;
                            onlineasm!(*self.asm(); move {T1}, 2;);
                            let tag_at = self.masm.assembler().mem(o, *offset as i32);
                            onlineasm!(*self.asm(); storeq {tag_at}, {T1};);
                            let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                            onlineasm!(*self.asm(); storeq {payload_at}, {s};);
                            self.masm.bind(done);
                        }
                    }
                }
            }
            LirInst::LoadNumberFixnum {
                dst,
                obj,
                offset,
                exit,
            } => {
                // Guards the Number tag (0 = fixnum), then sign-extends the payload.
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                let fail = self.exit_label(*exit);
                if !self.stress_guard(fail) {
                    let tag_at = self.masm.assembler().mem(o, *offset as i32);
                    onlineasm!(*self.asm(); loadq {T1}, {tag_at}; bqneq {T1}, 0, {fail};);
                    let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                    onlineasm!(*self.asm(); loadq {T1}, {payload_at};);
                    onlineasm!(*self.asm(); sxi2q {t.reg}, {T1};);
                }
                self.commit(t);
            }
            LirInst::LoadNumberWide {
                dst,
                obj,
                offset,
                exit,
            } => {
                let o = self.read(*obj, T0)?;
                let t = self.write(*dst)?;
                let fail = self.exit_label(*exit);
                if !self.stress_guard(fail) {
                    let fixnum = self.masm.label();
                    let zero = self.masm.label();
                    let have = self.masm.label();
                    let nonnegative = self.masm.label();
                    let valid = self.masm.label();
                    let done = self.masm.label();
                    let tag_at = self.masm.assembler().mem(o, *offset as i32);
                    onlineasm!(*self.asm(); loadq {T1}, {tag_at}; bqeq {T1}, 0, {fixnum};);
                    onlineasm!(*self.asm(); bqneq {T1}, 2, {fail};);
                    let ptr_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                    onlineasm!(*self.asm(); loadq {T3}, {ptr_at};);
                    let word_at = self.masm.assembler().mem(T3, 0);
                    onlineasm!(*self.asm(); loadq {T1}, {word_at}; zxi2q {T0}, {T1};);
                    onlineasm!(*self.asm(); bqa {T0}, 1, {fail};);
                    onlineasm!(*self.asm(); bqeq {T0}, 0, {zero};);
                    let limb_at = self.masm.assembler().mem(T3, 8);
                    onlineasm!(*self.asm(); loadq {T0}, {limb_at}; jmp {have};);
                    self.masm.bind(zero);
                    onlineasm!(*self.asm(); move {T0}, 0;);
                    self.masm.bind(have);
                    onlineasm!(*self.asm();
                        move {T3}, {T1};
                        urshiftq {T3}, 32;
                        andq {T3}, {T3}, 1;
                        negq {T3};
                        xorq {T0}, {T0}, {T3};
                        subq {T0}, {T0}, {T3};
                    );
                    onlineasm!(*self.asm(); btqz {T3}, {nonnegative}; bqgt {T0}, 0, {fail}; jmp {valid};);
                    self.masm.bind(nonnegative);
                    onlineasm!(*self.asm(); bqlt {T0}, 0, {fail};);
                    self.masm.bind(valid);
                    onlineasm!(*self.asm(); move {t.reg}, {T0}; jmp {done};);
                    self.masm.bind(fixnum);
                    let payload_at = self.masm.assembler().mem(o, *offset as i32 + 8);
                    onlineasm!(*self.asm(); loadq {T1}, {payload_at}; sxi2q {t.reg}, {T1};);
                    self.masm.bind(done);
                }
                self.commit(t);
            }
            LirInst::MulWide64 {
                dst_lo,
                dst_hi,
                lhs,
                rhs,
            } => {
                // Signed 64x64 to 128: multiply magnitudes with four 32-bit partial products,
                // negating when exactly one operand was negative.
                let (fl, fh) = self.wide_enter();
                let l = self.read(*lhs, T0)?;
                let r = self.read(*rhs, T1)?;
                onlineasm!(*self.asm();
                    move {T2}, {l};
                    move {T3}, {r};
                    move {fl}, {T2};
                    rshiftq {fl}, 63;
                    move {fh}, {T3};
                    rshiftq {fh}, 63;
                    xorq {T2}, {T2}, {fl};
                    subq {T2}, {T2}, {fl};
                    xorq {T3}, {T3}, {fh};
                    subq {T3}, {T3}, {fh};
                    xorq {fl}, {fl}, {fh};
                    move {fh}, {T2};
                    urshiftq {fh}, 32;
                    move {T0}, {T3};
                    urshiftq {T0}, 32;
                    zxi2q {T2}, {T2};
                    zxi2q {T3}, {T3};
                    move {T1}, {T2};
                    mulq {T1}, {T1}, {T3};
                    mulq {T2}, {T2}, {T0};
                    mulq {T3}, {fh}, {T3};
                    mulq {fh}, {fh}, {T0};
                    addq {T2}, {T2}, {T3};
                    cqb {T0}, {T2}, {T3};
                    move {T3}, {T2};
                    urshiftq {T3}, 32;
                    addq {fh}, {fh}, {T3};
                    addq {fh}, {fh}, {T0};
                    lshiftq {T2}, 32;
                    // `addqs` sets the carry on every target; plain `addq` does not on AArch64.
                    addqs {T1}, {T1}, {T2};
                    adcq {fh}, 0;
                );
                let positive = self.masm.label();
                onlineasm!(*self.asm(); btqz {fl}, {positive};);
                onlineasm!(*self.asm();
                    cqneq {T0}, {T1}, 0;
                    negq {T1};
                    negq {fh};
                    subq {fh}, {fh}, {T0};
                );
                self.masm.bind(positive);
                // Copy results out before restoring the pair: a destination may be in it.
                onlineasm!(*self.asm(); move {T0}, {T1}; move {T3}, {fh};);
                self.wide_leave();
                self.write_wide(*dst_lo, *dst_hi, T0, T3)?;
            }
            LirInst::WideAdd {
                dst_lo,
                dst_hi,
                lhs_lo,
                lhs_hi,
                rhs_lo,
                rhs_hi,
                exit,
            }
            | LirInst::WideSub {
                dst_lo,
                dst_hi,
                lhs_lo,
                lhs_hi,
                rhs_lo,
                rhs_hi,
                exit,
            } => {
                let is_add = matches!(inst, LirInst::WideAdd { .. });
                let fail = self.exit_label(*exit);
                if self.stress_guard(fail) {
                    return Ok(());
                }
                self.read_wide4(*lhs_lo, *lhs_hi, *rhs_lo, *rhs_hi)?;
                if is_add {
                    // OF after the carrying high add is the i128 signed overflow.
                    onlineasm!(*self.asm();
                        addqs {T2}, {T0}, {T2};
                        adcq {T3}, {T1};
                        bo {fail};
                    );
                    self.write_wide(*dst_lo, *dst_hi, T2, T3)?;
                } else {
                    onlineasm!(*self.asm();
                        subqs {T2}, {T0}, {T2};
                        sbcq {T1}, {T3};
                        bo {fail};
                    );
                    self.write_wide(*dst_lo, *dst_hi, T2, T1)?;
                }
            }
            LirInst::WideCmp {
                cmp,
                dst,
                lhs_lo,
                lhs_hi,
                rhs_lo,
                rhs_hi,
            } => {
                self.read_wide4(*lhs_lo, *lhs_hi, *rhs_lo, *rhs_hi)?;
                let low = self.masm.label();
                let done = self.masm.label();
                // High limbs compare signed; if equal, low limbs compare unsigned.
                onlineasm!(*self.asm(); bqeq {T1}, {T3}, {low};);
                wide_cmp_set(self.masm, *cmp, false, T1, T1, T3);
                onlineasm!(*self.asm(); jmp {done};);
                self.masm.bind(low);
                wide_cmp_set(self.masm, *cmp, true, T1, T0, T2);
                self.masm.bind(done);
                let t = self.write(*dst)?;
                self.mov(t.reg, T1);
                self.commit(t);
            }
            LirInst::WideShift {
                op,
                dst_lo,
                dst_hi,
                src_lo,
                src_hi,
                amount,
            } => {
                let amount = *amount;
                let lo = self.read(*src_lo, T0)?;
                if lo != T0 {
                    onlineasm!(*self.asm(); move {T0}, {lo};);
                }
                let hi = self.read(*src_hi, T1)?;
                if hi != T1 {
                    onlineasm!(*self.asm(); move {T1}, {hi};);
                }
                self.emit_wide_shift(*op, amount);
                self.write_wide(*dst_lo, *dst_hi, T2, T3)?;
            }
            LirInst::WideExtend {
                dst_lo,
                dst_hi,
                src,
            } => {
                let s = self.read(*src, T0)?;
                if s != T0 {
                    onlineasm!(*self.asm(); move {T0}, {s};);
                }
                onlineasm!(*self.asm(); move {T1}, {T0}; rshiftq {T1}, 63;);
                self.write_wide(*dst_lo, *dst_hi, T0, T1)?;
            }
            LirInst::WideSplit {
                dst,
                src_lo,
                src_hi,
                high,
            } => {
                let src = if *high { *src_hi } else { *src_lo };
                let s = self.read(src, T0)?;
                let t = self.write(*dst)?;
                if t.reg != s {
                    self.mov(t.reg, s);
                }
                self.commit(t);
            }
            LirInst::BoxInt128 {
                dst,
                src_lo,
                src_hi,
            } => {
                let lo = self.read(*src_lo, T0)?;
                if lo != T0 {
                    onlineasm!(*self.asm(); move {T0}, {lo};);
                }
                let hi = self.read(*src_hi, T1)?;
                if hi != T1 {
                    onlineasm!(*self.asm(); move {T1}, {hi};);
                }
                self.box_int128_t0_t1(*dst)?;
            }
            LirInst::BoxUInt64 { dst, src } => {
                let lo = self.read(*src, T0)?;
                if lo != T0 {
                    onlineasm!(*self.asm(); move {T0}, {lo};);
                }
                onlineasm!(*self.asm(); move {T1}, 0;);
                self.box_int128_t0_t1(*dst)?;
            }
            LirInst::LoadFree {
                dst,
                closure,
                index,
            } => {
                let c = self.read(*closure, T0)?;
                let t = self.write(*dst)?;
                let disp = sabi::CLOSURE_FREE as i32 + 8 * *index as i32;
                let mem = self.masm.assembler().mem(c, disp);
                onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::StoreFree {
                closure,
                index,
                src,
            } => {
                let c = self.read(*closure, T0)?;
                let s = self.read(*src, T1)?;
                let disp = sabi::CLOSURE_FREE as i32 + 8 * *index as i32;
                let mem = self.masm.assembler().mem(c, disp);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            LirInst::LoadReturned { dst, index, kind } => {
                // The popped callee's values sit above this frame, at `fp[2 + index]`.
                let t = self.write(*dst)?;
                let disp = 8 * self.frame_words as i32 + 16 + 8 * *index as i32;
                match kind {
                    ReturnedKind::Value => {
                        let mem = self.masm.assembler().mem(SFP, disp);
                        onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                    }
                    ReturnedKind::Addr => {
                        self.masm.lea_disp(t.reg, SFP, disp);
                    }
                    ReturnedKind::Count => {
                        let skip = i64::from(*index);
                        onlineasm!(*self.asm(); subp {t.reg}, {AC}, {skip};);
                    }
                }
                self.commit(t);
            }
            LirInst::LoadCell { dst, cell } => {
                let c = self.read(*cell, T0)?;
                let t = self.write(*dst)?;
                let mem = self.masm.assembler().mem(c, 0);
                onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::StoreCell { cell, src } => {
                let c = self.read(*cell, T0)?;
                let s = self.read(*src, T1)?;
                let mem = self.masm.assembler().mem(c, 0);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            LirInst::WriteBarrier { obj, value } => {
                let _ = value;
                let o = self.read(*obj, T0)?;
                let (slow, join) = (self.masm.label(), self.masm.label());
                self.gc.emit_unlogged_check(self.masm, o, T1, T2, slow);
                self.masm.bind(join);
                self.deferred.push(Deferred::Barrier {
                    slow,
                    join,
                    obj: o,
                    preserve: &[],
                });
            }
            LirInst::LoadElement { dst, vector, index } => {
                let v = self.read(*vector, T0)?;
                let i = self.read(*index, T1)?;
                let t = self.write(*dst)?;
                let mem = self.masm.assembler().mem_indexed(v, i, 8, 8);
                onlineasm!(*self.asm(); loadq {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::StoreElement { vector, index, src } => {
                let v = self.read(*vector, T0)?;
                let i = self.read(*index, T1)?;
                let s = self.read(*src, T2)?;
                let mem = self.masm.assembler().mem_indexed(v, i, 8, 8);
                onlineasm!(*self.asm(); storeq {mem}, {s};);
            }
            LirInst::StringRef {
                dst,
                string,
                index,
                exit,
            } => {
                let fail = self.exit_label(*exit);
                let obj = self.read(*string, T0)?;
                let idx = self.read(*index, T1)?;
                // The stringbuf header's class says narrow (1 byte) or wide (4-byte `char`).
                let sb_at = self.masm.assembler().mem(obj, 0);
                onlineasm!(*self.asm(); loadq {T2}, {sb_at};);
                let hdr_at = self.masm.assembler().mem(T2, -8);
                onlineasm!(*self.asm();
                    loadq {T3}, {hdr_at};
                    andq {T3}, {T3}, {sabi::CLASS_ID_MASK as i64};
                );
                let wide = self.masm.label();
                let ready = self.masm.label();
                onlineasm!(*self.asm();
                    bqeq {T3}, {builtin_class_ids::STRINGBUF_WIDE as i64}, {wide};
                    bqneq {T3}, {builtin_class_ids::STRINGBUF_NARROW as i64}, {fail};
                );
                let start_at = self.masm.assembler().mem(obj, 8);
                onlineasm!(*self.asm();
                    loadq {T0}, {start_at};
                    addp {T2}, {T2}, {sabi::STRINGBUF_DATA as i64};
                    addp {T2}, {T2}, {T0};
                    addp {T2}, {T2}, {idx};
                );
                let mem = self.masm.assembler().mem(T2, 0);
                onlineasm!(*self.asm();
                    loadb {T3}, {mem};
                    jmp {ready};
                );
                // Wide: `start` and the index count characters, so both are scaled.
                self.masm.bind(wide);
                onlineasm!(*self.asm();
                    loadq {T0}, {start_at};
                    move {T3}, {idx};
                    addp {T3}, {T3}, {T0};
                    lshiftq {T3}, 2;
                    addp {T2}, {T2}, {sabi::STRINGBUF_DATA as i64};
                    addp {T2}, {T2}, {T3};
                );
                let wide_mem = self.masm.assembler().mem(T2, 0);
                onlineasm!(*self.asm(); loadi {T3}, {wide_mem};);
                self.masm.bind(ready);
                onlineasm!(*self.asm();
                    lshiftq {T3}, 16;
                    orq {T3}, {T3}, {crate::runtime::objectmodel::Value::CHAR_TAG};
                );
                let t = self.write(*dst)?;
                self.mov(t.reg, T3);
                self.commit(t);
            }
            LirInst::LoadByte { dst, base, index } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let t = self.write(*dst)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                onlineasm!(*self.asm(); loadb {t.reg}, {mem};);
                self.commit(t);
            }
            LirInst::StoreByte { base, index, src } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let s = self.read(*src, T2)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                onlineasm!(*self.asm(); storeb {mem}, {s};);
            }
            LirInst::StoreBytes {
                elem,
                base,
                index,
                src,
            } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let s = self.read(*src, T2)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                // Swap in a scratch copy so the source keeps its value.
                let v = if elem.big_endian {
                    self.mov(T2, s);
                    match elem.bytes {
                        2 => onlineasm!(*self.asm(); bswapi {T2}, {T2}; urshifti {T2}, 16;),
                        4 => onlineasm!(*self.asm(); bswapi {T2}, {T2};),
                        _ => onlineasm!(*self.asm(); bswapq {T2}, {T2};),
                    }
                    T2
                } else {
                    s
                };
                match elem.bytes {
                    1 => onlineasm!(*self.asm(); storeb {mem}, {v};),
                    2 => onlineasm!(*self.asm(); storeh {mem}, {v};),
                    4 => onlineasm!(*self.asm(); storei {mem}, {v};),
                    _ => onlineasm!(*self.asm(); storeq {mem}, {v};),
                }
            }
            LirInst::StoreFloat {
                single,
                base,
                index,
                src,
            } => {
                let b = self.read(*base, T0)?;
                let i = self.read(*index, T1)?;
                let tmp = self.fpr_temp();
                let s = self.read(*src, tmp)?;
                let mem = self.masm.assembler().mem_indexed(b, i, 1, 0);
                if *single {
                    onlineasm!(*self.asm(); cd2f {tmp}, {s}; storef {mem}, {tmp};);
                } else {
                    onlineasm!(*self.asm(); stored {mem}, {s};);
                }
            }
            LirInst::SlotGet {
                dst,
                obj,
                meta,
                exit,
            } => self.slot_get(*dst, *obj, *meta, *exit)?,
            LirInst::SlotPut {
                obj,
                src,
                meta,
                exit,
            } => self.slot_put(*obj, *src, *meta, *exit)?,
            LirInst::Call {
                target,
                args,
                rv,
                safepoint,
                exit,
                values,
                lazy,
            } => self.call(*target, args, *rv, Some(*safepoint), *exit, *values, *lazy)?,
            LirInst::Poll { safepoint, lazy } => self.poll(*safepoint, *lazy)?,
        }
        Ok(())
    }

    /// The fixed pair for the two-limb multiply (`t0:t2`). Both are pool registers,
    /// saved by [`Emitter::wide_enter`].
    fn wide_pair(&self) -> (MReg, MReg) {
        (onlineasm::regs::t0, onlineasm::regs::t2)
    }

    fn wide_enter(&mut self) -> (MReg, MReg) {
        let (lo, hi) = self.wide_pair();
        onlineasm!(*self.asm(); push {lo}; push {hi};);
        (lo, hi)
    }

    /// Restores the pair. Stack use balances because no wide operation with a deopt
    /// exit uses it.
    fn wide_leave(&mut self) {
        let (lo, hi) = self.wide_pair();
        onlineasm!(*self.asm(); pop {hi}; pop {lo};);
    }

    /// Reads four i64 words into `T0..T3`, in order.
    fn read_wide4(&mut self, a_lo: VReg, a_hi: VReg, b_lo: VReg, b_hi: VReg) -> Result<(), String> {
        for (vreg, temp) in [(a_lo, T0), (a_hi, T1), (b_lo, T2), (b_hi, T3)] {
            let got = self.read(vreg, temp)?;
            if got != temp {
                self.mov(temp, got);
            }
        }
        Ok(())
    }

    /// `write`'s temporary is `T2`, so the low word is committed before the high one
    /// is read; `hi` must not be `T2`.
    fn write_wide(&mut self, dst_lo: VReg, dst_hi: VReg, lo: MReg, hi: MReg) -> Result<(), String> {
        let t = self.write(dst_lo)?;
        self.mov(t.reg, lo);
        self.commit(t);
        let t = self.write(dst_hi)?;
        self.mov(t.reg, hi);
        self.commit(t);
        Ok(())
    }

    /// Branches to `fail` unless `test` holds for `s`. `s` is a GPR. It may be
    /// `T0`, and `T1`/`T2` are scratch.
    fn branch_unless(&mut self, test: Test, s: MReg, fail: Label) -> Result<(), String> {
        match test {
            Test::Fixnum => self.masm.branch_if_not_fixnum(s, T1, fail),
            Test::FitsI32 => onlineasm!(*self.asm();
                sxi2q {T1}, {s};
                bqneq {T1}, {s}, {fail};
            ),
            Test::Flonum => self.masm.branch_if_not_double(s, T1, fail),
            Test::Pair => self
                .masm
                .branch_not_heap_class(s, ClassRef::PAIR.class_id(), T1, fail),
            Test::Class(class) => self
                .masm
                .branch_not_heap_class(s, class.class_id(), T1, fail),
            Test::Bytevector => self.masm.branch_if_not_bytevector(s, T1, fail),
            Test::Heap => self.masm.branch_if_not_cell(s, T1, fail),
            Test::Char => {
                let ok = self.masm.label();
                self.masm.branch_if_char(s, T1, T2, ok);
                onlineasm!(*self.asm(); jmp {fail};);
                self.masm.bind(ok);
            }
            Test::Boolean => {
                let ok = self.masm.label();
                onlineasm!(*self.asm(); bqeq {s}, {crate::runtime::objectmodel::Value::VALUE_TRUE}, {ok};);
                onlineasm!(*self.asm(); bqneq {s}, {crate::runtime::objectmodel::Value::VALUE_FALSE}, {fail};);
                self.masm.bind(ok);
            }
            Test::Number => {
                let ok = self.masm.label();
                let try_rational = self.masm.label();
                let try_complex = self.masm.label();
                self.masm.branch_if_fixnum(s, T1, ok);
                self.masm.branch_if_double(s, T1, ok);
                self.masm
                    .branch_not_heap_class(s, builtin_class_ids::BIGINT, T1, try_rational);
                onlineasm!(*self.asm(); jmp {ok};);
                self.masm.bind(try_rational);
                self.masm
                    .branch_not_heap_class(s, builtin_class_ids::RATIONAL, T1, try_complex);
                onlineasm!(*self.asm(); jmp {ok};);
                self.masm.bind(try_complex);
                self.masm
                    .branch_not_heap_class(s, builtin_class_ids::COMPLEX, T1, fail);
                self.masm.bind(ok);
            }
            Test::Code(code) | Test::CodeOfClosure(code) => {
                // Check for a closure first so its code-block field is a word to compare.
                let slot = self.code_slot(code)?;
                if matches!(test, Test::Code(_)) {
                    self.masm
                        .branch_not_heap_class(s, ClassRef::CLOSURE.class_id(), T1, fail);
                }
                let block_at = self
                    .masm
                    .assembler()
                    .mem(s, sabi::CLOSURE_CODE_BLOCK as i32);
                onlineasm!(*self.asm(); loadq {T1}, {block_at};);
                self.load_constant(T2, T2, slot)?;
                onlineasm!(*self.asm(); bqneq {T1}, {T2}, {fail};);
            }
            Test::NotInvalid => self.branch_invalid(fail),
            Test::Unwatched => {
                let watch = self
                    .masm
                    .assembler()
                    .mem(s, crate::runtime::variable::WATCH_OFFSET);
                onlineasm!(*self.asm(); loadq {T1}, {watch}; bqneq {T1}, 0, {fail};);
            }
        }
        Ok(())
    }

    fn branch_invalid(&mut self, fail: Label) {
        self.masm.load_import(T0, ImportKey::InvalidWord);
        let mem = self.masm.assembler().mem(T0, 0);
        onlineasm!(*self.asm(); loadi {T0}, {mem}; bqneq {T0}, 0, {fail};);
    }

    fn alloc(&mut self, dst: VReg, layout: AllocLayout) -> Result<(), String> {
        let (header, payload_words, length_word): (u64, usize, Option<u64>) = match layout {
            AllocLayout::Pair => (header_word(ClassRef::PAIR.class_id()), 2, None),
            AllocLayout::Flonum => (header_word(builtin_class_ids::FLONUM), 1, None),
            AllocLayout::Closure { free, .. } => (
                header_word(ClassRef::CLOSURE.class_id()),
                sabi::CLOSURE_SIZE / 8 + free as usize,
                None,
            ),
            AllocLayout::Env { slots } => (
                header_word(ClassRef::ENV_RECORD.class_id()),
                1 + slots as usize,
                Some(slots as u64),
            ),
            AllocLayout::Vector { len } => (
                header_word(ClassRef::VECTOR.class_id()),
                1 + len as usize,
                Some(len as u64),
            ),
            AllocLayout::Tuple { len } => (
                header_word(ClassRef::TUPLE.class_id()),
                1 + len as usize,
                Some(len as u64),
            ),
            // Payload `[class descriptor, storage]`, stored before any safepoint.
            AllocLayout::Instance { class, slots } => {
                if class == 0 || class > crate::heap::object::MAX_CLASS_ID {
                    return Err(format!("alloc.instance names class {class}"));
                }
                let _ = slots;
                (header_word(class), 2, None)
            }
            // Word 0 packs the layout stamp (low 32) and value count (high 32), which the
            // GC hooks read before tracing.
            AllocLayout::SlotStorage { header, stamp, len } => (
                header,
                1 + len as usize,
                Some((u64::from(len) << 32) | u64::from(stamp)),
            ),
            // No length word: the class header tells the collector how to trace.
            AllocLayout::Rational => (header_word(ClassRef::RATIONAL.class_id()), 4, None),
        };
        let bytes = sabi::OBJECT_HEADER_BYTES + 8 * payload_words;
        let t = self.write(dst)?;
        let obj = t.reg;
        let pending = self
            .gc
            .emit_alloc(self.masm, AllocSize::Bytes(bytes), header, obj, T0, T1);
        let (slow, join) = pending.labels();
        self.deferred.push(Deferred::Alloc {
            slow,
            join,
            obj,
            size: AllocDeferred::Bytes(bytes),
            header,
            saves: self.slow_saves(dst, &[])?,
        });
        if let Some(n) = length_word {
            onlineasm!(*self.asm(); move {T0}, {n as i64};);
            let mem = self.masm.assembler().mem(obj, 0);
            onlineasm!(*self.asm(); storeq {mem}, {T0};);
        }
        if let AllocLayout::Closure { code, free } = layout {
            self.init_closure(obj, code, free)?;
        }
        self.commit(t);
        Ok(())
    }

    /// Writes the non-free closure fields, as the baseline `closure` template does.
    /// `StoreFree`s fill the free variables before any safepoint.
    fn init_closure(&mut self, obj: MReg, code: CodeRef, free: u32) -> Result<(), String> {
        let slot = self.code_slot(code)?;
        self.masm
            .load_import(T0, ImportKey::Runtime(RuntimeSym::InterpreterEnter));
        let code_at = self.masm.assembler().mem(obj, sabi::CLOSURE_CODE as i32);
        onlineasm!(*self.asm(); storeq {code_at}, {T0};);
        self.load_constant(T1, T1, slot)?;
        let block_at = self
            .masm
            .assembler()
            .mem(obj, sabi::CLOSURE_CODE_BLOCK as i32);
        onlineasm!(*self.asm(); storeq {block_at}, {T1};);
        let meta = self
            .masm
            .assembler()
            .mem(T1, sabi::CODE_BLOCK_METADATA as i32);
        onlineasm!(*self.asm(); loadq {T0}, {meta};);
        let meta_at = self.masm.assembler().mem(obj, sabi::CLOSURE_META as i32);
        onlineasm!(*self.asm(); storeq {meta_at}, {T0};);
        onlineasm!(*self.asm(); move {T0}, {free as i64};);
        let nfree_at = self.masm.assembler().mem(obj, sabi::CLOSURE_NFREE as i32);
        onlineasm!(*self.asm(); storeq {nfree_at}, {T0};);
        Ok(())
    }

    /// `safepoint` is `None` for a tail call, which only frame calls can be.
    fn call(
        &mut self,
        target: CallTarget,
        args: &[VReg],
        rv: Option<VReg>,
        safepoint: Option<SafePoint>,
        exit: Option<DeoptExit>,
        values: ReturnValues,
        lazy: Option<DeoptExit>,
    ) -> Result<(), String> {
        match target {
            CallTarget::Known(code) => {
                self.frame_call_known(code, args, safepoint, values, exit, lazy)
            }
            CallTarget::Generic => self.frame_call(args, safepoint, values, exit, lazy),
            CallTarget::Helper(_) | CallTarget::Prim(_) | CallTarget::PrimN(_)
                if safepoint.is_none() =>
            {
                Err("only a frame call can be a tail call".to_string())
            }
            CallTarget::Helper(helper) => self.helper_call(helper, args, rv, exit),
            CallTarget::Prim(prim) => self.prim_call(prim, args, exit),
            CallTarget::PrimN(prim) => self.prim_n_call(prim, args, rv, exit),
        }
    }

    /// The callee frame goes at `fp[frame_words]`; with no `safepoint` it is a tail
    /// call that replaces this frame's arguments.
    fn frame_call(
        &mut self,
        args: &[VReg],
        safepoint: Option<SafePoint>,
        values: ReturnValues,
        exit: Option<DeoptExit>,
        lazy: Option<DeoptExit>,
    ) -> Result<(), String> {
        self.frame_call_common(None, args, safepoint, values, exit, false, lazy)
    }

    /// `checked` marks a profile-named entry: a code block mismatch falls back to
    /// the generic tail path, since a tail-call frame cannot deopt.
    fn tail_call(
        &mut self,
        target: CallTarget,
        args: &[VReg],
        checked: bool,
    ) -> Result<(), String> {
        match target {
            CallTarget::Known(code) => self.frame_call_common(
                Some(code),
                args,
                None,
                ReturnValues::Ignore,
                None,
                checked,
                None,
            ),
            CallTarget::Generic => {
                self.frame_call_common(None, args, None, ReturnValues::Ignore, None, false, None)
            }
            _ => Err("only a frame call can be a tail call".to_string()),
        }
    }

    /// A call to known code block `code`: the entry comes from the constant table,
    /// skipping the closure's `code` load and the baseline redirect.
    fn frame_call_known(
        &mut self,
        code: CodeRef,
        args: &[VReg],
        safepoint: Option<SafePoint>,
        values: ReturnValues,
        exit: Option<DeoptExit>,
        lazy: Option<DeoptExit>,
    ) -> Result<(), String> {
        self.frame_call_common(Some(code), args, safepoint, values, exit, false, lazy)
    }

    fn frame_call_common(
        &mut self,
        known: Option<CodeRef>,
        args: &[VReg],
        safepoint: Option<SafePoint>,
        values: ReturnValues,
        exit: Option<DeoptExit>,
        checked: bool,
        lazy: Option<DeoptExit>,
    ) -> Result<(), String> {
        let tail = safepoint.is_none();
        let callee = 8 * self.frame_words as i32;
        let mut closure = None;

        for i in (1..args.len()).chain(0..args.len().min(1)) {
            let r = self.read(args[i], T0)?;
            let mem = self.masm.assembler().mem(SFP, callee + 8 * (1 + i as i32));
            onlineasm!(*self.asm(); storeq {mem}, {r};);
            if i == 0 {
                closure = Some(r);
            }
        }

        if tail {
            let fallback = if checked {
                let code = known.ok_or("a checked tail call needs a known target")?;
                let mismatch = self.masm.label();
                let callee_value = self.read(args[0], T0)?;
                self.masm.branch_not_heap_class(
                    callee_value,
                    builtin_class_ids::CLOSURE,
                    T1,
                    mismatch,
                );
                let slot = self.code_slot(code)?;
                self.load_constant(T1, T1, slot)?;
                let block_at = self
                    .masm
                    .assembler()
                    .mem(callee_value, sabi::CLOSURE_CODE_BLOCK as i32);
                onlineasm!(*self.asm();
                    loadq {T2}, {block_at};
                    bqneq {T1}, {T2}, {mismatch};
                );
                Some(mismatch)
            } else {
                None
            };

            for i in 0..args.len() as i32 {
                let from = self.masm.assembler().mem(SFP, callee + 8 * (1 + i));
                onlineasm!(*self.asm(); loadq {T0}, {from};);
                let to = self.masm.assembler().mem(SFP, 8 * (1 + i));
                onlineasm!(*self.asm(); storeq {to}, {T0};);
            }

            self.set_cp_from_closure_arg(args, callee)?;
            let argc = args.len() as i64 - 1;
            onlineasm!(*self.asm(); move {AC}, {argc};);
            self.enter_frame_target(known)?;

            if let Some(mismatch) = fallback {
                self.masm.bind(mismatch);
                for i in 0..args.len() as i32 {
                    let from = self.masm.assembler().mem(SFP, callee + 8 * (1 + i));
                    onlineasm!(*self.asm(); loadq {T0}, {from};);
                    let to = self.masm.assembler().mem(SFP, 8 * (1 + i));
                    onlineasm!(*self.asm(); storeq {to}, {T0};);
                }
                self.set_cp_from_closure_arg(args, callee)?;
                onlineasm!(*self.asm(); move {AC}, {argc};);
                self.enter_frame_target(None)?;
            }
            return Ok(());
        }
        let safepoint = safepoint.ok_or("a call without a safepoint")?;
        let ra = self.masm.label();
        let livemask = self.livemask(safepoint)?;
        self.label_addr(T1, ra);
        let ra_slot = self.masm.assembler().mem(SFP, callee);
        onlineasm!(*self.asm(); storeq {ra_slot}, {T1};);
        if let Some(from) = closure {
            let cp = self.gpr_of(arch::CP)?;
            if from != cp {
                self.mov(cp, from);
            }
        }
        let argc = args.len() as i64 - 1;
        onlineasm!(*self.asm(); move {AC}, {argc};);
        self.masm.lea_disp(SFP, SFP, callee);
        self.enter_frame_target(known)?;

        let mut take_labels = None;
        let target = match values {
            ReturnValues::Error => HeaderTarget::Runtime(RuntimeSym::ValuesError),
            ReturnValues::Ignore => HeaderTarget::Label(ra),
            ReturnValues::Forward => {
                let exit = exit.ok_or("a forwarded return point has no deopt exit")?;
                let label = self.masm.label();
                self.deferred.push(Deferred::Returned {
                    exit,
                    label,
                    callee,
                });
                HeaderTarget::Label(label)
            }
            ReturnValues::Take(_) | ReturnValues::TakeRest(_) => {
                let exit = exit.ok_or("a forwarded return point has no deopt exit")?;
                let wrong = self.masm.label();
                self.deferred.push(Deferred::Returned {
                    exit,
                    label: wrong,
                    callee,
                });
                let taken = self.masm.label();
                take_labels = Some((taken, wrong));
                HeaderTarget::Label(taken)
            }
        };
        self.rp_header(ra, target, livemask);
        let state = self.func.safepoints[safepoint].frame;
        self.return_sites.push((ra, state));
        if let Some(exit) = lazy {
            // The shadow return point copies this header for stack walkers, then deopts.
            // Only a single-value point that raises on many keeps `values_error`.
            let shadow = self.masm.label();
            let shadow_target = match target {
                HeaderTarget::Runtime(sym) => HeaderTarget::Runtime(sym),
                HeaderTarget::Label(_) => HeaderTarget::Label(shadow),
            };
            self.deferred.push(Deferred::LazyReturn {
                exit,
                shadow,
                target: shadow_target,
                livemask,
                callee,
            });
            self.lazy_returns.push((ra, shadow));
            if matches!(shadow_target, HeaderTarget::Label(_)) {
                self.return_sites.push((shadow, state));
            }
        }
        let join = self.masm.label();
        if let (ReturnValues::Take(count) | ReturnValues::TakeRest(count), Some((taken, wrong))) =
            (values, take_labels)
        {
            let rest = matches!(values, ReturnValues::TakeRest(_));
            let fits = if rest { count <= 1 } else { count == 1 };

            if !fits || count == 0 {
                let slot2 = self.masm.assembler().mem(SFP, 16);
                onlineasm!(*self.asm(); storeq {slot2}, {RV};);
            }
            if !fits {
                onlineasm!(*self.asm();
                    move {AC}, 1;
                    jmp {wrong};
                );
            } else if rest {
                onlineasm!(*self.asm(); move {AC}, 1;);
            }
            self.deferred.push(Deferred::Taken {
                label: taken,
                join,
                wrong,
                count,
                rest,
            });
        }
        self.masm.bind(join);
        self.masm.lea_disp(SFP, SFP, -callee);
        Ok(())
    }

    fn enter_frame_target(&mut self, known: Option<CodeRef>) -> Result<(), String> {
        match known {
            Some(code) => self.enter_known(code),
            None => {
                emit_enter_callee(self.masm);
                Ok(())
            }
        }
    }

    fn enter_known(&mut self, code: CodeRef) -> Result<(), String> {
        if code.index() == 0 {
            let entry = self.entry;
            onlineasm!(*self.asm(); jmp {entry};);
            return Ok(());
        }
        let slot = self.code_slot(code)?;
        self.load_constant(T0, T0, slot)?;
        let entry = self.masm.assembler().mem(T0, sabi::CODE_BLOCK_ENTRY as i32);
        let interpreted = self.masm.label();
        onlineasm!(*self.asm();
            loadp {T1}, {entry};
            btpz {T1}, {interpreted};
            bpeq {T1}, -1, {interpreted};
            jmp {T1};
        );
        self.masm.bind(interpreted);
        emit_enter_callee(self.masm);
        Ok(())
    }

    fn prim_n_call(
        &mut self,
        prim: PrimRef,
        args: &[VReg],
        rv: Option<VReg>,
        exit: Option<DeoptExit>,
    ) -> Result<(), String> {
        let exit = exit.ok_or("a primitive call has no deopt exit")?;
        let fail = self.exit_label(exit);
        let area = 8 * (self.frame_words as i32 + 2);
        for (i, &arg) in args.iter().enumerate() {
            let r = self.read(arg, T0)?;
            let mem = self.masm.assembler().mem(SFP, area + 8 * i as i32);
            onlineasm!(*self.asm(); storeq {mem}, {r};);
        }
        self.masm.lea_disp(T3, SFP, area);
        let result = match rv {
            Some(_) => OpResult::Reg(self.gpr_of(self.regs.rv)?),
            None => OpResult::Reg(T0),
        };
        let call = OperationCall {
            target: OpTarget::Runtime(RuntimeExtern::OptPrimN),
            args: smallvec::smallvec![
                OpArg::Imm(prim.index() as i64),
                OpArg::Reg(T3),
                OpArg::Imm(args.len() as i64)
            ],
            preserve: smallvec::SmallVec::new(),
            result,
            checks_error: true,
            cont: OpContinue::Next,
        };
        emit_operation_call(
            self.masm,
            &call,
            &[],
            &mut |_: &mut Masm, _: OpArg, _: MReg| {
                unreachable!("the packed call's arguments are immediates and a register")
            },
        );
        onlineasm!(*self.asm(); bqneq {ERROR_REG}, 0, {fail};);
        Ok(())
    }

    fn helper_call(
        &mut self,
        helper: HelperRef,
        args: &[VReg],
        rv: Option<VReg>,
        exit: Option<DeoptExit>,
    ) -> Result<(), String> {
        let runtime = helper_extern(helper)?;
        let exit = exit.ok_or("a helper call has no deopt exit")?;
        let fail = self.exit_label(exit);
        let mut operands: smallvec::SmallVec<[OpArg; 8]> = smallvec::SmallVec::new();
        for i in 0..args.len() {
            let reg = *self
                .regs
                .op_args
                .get(i)
                .ok_or("a helper argument has no register")?;
            operands.push(OpArg::Reg(self.gpr_of(reg)?));
        }
        if helper == crate::runtime::codegen::opt::ir::inst::Helper::VariableSet.helper_ref() {
            // The owner word lets the helper spot a write breaking this unit's assumption.
            // `a3` is free: the call clobbers it.
            let (_, _, _, a3, _) = stubs::arg_regs5();
            self.label_addr(a3, self.owner);
            operands.push(OpArg::Reg(a3));
        }
        let result = match rv {
            Some(_) => OpResult::Reg(self.gpr_of(self.regs.rv)?),
            None => OpResult::None,
        };
        let call = OperationCall {
            target: OpTarget::Runtime(runtime),
            args: operands,
            preserve: smallvec::SmallVec::new(),
            result,
            checks_error: true,
            cont: OpContinue::Next,
        };
        emit_operation_call(
            self.masm,
            &call,
            &[],
            &mut |_: &mut Masm, _: OpArg, _: MReg| unreachable!("helper arguments are registers"),
        );
        onlineasm!(*self.asm(); bqneq {ERROR_REG}, 0, {fail};);
        Ok(())
    }

    fn prim_call(
        &mut self,
        prim: PrimRef,
        args: &[VReg],
        exit: Option<DeoptExit>,
    ) -> Result<(), String> {
        let exit = exit.ok_or("a primitive call has no deopt exit")?;
        let fail = self.exit_label(exit);
        let (a0, a1, _, _, _) = stubs::arg_regs5();
        let id = prim.index() as u16;
        let ac_slot = self.masm.assembler().mem(regs::TC, sabi::TC_AC as i32);
        // Optimized code has no bytecode position; clear `ip` so backtraces do not show
        // a stale line.
        let ip_slot = self.masm.assembler().mem(regs::TC, sabi::TC_IP as i32);
        onlineasm!(*self.asm(); storeq {ac_slot}, {AC}; move {a0}, 0; storep {ip_slot}, {a0};);
        let argc = args.len() as i64;
        onlineasm!(*self.asm(); move {a0}, {regs::TC}; move {a1}, {argc};);
        let target = self.masm.declare_prim_fn(id);
        self.masm.call_rust(target);
        let (_, error) = stubs::ret_regs();
        onlineasm!(*self.asm(); bqneq {error}, 0, {fail};);
        Ok(())
    }

    fn poll(&mut self, safepoint: SafePoint, lazy: Option<DeoptExit>) -> Result<(), String> {
        let livemask = self.livemask(safepoint)?;
        let lazy = lazy.map(|exit| self.exit_label(exit));
        let mut saves = Vec::new();
        for save in &self.alloc.polls[safepoint] {
            saves.push((self.gpr_of(save.reg)?, save.slot));
        }
        let (slow, join, ra) = (self.masm.label(), self.masm.label(), self.masm.label());
        self.masm.yieldpoint_check(T0, slow, false);
        self.masm.bind(join);
        self.deferred.push(Deferred::Poll {
            slow,
            join,
            ra,
            livemask,
            saves,
            lazy,
        });
        Ok(())
    }

    fn emit_wide_shift(&mut self, op: WideShiftOp, amount: u32) {
        debug_assert!(amount < 128);
        let (k, complement) = (amount as i64, (64 - amount) as i64);
        match (op, amount) {
            (_, 0) => onlineasm!(*self.asm(); move {T2}, {T0}; move {T3}, {T1};),
            (WideShiftOp::Shl, 64) => onlineasm!(*self.asm(); move {T2}, 0; move {T3}, {T0};),
            (WideShiftOp::Shl, 1..=63) => onlineasm!(*self.asm();
                move {T2}, {T0};
                lshiftq {T2}, {k};
                move {T3}, {T1};
                lshiftq {T3}, {k};
                urshiftq {T0}, {complement};
                orq {T3}, {T3}, {T0};
            ),
            (WideShiftOp::Shl, _) => onlineasm!(*self.asm();
                move {T2}, 0;
                move {T3}, {T0};
                lshiftq {T3}, {k - 64};
            ),
            (WideShiftOp::Shr, 64) => onlineasm!(*self.asm(); move {T2}, {T1}; move {T3}, 0;),
            (WideShiftOp::Shr, 1..=63) => onlineasm!(*self.asm();
                move {T2}, {T0};
                urshiftq {T2}, {k};
                move {T3}, {T1};
                lshiftq {T3}, {complement};
                orq {T2}, {T2}, {T3};
                move {T3}, {T1};
                urshiftq {T3}, {k};
            ),
            (WideShiftOp::Shr, _) => onlineasm!(*self.asm();
                move {T2}, {T1};
                urshiftq {T2}, {k - 64};
                move {T3}, 0;
            ),
            (WideShiftOp::Ashr, 64) => onlineasm!(*self.asm();
                move {T2}, {T1};
                move {T3}, {T1};
                rshiftq {T3}, 63;
            ),
            (WideShiftOp::Ashr, 1..=63) => onlineasm!(*self.asm();
                move {T2}, {T0};
                urshiftq {T2}, {k};
                move {T3}, {T1};
                lshiftq {T3}, {complement};
                orq {T2}, {T2}, {T3};
                move {T3}, {T1};
                rshiftq {T3}, {k};
            ),
            (WideShiftOp::Ashr, _) => onlineasm!(*self.asm();
                move {T2}, {T1};
                rshiftq {T2}, {k - 64};
                move {T3}, {T1};
                rshiftq {T3}, 63;
            ),
        }
    }

    fn cmp_branch_rhs(&mut self, cmp: Cmp, l: MReg, r: Rhs, label: Label) {
        match r {
            Rhs::Reg(r) => self.cmp_branch(cmp, l, r, label),
            Rhs::Imm(i) => match cmp {
                Cmp::Eq => onlineasm!(*self.asm(); bqeq {l}, {i}, {label};),
                Cmp::Ne => onlineasm!(*self.asm(); bqneq {l}, {i}, {label};),
                Cmp::Lt => onlineasm!(*self.asm(); bqlt {l}, {i}, {label};),
                Cmp::Le => onlineasm!(*self.asm(); bqlteq {l}, {i}, {label};),
                Cmp::Gt => onlineasm!(*self.asm(); bqgt {l}, {i}, {label};),
                Cmp::Ge => onlineasm!(*self.asm(); bqgteq {l}, {i}, {label};),
            },
        }
    }

    fn cmp_branch(&mut self, cmp: Cmp, l: MReg, r: MReg, label: Label) {
        match cmp {
            Cmp::Eq => onlineasm!(*self.asm(); bqeq {l}, {r}, {label};),
            Cmp::Ne => onlineasm!(*self.asm(); bqneq {l}, {r}, {label};),
            Cmp::Lt => onlineasm!(*self.asm(); bqlt {l}, {r}, {label};),
            Cmp::Le => onlineasm!(*self.asm(); bqlteq {l}, {r}, {label};),
            Cmp::Gt => onlineasm!(*self.asm(); bqgt {l}, {r}, {label};),
            Cmp::Ge => onlineasm!(*self.asm(); bqgteq {l}, {r}, {label};),
        }
    }

    fn dense_switch(
        &mut self,
        value: VReg,
        cases: &[(i32, LEdge)],
        default: &LEdge,
        min: i32,
    ) -> Result<(), String> {
        debug_assert!(
            cases.windows(2).all(|pair| pair[0].0 < pair[1].0),
            "a dense switch's cases must be strictly increasing"
        );
        let fallback = self.block_label(default.block);
        let span = cases.len();
        if span == 0 {
            onlineasm!(*self.asm(); jmp {fallback};);
            return Ok(());
        }
        let v = self.read(value, T0)?;
        let miss = self.masm.label();
        let table = self.masm.label();
        let min = i64::from(min);
        let span = span as i64;
        onlineasm!(*self.asm();
            move {T1}, {v};
            subq {T1}, {T1}, {min};
            bqaeq {T1}, {span}, {miss};
        );
        self.label_addr(T0, table);
        let slot = self.masm.assembler().mem_indexed(T0, T1, 8, 0);
        onlineasm!(*self.asm(); jmp {slot};);
        self.masm.bind(miss);
        onlineasm!(*self.asm(); jmp {fallback};);

        // Case `i` is key `min + i`; holes take the default.
        let mut targets = Vec::with_capacity(cases.len());
        let mut next = 0;
        for index in 0..cases.len() {
            let key = min + index as i64;
            let mut target = fallback;
            while next < cases.len() && i64::from(cases[next].0) < key {
                next += 1;
            }
            if next < cases.len() && i64::from(cases[next].0) == key {
                target = self.block_label(cases[next].1.block);
            }
            targets.push(target);
        }
        self.deferred.push(Deferred::SwitchTable {
            label: table,
            targets,
        });
        Ok(())
    }

    fn sparse_switch(
        &mut self,
        value: VReg,
        cases: &[(i32, LEdge)],
        default: &LEdge,
    ) -> Result<(), String> {
        let miss = self.block_label(default.block);
        if cases.is_empty() {
            onlineasm!(*self.asm(); jmp {miss};);
            return Ok(());
        }
        let v = self.read(value, T0)?;
        let mut sorted: Vec<(i32, Label)> = cases
            .iter()
            .map(|(key, edge)| (*key, self.block_label(edge.block)))
            .collect();
        sorted.sort_by_key(|&(key, _)| key);
        sorted.dedup_by_key(|&mut (key, _)| key);
        self.sparse_tree(v, &sorted, miss);
        Ok(())
    }

    /// Emits the search for `cases` (sorted) and leaves each miss at `miss`.
    fn sparse_tree(&mut self, v: MReg, cases: &[(i32, Label)], miss: Label) {
        match cases.len() {
            0 => onlineasm!(*self.asm(); jmp {miss};),
            1 => {
                let hit = cases[0].1;
                let key = i64::from(cases[0].0);
                onlineasm!(*self.asm();
                    bqeq {v}, {key}, {hit};
                    jmp {miss};
                );
            }
            _ => {
                let mid = cases.len() / 2;
                let key = i64::from(cases[mid].0);
                let (hit, left) = (cases[mid].1, self.masm.label());
                onlineasm!(*self.asm();
                    bqeq {v}, {key}, {hit};
                    bqlt {v}, {key}, {left};
                );
                self.sparse_tree(v, &cases[mid + 1..], miss);
                self.masm.bind(left);
                self.sparse_tree(v, &cases[..mid], miss);
            }
        }
    }

    fn term(&mut self, term: &LirTerm) -> Result<(), String> {
        match term {
            LirTerm::Jump(edge) => {
                if self.next_block != Some(edge.block) {
                    let target = self.block_label(edge.block);
                    onlineasm!(*self.asm(); jmp {target};);
                }
            }
            LirTerm::Branch {
                cond,
                then,
                otherwise,
            } => {
                let then_label = self.block_label(then.block);
                let else_label = self.block_label(otherwise.block);
                let then_next = self.next_block == Some(then.block);
                let else_next = self.next_block == Some(otherwise.block);
                if let Some(fused) = self.fused {
                    let here = self.g;
                    match fused {
                        Fused::Cmp(cmp, lhs, rhs, at) => {
                            self.g = at;
                            let l = self.read(lhs, T0)?;
                            let r = self.read_rhs(rhs, T1)?;
                            self.g = here;
                            if then_next && !else_next {
                                self.cmp_branch_rhs(cmp.negated(), l, r, else_label);
                            } else {
                                self.cmp_branch_rhs(cmp, l, r, then_label);
                                if !else_next {
                                    onlineasm!(*self.asm(); jmp {else_label};);
                                }
                            }
                        }
                        Fused::Test(test, src, at) => {
                            self.g = at;
                            let s = self.read(src, T0)?;
                            self.g = here;
                            self.branch_unless(test, s, else_label)?;
                            if !then_next {
                                onlineasm!(*self.asm(); jmp {then_label};);
                            }
                        }
                    }
                } else {
                    let c = self.read(*cond, T0)?;
                    if then_next && !else_next {
                        onlineasm!(*self.asm(); bqeq {c}, 0, {else_label};);
                    } else {
                        onlineasm!(*self.asm(); bqneq {c}, 0, {then_label};);
                        if !else_next {
                            onlineasm!(*self.asm(); jmp {else_label};);
                        }
                    }
                }
            }
            LirTerm::Switch {
                value,
                cases,
                default,
                density,
            } => match density {
                SwitchDensity::Dense { min } => self.dense_switch(*value, cases, default, *min)?,
                SwitchDensity::Sparse => self.sparse_switch(*value, cases, default)?,
            },
            LirTerm::Return { value } => {
                let v = self.read(*value, RV_TEMP)?;
                let slot2 = self.masm.assembler().mem(SFP, 16);
                onlineasm!(*self.asm(); storeq {slot2}, {v};);
                self.mov(RV, v);
                onlineasm!(*self.asm(); move {AC}, 1;);
                let ra = self.masm.assembler().mem(SFP, 0);
                onlineasm!(*self.asm(); jmp {ra};);
            }
            LirTerm::ReturnMany { values } => {
                // Find the mv target before writing anything. Every return address has one,
                // including interpreter glue and runtime markers.
                let ra_at = self.masm.assembler().mem(SFP, 0);
                onlineasm!(*self.asm(); loadq {T1}, {ra_at};);
                let values_error = ValuesError::Import;
                self.masm.emit_mv_target(T1, T2, T3, values_error);
                for (i, &value) in values.iter().enumerate() {
                    let src = self.read(value, RV_TEMP)?;
                    let dst = self.masm.assembler().mem(SFP, 16 + 8 * i as i32);
                    onlineasm!(*self.asm(); storeq {dst}, {src};);
                }
                let count = values.len() as i64;
                onlineasm!(*self.asm();
                    move {AC}, {count};
                    jmp {T2};
                );
            }
            LirTerm::TailCall {
                target,
                args,
                checked,
            } => {
                self.tail_call(*target, args, *checked)?;
            }
            LirTerm::Deopt { exit } => {
                let label = self.exit_label(*exit);
                onlineasm!(*self.asm(); jmp {label};);
            }
            LirTerm::Unreachable => {
                onlineasm!(*self.asm(); break;);
            }
        }
        Ok(())
    }

    /// Pops the callee frame, keeps the value count (`AC`) in the thread context and
    /// deopts to the return point.
    fn returned_exit(&mut self, exit: DeoptExit, callee: i32) {
        self.masm.lea_disp(SFP, SFP, -callee);
        let ac_slot = self.masm.assembler().mem(regs::TC, sabi::TC_AC as i32);
        onlineasm!(*self.asm(); storeq {ac_slot}, {AC};);
        let id = i64::from(self.alloc.exit_point[exit]);
        onlineasm!(*self.asm(); move {T3}, {id};);
        let common = self.deopt_common;
        onlineasm!(*self.asm(); jmp {common};);
    }

    fn deferred(&mut self) -> Result<(), String> {
        let deferred = std::mem::take(&mut self.deferred);
        for item in deferred {
            match item {
                Deferred::Exit { exit, label } => {
                    self.masm.bind(label);
                    let id = i64::from(self.alloc.exit_point[exit]);
                    onlineasm!(*self.asm(); move {T3}, {id};);
                    let common = self.deopt_common;
                    onlineasm!(*self.asm(); jmp {common};);
                }
                Deferred::Returned {
                    exit,
                    label,
                    callee,
                } => {
                    self.masm.bind(label);
                    self.returned_exit(exit, callee);
                }
                Deferred::LazyReturn {
                    exit,
                    shadow,
                    target,
                    livemask,
                    callee,
                } => {
                    self.rp_header(shadow, target, livemask);
                    self.returned_exit(exit, callee);
                }
                Deferred::Taken {
                    label,
                    join,
                    wrong,
                    count,
                    rest,
                } => {
                    self.masm.bind(label);
                    let n = count as i64;
                    if rest {
                        onlineasm!(*self.asm(); bqb {AC}, {n}, {wrong};);
                    } else {
                        onlineasm!(*self.asm(); bqneq {AC}, {n}, {wrong};);
                    }
                    if count >= 1 {
                        let first = self.masm.assembler().mem(SFP, 16);
                        onlineasm!(*self.asm(); loadq {RV}, {first};);
                    }
                    onlineasm!(*self.asm(); jmp {join};);
                }
                Deferred::Alloc {
                    slow,
                    join,
                    obj,
                    size,
                    header,
                    saves,
                } => {
                    self.masm.bind(slow);
                    self.alloc_slow(obj, size, header, join, &saves);
                }
                Deferred::BoxBigInt {
                    wide,
                    done,
                    obj,
                    slot,
                    src,
                    mask,
                    bytes,
                    header,
                    saves,
                } => {
                    self.masm.bind(wide);
                    // Save the raw i64 on the native stack: the slow path and bump clobber
                    // temporaries. No safepoint runs before the payload is written.
                    let s = match src {
                        BoxSrc::Reg(reg) => reg,
                        BoxSrc::Slot(slot) => {
                            let mem = self.slot_mem(slot);
                            onlineasm!(*self.asm(); loadq {T1}, {mem};);
                            T1
                        }
                    };
                    let raw = self.masm.assembler().mem(onlineasm::regs::sp, 0);
                    onlineasm!(*self.asm(); subp sp, 16; storeq {raw}, {s};);

                    let pending =
                        self.gc
                            .emit_alloc(self.masm, AllocSize::Bytes(bytes), header, obj, T0, T3);
                    let (slow, join) = pending.labels();
                    // `emit_alloc` already bound `join` after its fast path.

                    let (a, b) = (T0, T1);
                    let saved = self.masm.assembler().mem(onlineasm::regs::sp, 0);
                    onlineasm!(*self.asm(); loadq {a}, {saved}; addp sp, 16;);
                    match mask {
                        LimbMask::Sign => onlineasm!(*self.asm(); move {b}, {a}; rshiftq {b}, 63;),
                        LimbMask::Zero => onlineasm!(*self.asm(); move {b}, 0;),
                        LimbMask::Ones => onlineasm!(*self.asm(); move {b}, {-1i64};),
                    }
                    onlineasm!(*self.asm();
                        xorq {a}, {a}, {b};
                        subq {a}, {a}, {b};
                    );
                    let limb_at = self.masm.assembler().mem(obj, 8);
                    onlineasm!(*self.asm(); storeq {limb_at}, {a};);
                    // count = 1 (low 32 bits), `negative` at byte 4.
                    onlineasm!(*self.asm();
                        andq {b}, {b}, 1;
                        lshiftq {b}, 32;
                        orq {b}, {b}, 1;
                    );
                    let count_at = self.masm.assembler().mem(obj, 0);
                    onlineasm!(*self.asm(); storeq {count_at}, {b};);
                    self.commit(Target {
                        reg: obj,
                        slot,
                        class: RegClass::Gpr,
                    });
                    onlineasm!(*self.asm(); jmp {done};);

                    // The non-collecting allocator slow path, then back to the
                    // payload stores at `join`.
                    self.masm.bind(slow);
                    self.alloc_slow(obj, AllocDeferred::Bytes(bytes), header, join, &saves);
                }
                Deferred::BoxInt128Two {
                    wide,
                    done,
                    obj,
                    slot,
                    lo,
                    hi,
                    bytes,
                    header,
                    saves,
                } => {
                    self.masm.bind(wide);
                    let l = match lo {
                        BoxSrc::Reg(reg) => reg,
                        BoxSrc::Slot(slot) => {
                            let mem = self.slot_mem(slot);
                            onlineasm!(*self.asm(); loadq {T0}, {mem};);
                            T0
                        }
                    };
                    let h = match hi {
                        BoxSrc::Reg(reg) => reg,
                        BoxSrc::Slot(slot) => {
                            let mem = self.slot_mem(slot);
                            onlineasm!(*self.asm(); loadq {T1}, {mem};);
                            T1
                        }
                    };
                    let raw_lo = self.masm.assembler().mem(onlineasm::regs::sp, 0);
                    let raw_hi = self.masm.assembler().mem(onlineasm::regs::sp, 8);
                    onlineasm!(*self.asm();
                        subp sp, 16;
                        storeq {raw_lo}, {l};
                        storeq {raw_hi}, {h};
                    );
                    let pending =
                        self.gc
                            .emit_alloc(self.masm, AllocSize::Bytes(bytes), header, obj, T0, T3);
                    let (slow, join) = pending.labels();
                    let saved_lo = self.masm.assembler().mem(onlineasm::regs::sp, 0);
                    let saved_hi = self.masm.assembler().mem(onlineasm::regs::sp, 8);
                    onlineasm!(*self.asm();
                        loadq {T0}, {saved_lo};
                        loadq {T1}, {saved_hi};
                        addp sp, 16;
                    );
                    onlineasm!(*self.asm();
                        move {T2}, {T1};
                        rshiftq {T2}, 63;
                        cqneq {T3}, {T0}, 0;
                        andq {T3}, {T3}, {T2};
                        xorq {T0}, {T0}, {T2};
                        subq {T0}, {T0}, {T2};
                        xorq {T1}, {T1}, {T2};
                        subq {T1}, {T1}, {T2};
                        subq {T1}, {T1}, {T3};
                    );
                    let word_at = self.masm.assembler().mem(obj, 0);
                    let limb0_at = self.masm.assembler().mem(obj, 8);
                    let limb1_at = self.masm.assembler().mem(obj, 16);
                    onlineasm!(*self.asm();
                        andq {T2}, {T2}, 1;
                        lshiftq {T2}, 32;
                        orq {T2}, {T2}, 2;
                        storeq {word_at}, {T2};
                        storeq {limb0_at}, {T0};
                        storeq {limb1_at}, {T1};
                    );
                    self.commit(Target {
                        reg: obj,
                        slot,
                        class: RegClass::Gpr,
                    });
                    onlineasm!(*self.asm(); jmp {done};);
                    self.masm.bind(slow);
                    self.alloc_slow(obj, AllocDeferred::Bytes(bytes), header, join, &saves);
                }
                Deferred::Barrier {
                    slow,
                    join,
                    obj,
                    preserve,
                } => {
                    self.masm.bind(slow);
                    self.barrier_slow(obj, preserve, join);
                }
                Deferred::Poll {
                    slow,
                    join,
                    ra,
                    livemask,
                    saves,
                    lazy,
                } => {
                    self.masm.bind(slow);
                    // The yield may move objects, so registers go to slots named by the mask.
                    for &(r, s) in &saves {
                        let mem = self.slot_mem(s);
                        onlineasm!(*self.asm(); storeq {mem}, {r};);
                    }
                    let callee = 8 * self.frame_words as i32;
                    self.label_addr(T0, ra);
                    let ra_slot = self.masm.assembler().mem(SFP, callee);
                    onlineasm!(*self.asm(); storeq {ra_slot}, {T0};);
                    // The GC walks the parked callee frame as an entry frame (`fp+1..sp`), so `sp`
                    // parks on its `ra`; the old `sp` waits in the unwalked closure slot.
                    let next = self.masm.assembler().mem(SFP, callee + 8);
                    let sp_at = self
                        .masm
                        .assembler()
                        .mem(regs::TC, sabi::TC_STACK_SP as i32);
                    let rv_at = self.masm.assembler().mem(regs::TC, sabi::TC_RV as i32);
                    let undefined = crate::runtime::objectmodel::Value::undefined().bits() as i64;
                    onlineasm!(*self.asm();
                        loadp {T1}, {sp_at};
                        storep {next}, {T1};
                        leap {T1}, {next};
                        storep {sp_at}, {T1};
                        // `rv` is a GC root; never publish the scratch register to the collector.
                        move {T1}, {undefined};
                        storeq {rv_at}, {T1};
                    );
                    self.masm.lea_disp(SFP, SFP, callee);
                    let (a0, a1, _, _, _) = stubs::arg_regs5();
                    onlineasm!(*self.asm(); move {a0}, {regs::TC};);
                    self.label_addr(a1, self.owner);
                    let target = self.masm.declare_rust_fn(RuntimeExtern::OptYield);
                    let fprs: Vec<MReg> = self
                        .regs
                        .fprs
                        .iter()
                        .filter_map(|&p| arch::vreg(p))
                        .collect();
                    self.save_fprs(&fprs);
                    self.masm.call_rust(target);
                    self.restore_fprs(&fprs);
                    let saved_sp = self.masm.assembler().mem(SFP, 8);
                    onlineasm!(*self.asm();
                        loadp {T1}, {saved_sp};
                        storep {sp_at}, {T1};
                    );
                    self.masm.lea_disp(SFP, SFP, -callee);
                    for &(r, s) in &saves {
                        let mem = self.slot_mem(s);
                        onlineasm!(*self.asm(); loadq {r}, {mem};);
                    }
                    // A unit invalidated during the yield leaves here; the handshake patched frames.
                    if let Some(lazy) = lazy {
                        self.branch_invalid(lazy);
                    }
                    onlineasm!(*self.asm(); jmp {join};);
                    self.rp_header(ra, HeaderTarget::Label(ra), livemask);
                }
                Deferred::SwitchTable { label, targets } => {
                    // Data, never reached. Align before binding so the offset is the label's.
                    self.masm.align(8);
                    self.masm.bind(label);
                    self.masm.reserve_words(targets.len() * 8);
                    self.data.push((label, targets.len() * 8));
                    for (index, &target) in targets.iter().enumerate() {
                        self.relocs.push(Reloc::TableLabel {
                            table: label,
                            index,
                            target,
                        });
                    }
                }
            }
        }
        Ok(())
    }

    fn slow_saves(&self, result: VReg, reads_after: &[VReg]) -> Result<SlowSaves, String> {
        let late = super::regalloc::pos::late(self.g);
        let post = super::regalloc::pos::post(self.g);
        let early = self.use_pos();
        let mut gprs: Vec<MReg> = Vec::new();
        let mut fprs: Vec<MReg> = Vec::new();
        for v in self.func.vregs.keys() {
            if v == result {
                continue;
            }
            let after = reads_after.contains(&v);
            let at = if after && self.alloc.loc_at(v, early).is_some() {
                self.alloc.loc_at(v, early)
            } else if self.alloc.loc_at(v, post).is_some() {
                self.alloc.loc_at(v, late)
            } else {
                None
            };
            let Some(Loc::Reg(p)) = at else {
                continue;
            };
            if !self.regs.slow_clobbers.contains(&p) {
                continue;
            }
            let reg = match self.func.class(v) {
                RegClass::Gpr => self.gpr_of(p)?,
                RegClass::Fpr => self.fpr_of(p)?,
            };
            let list = match self.func.class(v) {
                RegClass::Gpr => &mut gprs,
                RegClass::Fpr => &mut fprs,
            };
            if !list.contains(&reg) {
                list.push(reg);
            }
        }
        Ok(SlowSaves::Live { gprs, fprs })
    }

    /// `operation.rs` spills what the helper clobbers; this saves the named GPRs and
    /// FPRs around it.
    fn alloc_slow(
        &mut self,
        obj: MReg,
        size: AllocDeferred,
        header: u64,
        join: Label,
        saves: &SlowSaves,
    ) {
        let (fprs, mut live): (Vec<MReg>, Vec<MReg>) = match saves {
            SlowSaves::All => (
                self.regs
                    .slow_clobbers
                    .iter()
                    .filter(|p| p.0 >= arch::FPR_BASE)
                    .filter_map(|&p| arch::vreg(p))
                    .collect(),
                self.regs
                    .slow_clobbers
                    .iter()
                    .filter(|p| p.0 < arch::FPR_BASE)
                    .filter_map(|&p| self.gpr_of(p).ok())
                    .filter(|&r| r != obj)
                    .collect(),
            ),
            SlowSaves::Live { gprs, fprs } => (
                fprs.clone(),
                gprs.iter().copied().filter(|&r| r != obj).collect(),
            ),
        };
        let bytes = match size {
            AllocDeferred::Bytes(bytes) => OpArg::Imm(bytes as i64),
            AllocDeferred::Words { count, base } => {
                if !live.contains(&count) {
                    live.push(count);
                }
                OpArg::Scaled {
                    reg: count,
                    shift: 3,
                    add: base as i64,
                }
            }
        };
        self.save_fprs(&fprs);
        let call = OperationCall {
            target: OpTarget::Runtime(RuntimeExtern::Alloc),
            args: smallvec::smallvec![OpArg::Imm(header as i64), bytes],
            preserve: smallvec::smallvec![],
            result: OpResult::Reg(obj),
            checks_error: false,
            cont: OpContinue::Join(join),
        };
        emit_operation_call(
            self.masm,
            &call,
            &live,
            &mut |_: &mut Masm, _: OpArg, _: MReg| {
                unreachable!("allocation helper arguments are immediates")
            },
        );
        self.restore_fprs(&fprs);
        onlineasm!(*self.asm(); jmp {join};);
    }

    fn alloc_vector_fill(
        &mut self,
        dst: VReg,
        size: VReg,
        fill: VReg,
        exit: DeoptExit,
    ) -> Result<(), String> {
        let fail = self.exit_label(exit);

        let count = self.read(size, T0)?;
        onlineasm!(*self.asm(); move {T3}, {count};);
        if !self.stress_guard(fail) {
            self.masm.branch_if_not_fixnum(T3, T0, fail);
            self.masm.unbox_int32(T3, T3);
            onlineasm!(*self.asm(); bqaeq {T3}, {i32::MAX as i64}, {fail};);
        }
        let t = self.write(dst)?;
        let obj = t.reg;
        let spilled = t.slot.is_some();
        let header = header_word(ClassRef::VECTOR.class_id());
        let base = sabi::OBJECT_HEADER_BYTES + sabi::VECTOR_SIZE;
        let pending = self.gc.emit_alloc(
            self.masm,
            AllocSize::Words { count: T3, base },
            header,
            obj,
            T0,
            T1,
        );
        let (slow, join) = pending.labels();
        self.deferred.push(Deferred::Alloc {
            slow,
            join,
            obj,
            size: AllocDeferred::Words { count: T3, base },
            header,
            saves: self.slow_saves(dst, &[fill])?,
        });
        onlineasm!(*self.asm();
            move {T0}, {T3};
            storeq [{obj}], {T0};
        );

        if spilled {
            self.mov(T0, obj);
        }
        let value = self.read(fill, T1)?;
        onlineasm!(*self.asm(); addp {T2}, {obj}, {sabi::VECTOR_DATA as i64};);
        self.gc.emit_fill(self.masm, T2, T3, value);
        self.commit(if spilled {
            Target {
                reg: T0,
                slot: t.slot,
                class: t.class,
            }
        } else {
            t
        });
        Ok(())
    }

    fn barrier_slow(&mut self, obj: MReg, preserve: &[MReg], join: Label) {
        let fprs: Vec<MReg> = self
            .regs
            .slow_clobbers
            .iter()
            .filter(|p| p.0 >= arch::FPR_BASE)
            .filter_map(|&p| arch::vreg(p))
            .collect();
        let live: Vec<MReg> = self
            .regs
            .slow_clobbers
            .iter()
            .filter(|p| p.0 < arch::FPR_BASE)
            .filter_map(|&p| self.gpr_of(p).ok())
            .collect();
        self.save_fprs(&fprs);
        let call = OperationCall {
            target: OpTarget::Runtime(RuntimeExtern::LogObject),
            args: smallvec::smallvec![OpArg::Reg(obj)],
            preserve: preserve.iter().copied().collect(),
            result: OpResult::None,
            checks_error: false,
            cont: OpContinue::Join(join),
        };
        emit_operation_call(
            self.masm,
            &call,
            &live,
            &mut |_: &mut Masm, _: OpArg, _: MReg| {
                unreachable!("barrier helper arguments are registers")
            },
        );
        self.restore_fprs(&fprs);
        onlineasm!(*self.asm(); jmp {join};);
    }

    fn save_fprs(&mut self, fprs: &[MReg]) {
        if fprs.is_empty() {
            return;
        }
        let bytes = round16(8 * fprs.len() as i64);
        onlineasm!(*self.asm(); subp sp, {bytes};);
        for (i, &f) in fprs.iter().enumerate() {
            let mem = self.masm.assembler().mem(onlineasm::regs::sp, 8 * i as i32);
            onlineasm!(*self.asm(); stored {mem}, {f};);
        }
    }

    fn restore_fprs(&mut self, fprs: &[MReg]) {
        if fprs.is_empty() {
            return;
        }
        let bytes = round16(8 * fprs.len() as i64);
        for (i, &f) in fprs.iter().enumerate() {
            let mem = self.masm.assembler().mem(onlineasm::regs::sp, 8 * i as i32);
            onlineasm!(*self.asm(); loadd {f}, {mem};);
        }
        onlineasm!(*self.asm(); addp sp, {bytes};);
    }

    fn deopt_common(&mut self) -> Result<(), String> {
        let label = self.deopt_common;
        self.masm.bind(label);
        let gprs: Vec<MReg> = self
            .regs
            .gprs
            .iter()
            .map(|&p| self.gpr_of(p))
            .collect::<Result<_, _>>()?;
        let fprs: Vec<MReg> = self
            .regs
            .fprs
            .iter()
            .map(|&p| arch::vreg(p).ok_or_else(|| format!("{p} has no onlineasm name")))
            .collect::<Result<_, _>>()?;
        let temps = [T0, T1, T2, T3, TC, regs::NUMBER_TAG, regs::NOT_CELL_MASK];
        let g = gprs.len();
        let words = 1 + g + SAVE_TEMPS + fprs.len();
        let bytes = round16(8 * words as i64);
        let sp = onlineasm::regs::sp;
        onlineasm!(*self.asm(); subp sp, {bytes};);
        let slot = |masm: &mut Masm, word: usize| masm.assembler().mem(sp, 8 * word as i32);
        let at_sfp = slot(self.masm, 0);
        onlineasm!(*self.asm(); storeq {at_sfp}, {regs::SFP};);
        for (i, &r) in gprs.iter().enumerate() {
            let at = slot(self.masm, 1 + i);
            onlineasm!(*self.asm(); storeq {at}, {r};);
        }
        for (i, &r) in temps.iter().enumerate() {
            let at = slot(self.masm, 1 + g + i);
            onlineasm!(*self.asm(); storeq {at}, {r};);
        }
        let at = slot(self.masm, 1 + g + SAVE_TEMPS - 1);
        onlineasm!(*self.asm(); move {T2}, 0; storeq {at}, {T2};);
        for (j, &f) in fprs.iter().enumerate() {
            let at = slot(self.masm, 1 + g + SAVE_TEMPS + j);
            onlineasm!(*self.asm(); stored {at}, {f};);
        }
        let (a0, a1, a2, a3, _) = stubs::arg_regs5();
        let save_area = self.masm.assembler().mem(sp, 0);
        onlineasm!(*self.asm();
            leap {a2}, {save_area};
            move {a1}, {T3};
            move {a0}, {TC};
        );
        let owner = self.owner;
        self.label_addr(a3, owner);
        let target = self.masm.declare_rust_fn(RuntimeExtern::OptDeopt);
        self.masm.call_rust(target);
        // Resume as `emit_control_tail` does.
        let (fp_slot, ac_slot, rv_slot, cp_slot) = (
            self.masm.assembler().mem(TC, sabi::TC_STACK_FP as i32),
            self.masm.assembler().mem(TC, sabi::TC_AC as i32),
            self.masm.assembler().mem(TC, sabi::TC_RV as i32),
            self.masm.assembler().mem(TC, sabi::TC_CP as i32),
        );
        onlineasm!(*self.asm();
            addp sp, {bytes};
            move {T2}, {RV};
            loadq {SFP}, {fp_slot};
            loadq {AC}, {ac_slot};
            loadq {RV}, {rv_slot};
            loadq {CP}, {cp_slot};
            jmp {T2};
        );
        Ok(())
    }
}

fn helper_extern(helper: HelperRef) -> Result<RuntimeExtern, String> {
    HELPERS
        .get(helper.index())
        .copied()
        .ok_or_else(|| format!("{helper} is not in the helper table"))
}

fn round16(n: i64) -> i64 {
    (n + 15) & !15
}

const RV_TEMP: MReg = T0;

fn wide_cmp_set(masm: &mut Masm, cmp: Cmp, unsigned: bool, dst: MReg, a: MReg, b: MReg) {
    match (cmp, unsigned) {
        (Cmp::Eq, _) => onlineasm!(*masm.assembler(); cqeq {dst}, {a}, {b};),
        (Cmp::Ne, _) => onlineasm!(*masm.assembler(); cqneq {dst}, {a}, {b};),
        (Cmp::Lt, false) => onlineasm!(*masm.assembler(); cqlt {dst}, {a}, {b};),
        (Cmp::Le, false) => onlineasm!(*masm.assembler(); cqlteq {dst}, {a}, {b};),
        (Cmp::Gt, false) => onlineasm!(*masm.assembler(); cqgt {dst}, {a}, {b};),
        (Cmp::Ge, false) => onlineasm!(*masm.assembler(); cqgteq {dst}, {a}, {b};),
        (Cmp::Lt, true) => onlineasm!(*masm.assembler(); cqb {dst}, {a}, {b};),
        (Cmp::Le, true) => onlineasm!(*masm.assembler(); cqbeq {dst}, {a}, {b};),
        (Cmp::Gt, true) => onlineasm!(*masm.assembler(); cqa {dst}, {a}, {b};),
        (Cmp::Ge, true) => onlineasm!(*masm.assembler(); cqaeq {dst}, {a}, {b};),
    }
}

#[cfg(test)]
mod helper_table_tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::inst::Helper;

    /// `HELPERS` is indexed by `Helper`, so the last variant ends the table.
    #[test]
    fn helper_table_matches_the_enum() {
        assert_eq!(HELPERS.len(), Helper::CharWhitespace as usize + 1);
        assert_eq!(
            HELPERS[Helper::StringEq as usize],
            RuntimeExtern::OptStringEq
        );
        assert_eq!(
            HELPERS[Helper::CharWhitespace as usize],
            RuntimeExtern::OptCharWhitespace
        );
    }
}
