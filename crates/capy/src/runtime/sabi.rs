//! Machine-level Scheme ABI (SABI) constants.
//!
//! The `TC` register points at the running [`VirtualThread`](crate::heap::sync::thread::VirtualThread),
//! so every `TC_*` offset is from the thread header.

use core::mem::{align_of, offset_of, size_of};

use crate::heap::object::{MAX_CLASS_ID, OBJECT_HEADER_OFFSET};
use crate::heap::sync::thread::VirtualThread;
use crate::runtime::interp::stack::StackState;
use crate::runtime::objectmodel::{
    ByteVector, Closure, CodeBlock, EnvRecord, NativeProc, Pair, Str, Tuple, Value, Vector,
};
use crate::runtime::thread::ThreadContext;

pub use crate::heap::object::builtin_class_ids;

pub const TC_OFFSET: usize = offset_of!(VirtualThread, tc);
/// Local allocation buffer cursor and limit.
pub const TC_AP: usize = offset_of!(VirtualThread, ap);
pub const TC_GC_SCRATCH: usize = offset_of!(VirtualThread, gc_scratch);
pub const TC_EAP: usize = offset_of!(VirtualThread, eap);
/// The thread's free-list windows, one [`FreeListWindow`](crate::heap::lab::FreeListWindow)
/// per size class.
pub const TC_FREE_LISTS: usize = offset_of!(VirtualThread, free_lists);

pub const TC_STACK_FP: usize =
    TC_OFFSET + offset_of!(ThreadContext<'static>, stack) + offset_of!(StackState<'static>, fp);
pub const TC_STACK_SP: usize =
    TC_OFFSET + offset_of!(ThreadContext<'static>, stack) + offset_of!(StackState<'static>, sp);
pub const TC_SCHEME_STACK: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, scheme_stack);
pub const TC_SCHEME_STACK_SIZE: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, scheme_stack_size);
pub const TC_STACK_SEGMENT: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, segment);
pub const TC_STACK_LINK: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, stack_link);
pub const TC_STACK_TOP_IP: usize =
    TC_OFFSET + offset_of!(ThreadContext<'static>, stack) + offset_of!(StackState<'static>, top_ip);
pub const TC_STACK_ACTIVATION: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, activation);
pub const TC_STACK_CALL_RATOR: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, call_rator);
pub const TC_STACK_CALL_K: usize =
    TC_OFFSET + offset_of!(ThreadContext<'static>, stack) + offset_of!(StackState<'static>, call_k);
pub const TC_STACK_CALL_ARGC: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, call_argc);
pub const TC_STACK_CALL_ARGS: usize = TC_OFFSET
    + offset_of!(ThreadContext<'static>, stack)
    + offset_of!(StackState<'static>, call_args);

/// Yieldpoint flag: `0` idle, `> 0` taken at prologues and loop back-edges,
/// `< 0` at prologues only.
pub const TC_YIELDPOINT: usize = offset_of!(VirtualThread, take_yieldpoint);

pub const TC_ESP: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, esp);
pub const TC_REAL_ESP: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, real_esp);
pub const TC_AC: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, ac);
pub const TC_RV: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, rv);
pub const TC_CP: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, cp);
pub const TC_IP: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, ip);
pub const TC_EXIT_VALUE: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, exit_value);
pub const TC_STUBS: usize = TC_OFFSET + offset_of!(ThreadContext<'static>, stubs);

pub const CLOSURE_CODE: usize = offset_of!(Closure<'static>, code);
pub const CLOSURE_FREE: usize = offset_of!(Closure<'static>, free);
pub const NATIVE_PROC_ADDRESS: usize = offset_of!(NativeProc, proc);
pub const PAIR_CAR: usize = offset_of!(Pair<'static>, car);
pub const PAIR_CDR: usize = offset_of!(Pair<'static>, cdr);
pub const VECTOR_LENGTH: usize = offset_of!(Vector<'static>, length);
pub const VECTOR_DATA: usize = Vector::OFFSET_OF_DATA;
pub const TUPLE_LENGTH: usize = offset_of!(Tuple<'static>, length);
pub const TUPLE_DATA: usize = offset_of!(Tuple<'static>, data);
pub const STRING_LENGTH: usize = offset_of!(Str<'static>, length);
/// Past the `length` and mutable/padding words.
pub const STRINGBUF_DATA: usize = 16;
pub const BYTEVECTOR_LENGTH: usize = offset_of!(ByteVector, len);
pub const BYTEVECTOR_CONTENTS: usize = offset_of!(ByteVector, contents);
pub const POINTER_VALUE: usize = offset_of!(crate::runtime::objectmodel::ffi::Pointer, value);
pub const VECTOR_SIZE: usize = size_of::<Vector<'static>>();
pub const ENV_DATA: usize = EnvRecord::DATA_OFFSET as usize;
pub const ENV_LENGTH: usize = offset_of!(EnvRecord<'static>, length);
pub const ENV_SIZE: usize = size_of::<EnvRecord<'static>>();
pub const PAIR_SIZE: usize = size_of::<Pair<'static>>();
pub const CLOSURE_CODE_BLOCK: usize = offset_of!(Closure<'static>, code_block);
pub const CLOSURE_META: usize = offset_of!(Closure<'static>, meta);
pub const CLOSURE_NFREE: usize = offset_of!(Closure<'static>, nfree);
pub const CLOSURE_SIZE: usize = size_of::<Closure<'static>>();
pub const CODE_BLOCK_ENTRYPOINT: usize = offset_of!(CodeBlock<'static>, entrypoint);
pub const CODE_BLOCK_METADATA: usize = offset_of!(CodeBlock<'static>, metadata);
pub const CODE_BLOCK_ENTRY: usize = offset_of!(CodeBlock<'static>, entry);
pub const CODE_BLOCK_BASELINE_ENTRY: usize = offset_of!(CodeBlock<'static>, baseline_entry);
pub const CODE_BLOCK_HOT_COUNT: usize = offset_of!(CodeBlock<'static>, hot_count);
pub const OBJECT_HEADER_BYTES: usize = 8;
/// Offset from the object pointer to the header word.
pub const HEADER_OFFSET: isize = OBJECT_HEADER_OFFSET;
pub const CLASS_ID_MASK: u64 = MAX_CLASS_ID as u64;

#[cfg(target_pointer_width = "64")]
pub const NUMBER_TAG: i64 = Value::NUMBER_TAG;
#[cfg(target_pointer_width = "64")]
pub const NOT_CELL_MASK: i64 = Value::NOT_CELL_MASK;

/// The address just after an [`RpHeader`] or [`RpCompactHeader`].
pub type Ra = *const u8;

/// Header just before a non-compact return address. The word before `ra` tells the two
/// apart: `frame_size` here has low bit 0, `RpCompactHeader::mask_size_mode` has 1.
#[repr(C)]
pub struct RpHeader {
    /// For a return count other than one: an mv entry, the `values_error` stub, or `ra`.
    pub mv_return_address: usize,
    /// Live slots, bit `i` for `fp[i + 1]`: inline as `(bits << 1) | 1`
    /// ([`livemask_fixnum`]) or a pointer to `[nwords: u64][words: u64...]`.
    pub livemask: usize,
    /// Bytes back from this field to the owning code, which the walker keeps alive.
    pub toplink: usize,
    /// Frame bytes, low bit 0. For [`INTERPRETER_FRAME_SIZE`], size and mask come from
    /// the bytecode return point in `fp[-1]`.
    pub frame_size: isize,
}

/// `toplink` (same distance from `ra` as in [`RpHeader`]), then size, mask and mode.
/// No mv entry: other return counts go to `ra`, or `values_error` when
/// [`COMPACT_HEADER_VALUES_ERROR_MASK`] is set.
#[repr(C)]
pub struct RpCompactHeader {
    pub toplink: usize,
    pub mask_size_mode: isize,
}

pub const SIZE_RP_HEADER: usize = size_of::<RpHeader>();
pub const SIZE_RP_COMPACT_HEADER: usize = size_of::<RpCompactHeader>();
pub const RETURN_ADDRESS_MV_RETURN_ADDRESS_DISP: isize = -(SIZE_RP_HEADER as isize);
pub const RETURN_ADDRESS_LIVEMASK_DISP: isize = RETURN_ADDRESS_MV_RETURN_ADDRESS_DISP + 8;
pub const RETURN_ADDRESS_TOPLINK_DISP: isize = RETURN_ADDRESS_MV_RETURN_ADDRESS_DISP + 16;
pub const RETURN_ADDRESS_FRAME_SIZE_DISP: isize = RETURN_ADDRESS_MV_RETURN_ADDRESS_DISP + 24;
pub const COMPACT_RETURN_ADDRESS_TOPLINK_DISP: isize = -(SIZE_RP_COMPACT_HEADER as isize);
pub const COMPACT_RETURN_ADDRESS_MASK_SIZE_MODE_DISP: isize =
    COMPACT_RETURN_ADDRESS_TOPLINK_DISP + 8;

/// `mask+size+mode`: bit 0 is 1.
pub const COMPACT_HEADER_MASK: isize = 0b01;
/// Bit 1: the mv return is `values_error` rather than `ra`.
pub const COMPACT_HEADER_VALUES_ERROR_MASK: isize = 0b10;
/// Bits 2..2+`COMPACT_FRAME_WORDS_BITS` are the frame words, the rest the live mask.
pub const COMPACT_FRAME_WORDS_OFFSET: u32 = 2;
pub const COMPACT_FRAME_WORDS_BITS: u32 = 5;
pub const COMPACT_FRAME_MAX_WORDS: usize = (1 << COMPACT_FRAME_WORDS_BITS) - 1;
pub const COMPACT_FRAME_WORDS_MASK: usize = COMPACT_FRAME_MAX_WORDS;
pub const COMPACT_FRAME_MASK_OFFSET: u32 = 2 + COMPACT_FRAME_WORDS_BITS;

/// `frame_size` of the interpreter glue: the interpreted frame's size and mask are
/// those of the bytecode return point in `fp[-1]`.
pub const INTERPRETER_FRAME_SIZE: isize = -8;

/// The inline form of [`RpHeader::livemask`], up to 63 slots.
pub const fn livemask_fixnum(bits: usize) -> usize {
    (bits << 1) | 1
}

impl RpHeader {
    pub const fn new(
        mv_return_address: usize,
        livemask: usize,
        toplink: usize,
        frame_size: isize,
    ) -> Self {
        Self {
            mv_return_address,
            livemask,
            toplink,
            frame_size,
        }
    }
}

impl RpCompactHeader {
    /// `frame_words <= COMPACT_FRAME_MAX_WORDS` and `livemask` fits the remaining bits.
    pub const fn new(
        toplink: usize,
        values_error: bool,
        frame_words: usize,
        livemask: usize,
    ) -> Self {
        assert!(frame_words <= COMPACT_FRAME_MAX_WORDS);
        assert!(livemask < 1 << (63 - COMPACT_FRAME_MASK_OFFSET));
        let error = if values_error {
            COMPACT_HEADER_VALUES_ERROR_MASK
        } else {
            0
        };
        Self {
            toplink,
            mask_size_mode: COMPACT_HEADER_MASK
                | error
                | ((frame_words as isize) << COMPACT_FRAME_WORDS_OFFSET)
                | ((livemask as isize) << COMPACT_FRAME_MASK_OFFSET),
        }
    }
}

/// # Safety
///
/// `ra` is a return address on the Scheme stack with `!is_entry_compact(ra)`.
#[inline(always)]
pub unsafe fn rp_header(ra: Ra) -> &'static RpHeader {
    unsafe { &*(ra.offset(RETURN_ADDRESS_MV_RETURN_ADDRESS_DISP) as *const RpHeader) }
}

/// The word before `ra`, in either header (`RPCOMPACTHEADERMASKANDSIZE`).
#[inline(always)]
unsafe fn mask_size_mode(ra: Ra) -> isize {
    unsafe { *(ra.offset(COMPACT_RETURN_ADDRESS_MASK_SIZE_MODE_DISP) as *const isize) }
}

/// # Safety
///
/// `ra` is a return address on the Scheme stack.
#[inline(always)]
pub unsafe fn is_entry_compact(ra: Ra) -> bool {
    unsafe { mask_size_mode(ra) & COMPACT_HEADER_MASK != 0 }
}

#[inline(always)]
unsafe fn compact_entry_field(ra: Ra, offset: u32) -> usize {
    unsafe { (mask_size_mode(ra) as usize) >> offset }
}

/// Frame bytes, or [`INTERPRETER_FRAME_SIZE`] for the interpreter glue.
/// # Safety
/// `ra` is a return address on the Scheme stack.
#[inline(always)]
pub unsafe fn entry_frame_size(ra: Ra) -> isize {
    unsafe {
        if is_entry_compact(ra) {
            ((compact_entry_field(ra, COMPACT_FRAME_WORDS_OFFSET) & COMPACT_FRAME_WORDS_MASK) << 3)
                as isize
        } else {
            rp_header(ra).frame_size
        }
    }
}

/// In the form of [`RpHeader::livemask`].
/// # Safety
/// `ra` is a return address on the Scheme stack.
#[inline(always)]
pub unsafe fn entry_livemask(ra: Ra) -> usize {
    unsafe {
        if is_entry_compact(ra) {
            livemask_fixnum(compact_entry_field(ra, COMPACT_FRAME_MASK_OFFSET))
        } else {
            rp_header(ra).livemask
        }
    }
}

/// # Safety
///
/// `ra` is a return address on the Scheme stack.
#[inline(always)]
pub unsafe fn entry_offset(ra: Ra) -> usize {
    unsafe { *(ra.offset(COMPACT_RETURN_ADDRESS_TOPLINK_DISP) as *const usize) }
}

/// `ra - MV_DISP` is a full header's mv return address.
pub const MV_DISP: usize = SIZE_RP_HEADER;

/// Frame pushed by `Masm::scheme_entry_prologue`. x86-64 (entry `sp` is 16n+8):
/// ```text
/// [sp+ 0] rbx (numberTag)   [sp+ 8] r12 (CONSTANT_POINTER)         [sp+16] r13 (MD)
/// [sp+24] r14 (TC)          [sp+32] r15 (notCellMask) [sp+40] pad
/// [sp+48] saved rbp (caller's) <- native fp         [sp+56] return address
/// ```
/// AArch64 (entry `sp` is 16-aligned, `x29` is never touched):
/// ```text
/// [sp+ 0] x19 (TC)  [sp+ 8] x20 (SFP) [sp+16] x21 (AP)    [sp+24] x22 (DISPATCH)
/// [sp+32] x23 (PC)  [sp+40] x24 (CONSTANT_POINTER)  [sp+48] x25 (MD)    [sp+56] x26 (numberTag)
/// [sp+64] x27 (notCellMask) [sp+72] x28 (free)            [sp+80] lr  [sp+88] pad
/// ```
/// `x22` is the opcode-map base, set per activation so nested ones see their own image's map.
#[cfg(target_arch = "x86_64")]
pub const SCHEME_ENTRY_FRAME_BYTES: usize = 56;
#[cfg(target_arch = "aarch64")]
pub const SCHEME_ENTRY_FRAME_BYTES: usize = 96;
#[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
compile_error!("capy supports only x86_64 and aarch64");
/// `CFA = sp + SCHEME_ENTRY_CFA_OFFSET`, the caller's `sp`. The return address is at
/// `[CFA-8]` (x86-64) or `lr` saved at `[CFA-16]` (AArch64).
#[cfg(target_arch = "x86_64")]
pub const SCHEME_ENTRY_CFA_OFFSET: usize = 64;
#[cfg(target_arch = "aarch64")]
pub const SCHEME_ENTRY_CFA_OFFSET: usize = 96;
/// x86-64 `save_scheme_state` points `rbp` this far above `sp`, at the saved caller
/// `rbp`. Zero elsewhere.
#[cfg(target_arch = "x86_64")]
pub const NATIVE_FP_FROM_SP: usize = 48;
#[cfg(not(target_arch = "x86_64"))]
pub const NATIVE_FP_FROM_SP: usize = 0;

const _: () = {
    assert!(SIZE_RP_HEADER == 32);
    assert!(SIZE_RP_COMPACT_HEADER == 16);
    assert!(align_of::<RpHeader>() == 8);
    assert!(offset_of!(RpHeader, mv_return_address) == 0);
    assert!(offset_of!(RpHeader, livemask) == 8);
    assert!(offset_of!(RpHeader, toplink) == 16);
    assert!(offset_of!(RpHeader, frame_size) == 24);
    // `top-link` must be a fixed distance from the end of either header.
    assert!(COMPACT_RETURN_ADDRESS_TOPLINK_DISP == RETURN_ADDRESS_TOPLINK_DISP);
    assert!(COMPACT_RETURN_ADDRESS_MASK_SIZE_MODE_DISP == RETURN_ADDRESS_FRAME_SIZE_DISP);
    assert!(INTERPRETER_FRAME_SIZE & COMPACT_HEADER_MASK == 0);
    assert!(CLOSURE_CODE == 0);
    assert!(CLOSURE_FREE == Closure::DATA_OFFSET as usize);
    assert!(NATIVE_PROC_ADDRESS == 0);
    assert!(PAIR_CAR == 0);
    assert!(PAIR_CDR == size_of::<Value<'static>>());
    assert!(VECTOR_LENGTH == 0);
    assert!(VECTOR_DATA == size_of::<usize>());
    assert!(TUPLE_LENGTH == 0);
    assert!(TUPLE_DATA == size_of::<usize>());
    assert!(STRING_LENGTH == 2 * size_of::<usize>());
    assert!(BYTEVECTOR_LENGTH == 0);
    assert!(BYTEVECTOR_CONTENTS == size_of::<usize>());
    assert!(POINTER_VALUE == 0);
    assert!(VECTOR_SIZE == VECTOR_DATA);
    assert!(HEADER_OFFSET == -8);
    assert!(OBJECT_HEADER_BYTES as isize == -HEADER_OFFSET);
    assert!(CLOSURE_FREE == CLOSURE_SIZE && ENV_DATA == ENV_SIZE);
    assert!(CLASS_ID_MASK == 0x00ff_ffff);
    assert!(size_of::<Value<'static>>() == 8);
    assert!(TC_OFFSET + size_of::<ThreadContext<'static>>() < i32::MAX as usize);
    assert!(TC_EAP + 8 < i32::MAX as usize);
};

#[cfg(target_arch = "x86_64")]
const _: () = {
    // Entry sp is 16n+8 and the frame keeps it aligned.
    assert!(SCHEME_ENTRY_FRAME_BYTES % 16 == 8);
    assert!(SCHEME_ENTRY_CFA_OFFSET == SCHEME_ENTRY_FRAME_BYTES + 8);
    assert!(NATIVE_FP_FROM_SP == SCHEME_ENTRY_FRAME_BYTES - 8);
};

#[cfg(target_arch = "aarch64")]
const _: () = {
    assert!(SCHEME_ENTRY_FRAME_BYTES % 16 == 0);
    assert!(SCHEME_ENTRY_CFA_OFFSET == SCHEME_ENTRY_FRAME_BYTES);
};

/// Role to portable register map. On x86-64 `AP` is a `ThreadContext` slot ([`TC_AP`]),
/// and `csr3` is `TC`, so `AP` and `DISPATCH` are AArch64-only.
#[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
pub mod regs {
    #[cfg(target_arch = "x86_64")]
    mod target {
        use onlineasm::regs as r;
        use onlineasm::regs::VReg;

        pub const TC: VReg = r::csr3;
        pub const SFP: VReg = r::cfr;
        pub const CP: VReg = r::t3;
        pub const AC: VReg = r::t2;
        pub const RV: VReg = r::t0;
        pub const PC: VReg = r::t4;
        pub const CONSTANT_POINTER: VReg = r::csr1;
        pub const MD: VReg = r::csr2;
        pub const NUMBER_TAG: VReg = r::csr0;
        pub const NOT_CELL_MASK: VReg = r::csr4;
        /// `rdi`, `rsi`, `rdx`, `rcx`, `r8`.
        pub const ARG_REGS: [VReg; 5] = [r::t6, r::t1, r::t2, r::t3, r::t4];
        /// `rax`, `rdx`.
        pub const RET_REGS: [VReg; 2] = [r::t0, r::t2];
    }

    #[cfg(target_arch = "aarch64")]
    mod target {
        use onlineasm::regs as r;
        use onlineasm::regs::VReg;

        pub const TC: VReg = r::csr0;
        pub const SFP: VReg = r::csr1;
        pub const AP: VReg = r::csr2;
        pub const CP: VReg = r::t3;
        pub const AC: VReg = r::t2;
        pub const RV: VReg = r::t0;
        pub const PC: VReg = r::csr4;
        pub const CONSTANT_POINTER: VReg = r::csr5;
        pub const MD: VReg = r::csr6;
        pub const NUMBER_TAG: VReg = r::csr7;
        pub const NOT_CELL_MASK: VReg = r::csr8;
        pub const DISPATCH: VReg = r::csr3;
        /// `x0`..`x4`.
        pub const ARG_REGS: [VReg; 5] = [r::t0, r::t1, r::t2, r::t3, r::t4];
        /// `x0`, `x1`.
        pub const RET_REGS: [VReg; 2] = [r::t0, r::t1];
    }

    pub use target::*;
}
