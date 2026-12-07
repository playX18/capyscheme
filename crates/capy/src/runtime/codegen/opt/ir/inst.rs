//! Instructions, terminators and the effect model.

use cranelift_entity::{EntityList, EntityRef, entity_impl};
use smallvec::SmallVec;

use crate::runtime::prims::def::Primitive;

use super::frame_state::FrameState;
use super::func::{Block, Value};
use super::types::{ClassRef, CodeRef, Type};

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Inst(u32);
entity_impl!(Inst, "inst");

/// An allocation escape analysis removed. The marker has no runtime definition:
/// the object exists only in frame states, and deopt rebuilds it from the
/// marker's operands (its fields).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum RematKind {
    /// `[car, cdr] -> pair`
    Pair,
    /// `[free...] -> closure` running `code`. `free` counts the operands.
    Closure { code: CodeRef, free: u32 },
    /// `[slot...] -> env record`. `slots` counts the operands.
    Env { slots: u32 },
    /// `[element...] -> vector`. `len` counts the operands.
    Vector { len: u32 },
    /// `[data...] -> tuple`. `len` counts the operands. Records use this
    /// layout (`[length][rtd, field...]`).
    Tuple { len: u32 },
    /// `[slot...] -> class instance` of class id `class`. Deopt looks the descriptor
    /// up in the class table and rebuilds the slot storage.
    Instance { class: u32, slots: u32 },
    /// `[value] -> variable`: a fresh `VARIABLE` cell with no watchpoint set, for a
    /// boxed local that only needs to exist again when baseline resumes.
    Variable,
    /// `[bits: Int64] -> exact integer`: the word as unsigned, for a sunk
    /// [`Op::BoxU64`]: a fixnum if it fits, otherwise a one-limb bignum.
    U64,
}

impl RematKind {
    pub const fn field_count(self) -> usize {
        match self {
            RematKind::Pair => 2,
            RematKind::Closure { free, .. } => free as usize,
            RematKind::Env { slots } => slots as usize,
            RematKind::Vector { len } => len as usize,
            RematKind::Tuple { len } => len as usize,
            RematKind::Instance { slots, .. } => slots as usize,
            RematKind::Variable | RematKind::U64 => 1,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PrimRef(u32);
entity_impl!(PrimRef, "prim");

impl PrimRef {
    pub fn is(self, prim: Primitive) -> bool {
        self.index() as u16 == prim as u16
    }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HelperRef(u32);
entity_impl!(HelperRef, "helper");

/// Helpers called through [`Op::CallHelper`], returning value and status
/// (`OptReturn` in glue.rs); nonzero status deopts before the instruction.
/// Order matches `HELPERS` in emit/mod.rs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Helper {
    /// `[id] -> Any`: the runtime procedure at index `id`.
    RuntimeProc = 0,
    /// `[value, table] -> Any`: a fixnum, the case index of a symbol switch or -1.
    SwitchSymbol = 1,
    /// `[obj, metadata] -> Any`: the cached slot of `obj`.
    GetSlot = 2,
    /// `[obj, src, metadata] -> none`: stores `src` in the cached slot of `obj`.
    PutSlot = 3,
    /// `[ptr, count] -> Any`: a vector of the `count` words at `ptr`. Only the
    /// entry glue calls it, for the extra arguments of a variadic procedure.
    CollectRest = 4,
    /// `[vector, skip] -> Any`: the list of a rest vector's elements from `skip`.
    RestList = 5,
    /// `[var, value] -> none`: stores `value` in the variable `var` and fires
    /// its watchpoint set. Never fails.
    VariableSet = 6,
    /// `[kind, lhs, rhs] -> Any`: the generic numeric operation `kind` (a
    /// fixnum, see `build/arith.rs` `NumOp`) on two Scheme values. A non-number
    /// operand is the status, so baseline raises the error.
    Arith = 7,
    /// `[list] -> Any`: the length of a proper list as a fixnum. An improper
    /// or circular list is the status, so baseline raises the error.
    Length = 8,
    /// `[num_lo, num_hi, den_lo, den_hi] -> Any`
    ReduceRational128 = 9,
    /// `[generic, obj] -> Any`: a plain slot resolved by the generic's slot cache,
    /// guarded by class, writer bit and layout stamp; epoch is read before and
    /// after. A miss or an odd or changed epoch is the status.
    GenericSlotGet = 10,
    /// `[generic, obj, src] -> src`: the writer counterpart, through the checked
    /// slot setter. Never allocates, so no root is needed.
    GenericSlotPut = 11,
    /// `[generic, arg0, arg1, argc] -> Any`: cached `NO_NEXT` method body, read
    /// under the epoch seqlock. `argc` is raw; `arg1` is ignored when it is one.
    /// A non-cell argument, miss or changed epoch is the status.
    GenericMethod = 12,
    /// `[string, index, char] -> none`: `string-set!` after inline class and index
    /// checks. Immutable or shared strings, and wide characters in narrow buffers,
    /// deopt so baseline raises or detaches.
    StringSet = 13,
    /// `[ptr, count] -> Any`: list of `count` values at `ptr` (rest extras). Must
    /// not collect, so the unrooted callee frame it reads stays valid.
    ValuesRest = 14,
    /// `[list, index] -> Any`: `(list-ref list index)` for a fixnum index and
    /// a list with a pair at that position. Anything else is the status.
    ListRef = 15,
    /// `[list, n] -> Any`: `(list-head list n)`, a fresh list of the first `n`
    /// elements. A short list or a bad count is the status. It allocates.
    ListHead = 16,
    /// `[a, b] -> Any`: `(string=? a b)` for two strings. Anything else is the
    /// status.
    StringEq = 17,
    /// `[a, b] -> Any`: `(string-append a b)` for two strings; a fresh string.
    /// It allocates.
    StringAppend = 18,
    /// `[string, start, end] -> Any`: `(substring string start end)`. A bad range
    /// or operand is the status. It allocates.
    Substring = 19,
    /// `[list] -> Any`: `(list->vector list)` for a proper list. It allocates.
    ListToVector = 20,
    /// `[vector] -> Any`: `(vector->list vector)`. It allocates.
    VectorToList = 21,
    /// `[char] -> Any`: `(char-whitespace? char)` as `#t`/`#f`, the slow path
    /// for a non-ASCII character.
    CharWhitespace = 22,
}

/// Effects of a helper call. List and string helpers never run Scheme code or
/// write variables, and failing checks deopt first; the rest are calls.
fn helper_effects(helper: HelperRef) -> Effects {
    let is = |h: Helper| helper == h.helper_ref();
    let reads = SemanticEffects::CAR
        .union(SemanticEffects::CDR)
        .union(SemanticEffects::VECTOR)
        .union(SemanticEffects::STRING);
    if is(Helper::ListRef) || is(Helper::StringEq) {
        Effects::read(MemoryRegion::Heap, reads).checked()
    } else if is(Helper::CharWhitespace) {
        Effects::pure().checked()
    } else if is(Helper::ListHead)
        || is(Helper::StringAppend)
        || is(Helper::Substring)
        || is(Helper::ListToVector)
        || is(Helper::VectorToList)
    {
        Effects::allocate()
            .union(Effects::read(MemoryRegion::Heap, reads))
            .checked()
    } else {
        Effects::for_call()
    }
}

impl Helper {
    pub fn helper_ref(self) -> HelperRef {
        HelperRef::from_u32(self as u32)
    }
}

/// An immediate or a constant-table slot. Never a movable heap pointer, so code
/// can embed it directly.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Constant {
    Int32(i32),
    /// A raw 64-bit integer immediate. Like a raw int32 it is not a Scheme
    /// value and can be embedded in code.
    Int64(i64),
    Double(u64),
    /// A tagged immediate such as a boolean, null or character, as raw bits.
    Bits(u64),
    /// A slot in the unit's constant table, for objects that may move.
    Table(u32),
    /// Constant `index` of the bytecode of `code`, which lives in its
    /// non-moving code buffer. Code embeds its address.
    Pool {
        code: CodeRef,
        index: u32,
    },
    /// Address `offset` bytes into a section of `code`'s non-moving buffer. Code
    /// loads it through the import table, never as an immediate.
    Block {
        code: CodeRef,
        section: crate::runtime::codegen::import::Section,
        offset: i32,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Repr {
    Int32,
    Int64,
    /// An unboxed two-limb integer. Only `Box(Repr::Int128)` is defined for it:
    /// a fixnum if it fits `i32`, else a one- or two-limb `BIGINT`.
    Int128,
    Double,
}

/// What a call's return point does when the callee returns other than one
/// value. These are the bytecode's `MV_ERROR` and `MV_IGNORE`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ReturnValues {
    /// Raise, as a single-value return point does (`MV_ERROR`).
    Error,
    /// Take the first value and continue (`MV_IGNORE`).
    Ignore,
    /// A return point that forwards to a multiple-value entry
    /// (`return_point_forward`). One value continues; any other count leaves
    /// for a deopt exit at the entry, which baseline resumes.
    Forward,
    /// Forwards to a `return_point_values` entry taking exactly this many values
    /// (never one), read by `Op::ReturnedValue`. Other counts deopt at the entry.
    Take(u32),
    /// Like `Take` for `return_point_values_rest`: this many values or more; extras
    /// use `Op::ReturnedCount`/`ReturnedAddr`. Fewer deopts at the entry.
    TakeRest(u32),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum BitOp {
    And,
    Or,
    Xor,
}

/// The operation of [`Op::ShiftI32`] and [`Op::ShiftI64`]. The count is an
/// immediate below the lane width.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ShiftKind {
    /// Shift left, dropping the bits shifted out of the lane.
    Shl,
    /// Arithmetic (sign-filling) shift right.
    Sar,
    /// Logical (zero-filling) shift right of the lane's bit pattern.
    Shr,
    /// Rotate the lane's bit pattern right.
    Rotr,
}

/// The integer element [`Op::LoadBytevector`] reads.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct BvElem {
    /// 1, 2, 4 or 8. An 8-byte element is the raw 64-bit pattern, whose
    /// Scheme value is unsigned ([`Op::BoxU64`]) unless `signed`.
    pub bytes: u8,
    pub signed: bool,
    pub big_endian: bool,
}

impl BvElem {
    /// The IR type of the loaded value. An unsigned 32-bit element does not
    /// fit the int32 lane.
    pub fn result_type(self) -> crate::runtime::codegen::opt::ir::types::Type {
        use crate::runtime::codegen::opt::ir::types::Type;
        if self.bytes == 8 || (self.bytes == 4 && !self.signed) {
            Type::Int64
        } else {
            Type::Int32
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Cmp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl Cmp {
    /// The relation that holds exactly when this one does not.
    pub fn negated(self) -> Cmp {
        match self {
            Cmp::Eq => Cmp::Ne,
            Cmp::Ne => Cmp::Eq,
            Cmp::Lt => Cmp::Ge,
            Cmp::Le => Cmp::Gt,
            Cmp::Gt => Cmp::Le,
            Cmp::Ge => Cmp::Lt,
        }
    }

    /// The relation with its operands exchanged.
    pub fn swapped(self) -> Cmp {
        match self {
            Cmp::Lt => Cmp::Gt,
            Cmp::Le => Cmp::Ge,
            Cmp::Gt => Cmp::Lt,
            Cmp::Ge => Cmp::Le,
            other => other,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
#[repr(u8)]
pub enum MemoryRegion {
    /// Heap words no finer region names. As an effect it stands for every
    /// heap region, so a generic heap access aliases each of them.
    Heap = 0,
    Variables = 1,
    Modules = 2,
    Continuations = 3,
    Runtime = 4,
    Unknown = 5,
    Fixed = 6,
    /// The car of a pair.
    Car = 7,
    /// The cdr of a pair.
    Cdr = 8,
    /// The elements of a vector.
    VectorElements = 9,
    /// The free variables of a closure. Only `closure-set` on a closure the
    /// same procedure just allocated writes one, so no call clobbers them.
    ClosureFree = 10,
    /// The bytes of a bytevector.
    Bytevector = 11,
}

impl MemoryRegion {
    /// The region of word `field` of an instance of `class`.
    pub fn of_field(class: super::types::ClassRef, field: u32) -> Self {
        match (class, field) {
            (super::types::ClassRef::PAIR, 0) => MemoryRegion::Car,
            (super::types::ClassRef::PAIR, 1) => MemoryRegion::Cdr,
            _ => MemoryRegion::Heap,
        }
    }

    /// Whether the region is heap object memory: [`MemoryRegion::Heap`] or one
    /// of its parts.
    pub const fn is_heap(self) -> bool {
        matches!(
            self,
            MemoryRegion::Heap
                | MemoryRegion::Car
                | MemoryRegion::Cdr
                | MemoryRegion::VectorElements
                | MemoryRegion::ClosureFree
                | MemoryRegion::Bytevector
        )
    }
}

/// An instruction's operation, without operands; `[args]` lists them.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Op {
    /// `[] -> ty`
    Const(Constant),

    /// `[v] -> Int32`. Deopts unless `v` is a fixnum.
    CheckInt32,
    /// `[v] -> Int64`. Deopts unless `v` is a fixnum (still 32-bit at runtime, so
    /// the guard matches `CheckInt32`); sign-extends the payload.
    CheckInt64,
    /// `[v: Int64] -> Int64`. Deopts unless in fixnum range. Left from
    /// [`Op::CheckInt64`] after representation selection.
    CheckFitsI32,
    /// `[v] -> Int64`: a fixnum or a `BIGINT` fitting i64 (`i64::MIN` included),
    /// else deopt; reads it as `BigInt::try_as_i64` does. Accepting fixnums lets
    /// one guard type an `Int64` loop parameter that may hold either.
    CheckBigIntFits64,
    /// `[v] -> Int64`: bits of an exact integer in `0..2^64`, else deopt. Values
    /// `>= 2^63` read negative, so only [`Op::BitI64`], shifts, total i64
    /// arithmetic and [`Op::BoxU64`] may consume the result.
    CheckU64,
    /// `[v] -> Double`. Deopts unless `v` is a flonum.
    CheckDouble,
    /// `[v] -> Int32`. Deopts unless `v` is a character. The result is the
    /// code point.
    CheckChar,
    /// `[v: Any] -> Bytevector`. Deopts unless `v` is a mutable or an
    /// immutable bytevector. A bytevector's class and length never change.
    CheckBytevector,
    /// `[v] -> Heap(class)`. Deopts unless `v` is an instance of the class.
    CheckClass(ClassRef),
    /// `[closure] -> Closure(Some(code))`. Deopts unless the closure runs `code`.
    CheckCode(CodeRef),
    /// `[] -> none`. Deopts once the unit has been invalidated.
    CheckNotInvalid,
    /// `[variable] -> none`. Deopts while a watchpoint is installed on the
    /// variable, so the store after it need not fire one. A compile on another
    /// thread installs watchpoints, so the check stays with its store.
    CheckUnwatched,

    /// `[v] -> Any`. `Box(Repr::Int64)` gives a fixnum or allocates a one-limb
    /// `BIGINT`, which has no GC fields and is written before any safepoint (see
    /// [`Op::effects`]).
    Box(Repr),
    /// `[v] -> Int32 | Int64 | Double`. Assumes `v` was checked.
    Unbox(Repr),
    /// `[v: Int64] -> Int32`: the low 32 bits, for a raw i64 loop parameter feeding
    /// the int32 lane without boxing.
    Int64ToInt32,
    /// `[v: Int32] -> Int64`. The sign extension of an int32.
    Int32ToInt64,
    /// `[v: Int64] -> Any`: the bits boxed as unsigned (allocates). When only frame
    /// states name it, representation selection makes it `Remat(RematKind::U64)`.
    BoxU64,

    /// `[a, b] -> Int32`. Deopts on overflow.
    AddI32Ovf,
    /// `[a, b] -> Int32`. Deopts on overflow.
    SubI32Ovf,
    /// `[a, b] -> Int32`. Deopts on overflow.
    MulI32Ovf,
    /// `[a, b] -> Int32`, truncating quotient. Deopts when `b` is zero or the
    /// quotient overflows (`MIN / -1`), so baseline raises or wraps.
    QuotI32,
    /// `[a, b] -> Int32`, remainder with the sign of `a`. Deopts when `b` is
    /// zero.
    RemI32,
    /// `[a, b] -> Int32`, modulo with the sign of `b`. Deopts when `b` is zero.
    ModI32,

    /// `[a, b] -> Int32`. Total 32-bit two's-complement wrapping add.
    AddI32,
    /// `[a, b] -> Int32`. Total wrapping subtract.
    SubI32,
    /// `[a, b] -> Int32`. Total wrapping multiply (the low 32 bits).
    MulI32,
    /// `[a, b] -> Int32`. Total bitwise operation. Both operands are
    /// sign-extended int32s, so the result is one too.
    BitI32(BitOp),
    /// `[a, b] -> Int64`. Total bitwise operation.
    BitI64(BitOp),
    /// `[a] -> Int32`. Total shift or rotate of the 32-bit pattern by an
    /// immediate in `1..32`; the result is the sign-extended 32-bit pattern.
    ShiftI32(ShiftKind, u8),
    /// `[a] -> Int64`. Total shift or rotate by an immediate in `1..64`.
    ShiftI64(ShiftKind, u8),
    /// `[a] -> Int32`. `a << n` for an immediate `n` in `0..32`. Deopts
    /// unless the exact product fits int32.
    ShlI32Ovf(u8),
    /// `[a, n] -> Int32`. Total shift or rotate of the 32-bit pattern of `a`
    /// by the low five bits of the int32 `n`, which is how the machine
    /// instructions read a register count.
    ShiftI32Var(ShiftKind),
    /// `[a, n] -> Int32`. `a << n` for an int32 `n`. Deopts unless `n` is in
    /// `0..32` and the exact product fits int32.
    ShlI32OvfVar,
    /// `[a, b] -> Int64`. Total.
    AddI64,
    SubI64,
    MulI64,
    /// `[a, b] -> Int64`. Deopts on overflow.
    AddI64Ovf,
    /// `[a, b] -> Int64`. Deopts on overflow.
    SubI64Ovf,
    /// `[a, b] -> Int64`. Deopts on overflow.
    MulI64Ovf,
    /// `[a, b] -> Int64`, truncating quotient. Deopts when `b` is zero or the
    /// quotient overflows (`MIN / -1`).
    QuotI64,
    /// `[a, b] -> Int64`, remainder with the sign of `a`. Deopts when `b` is
    /// zero.
    RemI64,
    ModI64,
    /// `[a, b] -> Bool`
    CmpI64(Cmp),
    /// `[a, b] -> Double`
    AddF64,
    /// `[a, b] -> Double`
    SubF64,
    /// `[a, b] -> Double`
    MulF64,
    /// `[a, b] -> Double`
    DivF64,
    MinF64,
    MaxF64,
    FloorF64,
    /// `[v: Double] -> Double`. The smallest integral value not less than `v`.
    CeilingF64,
    /// `[v: Double] -> Double`. The integral value nearest `v` toward zero.
    TruncateF64,
    /// `[v: Double] -> Double`. The hardware square root, as the baseline's
    /// `sqrt` flonum fast path computes it (libm's `sqrt` for a flonum).
    SqrtF64,
    /// `[v: Double] -> Double`. The absolute value: clears the sign bit.
    AbsF64,
    /// `[a, b] -> Bool`
    CmpI32(Cmp),
    /// `[cond: Bool, a, b] -> ty`. `a` when `cond` holds, `b` otherwise,
    /// without a branch. The operands are words of one general-purpose
    /// representation (tagged, or a raw integer).
    Select,
    /// `[a, b] -> Bool`
    CmpF64(Cmp),
    /// `[a, b] -> Bool`. Compares the raw bits of two values, as `eq?`.
    EqBits,
    /// `[v] -> Bool`. Whether `v` is a fixnum.
    TestInt32,
    /// `[v] -> Bool`. Whether `v` is a fixnum, for the wide lane. Runtime
    /// fixnums are still 32-bit values, so it tests exactly what `TestInt32`
    /// does; it exists so the wide path names its own test.
    TestInt64,
    /// `[v: Int64] -> Bool`. Whether the raw value is in the fixnum range:
    /// [`Op::TestInt64`] on a raw int64.
    TestFitsI32,
    /// `[v] -> Bool`. Whether `v` is a flonum.
    TestDouble,
    /// `[v: Int32] -> Double`. The exact double of an int32.
    Int32ToDouble,
    /// `[v: Int64] -> Double`. The double of an int64, rounded to nearest.
    Int64ToDouble,
    /// `[v] -> Bool`. Whether `v` is a pair.
    TestPair,
    /// `[v] -> Bool`. Whether `v` is a character with a Unicode scalar
    /// value, exactly the test the baseline's `char?` fast path makes. Total.
    TestChar,
    /// `[v] -> Bool`. Whether `v` is `#t` or `#f`. Total.
    TestBoolean,
    /// `[v] -> Bool`. Whether `v` is a number: a fixnum, flonum, or a heap
    /// object of class `BIGINT`, `RATIONAL` or `COMPLEX`. Total, as the
    /// baseline's `number?` fast path.
    TestNumber,
    /// `[v] -> Bool`. Whether `v` is a heap object of the class. Total.
    TestClass(ClassRef),
    /// `[v] -> Bool`. Whether `v` is a heap object (a cell). Total.
    TestHeap,
    /// `[value] -> Bool`. Whether the value is a closure that runs `code`.
    TestCode(CodeRef),
    /// `[b] -> Any`. Boxes the boolean `b` as `#t` or `#f`. A Bool is a raw
    /// 0/1 flag, so a value that goes into a register or a frame state must
    /// pass through this first. Pure.
    BoolToValue,

    /// `[rational] -> Int64`: component `index` (0 numerator, 1 denominator) of a
    /// checked `RATIONAL`; deopts unless that `Number` is tagged `TAG_FIXNUM`.
    /// See objectmodel/number/layout.rs.
    LoadRationalComponent {
        index: u32,
    },
    /// `[rational] -> Int64`
    LoadRationalComponentWide {
        index: u32,
    },

    /// `[a: Int64, b: Int64] -> Int128`. The signed 64x64 widening product:
    /// the low limb is the truncating product and the high limb its signed
    /// high half. Total (every i64 pair has an exact i128 product).
    Mul64x64To128,
    /// `[a: Int128, b: Int128] -> Int128`. Deopts when the exact sum leaves i128.
    Add128Ovf,
    /// `[a: Int128, b: Int128] -> Int128`. Deopts on i128 overflow.
    Sub128Ovf,
    /// `[a: Int128, b: Int128] -> Bool`. Signed 128-bit comparison.
    Cmp128(Cmp),
    /// `[a: Int128] -> Int128`. Shift left by the immediate amount, which is
    /// at most 127.
    Shl128(u32),
    /// `[a: Int128] -> Int128`. Zero-filling shift right by the immediate
    /// amount, which is at most 127.
    Shr128(u32),
    /// `[a: Int128] -> Int128`. Sign-filling shift right by the immediate
    /// amount, which is at most 127.
    Ashr128(u32),
    /// `[a: Int64] -> Int128`. Sign-extends an i64 into the two-limb lane.
    ExtendI64To128,
    /// `[a: Int128] -> Int64`. The low limb.
    Int128Low,
    /// `[a: Int128] -> Int64`. The high limb.
    Int128High,
    /// `[obj] -> ty`. Reads word `field` of `obj`.
    Load {
        field: u32,
        region: MemoryRegion,
    },
    /// `[obj, v] -> none`. Writes word `field` of `obj`.
    Store {
        field: u32,
        region: MemoryRegion,
    },
    /// `[closure] -> Any`. Reads free variable `index`.
    LoadFree {
        index: u32,
    },
    /// `[cell] -> Any`
    LoadCell,
    /// `[cell, v] -> none`
    StoreCell,
    /// `[closure, v] -> none`. Writes free variable `index`.
    StoreFree {
        index: u32,
    },
    /// `[obj, v] -> none`. Records that `obj` now refers to `v`.
    WriteBarrier,

    /// `[vector] -> Int32`. The length of a checked vector. Deopts unless
    /// the length fits an int32.
    VectorLength,
    /// `[string, index] -> Int32`. Checks that `index` is a fixnum below the
    /// length of a checked string, and yields it as an int32. Deopts
    /// otherwise. The length word is payload word `STRING_LENGTH / 8`.
    CheckStringIndex,
    /// `[string, index: Int32] -> Any`. Reads character `index` of a checked
    /// string (bounds checked by [`Op::CheckStringIndex`]) and tags it. A
    /// wide string deopts to baseline.
    StringRef,
    /// `[vector, index] -> Int32`. Checks that `index` is a fixnum below the
    /// length of a checked vector, and yields it as an int32. Deopts otherwise.
    CheckIndex,
    /// `[vector, index: Int64] -> Int32`: [`Op::CheckIndex`] on a raw index of a
    /// class-checked vector (negatives fail the unsigned compare), so a counted
    /// loop can keep its counter unboxed.
    CheckIndexRaw,
    /// `[index] -> Int32` (`Int64` input when `raw`): bounds check against a
    /// constant length, left by partial escape analysis for a virtual aggregate.
    CheckBound {
        len: u32,
        raw: bool,
    },
    /// `[vector, index: Int32] -> Any`. Reads element `index`. The index was
    /// checked by [`Op::CheckIndex`].
    LoadElement,
    /// `[vector, index: Int32, v] -> none`. Writes element `index`. The index
    /// was checked by [`Op::CheckIndex`].
    StoreElement,
    /// `[bytevector, index: Int32] -> Int32`. Reads the unsigned byte
    /// `index`. The object is a class-checked bytevector and the index was
    /// checked by [`Op::CheckIndex`].
    LoadBytevectorU8,
    /// `[bytevector, index: Int32] -> Int32 | Int64`: integer at byte offset
    /// `index`; class and `index..index + bytes` already checked. See
    /// [`BvElem::result_type`].
    LoadBytevector(BvElem),
    /// `[bytevector, index: Int32] -> Double`: native-endian binary64, or binary32
    /// widened if `single`. Class and bounds checked; no alignment required.
    LoadBytevectorFloat {
        single: bool,
    },
    /// `[code: Int32] -> Any`. The character with code point `code`, which
    /// was checked to be a Unicode scalar value.
    CharFromCode,
    /// `[bytevector, index: Int32, v: Int32] -> none`: writes byte `v` of a
    /// class-checked bytevector; the index passed [`Op::CheckIndex`] and `v` is a
    /// fixnum in `0..=255`.
    StoreBytevectorU8,
    /// `[bytevector, index: Int32, v: Int32 | Int64] -> none`: low `elem.bytes`
    /// bytes in `elem`'s order. Class, bounds and range of `v` already checked.
    StoreBytevector(BvElem),
    /// `[bytevector, index: Int32, v: Double] -> none`: native-endian binary64, or
    /// binary32 if `single`. Class and bounds checked; no alignment required.
    StoreBytevectorFloat {
        single: bool,
    },

    /// `[car, cdr] -> Pair`
    AllocPair,
    /// `[free...] -> Closure(Some(code))`
    AllocClosure(CodeRef),
    /// `[slots...] -> Any`
    AllocEnv,
    /// `[elements...] -> Vector`
    AllocVector,
    /// `[size, fill] -> Vector` with fixnum length `size`. A non-fixnum, negative or
    /// too-large size deopts, so baseline runs `make-vector` and reports.
    AllocVectorFill,
    /// `[element...] -> Tuple` (class `TUPLE`): payload is the element count, then
    /// the elements. Records use it with the rtd first.
    AllocTuple,
    /// `[class, header, stamp_len, slot...] -> Any`: a class instance and its slot
    /// storage. `header` and `stamp_len` (`slots << 32 | stamp`) are raw `Int64`;
    /// `class` is a constant-table descriptor. For initarg-less `make-instance`.
    AllocInstance {
        class: u32,
        slots: u32,
    },
    /// `[num, den] -> Rational` from fixnums or single-limb `BIGINT`s, else deopt.
    /// Fresh and without a safepoint before its stores, so no write barrier.
    AllocRational,

    /// Marker for a removed allocation, rebuilt only at deopt; emits no code. It may
    /// appear only in frame states and as another marker's field, and a pass that
    /// mutates the object must not remove its stores.
    Remat(RematKind),

    /// `[obj] -> Any`: the slot cached by the `get_slot` site whose
    /// `OpGetSlotMetadata` is at `meta`. Deopts unless class and layout match and
    /// the slot is bound (see `build/object.rs`).
    SlotGet {
        meta: u64,
    },
    /// `[obj, v] -> none`: the `put_slot` counterpart; deopts before any store. The
    /// write barrier is built in, since it must name the slot storage, not `obj`.
    SlotPut {
        meta: u64,
    },

    /// `[callee, args...] -> Any`. A call to a known code block.
    CallKnown(CodeRef, ReturnValues),
    /// `[callee, args...] -> Any`
    CallGeneric(ReturnValues),
    /// `[call] -> Any`. The `index`th value a `ReturnValues::Take` call left
    /// in the callee frame. It reads the frame the next call reuses, so it
    /// must run right after `call` and stays ordered before any later call.
    ReturnedValue(u32),
    /// `[call] -> Int32`. The number of values a `Take`/`TakeRest` call
    /// returned, less `skip`. It reads the count register, so it must run
    /// right after `call`.
    ReturnedCount(u32),
    /// `[call] -> Int64`. The address of the `index`th value the call left in
    /// the callee frame, for a helper that reads the extras.
    ReturnedAddr(u32),
    /// `[args...] -> Any`. A returning runtime helper.
    CallHelper(HelperRef),
    /// `[args...] -> Any`
    CallPrim {
        prim: PrimRef,
        effects: Effects,
    },
    /// `[] -> none`. A yieldpoint, where GC may run.
    Safepoint,
}

impl Op {
    /// The operand count, or `None` when it varies.
    pub fn fixed_arity(self) -> Option<usize> {
        match self {
            Op::Const(_) | Op::CheckNotInvalid | Op::Safepoint => Some(0),
            Op::CheckInt32
            | Op::CheckUnwatched
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckBigIntFits64
            | Op::CheckU64
            | Op::BoxU64
            | Op::CheckDouble
            | Op::CheckChar
            | Op::VectorLength
            | Op::CheckClass(_)
            | Op::CheckBytevector
            | Op::CheckCode(_)
            | Op::Box(_)
            | Op::Unbox(_)
            | Op::Int64ToInt32
            | Op::Int32ToInt64
            | Op::ShiftI32(..)
            | Op::ShiftI64(..)
            | Op::ShlI32Ovf(_)
            | Op::CharFromCode
            | Op::LoadRationalComponent { .. }
            | Op::LoadRationalComponentWide { .. }
            | Op::Shl128(_)
            | Op::Shr128(_)
            | Op::Ashr128(_)
            | Op::ExtendI64To128
            | Op::Int128Low
            | Op::Int128High
            | Op::Load { .. }
            | Op::TestInt32
            | Op::TestInt64
            | Op::TestFitsI32
            | Op::TestDouble
            | Op::Int32ToDouble
            | Op::Int64ToDouble
            | Op::FloorF64
            | Op::CeilingF64
            | Op::TruncateF64
            | Op::SqrtF64
            | Op::AbsF64
            | Op::TestPair
            | Op::TestChar
            | Op::TestBoolean
            | Op::TestNumber
            | Op::TestClass(_)
            | Op::TestHeap
            | Op::TestCode(_)
            | Op::BoolToValue
            | Op::LoadFree { .. }
            | Op::LoadCell
            | Op::ReturnedValue(_)
            | Op::ReturnedCount(_)
            | Op::ReturnedAddr(_)
            | Op::CheckBound { .. }
            | Op::SlotGet { .. } => Some(1),
            Op::CheckIndex
            | Op::CheckIndexRaw
            | Op::CheckStringIndex
            | Op::StringRef
            | Op::LoadElement
            | Op::LoadBytevector(_)
            | Op::LoadBytevectorFloat { .. }
            | Op::LoadBytevectorU8 => Some(2),
            Op::StoreElement
            | Op::StoreBytevectorU8
            | Op::StoreBytevector(_)
            | Op::StoreBytevectorFloat { .. }
            | Op::Select => Some(3),
            Op::AddI32Ovf
            | Op::SubI32Ovf
            | Op::MulI32Ovf
            | Op::ShiftI32Var(_)
            | Op::ShlI32OvfVar
            | Op::QuotI32
            | Op::RemI32
            | Op::ModI32
            | Op::AddI32
            | Op::SubI32
            | Op::MulI32
            | Op::BitI32(_)
            | Op::BitI64(_)
            | Op::AddI64
            | Op::SubI64
            | Op::MulI64
            | Op::AddI64Ovf
            | Op::SubI64Ovf
            | Op::MulI64Ovf
            | Op::QuotI64
            | Op::RemI64
            | Op::ModI64
            | Op::CmpI64(_)
            | Op::Mul64x64To128
            | Op::Add128Ovf
            | Op::Sub128Ovf
            | Op::Cmp128(_)
            | Op::AddF64
            | Op::SubF64
            | Op::MulF64
            | Op::DivF64
            | Op::MinF64
            | Op::MaxF64
            | Op::CmpI32(_)
            | Op::CmpF64(_)
            | Op::EqBits
            | Op::Store { .. }
            | Op::StoreCell
            | Op::StoreFree { .. }
            | Op::WriteBarrier
            | Op::SlotPut { .. }
            | Op::AllocPair => Some(2),
            Op::AllocRational => Some(2),
            Op::AllocClosure(_)
            | Op::AllocEnv
            | Op::AllocVector
            | Op::AllocVectorFill
            | Op::AllocTuple
            | Op::AllocInstance { .. }
            | Op::Remat(_)
            | Op::CallKnown(..)
            | Op::CallGeneric(_)
            | Op::CallHelper(_)
            | Op::CallPrim { .. } => None,
        }
    }

    /// Whether the instruction produces a value.
    pub fn has_result(self) -> bool {
        !matches!(
            self,
            Op::CheckNotInvalid
                | Op::CheckUnwatched
                | Op::Store { .. }
                | Op::StoreCell
                | Op::StoreFree { .. }
                | Op::WriteBarrier
                | Op::StoreElement
                | Op::StoreBytevectorU8
                | Op::StoreBytevector(_)
                | Op::StoreBytevectorFloat { .. }
                | Op::SlotPut { .. }
                | Op::Safepoint
        )
    }

    /// Whether a failed check makes the instruction deopt. Such an
    /// instruction needs a frame state.
    pub fn can_deopt(self) -> bool {
        matches!(
            self,
            Op::CheckInt32
                | Op::CheckInt64
                | Op::CheckFitsI32
                | Op::CheckBigIntFits64
                | Op::CheckU64
                | Op::CheckDouble
                | Op::CheckChar
                | Op::CheckClass(_)
                | Op::CheckBytevector
                | Op::CheckCode(_)
                | Op::CheckNotInvalid
                | Op::CheckUnwatched
                | Op::VectorLength
                | Op::CheckIndex
                | Op::CheckIndexRaw
                | Op::CheckBound { .. }
                | Op::CheckStringIndex
                | Op::LoadRationalComponent { .. }
                | Op::LoadRationalComponentWide { .. }
                | Op::AllocRational
                | Op::Add128Ovf
                | Op::Sub128Ovf
                | Op::AddI32Ovf
                | Op::SubI32Ovf
                | Op::MulI32Ovf
                | Op::ShlI32Ovf(_)
                | Op::ShlI32OvfVar
                | Op::QuotI32
                | Op::RemI32
                | Op::ModI32
                | Op::AddI64Ovf
                | Op::SubI64Ovf
                | Op::MulI64Ovf
                | Op::QuotI64
                | Op::RemI64
                | Op::ModI64
                | Op::SlotGet { .. }
                | Op::SlotPut { .. }
        )
    }

    /// Whether the instruction is a call or a safepoint. Such an instruction
    /// needs a frame state for its livemask.
    /// Whether this is one of the dedicated allocation operations.
    pub fn is_alloc(self) -> bool {
        matches!(
            self,
            Op::AllocPair
                | Op::AllocClosure(_)
                | Op::AllocEnv
                | Op::AllocVector
                | Op::AllocVectorFill
                | Op::AllocTuple
                | Op::AllocInstance { .. }
        )
    }

    pub fn is_call(self) -> bool {
        matches!(
            self,
            Op::CallKnown(..)
                | Op::CallGeneric(_)
                | Op::CallHelper(_)
                | Op::CallPrim { .. }
                | Op::Safepoint
        )
    }

    /// Whether the instruction is a load of a [`MemoryRegion::Fixed`] word.
    pub fn is_fixed_load(self) -> bool {
        matches!(
            self,
            Op::Load {
                region: MemoryRegion::Fixed,
                ..
            }
        )
    }

    /// Whether a store whose object has type `object` may write a
    /// [`MemoryRegion::Fixed`] word.
    pub fn store_writes_fixed(self, object: Type) -> bool {
        if !self.effects().writes.overlaps(MemoryRanges::FIXED) {
            return false;
        }
        match (self, object) {
            (Op::StoreElement, Type::Vector) => false,
            (Op::StoreElement, Type::Heap(class)) => class == ClassRef::TUPLE,
            _ => true,
        }
    }

    pub fn effects(self) -> Effects {
        let guard = Effects::pure().checked();
        match self {
            Op::Const(_)
            | Op::Box(Repr::Int32)
            | Op::Box(Repr::Double)
            | Op::Unbox(Repr::Int32)
            | Op::Unbox(Repr::Int64)
            | Op::Unbox(Repr::Int128)
            | Op::Int64ToInt32
            | Op::Int32ToInt64
            | Op::AddI32
            | Op::SubI32
            | Op::MulI32
            | Op::BitI32(_)
            | Op::BitI64(_)
            | Op::ShiftI32(..)
            | Op::ShiftI32Var(_)
            | Op::ShiftI64(..)
            | Op::CharFromCode
            | Op::AddI64
            | Op::SubI64
            | Op::MulI64
            | Op::CmpI64(_)
            | Op::Mul64x64To128
            | Op::Cmp128(_)
            | Op::Shl128(_)
            | Op::Shr128(_)
            | Op::Ashr128(_)
            | Op::ExtendI64To128
            | Op::Int128Low
            | Op::Int128High
            | Op::AddF64
            | Op::SubF64
            | Op::MulF64
            | Op::DivF64
            | Op::MinF64
            | Op::MaxF64
            | Op::CmpI32(_)
            | Op::CmpF64(_)
            | Op::Select
            | Op::EqBits
            | Op::TestInt32
            | Op::TestInt64
            | Op::TestFitsI32
            | Op::TestDouble
            | Op::Int32ToDouble
            | Op::Int64ToDouble
            | Op::FloorF64
            | Op::CeilingF64
            | Op::TruncateF64
            | Op::SqrtF64
            | Op::AbsF64
            | Op::TestPair
            | Op::TestChar
            | Op::TestBoolean
            | Op::TestNumber
            | Op::TestClass(_)
            | Op::TestHeap
            | Op::BoolToValue
            // A marker allocates nothing while optimized code runs; its object
            // is rebuilt only at a deopt, so it has no runtime effect.
            | Op::Remat(_) => Effects::pure(),
            Op::TestCode(_) => Effects::read(MemoryRegion::Heap, SemanticEffects::NONE),
            Op::AllocPair
            | Op::AllocClosure(_)
            | Op::AllocEnv
            | Op::AllocVector
            | Op::AllocVectorFill
            | Op::AllocTuple
            | Op::AllocInstance { .. }
            | Op::AllocRational
            | Op::Box(Repr::Int64)
            | Op::Box(Repr::Int128)
            | Op::BoxU64 => Effects::allocate(),
            Op::Unbox(Repr::Double) | Op::StringRef => {
                Effects::read(MemoryRegion::Heap, SemanticEffects::NONE)
            }
            // A failed check deopts, so it cannot be dropped. `CheckBigIntFits64` also
            // reads the object's class and limbs.
            Op::CheckInt32
            | Op::CheckInt64
            | Op::CheckFitsI32
            | Op::CheckDouble
            | Op::CheckChar
            | Op::CheckClass(_)
            | Op::CheckBytevector
            | Op::CheckCode(_)
            | Op::VectorLength
            | Op::CheckIndex
            | Op::CheckIndexRaw
            | Op::CheckBound { .. }
            | Op::CheckStringIndex
            | Op::AddI32Ovf
            | Op::SubI32Ovf
            | Op::MulI32Ovf
            | Op::ShlI32Ovf(_)
            | Op::ShlI32OvfVar
            | Op::QuotI32
            | Op::RemI32
            | Op::ModI32
            | Op::AddI64Ovf
            | Op::SubI64Ovf
            | Op::MulI64Ovf
            | Op::QuotI64
            | Op::RemI64
            | Op::ModI64
            | Op::Add128Ovf
            | Op::Sub128Ovf => guard,
            Op::CheckBigIntFits64 | Op::CheckU64 => guard.union(Effects::read(
                MemoryRegion::Heap,
                SemanticEffects::NONE,
            )),
            // Reads the rational's class-checked tag and payload words; a
            // non-fixnum component deopts, so it is observable.
            Op::LoadRationalComponent { .. } | Op::LoadRationalComponentWide { .. } => {
                Effects::read(MemoryRegion::Heap, SemanticEffects::NONE).checked()
            }
            Op::LoadElement => {
                Effects::read(MemoryRegion::VectorElements, SemanticEffects::VECTOR)
            }
            Op::StoreElement => {
                let mut effects =
                    Effects::write(MemoryRegion::VectorElements, SemanticEffects::VECTOR);
                effects.writes = effects.writes.union(MemoryRanges::FIXED);
                effects
            }
            // Bytevector storage is separate from every other effect kind, so
            // these load and store no aliasing semantic state.
            Op::LoadBytevectorU8 | Op::LoadBytevector(_) | Op::LoadBytevectorFloat { .. } => {
                Effects::read(MemoryRegion::Bytevector, SemanticEffects::NONE)
            }
            Op::StoreBytevectorU8 | Op::StoreBytevector(_) | Op::StoreBytevectorFloat { .. } => {
                Effects::write(MemoryRegion::Bytevector, SemanticEffects::NONE)
            }
            Op::SlotGet { .. } => Effects::read(MemoryRegion::Heap, SemanticEffects::NONE).checked(),
            Op::SlotPut { .. } => Effects::write(MemoryRegion::Heap, SemanticEffects::NONE).checked(),
            Op::CheckNotInvalid => {
                Effects::read(MemoryRegion::Runtime, SemanticEffects::NONE).checked()
            }
            Op::CheckUnwatched => {
                Effects::read(MemoryRegion::Runtime, SemanticEffects::NONE).checked()
            }
            // A fixed word reads the same on every execution, so the load
            // does not depend on mutable state. It is still control
            // dependent: its object must be the right kind.
            Op::Load {
                region: MemoryRegion::Fixed,
                ..
            } => Effects {
                flags: EffectFlags::CONTROL_DEPENDENT,
                ..Effects::read(MemoryRegion::Fixed, SemanticEffects::NONE)
            },
            Op::Load { region, .. } => Effects::read(region, SemanticEffects::NONE),
            Op::Store { region, .. } => Effects::write(region, SemanticEffects::NONE),
            Op::LoadFree { .. } => Effects::read(MemoryRegion::ClosureFree, SemanticEffects::NONE),
            Op::LoadCell => Effects::read(MemoryRegion::Variables, SemanticEffects::VARIABLE),
            // The callee frame is stack memory no other region names, and
            // every call writes everything, so a later call stays after it.
            Op::ReturnedValue(_) | Op::ReturnedCount(_) | Op::ReturnedAddr(_) => {
                Effects::read(MemoryRegion::Unknown, SemanticEffects::NONE)
            }
            Op::StoreCell => Effects::write(MemoryRegion::Variables, SemanticEffects::VARIABLE),
            Op::StoreFree { .. } => {
                Effects::write(MemoryRegion::ClosureFree, SemanticEffects::NONE)
            }
            Op::WriteBarrier => Effects::write(MemoryRegion::Heap, SemanticEffects::NONE),
            Op::CallHelper(helper) => helper_effects(helper),
            Op::CallKnown(..) | Op::CallGeneric(_) => Effects::for_call(),
            // A safepoint can switch tasks, but unsynchronized writes need not be seen
            // ("Visibility of writes", docs/CONCURRENCY.md), so loads may move across it.
            Op::Safepoint => Effects::pure(),
            Op::CallPrim { effects, .. } => effects,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct InstData {
    pub op: Op,
    pub args: EntityList<Value>,
    pub result: Option<Value>,
    /// The state a deopt or call rebuilds. Set on every instruction that
    /// deopts or calls.
    pub frame: Option<FrameState>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Edge {
    pub block: Block,
    pub args: EntityList<Value>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum SwitchDensity {
    /// Entry `i` is the case for key `min + i`; holes hold the default target.
    Dense { min: i32 },
    /// The cases are sorted by key and need a search.
    Sparse,
}

/// The last instruction of a block.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Terminator {
    Jump(Edge),
    Branch {
        cond: Value,
        then: Edge,
        otherwise: Edge,
    },
    Switch {
        value: Value,
        cases: Vec<(i32, Edge)>,
        default: Edge,
        density: SwitchDensity,
    },
    Return(Value),
    /// Returns other than one value: values go to `fp[2..]`, count to `AC`. Every
    /// return address has a `%mv-jump` target, so this never deopts.
    ReturnMany {
        values: Vec<Value>,
    },
    /// A call that replaces the current frame (`frame` is the caller's). `check` is
    /// not a deopt guard: on a block mismatch the generic tail path is taken, since
    /// a tail-call frame is never rebuilt.
    TailCall {
        callee: Value,
        args: EntityList<Value>,
        frame: FrameState,
        check: Option<CodeRef>,
    },
    /// Leaves compiled code, rebuilding the frames in `frame`.
    Deopt {
        frame: FrameState,
        /// The block is code the profile never saw run, so an exit here says the profile is stale.
        unreached: bool,
    },
    Unreachable,
}

impl Terminator {
    /// The frame state of a terminator that leaves through one.
    pub fn frame(&self) -> Option<FrameState> {
        match self {
            Terminator::TailCall { frame, .. } | Terminator::Deopt { frame, .. } => Some(*frame),
            _ => None,
        }
    }

    pub fn edges(&self) -> SmallVec<[Edge; 2]> {
        match self {
            Terminator::Jump(edge) => smallvec::smallvec![*edge],
            Terminator::Branch {
                then, otherwise, ..
            } => smallvec::smallvec![*then, *otherwise],
            Terminator::Switch { cases, default, .. } => cases
                .iter()
                .map(|&(_, edge)| edge)
                .chain(std::iter::once(*default))
                .collect(),
            Terminator::Return(_)
            | Terminator::ReturnMany { .. }
            | Terminator::TailCall { .. }
            | Terminator::Deopt { .. }
            | Terminator::Unreachable => smallvec::smallvec![],
        }
    }

    pub fn edges_mut(&mut self) -> SmallVec<[&mut Edge; 2]> {
        match self {
            Terminator::Jump(edge) => smallvec::smallvec![edge],
            Terminator::Branch {
                then, otherwise, ..
            } => smallvec::smallvec![then, otherwise],
            Terminator::Switch { cases, default, .. } => cases
                .iter_mut()
                .map(|(_, edge)| edge)
                .chain(std::iter::once(default))
                .collect(),
            Terminator::Return(_)
            | Terminator::ReturnMany { .. }
            | Terminator::TailCall { .. }
            | Terminator::Deopt { .. }
            | Terminator::Unreachable => smallvec::smallvec![],
        }
    }

    /// Iterate each edge of the terminator. Same as [`edges`](Self::edges), but does not allocate a vector.
    pub fn for_each_edge_mut(&mut self, mut f: impl FnMut(&mut Edge) -> bool) {
        match self {
            Terminator::Jump(edge) => {
                f(edge);
            }
            Terminator::Branch {
                cond: _,
                then,
                otherwise,
            } => {
                if !f(then) {
                    return;
                }

                f(otherwise);
            }

            Terminator::Switch {
                value: _,
                cases,
                default,
                density: _,
            } => {
                for (_, edge) in cases.iter_mut() {
                    if !f(edge) {
                        return;
                    }
                }

                f(default);
            }

            _ => (),
        }
    }
}

/// The effect of an operation: memory ranges for aliasing, semantic bits for
/// dependencies and causes. A cause forces execution even if unused.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
#[repr(transparent)]
pub struct MemoryRanges(u16);

impl MemoryRanges {
    pub const NONE: Self = Self(0);
    /// Every heap region.
    pub const HEAP: Self = Self(
        1 << MemoryRegion::Heap as u8
            | 1 << MemoryRegion::Car as u8
            | 1 << MemoryRegion::Cdr as u8
            | 1 << MemoryRegion::VectorElements as u8
            | 1 << MemoryRegion::ClosureFree as u8
            | 1 << MemoryRegion::Bytevector as u8,
    );
    /// Every region an arbitrary call may read. [`MemoryRegion::Fixed`] is
    /// not in it.
    pub const TOP: Self = Self(((1 << (MemoryRegion::Unknown as u8 + 1)) - 1) | Self::HEAP.0);
    /// Every region an arbitrary call may write: [`MemoryRanges::TOP`] without
    /// closure free variables.
    pub const CALL_WRITES: Self = Self(Self::TOP.0 & !(1 << MemoryRegion::ClosureFree as u8));
    /// The words of [`MemoryRegion::Fixed`].
    pub const FIXED: Self = Self::region(MemoryRegion::Fixed);

    /// The words `region` names. [`MemoryRegion::Heap`] names every heap
    /// region.
    pub const fn region(region: MemoryRegion) -> Self {
        match region {
            MemoryRegion::Heap => Self::HEAP,
            _ => Self(1 << region as u8),
        }
    }

    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    pub const fn contains(self, other: Self) -> bool {
        self.0 & other.0 == other.0
    }

    pub const fn overlaps(self, other: Self) -> bool {
        self.0 & other.0 != 0
    }

    pub const fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    pub const fn without(self, other: Self) -> Self {
        Self(self.0 & !other.0)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
#[repr(transparent)]
pub struct EffectFlags(u16);

impl EffectFlags {
    pub const NONE: Self = Self(0);
    pub const TERMINAL: Self = Self(1 << 0);
    pub const EXITS_SIDEWAYS: Self = Self(1 << 1);
    pub const CONTROL_DEPENDENT: Self = Self(1 << 2);
    pub const READS_MUTABLE: Self = Self(1 << 3);
    pub const WRITES_LOCAL_STATE: Self = Self(1 << 4);
    pub const READS_LOCAL_STATE: Self = Self(1 << 5);
    pub const READS_PINNED: Self = Self(1 << 6);
    pub const WRITES_PINNED: Self = Self(1 << 7);
    pub const FENCE: Self = Self(1 << 8);
    pub const MAY_CALL: Self = Self(1 << 9);
    pub const MAY_RAISE: Self = Self(1 << 10);
    pub const ALLOCATES: Self = Self(1 << 11);

    pub const fn contains(self, flags: Self) -> bool {
        self.0 & flags.0 == flags.0
    }

    pub const fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
#[repr(transparent)]
pub struct SemanticEffects(u32);

impl SemanticEffects {
    pub const NONE: Self = Self(0);
    pub const MUTABLE_LEXICAL: Self = Self(1 << 0);
    pub const TOPLEVEL: Self = Self(1 << 1);
    pub const FLUID: Self = Self(1 << 2);
    pub const DEFINITE_BAILOUT: Self = Self(1 << 3);
    pub const POSSIBLE_BAILOUT: Self = Self(1 << 4);
    pub const ZERO_VALUES: Self = Self(1 << 5);
    pub const ALLOCATION: Self = Self(1 << 6);
    pub const TYPE_CHECK: Self = Self(1 << 7);
    pub const CAR: Self = Self(1 << 8);
    pub const CDR: Self = Self(1 << 9);
    pub const VECTOR: Self = Self(1 << 10);
    pub const VARIABLE: Self = Self(1 << 11);
    pub const STRING: Self = Self(1 << 12);
    pub const BYTEVECTOR: Self = Self(1 << 13);
    pub const UNKNOWN: Self = Self(1 << 14);
    pub const ALL: Self = Self((1 << 15) - 1);

    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    pub const fn contains(self, other: Self) -> bool {
        self.0 & other.0 == other.0
    }

    pub const fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    pub const fn without(self, other: Self) -> Self {
        Self(self.0 & !other.0)
    }

    pub const fn overlaps(self, other: Self) -> bool {
        self.0 & other.0 != 0
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
pub struct Effects {
    pub flags: EffectFlags,
    pub depends_on: SemanticEffects,
    pub causes: SemanticEffects,
    pub reads: MemoryRanges,
    pub writes: MemoryRanges,
}

impl Effects {
    pub const fn pure() -> Self {
        Self {
            flags: EffectFlags::NONE,
            depends_on: SemanticEffects::NONE,
            causes: SemanticEffects::NONE,
            reads: MemoryRanges::NONE,
            writes: MemoryRanges::NONE,
        }
    }

    /// A call, which may run anything.
    pub const fn for_call() -> Self {
        Self {
            flags: EffectFlags::EXITS_SIDEWAYS
                .union(EffectFlags::CONTROL_DEPENDENT)
                .union(EffectFlags::READS_MUTABLE)
                .union(EffectFlags::READS_PINNED)
                .union(EffectFlags::WRITES_PINNED)
                .union(EffectFlags::MAY_CALL)
                .union(EffectFlags::MAY_RAISE)
                .union(EffectFlags::ALLOCATES),
            depends_on: SemanticEffects::ALL,
            causes: SemanticEffects::ALL.without(SemanticEffects::DEFINITE_BAILOUT),
            reads: MemoryRanges::TOP,
            writes: MemoryRanges::CALL_WRITES,
        }
    }

    /// A primitive may touch heap and runtime state, allocate and raise, but runs no
    /// Scheme code and writes no [`MemoryRegion::Variables`] (so `load.cell` can
    /// hoist). `variable-set!` uses [`Effects::for_call`] instead.
    pub const fn for_primitive() -> Self {
        Self {
            flags: EffectFlags::CONTROL_DEPENDENT
                .union(EffectFlags::READS_MUTABLE)
                .union(EffectFlags::MAY_CALL)
                .union(EffectFlags::MAY_RAISE)
                .union(EffectFlags::ALLOCATES),
            depends_on: SemanticEffects::ALL,
            causes: SemanticEffects::ALL.without(SemanticEffects::DEFINITE_BAILOUT),
            reads: MemoryRanges::TOP,
            writes: MemoryRanges::CALL_WRITES
                .without(MemoryRanges::region(MemoryRegion::Variables)),
        }
    }

    pub const fn read(region: MemoryRegion, semantic: SemanticEffects) -> Self {
        Self {
            flags: EffectFlags::CONTROL_DEPENDENT.union(EffectFlags::READS_MUTABLE),
            depends_on: semantic,
            causes: SemanticEffects::NONE,
            reads: MemoryRanges::region(region),
            writes: MemoryRanges::NONE,
        }
    }

    pub const fn write(region: MemoryRegion, semantic: SemanticEffects) -> Self {
        Self {
            flags: EffectFlags::NONE,
            depends_on: SemanticEffects::NONE,
            causes: semantic,
            reads: MemoryRanges::NONE,
            writes: MemoryRanges::region(region),
        }
    }

    /// Adds the type-check cause and the raise flag, for an operation that
    /// may fail a check.
    pub const fn checked(mut self) -> Self {
        self.causes = self.causes.union(SemanticEffects::TYPE_CHECK);
        self.flags = self.flags.union(EffectFlags::MAY_RAISE);
        self
    }

    pub const fn allocate() -> Self {
        Self {
            flags: EffectFlags::ALLOCATES,
            depends_on: SemanticEffects::NONE,
            causes: SemanticEffects::ALLOCATION,
            reads: MemoryRanges::NONE,
            writes: MemoryRanges::region(MemoryRegion::Heap),
        }
    }

    pub const fn union(self, other: Self) -> Self {
        Self {
            flags: self.flags.union(other.flags),
            depends_on: self.depends_on.union(other.depends_on),
            causes: self.causes.union(other.causes),
            reads: self.reads.union(other.reads),
            writes: self.writes.union(other.writes),
        }
    }

    /// True when the operation has no observable cause and can be dropped
    /// when its result is unused. Dependencies alone do not force execution.
    pub const fn effect_free(self) -> bool {
        self.causes.is_empty()
            && !self.flags.contains(
                EffectFlags::TERMINAL
                    .union(EffectFlags::EXITS_SIDEWAYS)
                    .union(EffectFlags::MAY_CALL)
                    .union(EffectFlags::MAY_RAISE)
                    .union(EffectFlags::WRITES_LOCAL_STATE)
                    .union(EffectFlags::WRITES_PINNED)
                    .union(EffectFlags::FENCE),
            )
            && self.writes.is_empty()
    }

    /// True when the operation only allocates a fresh object. Such an
    /// operation can be dropped when its result is unused, since no program
    /// can observe the object.
    pub const fn allocation_only(self) -> bool {
        self.causes.contains(SemanticEffects::ALLOCATION)
            && self.causes.without(SemanticEffects::ALLOCATION).is_empty()
            && !self.flags.contains(
                EffectFlags::TERMINAL
                    .union(EffectFlags::EXITS_SIDEWAYS)
                    .union(EffectFlags::MAY_CALL)
                    .union(EffectFlags::MAY_RAISE)
                    .union(EffectFlags::WRITES_LOCAL_STATE)
                    .union(EffectFlags::WRITES_PINNED)
                    .union(EffectFlags::FENCE),
            )
            && self.reads.is_empty()
            && (self.writes.is_empty()
                || (self
                    .writes
                    .contains(MemoryRanges::region(MemoryRegion::Heap))
                    && self
                        .writes
                        .without(MemoryRanges::region(MemoryRegion::Heap))
                        .is_empty()))
    }

    /// True when reordering `self` and `other` would change behavior.
    pub const fn interferes(self, other: Self) -> bool {
        (self.flags.contains(EffectFlags::TERMINAL)
            && (other.flags.contains(EffectFlags::TERMINAL)
                || other.flags.contains(EffectFlags::CONTROL_DEPENDENT)
                || !other.writes.is_empty()))
            || (other.flags.contains(EffectFlags::TERMINAL)
                && (self.flags.contains(EffectFlags::CONTROL_DEPENDENT) || !self.writes.is_empty()))
            || (self.flags.contains(EffectFlags::EXITS_SIDEWAYS)
                && (!other.writes.is_empty()
                    || other.flags.contains(EffectFlags::CONTROL_DEPENDENT)))
            || (other.flags.contains(EffectFlags::EXITS_SIDEWAYS)
                && (!self.writes.is_empty() || self.flags.contains(EffectFlags::CONTROL_DEPENDENT)))
            || (self.flags.contains(EffectFlags::WRITES_LOCAL_STATE)
                && (other.flags.contains(EffectFlags::WRITES_LOCAL_STATE)
                    || other.flags.contains(EffectFlags::READS_LOCAL_STATE)))
            || (other.flags.contains(EffectFlags::WRITES_LOCAL_STATE)
                && (self.flags.contains(EffectFlags::WRITES_LOCAL_STATE)
                    || self.flags.contains(EffectFlags::READS_LOCAL_STATE)))
            || (self.flags.contains(EffectFlags::WRITES_PINNED)
                && (other.flags.contains(EffectFlags::WRITES_PINNED)
                    || other.flags.contains(EffectFlags::READS_PINNED)))
            || (other.flags.contains(EffectFlags::WRITES_PINNED)
                && (self.flags.contains(EffectFlags::WRITES_PINNED)
                    || self.flags.contains(EffectFlags::READS_PINNED)))
            || self.writes.overlaps(other.writes.union(other.reads))
            || other.writes.overlaps(self.writes.union(self.reads))
            || self.causes.overlaps(other.depends_on)
            || other.causes.overlaps(self.depends_on)
            || (self.flags.contains(EffectFlags::FENCE) && other.flags.contains(EffectFlags::FENCE))
    }
}
