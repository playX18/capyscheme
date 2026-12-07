use std::fmt::{self, Display, Formatter};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum GuardKind {
    /// A fixnum check (`CheckInt32`, or the fixnum test in a bounds check).
    Fixnum,
    Flonum,
    Char,
    Class,
    Code,
    /// The post-call invalidation check.
    Invalidated,
    /// A variable store found a watchpoint to fire.
    Watched,
    /// An int32 add/sub/multiply overflow.
    IntOverflow,
    /// An int64 value that leaves the fixnum range when it is boxed.
    Int64Range,
    /// A `BIGINT` guard: the wrong class, more than one limb, or a magnitude
    /// that does not fit an i64.
    BigInt,
    /// A rational component or operand guard: not a `RATIONAL`, a component
    /// that is not an `i32` fixnum, or an integer operand that is not a
    /// fixnum.
    Rational,
    /// A quotient/remainder/modulo zero-divisor or overflow.
    Division,
    /// A vector length or index range check.
    Range,
    /// A `get_slot`/`put_slot` cache miss.
    Slot,
    /// A primitive or runtime-helper error.
    Call,
    /// A multiple-value return point that exits.
    Return,
    /// An explicit `Terminator::Deopt` in the IR.
    Explicit,
    /// Code the profile never saw run: the unit is stale and is recompiled at once.
    Unreached,
    /// A lazy deopt: a return into, or a helper return in, a unit whose
    /// assumptions broke while the frame was live. Not a speculation failure,
    /// so it is not counted in the exit profile.
    Lazy,
}

impl GuardKind {
    pub fn as_str(self) -> &'static str {
        match self {
            GuardKind::Fixnum => "fixnum",
            GuardKind::Flonum => "flonum",
            GuardKind::Char => "char",
            GuardKind::Class => "class",
            GuardKind::Code => "code",
            GuardKind::Invalidated => "invalidated",
            GuardKind::Watched => "watched",
            GuardKind::IntOverflow => "int-overflow",
            GuardKind::Int64Range => "int64-range",
            GuardKind::BigInt => "bigint",
            GuardKind::Rational => "rational",
            GuardKind::Division => "division",
            GuardKind::Range => "range",
            GuardKind::Slot => "slot",
            GuardKind::Call => "call",
            GuardKind::Return => "return",
            GuardKind::Explicit => "explicit",
            GuardKind::Unreached => "unreached",
            GuardKind::Lazy => "lazy",
        }
    }
}

impl Display for GuardKind {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}
