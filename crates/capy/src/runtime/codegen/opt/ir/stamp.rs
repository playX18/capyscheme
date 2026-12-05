//! Stamps: what is known about the Scheme value an SSA value holds.
//!
//! A stamp is a set of value kinds (a value of one kind is never one of
//! another), refined by the exact class of a heap object or the code of a
//! closure. Stamps describe tagged values only; a raw value has
//! [`Stamp::TOP`].

use std::fmt;

use super::types::{ClassRef, CodeRef, Type};
use crate::heap::object::builtin_class_ids;
use crate::runtime::objectmodel::Value as SchemeValue;

/// A set of value kinds.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct Kinds(u32);

impl Kinds {
    pub const NONE: Self = Self(0);
    pub const FIXNUM: Self = Self(1 << 0);
    pub const FLONUM: Self = Self(1 << 1);
    pub const NULL: Self = Self(1 << 2);
    pub const TRUE: Self = Self(1 << 3);
    pub const FALSE: Self = Self(1 << 4);
    pub const CHAR: Self = Self(1 << 5);
    /// Every other immediate: unspecified, eof, void, undefined and so on.
    pub const OTHER_IMMEDIATE: Self = Self(1 << 6);
    pub const PAIR: Self = Self(1 << 7);
    pub const VECTOR: Self = Self(1 << 8);
    pub const CLOSURE: Self = Self(1 << 9);
    /// A mutable or immutable bytevector, the classes the bytevector
    /// primitives accept.
    pub const BYTEVECTOR: Self = Self(1 << 10);
    pub const STRING: Self = Self(1 << 11);
    pub const SYMBOL: Self = Self(1 << 12);
    pub const VARIABLE: Self = Self(1 << 13);
    pub const BIGINT: Self = Self(1 << 14);
    pub const RATIONAL: Self = Self(1 << 15);
    /// Every heap object of another class.
    pub const OTHER_HEAP: Self = Self(1 << 16);

    pub const BOOLEAN: Self = Self(Self::TRUE.0 | Self::FALSE.0);
    pub const IMMEDIATE: Self = Self(
        Self::FIXNUM.0
            | Self::FLONUM.0
            | Self::NULL.0
            | Self::BOOLEAN.0
            | Self::CHAR.0
            | Self::OTHER_IMMEDIATE.0,
    );
    pub const HEAP: Self = Self(
        Self::PAIR.0
            | Self::VECTOR.0
            | Self::CLOSURE.0
            | Self::BYTEVECTOR.0
            | Self::STRING.0
            | Self::SYMBOL.0
            | Self::VARIABLE.0
            | Self::BIGINT.0
            | Self::RATIONAL.0
            | Self::OTHER_HEAP.0,
    );
    /// The kinds `number?` accepts. A complex number is an `OTHER_HEAP`
    /// object, so a number may be one.
    pub const NUMBER: Self = Self(
        Self::FIXNUM.0 | Self::FLONUM.0 | Self::BIGINT.0 | Self::RATIONAL.0 | Self::OTHER_HEAP.0,
    );
    /// The kinds that are certainly numbers.
    pub const SURE_NUMBER: Self =
        Self(Self::FIXNUM.0 | Self::FLONUM.0 | Self::BIGINT.0 | Self::RATIONAL.0);
    pub const ALL: Self = Self(Self::IMMEDIATE.0 | Self::HEAP.0);

    pub const fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    pub const fn intersect(self, other: Self) -> Self {
        Self(self.0 & other.0)
    }

    pub const fn without(self, other: Self) -> Self {
        Self(self.0 & !other.0)
    }

    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    pub const fn is_subset(self, other: Self) -> bool {
        self.0 & !other.0 == 0
    }

    pub const fn overlaps(self, other: Self) -> bool {
        self.0 & other.0 != 0
    }

    /// Whether every value of these kinds is one value: `'()`, `#t` or `#f`.
    pub const fn is_singleton(self) -> bool {
        self.0 == Self::NULL.0 || self.0 == Self::TRUE.0 || self.0 == Self::FALSE.0
    }

    /// The kind of an instance of `class`.
    pub fn of_class(class: ClassRef) -> Self {
        match class.class_id() {
            builtin_class_ids::PAIR => Self::PAIR,
            builtin_class_ids::VECTOR => Self::VECTOR,
            builtin_class_ids::CLOSURE => Self::CLOSURE,
            builtin_class_ids::MUTABLE_BYTEVECTOR | builtin_class_ids::IMMUTABLE_BYTEVECTOR => {
                Self::BYTEVECTOR
            }
            builtin_class_ids::STRING => Self::STRING,
            builtin_class_ids::SYMBOL => Self::SYMBOL,
            builtin_class_ids::VARIABLE => Self::VARIABLE,
            builtin_class_ids::BIGINT => Self::BIGINT,
            builtin_class_ids::RATIONAL => Self::RATIONAL,
            _ => Self::OTHER_HEAP,
        }
    }

    /// Whether `class` is the only class of its kind, so that a failed
    /// test of the class rules the kind out.
    pub fn class_is_kind(class: ClassRef) -> bool {
        Self::of_class(class) != Self::OTHER_HEAP && Self::of_class(class) != Self::BYTEVECTOR
    }

    /// The kind of the tagged value `bits`.
    pub fn of_bits(bits: u64) -> Self {
        let value = SchemeValue::from_raw(bits);
        if value.is_int32() {
            Self::FIXNUM
        } else if value.is_flonum() {
            Self::FLONUM
        } else if value.is_null() {
            Self::NULL
        } else if value.raw_i64() == SchemeValue::VALUE_TRUE {
            Self::TRUE
        } else if value.raw_i64() == SchemeValue::VALUE_FALSE {
            Self::FALSE
        } else if value.is_char() {
            Self::CHAR
        } else if value.is_cell() {
            Self::HEAP
        } else {
            Self::OTHER_IMMEDIATE
        }
    }
}

impl fmt::Debug for Kinds {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        const NAMES: [&str; 17] = [
            "fixnum",
            "flonum",
            "null",
            "true",
            "false",
            "char",
            "imm",
            "pair",
            "vector",
            "closure",
            "bytevector",
            "string",
            "symbol",
            "variable",
            "bigint",
            "rational",
            "heap",
        ];
        if *self == Self::ALL {
            return write!(f, "any");
        }
        let names: Vec<&str> = (0..NAMES.len())
            .filter(|bit| self.0 & (1 << bit) != 0)
            .map(|bit| NAMES[bit])
            .collect();
        if names.is_empty() {
            write!(f, "none")
        } else {
            write!(f, "{}", names.join("|"))
        }
    }
}

/// The kinds of a value, and for a heap object of a single kind its exact
/// class and, for a closure, its code.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Stamp {
    pub kinds: Kinds,
    /// Every heap object of the stamp is an instance of exactly this class.
    /// Set only when `kinds` holds no other heap kind.
    pub class: Option<ClassRef>,
    /// Every closure of the stamp runs this code. Set only with `kinds`
    /// [`Kinds::CLOSURE`].
    pub code: Option<CodeRef>,
}

impl Stamp {
    pub const TOP: Self = Self::kinds(Kinds::ALL);
    pub const BOTTOM: Self = Self::kinds(Kinds::NONE);

    pub const fn kinds(kinds: Kinds) -> Self {
        Self {
            kinds,
            class: None,
            code: None,
        }
    }

    pub fn class(class: ClassRef) -> Self {
        Self {
            kinds: Kinds::of_class(class),
            class: Some(class),
            code: None,
        }
    }

    pub fn code(code: CodeRef) -> Self {
        Self {
            kinds: Kinds::CLOSURE,
            class: Some(ClassRef::CLOSURE),
            code: Some(code),
        }
    }

    pub fn is_bottom(self) -> bool {
        self.kinds.is_empty()
    }

    /// The stamp a value of static type `ty` has.
    pub fn of_type(ty: Type) -> Self {
        match ty {
            Type::Bottom => Self::BOTTOM,
            Type::Null => Self::kinds(Kinds::NULL),
            Type::Pair => Self::class(ClassRef::PAIR),
            Type::Closure(Some(code)) => Self::code(code),
            Type::Closure(None) => Self::class(ClassRef::CLOSURE),
            Type::Vector => Self::class(ClassRef::VECTOR),
            Type::Cell => Self::class(ClassRef::VARIABLE),
            Type::Heap(class) => Self::class(class),
            Type::Bytevector => Self::kinds(Kinds::BYTEVECTOR),
            Type::Rational => Self::class(ClassRef::RATIONAL),
            _ => Self::TOP,
        }
    }

    /// The values both stamps allow.
    pub fn meet(self, other: Self) -> Self {
        let mut kinds = self.kinds.intersect(other.kinds);
        let class = match (self.class, other.class) {
            (Some(a), Some(b)) if a != b => {
                kinds = kinds.without(Kinds::HEAP);
                None
            }
            (a, b) => a.or(b),
        };
        let code = match (self.code, other.code) {
            (Some(a), Some(b)) if a != b => {
                kinds = kinds.without(Kinds::CLOSURE);
                None
            }
            (a, b) => a.or(b),
        };
        Self::normal(kinds, class, code)
    }

    /// The values either stamp allows.
    pub fn join(self, other: Self) -> Self {
        if self.is_bottom() {
            return other;
        }
        if other.is_bottom() {
            return self;
        }
        let kinds = self.kinds.union(other.kinds);
        let class = (self.class == other.class).then_some(self.class).flatten();
        let code = (self.code == other.code).then_some(self.code).flatten();
        Self::normal(kinds, class, code)
    }

    /// Drops a class or code that `kinds` no longer supports.
    fn normal(kinds: Kinds, class: Option<ClassRef>, code: Option<CodeRef>) -> Self {
        let heap = kinds.intersect(Kinds::HEAP);
        let class = class.filter(|&class| !heap.is_empty() && heap == Kinds::of_class(class));
        let code = code.filter(|_| heap == Kinds::CLOSURE);
        Self { kinds, class, code }
    }

    /// The stamp without `kinds`.
    pub fn without(self, kinds: Kinds) -> Self {
        Self::normal(self.kinds.without(kinds), self.class, self.code)
    }

    /// Whether every value of the stamp is an instance of `class`.
    pub fn proves_class(self, class: ClassRef) -> bool {
        !self.is_bottom()
            && self.kinds.is_subset(Kinds::of_class(class))
            && (self.class == Some(class) || Kinds::class_is_kind(class))
    }

    /// Whether no value of the stamp is an instance of `class`.
    pub fn excludes_class(self, class: ClassRef) -> bool {
        !self.kinds.overlaps(Kinds::of_class(class))
            || self.class.is_some_and(|known| known != class)
    }
}
