//! The static type lattice of IR values.

use cranelift_entity::entity_impl;

use crate::heap::object::builtin_class_ids;

/// A code block of the unit, named by its index in [`Func::codes`](super::func::Func).
/// The IR never holds the code block itself, since it is a movable heap object.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CodeRef(u32);
entity_impl!(CodeRef, "code");

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CodeSource<'gc> {
    Root,
    /// Constant `index` of the root's bytecode pool, which holds a code block
    /// in the non-moving buffer.
    Pool(u32),
    /// A code block held as a rooted value from build to install, as for an inlined
    /// callee; the unit's constant table keeps it alive.
    Heap(crate::runtime::objectmodel::Value<'gc>),
}

/// A heap class. The payload is the builtin class id the object header
/// carries, so a `CheckClass` tests the header directly.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ClassRef(u32);
entity_impl!(ClassRef, "class");

impl ClassRef {
    pub const PAIR: Self = Self(builtin_class_ids::PAIR);
    pub const VARIABLE: Self = Self(builtin_class_ids::VARIABLE);
    pub const CLOSURE: Self = Self(builtin_class_ids::CLOSURE);
    pub const ENV_RECORD: Self = Self(builtin_class_ids::ENV_RECORD);
    pub const VECTOR: Self = Self(builtin_class_ids::VECTOR);
    pub const SYMBOL: Self = Self(builtin_class_ids::SYMBOL);

    pub const STRING: Self = Self(builtin_class_ids::STRING);
    pub const TUPLE: Self = Self(builtin_class_ids::TUPLE);
    /// The two bytevector classes. The bytevector primitives accept either.
    pub const MUTABLE_BYTEVECTOR: Self = Self(builtin_class_ids::MUTABLE_BYTEVECTOR);
    pub const IMMUTABLE_BYTEVECTOR: Self = Self(builtin_class_ids::IMMUTABLE_BYTEVECTOR);
    pub const BIGINT: Self = Self(builtin_class_ids::BIGINT);
    pub const RTD: Self = Self(builtin_class_ids::RTD);
    /// The exact rational class: two inline `Number`s, numerator then denominator
    /// (see `objectmodel/number/layout.rs`).
    pub const RATIONAL: Self = Self(builtin_class_ids::RATIONAL);

    pub const fn class_id(self) -> u32 {
        self.0
    }

    /// The class named by a class id, builtin or user-defined. The test is
    /// the header id, so it matches exact instances of that class only.
    pub const fn from_class_id(id: u32) -> Self {
        Self(id)
    }
}

/// The type of an SSA value. `Bottom` (unreachable) is below and `Any` above
/// every type, `Closure(Some(code))` is below `Closure(None)`, and the other
/// kinds are incomparable.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Type {
    Bottom,
    Int32,
    /// An unboxed 64-bit integer. It is not a Scheme value and exists only inside
    /// compiled code.
    Int64,
    /// An unboxed 128-bit integer (low, high limbs). Lowered to a fixed pair of LIR
    /// registers; never a block parameter or a frame value.
    Int128,
    Double,
    Bool,
    Null,
    Pair,
    Closure(Option<CodeRef>),
    Vector,
    Cell,
    Heap(ClassRef),
    Bytevector,
    /// An exact rational: a Scheme value known to have the two-`Number` payload of
    /// `alloc.rational`.
    Rational,
    Any,
}

impl Type {
    pub fn is_tagged(self) -> bool {
        !matches!(
            self,
            Type::Int32 | Type::Int64 | Type::Int128 | Type::Double | Type::Bool
        )
    }

    pub fn is_subtype_of(self, other: Type) -> bool {
        match (self, other) {
            (a, b) if a == b => true,
            (Type::Bottom, _) | (_, Type::Any) => true,
            (Type::Closure(Some(_)), Type::Closure(None)) => true,
            (Type::Heap(class), Type::Bytevector) => {
                class == ClassRef::MUTABLE_BYTEVECTOR || class == ClassRef::IMMUTABLE_BYTEVECTOR
            }
            _ => false,
        }
    }

    /// The least type above both `self` and `other`.
    pub fn join(self, other: Type) -> Type {
        if self.is_subtype_of(other) {
            other
        } else if other.is_subtype_of(self) {
            self
        } else if let (Type::Closure(_), Type::Closure(_)) = (self, other) {
            Type::Closure(None)
        } else {
            Type::Any
        }
    }

    /// The greatest type below both `self` and `other`.
    pub fn meet(self, other: Type) -> Type {
        if self.is_subtype_of(other) {
            self
        } else if other.is_subtype_of(self) {
            other
        } else {
            Type::Bottom
        }
    }
}
