//! Bitfields over any storage and value types implementing `ToBitfield` and `FromBitfield`.

use atomic::Atomic;
use num::traits::*;
use std::{marker::PhantomData, sync::atomic::Ordering};

/// A bitfield descriptor, used through an alias. `S` storage, `T` value type, `POSITION`
/// and `SIZE` in bits (extra value bits are dropped), `SIGN_EXTEND` sign-extends on decode.
pub struct BitField<S, T, const POSITION: usize, const SIZE: usize, const SIGN_EXTEND: bool>(
    PhantomData<(S, T)>,
);

impl<S, T, const POSITION: usize, const SIZE: usize, const SIGN_EXTEND: bool> BitFieldTrait<S>
    for BitField<S, T, POSITION, SIZE, SIGN_EXTEND>
where
    S: ToPrimitive + FromPrimitive + One + PrimInt,
    T: FromBitfield<S> + ToBitfield<S> + PartialEq + Eq + Copy,
{
    type Type = T;

    const NEXT_BIT: usize = POSITION + SIZE;

    fn mask() -> S {
        S::from_usize((1 << SIZE) - 1).expect("invariant holds")
    }

    fn mask_in_place() -> S {
        S::from_usize(((1 << SIZE) - 1) << POSITION).expect("invariant holds")
    }

    fn shift() -> usize {
        POSITION
    }

    fn bitsize() -> usize {
        SIZE
    }

    fn encode(value: T) -> S {
        debug_assert!(Self::is_valid(value));
        Self::encode_unchecked(value)
    }

    fn decode(value: S) -> T {
        if SIGN_EXTEND {
            let u = value.to_u64().expect("invariant holds");

            let res = ((u << (64 - Self::NEXT_BIT)) as i64) >> (64 - SIZE);

            T::from_i64(res as _)
        } else {
            let u = value;

            T::from_bitfield(u.unsigned_shr(POSITION as _) & Self::mask())
        }
    }

    fn update(value: T, original: S) -> S {
        Self::encode(value) | (!Self::mask_in_place() & original)
    }

    fn is_valid(value: T) -> bool {
        Self::decode(Self::encode_unchecked(value)) == value
    }

    fn encode_unchecked(value: T) -> S {
        let u = value.to_bitfield();

        (u.bitand(Self::mask())).unsigned_shl(POSITION as _)
    }
}

pub trait ToBitfield<S>: Sized {
    fn to_bitfield(self) -> S;
    fn one() -> Self;
    fn zero() -> Self;
}

pub trait FromBitfield<S>: Sized {
    fn from_bitfield(value: S) -> Self;
    fn from_i64(value: i64) -> Self;
}

impl<S: One + Zero> ToBitfield<S> for bool {
    fn to_bitfield(self) -> S {
        if self { S::one() } else { S::zero() }
    }

    fn one() -> Self {
        true
    }

    fn zero() -> Self {
        false
    }
}

impl<S: One + Zero + PartialEq + Eq> FromBitfield<S> for bool {
    fn from_bitfield(value: S) -> Self {
        value != S::zero()
    }

    fn from_i64(value: i64) -> Self {
        value != 0
    }
}

macro_rules! impl_tofrom_bitfield {
    ($($t:ty)*) => {
        $(
            impl<S: NumCast + One + Zero + ToPrimitive + FromPrimitive> ToBitfield<S> for $t {
                fn to_bitfield(self) -> S {
                    <S as NumCast>::from(self).expect("invariant holds")
                }

                fn one() -> Self {
                    1
                }

                fn zero() -> Self {
                    0
                }
            }

            impl<S: One + Zero + ToPrimitive + FromPrimitive> FromBitfield<S> for $t {
                fn from_bitfield(value: S) -> Self {
                    <$t as NumCast>::from(value).expect("invariant holds")
                }

                fn from_i64(value: i64) -> Self {
                    value as _
                }
            }
        )*
    };
}

impl_tofrom_bitfield!(u8 u16 u32 u64 usize);
macro_rules! impl_tofrom_bitfield_signed {
    ($($t:ty => $unsigned:ty)*) => {
        $(
            impl<S: NumCast + One + Zero + ToPrimitive + FromPrimitive> ToBitfield<S> for $t {
                fn to_bitfield(self) -> S {
                    <S as NumCast>::from(self as $unsigned).expect("invariant holds")
                }

                fn one() -> Self {
                    1
                }

                fn zero() -> Self {
                    0
                }
            }

            impl<S: One + Zero + ToPrimitive + FromPrimitive> FromBitfield<S> for $t {
                fn from_bitfield(value: S) -> Self {
                    <$t as NumCast>::from(value).expect("invariant holds")
                }

                fn from_i64(value: i64) -> Self {
                    value as _
                }
            }
        )*
    };
}

impl_tofrom_bitfield_signed!(i8 => u8 i16 => u16 i32 => u32 i64 => u64 isize => usize);

/// Lets storage and value types be generic.
pub trait BitFieldTrait<S>
where
    S: PrimInt + ToPrimitive + FromPrimitive + One,
{
    type Type: Copy + FromBitfield<S> + ToBitfield<S> + PartialEq + Eq;

    /// Position of the bit after this field.
    const NEXT_BIT: usize;
    fn mask() -> S;
    fn mask_in_place() -> S;
    fn shift() -> usize;
    fn bitsize() -> usize;
    /// Encodes `value` as bitfield.
    /// # Panics
    /// If `value` is not valid.
    fn encode(value: Self::Type) -> S;
    fn decode(storage: S) -> Self::Type;
    fn update(value: Self::Type, original: S) -> S;
    fn is_valid(value: Self::Type) -> bool;
    /// Bits that cannot be encoded are stripped.
    fn encode_unchecked(value: Self::Type) -> S;
}

pub struct AtomicBitfieldContainer<T: bytemuck::NoUninit>(Atomic<T>);

impl<T: bytemuck::NoUninit + FromPrimitive + ToPrimitive + PrimInt> AtomicBitfieldContainer<T> {
    pub fn new(value: T) -> Self {
        Self(Atomic::new(value))
    }

    pub fn load(&self, order: Ordering) -> T {
        self.0.load(order)
    }

    pub fn store(&self, value: T, order: Ordering) {
        self.0.store(value, order)
    }

    /// Weak CAS, as `compare_exchange_weak` on std atomics.
    pub fn compare_exchange_weak(
        &self,
        current: T,
        new: T,
        success: Ordering,
        failure: Ordering,
    ) -> Result<T, T> {
        self.0.compare_exchange_weak(current, new, success, failure)
    }

    pub fn read<B: BitFieldTrait<T>>(&self) -> B::Type {
        B::decode(self.load(Ordering::Relaxed))
    }

    /// Update container according to bitfield `B`, performs CAS under the hood.
    pub fn update<B: BitFieldTrait<T>>(&self, value: B::Type) {
        let mut old_field = self.0.load(Ordering::Relaxed);
        let mut new_field;
        loop {
            new_field = B::update(value, old_field);
            match self.0.compare_exchange_weak(
                old_field,
                new_field,
                Ordering::Relaxed,
                Ordering::Relaxed,
            ) {
                Ok(_) => {
                    break;
                }
                Err(x) => {
                    old_field = x;
                }
            }
        }
    }
}

macro_rules! atomic_ops_common {
    ($($t: ty)*) => {
        $(impl AtomicBitfieldContainer<$t> {
            pub fn fetch_or<B: BitFieldTrait<$t>>(&self, value: B::Type) {
                self.0.fetch_or(B::encode(value), Ordering::Relaxed);
            }
            pub fn fetch_and<B: BitFieldTrait<$t>>(&self, value: B::Type) {
                self.0.fetch_and(B::encode(value), Ordering::Relaxed);
            }
            pub fn fetch_xor<B: BitFieldTrait<$t>>(&self, value: B::Type) {
                self.0.fetch_xor(B::encode(value), Ordering::Relaxed);
            }

            pub fn try_acquire<B: BitFieldTrait<$t>>(&self) -> bool {
                let mask = B::encode(B::Type::one());
                let old_field = self.0.fetch_or(mask, Ordering::Relaxed);
                B::decode(old_field) == B::Type::zero()
            }
        })*
    };
}

atomic_ops_common!(u8 u16 u32 u64 i8 i16 i32 i64 usize isize);
