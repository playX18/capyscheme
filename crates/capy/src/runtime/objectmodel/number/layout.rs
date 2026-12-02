//! In-memory [`Number`] layout, loaded directly by the JIT: a `u64` tag at 0, payload at 8.
//! | tag | variant | payload |
//! |-----|---------|---------|
//! | 0 | `Fixnum` | `i32` in the low 4 bytes (sign-extend; never read the rest) |
//! | 1 | `Flonum` | `f64` bits |
//! | 2, 3, 4 | `BigInt`, `Rational`, `Complex` | non-null `Gc` pointer |
//! A `Gc` payload must stay rooted or traced across any safepoint.
use super::{BigInt, Complex, Number, Rational};
use crate::heap::Gc;
use core::mem::{align_of, offset_of, size_of};
use core::ptr;

pub const TAG_FIXNUM: u64 = 0;
pub const TAG_FLONUM: u64 = 1;
pub const TAG_BIGINT: u64 = 2;
pub const TAG_RATIONAL: u64 = 3;
pub const TAG_COMPLEX: u64 = 4;

/// `repr(u64)` puts the discriminant first.
pub const TAG_OFFSET: usize = 0;
pub const TAG_BYTES: usize = size_of::<u64>();
pub const PAYLOAD_OFFSET: usize = TAG_BYTES;
/// Size of the largest payload (an `f64` or a `Gc` pointer).
pub const PAYLOAD_BYTES: usize = size_of::<u64>();
pub const SIZE: usize = size_of::<Number<'static>>();
pub const ALIGN: usize = align_of::<Number<'static>>();

/// Only these 4 bytes of the 8-byte payload word hold the value.
pub const FIXNUM_BYTES: usize = size_of::<i32>();
pub const FLONUM_BYTES: usize = size_of::<f64>();
pub const GC_POINTER_BYTES: usize = size_of::<Gc<'static, BigInt<'static>>>();

/// # Safety
///
/// `value` must point to a live, initialized `Number`.
#[inline(always)]
pub const unsafe fn tag(value: &Number<'_>) -> u64 {
    // SAFETY: a live `Number` starts with its `u64` discriminant.
    unsafe { ptr::read(value as *const Number<'_> as *const u64) }
}

/// # Safety
///
/// `value` must be a live `Number` tagged [`TAG_FIXNUM`].
#[inline(always)]
pub const unsafe fn fixnum_payload(value: &Number<'_>) -> i32 {
    // SAFETY: the caller guarantees the tag; the payload is 8-byte aligned.
    unsafe { payload_read::<i32>(value) }
}

/// # Safety
///
/// `value` must be a live `Number` tagged [`TAG_FLONUM`].
#[inline(always)]
pub const unsafe fn flonum_bits(value: &Number<'_>) -> u64 {
    // SAFETY: the caller guarantees the tag.
    unsafe { payload_read::<u64>(value) }
}

/// # Safety
///
/// `value` must be tagged [`TAG_BIGINT`], [`TAG_RATIONAL`] or [`TAG_COMPLEX`].
#[inline(always)]
pub const unsafe fn gc_pointer(value: &Number<'_>) -> usize {
    // SAFETY: the caller guarantees the tag.
    unsafe { payload_read::<usize>(value) }
}

/// # Safety
/// The caller has checked the tag, so the payload bytes of `T` are initialized and aligned.
#[inline(always)]
const unsafe fn payload_read<T>(value: &Number<'_>) -> T {
    // SAFETY: forwarded from the caller.
    unsafe { ptr::read((value as *const Number<'_> as *const u8).add(PAYLOAD_OFFSET) as *const T) }
}

/// Dangling `Gc` for the compile-time checks; never traced or dereferenced.
const fn unreachable_gc<'gc, T>() -> Gc<'gc, T> {
    // SAFETY: `Gc` is `repr(transparent)` over `NonNull<T>`; only the tag is matched.
    unsafe { core::mem::transmute(core::ptr::NonNull::<T>::dangling()) }
}

const _: () = {
    assert!(TAG_OFFSET == 0);
    assert!(TAG_BYTES == 8);
    assert!(PAYLOAD_OFFSET == TAG_BYTES);
    assert!(PAYLOAD_OFFSET == 8);
    assert!(PAYLOAD_BYTES == 8);
    assert!(SIZE == PAYLOAD_OFFSET + PAYLOAD_BYTES);
    assert!(SIZE == 16);
    assert!(ALIGN == 8);

    assert!(FIXNUM_BYTES == 4);
    assert!(FLONUM_BYTES == 8);
    assert!(GC_POINTER_BYTES == 8);

    let fixnum = Number::Fixnum(-7);
    assert!(unsafe { tag(&fixnum) } == TAG_FIXNUM);
    assert!(unsafe { fixnum_payload(&fixnum) } == -7);

    let flonum = Number::Flonum(-2.5);
    assert!(unsafe { tag(&flonum) } == TAG_FLONUM);
    assert!(unsafe { flonum_bits(&flonum) } == (-2.5f64).to_bits());

    let bigint = Number::BigInt(unreachable_gc());
    assert!(unsafe { tag(&bigint) } == TAG_BIGINT);

    let rational = Number::Rational(unreachable_gc());
    assert!(unsafe { tag(&rational) } == TAG_RATIONAL);

    let complex = Number::Complex(unreachable_gc());
    assert!(unsafe { tag(&complex) } == TAG_COMPLEX);

    // `Rational` and `Complex` are `repr(C)` pairs of `Number`s allocated at
    // `size_of::<T>()` (no `compute_size` hook), which the GC and JIT rely on.
    assert!(size_of::<Rational<'static>>() == 2 * SIZE);
    assert!(align_of::<Rational<'static>>() == ALIGN);
    assert!(offset_of!(Rational<'static>, numerator) == 0);
    assert!(offset_of!(Rational<'static>, denominator) == SIZE);
    assert!(size_of::<Rational<'static>>() == 32);

    assert!(size_of::<Complex<'static>>() == 2 * SIZE);
    assert!(align_of::<Complex<'static>>() == ALIGN);
    assert!(offset_of!(Complex<'static>, real) == 0);
    assert!(offset_of!(Complex<'static>, imag) == SIZE);
    assert!(size_of::<Complex<'static>>() == 32);
};
