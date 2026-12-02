//! Scheme numeric tower: fixnums, flonums, bignums, rationals and complex numbers.

mod arith;
mod bigint;
mod bitwise;
mod coerce;
mod compare;
mod complex_ops;
mod construct;
mod convert;
mod display;
mod exact;
pub mod layout;
mod parse;
mod predicates;
mod print;
mod rational;
mod rounding;
mod transcendental;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;
pub use bigint::*;
pub use convert::*;
pub use exact::*;
pub use parse::*;

use core::f64;
use std::{
    fmt,
    hash::{Hash, Hasher},
    iter::Peekable,
};

use crate::heap::{Gc, Trace, collection::Visitor};

use crate::heap::object::builtin_class_ids;
use crate::runtime::{MutationContext, objectmodel::ConversionError};

use crate::runtime::objectmodel::{ClassTagged, FromValue, IntoValue, Value};

const IEXPT_2N53: i64 = 0x20000000000000;
const IEXPT_2N52: i64 = 0x10000000000000;

#[derive(Trace)]
#[collect(no_drop)]
#[repr(C)]
pub struct Complex<'gc> {
    pub real: Number<'gc>,
    pub imag: Number<'gc>,
}

impl<'gc> Complex<'gc> {
    pub fn new(ctx: MutationContext<'gc>, real: Number<'gc>, imag: Number<'gc>) -> Gc<'gc, Self> {
        let complex = Complex { real, imag };
        ctx.allocate_with(complex, builtin_header_word(builtin_class_ids::COMPLEX))
    }
}
unsafe impl<'gc> ClassTagged for Complex<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::COMPLEX];
    const TYPE_NAME: &'static str = "complex";
}

#[derive(Trace)]
#[collect(no_drop)]
#[repr(C)]
pub struct Rational<'gc> {
    pub numerator: Number<'gc>,
    pub denominator: Number<'gc>,
}

impl<'gc> Rational<'gc> {
    pub fn new(
        ctx: MutationContext<'gc>,
        numerator: Number<'gc>,
        denominator: Number<'gc>,
    ) -> Gc<'gc, Self> {
        let rational = Rational {
            numerator,
            denominator,
        };
        ctx.allocate_with(rational, builtin_header_word(builtin_class_ids::RATIONAL))
    }
}

unsafe impl<'gc> ClassTagged for Rational<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::RATIONAL];
    const TYPE_NAME: &'static str = "rational";
}

/// A number of the Scheme numeric tower; `Fixnum` is 32-bit. The layout is runtime ABI
/// (see [`layout`]): do not reorder variants or add one before these five.
#[derive(Clone, Copy)]
#[repr(C, u64)]
pub enum Number<'gc> {
    Fixnum(i32),
    Flonum(f64),
    BigInt(Gc<'gc, BigInt<'gc>>),
    Rational(Gc<'gc, Rational<'gc>>),
    Complex(Gc<'gc, Complex<'gc>>),
}

unsafe impl<'gc> Trace for Number<'gc> {
    unsafe fn trace(&mut self, tracer: &mut Visitor) {
        match self {
            Number::Fixnum(_) => {}
            Number::Flonum(_) => {}
            Number::BigInt(b) => tracer.trace(b),
            Number::Rational(r) => tracer.trace(r),
            Number::Complex(c) => tracer.trace(c),
        }
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        let _ = weak_processor;
    }
}

impl<'gc> IntoValue<'gc> for Number<'gc> {
    fn into_value(self, _ctx: MutationContext<'gc>) -> Value<'gc> {
        match self {
            Number::Fixnum(i) => Value::new(i),
            Number::Flonum(f) => Value::new(f),
            Number::BigInt(b) => b
                .try_as_i64()
                .and_then(|v| i32::try_from(v).ok())
                .map(Value::new)
                .unwrap_or_else(|| Value::new(b)),
            Number::Rational(r) => Value::new(r),
            Number::Complex(c) => Value::new(c),
        }
    }
}

impl<'gc> FromValue<'gc> for Number<'gc> {
    fn try_from_value(
        _ctx: MutationContext<'gc>,
        value: Value<'gc>,
    ) -> Result<Self, ConversionError<'gc>> {
        if value.is_int32() {
            Ok(Number::Fixnum(value.as_int32()))
        } else if value.is::<BigInt>() {
            Ok(Number::BigInt(value.downcast::<BigInt>()))
        } else if value.is::<Rational>() {
            Ok(Number::Rational(value.downcast::<Rational>()))
        } else if value.is::<Complex>() {
            Ok(Number::Complex(value.downcast::<Complex>()))
        } else if value.is_flonum() {
            Ok(Number::Flonum(value.as_flonum()))
        } else {
            Err(ConversionError::TypeMismatch {
                pos: 0,
                expected: "number",
                found: value,
            })
        }
    }
}

impl<'gc> Value<'gc> {
    pub fn is_number(self) -> bool {
        self.is_inline_number()
            || self.is::<BigInt>()
            || self.is::<Rational>()
            || self.is::<Complex>()
    }

    pub fn number(self) -> Option<Number<'gc>> {
        if self.is_inline_number() {
            if self.is_int32() {
                return Some(Number::Fixnum(self.as_int32()));
            } else {
                return Some(Number::Flonum(self.as_flonum()));
            }
        }

        if self.is::<BigInt>() {
            return Some(Number::BigInt(self.downcast()));
        }

        if self.is::<Rational>() {
            return Some(Number::Rational(self.downcast()));
        }

        if self.is::<Complex>() {
            return Some(Number::Complex(self.downcast()));
        }

        None
    }
}

impl<'gc> Hash for Number<'gc> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        match self {
            Number::Fixnum(n) => n.hash(state),
            Number::Flonum(n) => n.to_bits().hash(state),
            Number::BigInt(b) => b.hash(state),
            Number::Rational(r) => {
                r.numerator.hash(state);
                r.denominator.hash(state);
            }
            Number::Complex(c) => {
                c.real.hash(state);
                c.imag.hash(state);
            }
        }
    }
}

const fn nbits32(mut x: u32) -> u32 {
    x = x - ((x >> 1) & 0x55555555);
    let t = (x >> 2) & 0x33333333;
    x = (x & 0x33333333) + t;
    x = (x + (x >> 4)) & 0x0F0F0F0F;
    // The top byte sums the four byte counts; the product wraps by design.
    x = x.wrapping_mul(0x01010101);
    x >> 24
}
