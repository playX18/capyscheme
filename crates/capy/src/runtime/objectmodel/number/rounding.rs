use super::*;

impl<'gc> Number<'gc> {
    pub fn floor(self, ctx: MutationContext<'gc>) -> Self {
        let n = self;
        match n {
            Number::Fixnum(_) | Number::BigInt(_) => n,
            Number::Flonum(fl) => Self::Flonum(libm::floor(fl)),

            Number::Rational(rn) => {
                if rn.numerator.is_negative() {
                    return Self::sub(
                        ctx,
                        Self::quotient(ctx, rn.numerator, rn.denominator),
                        Number::Fixnum(1),
                    );
                }

                Self::quotient(ctx, rn.numerator, rn.denominator)
            }

            _ => unreachable!(),
        }
    }

    pub fn ceiling(self, ctx: MutationContext<'gc>) -> Self {
        let n = self;
        match n {
            Number::Fixnum(_) | Number::BigInt(_) => n,
            Number::Flonum(fl) => Self::Flonum(libm::ceil(fl)),

            Number::Rational(rn) => {
                if rn.numerator.is_positive() {
                    return Self::add(
                        ctx,
                        Self::quotient(ctx, rn.numerator, rn.denominator),
                        Number::Fixnum(1),
                    );
                }

                Self::quotient(ctx, rn.numerator, rn.denominator)
            }

            _ => unreachable!(),
        }
    }

    pub fn truncate(self, ctx: MutationContext<'gc>) -> Self {
        match self {
            Self::Fixnum(_) | Self::BigInt(_) => self,
            Self::Flonum(fl) => Self::Flonum(fl.trunc()),

            Self::Rational(rn) => Self::quotient(ctx, rn.numerator, rn.denominator),

            _ => unreachable!(),
        }
    }

    /// The nearest integer, choosing the even one at a tie, as R6RS and R7RS require.
    pub fn round(self, ctx: MutationContext<'gc>) -> Self {
        match self {
            Self::Fixnum(_) | Self::BigInt(_) => self,
            Self::Flonum(fl) => Self::Flonum(fl.round_ties_even()),
            Self::Rational(_) => {
                // Compare the fractional part with 1/2.
                let floor = self.floor(ctx);
                let frac = Self::sub(ctx, self, floor);
                let half = Self::Rational(Rational::new(ctx, Number::Fixnum(1), Number::Fixnum(2)));
                let up = Self::add(ctx, floor, Number::Fixnum(1));
                match Self::compare(ctx, frac, half) {
                    Some(std::cmp::Ordering::Less) => floor,
                    Some(std::cmp::Ordering::Greater) => up,
                    _ if floor.is_even() => floor,
                    _ => up,
                }
            }
            _ => unreachable!(),
        }
    }

    pub fn to_exact(self, ctx: MutationContext<'gc>) -> Self {
        match self {
            Self::Flonum(n) => {
                if n == 0.0 {
                    return Self::Fixnum(0);
                }
                // Integral and within 2^53: exact as an i64, no BigInt or ratio needed.
                if n.fract() == 0.0 && n.abs() < 9007199254740992.0 {
                    return Self::from_i64(ctx, n as i64);
                }
                let (mant, exp, sign) = decode_double(n);

                if mant > 0 {
                    if exp == 0 {
                        return Self::from_i64(ctx, sign as i64 * mant);
                    }

                    if exp > 0 {
                        let bn = BigInt::from_i64(ctx, sign as i64 * mant);
                        let bn = BigInt::shift_left(bn, ctx, exp as usize);
                        return bn.into_number(ctx);
                    }

                    let mut bn = BigInt::one(ctx);
                    bn = BigInt::shift_left(bn, ctx, (-exp) as usize);

                    if sign < 0 {
                        bn = BigInt::negate(bn, ctx);
                    }
                    return Self::reduce(ctx, Self::from_i64(ctx, mant), bn.into_number(ctx));
                }
                unreachable!()
            }

            _ => self,
        }
    }
}
