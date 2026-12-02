//! Exit accounting for deopts.

pub(crate) use crate::runtime::code::exits::*;

use crate::runtime::codegen::jit::config::opt;

/// `CAPY_OPT_STRESS_DEOPT=n`: every n-th emitted guard site (by `ordinal`, from
/// 0) must deoptimize.
pub(crate) fn stress_deopt_due(ordinal: u64) -> bool {
    let period = opt().stress_deopt as u64;
    period != 0 && ordinal % period == period - 1
}
