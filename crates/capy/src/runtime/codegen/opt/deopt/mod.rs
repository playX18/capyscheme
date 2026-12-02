//! Deoptimization: leaving Tier 2 code for baseline at a failed guard.
//! [`metadata`] records exits, [`runtime`] rebuilds baseline frames,
//! [`exits`] profiles exits to decide invalidation, and [`lazy`] patches the
//! return addresses of live frames in invalidated units.

pub(crate) mod exits;
pub(crate) mod lazy;
pub(crate) mod metadata;
pub(crate) mod runtime;
