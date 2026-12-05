use mmtk::BarrierSelector;
use mmtk::util::options::PlanSelector;
use std::sync::atomic::{AtomicU8, Ordering};

pub const ALLOWED_GC_PLAN_NAMES: &[&str] = &[
    "StickyImmix",
    "ConcurrentImmix",
    "MarkSweep",
    "IncrementalMarkSweep",
    "Immix",
    "SemiSpace",
    "GenImmix",
    "GenCopy",
    "Regional",
    "ConcurrentGenImmix",
];

pub fn is_allowed_plan(plan: PlanSelector) -> bool {
    matches!(
        plan,
        PlanSelector::StickyImmix
            | PlanSelector::ConcurrentImmix
            | PlanSelector::MarkSweep
            | PlanSelector::IncrementalMarkSweep
            | PlanSelector::Immix
            | PlanSelector::SemiSpace
            | PlanSelector::GenImmix
            | PlanSelector::GenCopy
            | PlanSelector::Regional
            | PlanSelector::ConcurrentGenImmix
    )
}

pub const FALLBACK_PLAN: PlanSelector = PlanSelector::ConcurrentImmix;

/// Must run before `MMTKBuilder::build` fixes the plan. Returns whether it replaced the plan.
pub fn apply_plan_fallback(builder: &mut mmtk::MMTKBuilder) -> bool {
    let requested = *builder.options.plan;
    if is_allowed_plan(requested) {
        return false;
    }
    log::warn!("GC plan {requested:?} is not supported; falling back to {FALLBACK_PLAN:?}");
    builder.options.plan.set(FALLBACK_PLAN);
    true
}

pub fn validate_plan(plan: PlanSelector) {
    assert!(
        is_allowed_plan(plan),
        "unsupported MMTK plan {plan:?}; allowed: {}",
        ALLOWED_GC_PLAN_NAMES.join(", ")
    );
}

/// Whether the plan alone decides when to collect. IncrementalMarkSweep, Regional and ConcurrentGenImmix
/// pace their cycles themselves: an extra trigger during a cycle would only force more pauses.
pub fn paces_itself(plan: PlanSelector) -> bool {
    matches!(
        plan,
        PlanSelector::IncrementalMarkSweep
            | PlanSelector::Regional
            | PlanSelector::ConcurrentGenImmix
    )
}

/// Stdlib / cache directory bucket for FASL keyed by the live plan's write barrier.
/// For Regional this is its default barrier. With `MMTK_REGIONAL_SATB_BARRIER` it uses
/// `satbbarrier`, which [`compile_barrier_artifact_kind`] reports from the live barrier.
pub fn barrier_artifact_kind(plan: PlanSelector) -> &'static str {
    match plan {
        PlanSelector::MarkSweep | PlanSelector::SemiSpace | PlanSelector::Immix => "nobarrier",
        PlanSelector::StickyImmix | PlanSelector::GenImmix | PlanSelector::GenCopy => "objbarrier",
        PlanSelector::ConcurrentImmix
        | PlanSelector::IncrementalMarkSweep
        | PlanSelector::ConcurrentGenImmix => "satbbarrier",
        PlanSelector::Regional => "cardbarrier",
        _ => unreachable!("GC plan validated at startup"),
    }
}

pub fn parse_barrier_artifact_kind(s: &str) -> Option<BarrierSelector> {
    match s {
        "nobarrier" => Some(BarrierSelector::NoBarrier),
        "objbarrier" => Some(BarrierSelector::ObjectBarrier),
        "satbbarrier" => Some(BarrierSelector::SATBBarrier),
        "cardbarrier" => Some(BarrierSelector::CardMarkingBarrier),
        _ => None,
    }
}

pub fn barrier_selector_artifact_kind(barrier: BarrierSelector) -> &'static str {
    match barrier {
        BarrierSelector::NoBarrier => "nobarrier",
        BarrierSelector::ObjectBarrier => "objbarrier",
        BarrierSelector::SATBBarrier => "satbbarrier",
        BarrierSelector::FieldBarrier => "fieldbarrier",
        BarrierSelector::CardMarkingBarrier => "cardbarrier",
    }
}

/// 0 = unset (fall through to env / live plan), else BarrierSelector as u8 + 1
static COMPILE_BARRIER_OVERRIDE: AtomicU8 = AtomicU8::new(0);

fn encode_barrier(barrier: BarrierSelector) -> u8 {
    (barrier as u8).wrapping_add(1)
}

fn decode_barrier(encoded: u8) -> Option<BarrierSelector> {
    match encoded {
        0 => None,
        n => match n.wrapping_sub(1) {
            0 => Some(BarrierSelector::NoBarrier),
            1 => Some(BarrierSelector::ObjectBarrier),
            2 => Some(BarrierSelector::FieldBarrier),
            3 => Some(BarrierSelector::SATBBarrier),
            4 => Some(BarrierSelector::CardMarkingBarrier),
            _ => None,
        },
    }
}

/// Set a process-wide compile-time barrier override (codegen only).
pub fn set_compile_barrier_override(kind: Option<BarrierSelector>) {
    let encoded = kind.map(encode_barrier).unwrap_or(0);
    COMPILE_BARRIER_OVERRIDE.store(encoded, Ordering::Relaxed);
}

pub fn get_compile_barrier_override() -> Option<BarrierSelector> {
    decode_barrier(COMPILE_BARRIER_OVERRIDE.load(Ordering::Relaxed))
}

/// Barrier kind generated code should emit: explicit override, else live plan.
pub fn compile_barrier(live: BarrierSelector) -> BarrierSelector {
    if let Some(b) = get_compile_barrier_override() {
        return b;
    }

    live
}

pub fn compile_barrier_artifact_kind(live: BarrierSelector) -> &'static str {
    barrier_selector_artifact_kind(compile_barrier(live))
}

#[cfg(test)]
mod fallback_tests {
    use super::*;

    #[test]
    fn compile_barrier_override_round_trips() {
        for barrier in [
            BarrierSelector::NoBarrier,
            BarrierSelector::ObjectBarrier,
            BarrierSelector::SATBBarrier,
            BarrierSelector::CardMarkingBarrier,
        ] {
            assert_eq!(decode_barrier(encode_barrier(barrier)), Some(barrier));
            assert_eq!(
                parse_barrier_artifact_kind(barrier_selector_artifact_kind(barrier)),
                Some(barrier)
            );
        }
    }

    #[test]
    fn disallowed_plan_falls_back_before_build() {
        let mut builder = mmtk::MMTKBuilder::new_no_env_vars();
        builder.options.plan.set(PlanSelector::PageProtect);
        assert!(apply_plan_fallback(&mut builder));
        assert_eq!(*builder.options.plan, FALLBACK_PLAN);
    }

    #[test]
    fn allowed_plan_is_kept() {
        let mut builder = mmtk::MMTKBuilder::new_no_env_vars();
        builder.options.plan.set(PlanSelector::SemiSpace);
        assert!(!apply_plan_fallback(&mut builder));
        assert_eq!(*builder.options.plan, PlanSelector::SemiSpace);
    }
}
