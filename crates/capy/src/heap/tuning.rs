use std::fmt::Write as _;
use std::str::FromStr;
use std::sync::OnceLock;

use mmtk::MMTKBuilder;
use mmtk::util::options::{GCTriggerSelector, PlanSelector};

use super::heuristics::{PacingPolicy, PolicySet, SizingPolicy, TriggerPolicy, sysmem};
use crate::utils::flags::{FlagId, Flags, Value};

const KIB: usize = 1024;
const MIB: usize = 1024 * KIB;
const GIB: usize = 1024 * MIB;

const DEFAULT_MAX_HEAP_BYTES: usize = 2 * GIB;
const MAX_HEAP_RAM_DIVISOR: usize = 4;
const INITIAL_HEAP_RAM_DIVISOR: usize = 64;
const MAX_HEAP_FLOOR_BYTES: usize = 256 * MIB;
const DEFAULT_GROWTH_FREE_PERCENT: usize = 75;
const MAX_CONCURRENT_THREADS: usize = 4;

pub(crate) trait EnvSource {
    fn var(&self, name: &str) -> Option<String>;
    fn vars(&self) -> Vec<(String, String)>;
}

pub(crate) struct ProcessEnv;

impl EnvSource for ProcessEnv {
    fn var(&self, name: &str) -> Option<String> {
        crate::utils::flags::var(name)
    }

    fn vars(&self) -> Vec<(String, String)> {
        crate::utils::flags::vars()
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Resources {
    pub physical_ram: Option<usize>,
    pub cgroup_limit: Option<usize>,
    /// Reported only, never used for sizing.
    pub available_ram: Option<usize>,
    pub cores: usize,
}

impl Resources {
    pub(crate) fn detect() -> Self {
        let memory = sysmem::system_memory();
        Self {
            physical_ram: memory.map(|memory| memory.total),
            cgroup_limit: sysmem::cgroup_memory_limit(),
            available_ram: memory.map(|memory| memory.available),
            cores: std::thread::available_parallelism().map_or(1, |cores| cores.get()),
        }
    }

    pub(crate) fn effective_ram(&self) -> Option<usize> {
        match (self.physical_ram, self.cgroup_limit) {
            (Some(ram), Some(limit)) => Some(ram.min(limit)),
            (ram, limit) => ram.or(limit),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum Provenance {
    MmtkEnv { var: String, raw: String },
    CapyEnv { var: &'static str, raw: String },
    Auto(String),
    Default,
}

impl Provenance {
    fn auto(rule: impl Into<String>) -> Self {
        Self::Auto(rule.into())
    }

    fn is_explicit(&self) -> bool {
        matches!(self, Self::MmtkEnv { .. } | Self::CapyEnv { .. })
    }

    fn describe(&self) -> String {
        match self {
            Self::MmtkEnv { var, raw } => format!("{var}={raw}"),
            Self::CapyEnv { var, raw } => format!("{var}={raw}"),
            Self::Auto(rule) => format!("auto: {rule}"),
            Self::Default => "default".to_string(),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Tuned<T> {
    pub value: T,
    pub from: Provenance,
}

impl<T> Tuned<T> {
    fn new(value: T, from: Provenance) -> Self {
        Self { value, from }
    }

    fn default(value: T) -> Self {
        Self::new(value, Provenance::Default)
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct PlanProfile {
    pub max_ram_divisor: usize,
    pub init_floor: usize,
    pub growth_free_percent: usize,
    pub low_core_growth_free_percent: Option<usize>,
    pub capy_trigger: Option<TriggerPolicy>,
    pub self_paced: bool,
    pub cap_concurrent_threads: bool,
}

pub(crate) fn plan_profile(plan: PlanSelector) -> PlanProfile {
    use PlanSelector::*;
    let (init_floor, growth, low_core, trigger, self_paced, cap_threads) = match plan {
        ConcurrentImmix => (
            64 * MIB,
            75,
            Some(80),
            Some(TriggerPolicy::Predictive),
            false,
            true,
        ),
        ConcurrentGenImmix => (128 * MIB, 75, None, None, true, true),
        IncrementalMarkSweep => (64 * MIB, 75, None, None, true, false),
        Regional => (64 * MIB, 75, None, None, true, true),
        Immix => (
            32 * MIB,
            75,
            None,
            Some(TriggerPolicy::Predictive),
            false,
            false,
        ),
        GenImmix => (
            64 * MIB,
            75,
            None,
            Some(TriggerPolicy::Generational),
            false,
            false,
        ),
        StickyImmix | GenCopy => (
            64 * MIB,
            75,
            None,
            Some(TriggerPolicy::Predictive),
            false,
            false,
        ),
        SemiSpace => (
            64 * MIB,
            75,
            None,
            Some(TriggerPolicy::Predictive),
            false,
            false,
        ),
        MarkSweep => (
            32 * MIB,
            75,
            None,
            Some(TriggerPolicy::Predictive),
            false,
            false,
        ),
        _ => (
            32 * MIB,
            75,
            None,
            Some(TriggerPolicy::Predictive),
            false,
            false,
        ),
    };
    PlanProfile {
        max_ram_divisor: MAX_HEAP_RAM_DIVISOR,
        init_floor,
        growth_free_percent: growth,
        low_core_growth_free_percent: low_core,
        capy_trigger: trigger,
        self_paced,
        cap_concurrent_threads: cap_threads,
    }
}

fn plan_is_generational(plan: PlanSelector) -> bool {
    matches!(
        plan,
        PlanSelector::GenImmix | PlanSelector::GenCopy | PlanSelector::StickyImmix
    )
}

#[derive(Clone, Debug)]
pub(crate) struct DelegatedTuning {
    pub capy_trigger: Tuned<TriggerPolicy>,
    pub sizing: Tuned<SizingPolicy>,
    pub pacing: Tuned<PacingPolicy>,
    pub max_heap: Tuned<usize>,
    /// `usize::MAX` means fixed at the maximum.
    pub initial_heap: Tuned<usize>,
    pub growth_free_percent: Tuned<usize>,
}

#[derive(Clone, Debug)]
pub(crate) struct GcTuning {
    pub plan: Tuned<PlanSelector>,
    pub trigger: Tuned<GCTriggerSelector>,
    pub delegated: Option<DelegatedTuning>,
    pub mmtk_auto: Vec<(&'static str, Tuned<String>)>,
    pub mmtk_explicit: Vec<(String, String)>,
    pub resources: Resources,
    pub warnings: Vec<String>,
}

fn flag_word(flags: &Flags, id: FlagId) -> &'static str {
    match &flags.get(id).value {
        Value::Word(word) => word,
        _ => "",
    }
}

fn flag_usize(flags: &Flags, id: FlagId) -> usize {
    match &flags.get(id).value {
        Value::Usize(value) => *value,
        _ => 0,
    }
}

fn env_name(id: FlagId) -> &'static str {
    crate::utils::flags::FLAG_DEFS[id as usize].env
}

fn non_empty(env: &dyn EnvSource, name: &str) -> Option<String> {
    env.var(name)
        .map(|raw| raw.trim().to_string())
        .filter(|raw| !raw.is_empty())
}

fn parse_mmtk_trigger(raw: &str) -> Result<GCTriggerSelector, String> {
    let trigger = GCTriggerSelector::from_str(raw).map_err(|_| {
        "not MMTk syntax (Delegated, FixedHeapSize:<size> or DynamicHeapSize:<min>,<max>; sizes are \
         digits plus an optional k/m/g/t; names are case-sensitive)"
            .to_string()
    })?;
    let mut scratch = MMTKBuilder::new_no_env_vars();
    if scratch.options.gc_trigger.set(trigger) {
        Ok(trigger)
    } else {
        Err("the sizes are invalid (a fixed size must be positive and a dynamic minimum must not exceed its maximum)".to_string())
    }
}

fn human(bytes: usize) -> String {
    if bytes == usize::MAX {
        "max".to_string()
    } else if bytes >= GIB {
        format!("{:.1}G", bytes as f64 / GIB as f64)
    } else if bytes >= MIB {
        format!("{}M", bytes / MIB)
    } else if bytes >= KIB {
        format!("{}K", bytes / KIB)
    } else {
        format!("{bytes}")
    }
}

pub(crate) fn resolve(env: &dyn EnvSource, resources: &Resources) -> GcTuning {
    let flags = Flags::parse_with(&|name| env.var(name));
    let mut warnings = Vec::new();

    let mut mmtk_explicit = Vec::new();
    {
        let mut scratch = MMTKBuilder::new_no_env_vars();
        let mut all = env.vars();
        all.sort();
        for (key, raw) in all {
            let Some(rest) = key.strip_prefix("MMTK_") else {
                continue;
            };
            let name = rest.to_lowercase();
            let raw = raw.trim().to_string();
            if raw.is_empty() || name == "plan" || name == "gc_trigger" {
                continue;
            }
            if scratch.options.set_from_string(&name, &raw) {
                mmtk_explicit.push((name, raw));
            } else if matches!(name.as_str(), "nursery" | "threads" | "concurrent_threads") {
                warnings.push(format!("{key}={raw} ignored: not a valid value"));
            }
        }
    }
    let mmtk_set = |name: &str| mmtk_explicit.iter().any(|(key, _)| key == name);

    let plan = match non_empty(env, "MMTK_PLAN") {
        Some(raw) => match super::plans::parse_plan(&raw) {
            Some(plan) => Tuned::new(
                plan,
                Provenance::MmtkEnv {
                    var: "MMTK_PLAN".into(),
                    raw,
                },
            ),
            None => {
                warnings.push(format!(
                    "MMTK_PLAN={raw} ignored: expected one of {} (case-sensitive); using {:?}",
                    super::plans::ALLOWED_GC_PLAN_NAMES.join(", "),
                    super::plans::FALLBACK_PLAN
                ));
                Tuned::default(super::plans::FALLBACK_PLAN)
            }
        },
        None => Tuned::default(super::plans::FALLBACK_PLAN),
    };
    let plan_value = plan.value;
    let profile = plan_profile(plan_value);

    let trigger = match non_empty(env, "MMTK_GC_TRIGGER") {
        Some(raw) => match parse_mmtk_trigger(&raw) {
            Ok(trigger) => Tuned::new(
                trigger,
                Provenance::MmtkEnv {
                    var: "MMTK_GC_TRIGGER".into(),
                    raw,
                },
            ),
            Err(reason) => {
                warnings.push(format!(
                    "MMTK_GC_TRIGGER={raw} ignored: {reason}; using Delegated"
                ));
                Tuned::new(
                    GCTriggerSelector::Delegated,
                    Provenance::auto("MMTK_GC_TRIGGER invalid"),
                )
            }
        },
        None => Tuned::new(
            GCTriggerSelector::Delegated,
            Provenance::auto("MMTK_GC_TRIGGER unset"),
        ),
    };

    let capy_gc_flags = [
        FlagId::capy_gc_trigger,
        FlagId::gc_trigger_policy,
        FlagId::gc_heuristic,
        FlagId::gc_sizing,
        FlagId::gc_pacing,
        FlagId::gc_max_heap,
        FlagId::gc_init_heap,
        FlagId::gc_heap_growth_free_percent,
    ];
    for id in capy_gc_flags {
        let flag = flags.get(id);
        if flag.set && !flag.valid {
            warnings.push(format!(
                "{}={} ignored: not a valid value",
                env_name(id),
                env.var(env_name(id)).unwrap_or_default()
            ));
        }
    }

    let delegated =
        if matches!(trigger.value, GCTriggerSelector::Delegated) {
            Some(resolve_delegated(
                &flags,
                env,
                plan_value,
                &profile,
                resources,
                &mut warnings,
            ))
        } else {
            for id in capy_gc_flags {
                if flags.explicit(id) {
                    warnings.push(format!(
                    "{}={} ignored: MMTK_GC_TRIGGER={} decides when to collect and the heap size",
                    env_name(id),
                    env.var(env_name(id)).unwrap_or_default(),
                    trigger.from.describe().trim_start_matches("MMTK_GC_TRIGGER="),
                ));
                }
            }
            None
        };

    let mut mmtk_auto = Vec::new();
    if profile.cap_concurrent_threads && !mmtk_set("concurrent_threads") {
        let gmp_off = plan_value == PlanSelector::Regional
            && mmtk_explicit.iter().any(|(key, raw)| {
                key == "regional_concurrent_gmp" && matches!(raw.as_str(), "false" | "0")
            });
        if !gmp_off {
            let threads = (resources.cores / 4).clamp(1, MAX_CONCURRENT_THREADS);
            mmtk_auto.push((
                "concurrent_threads",
                Tuned::new(
                    threads.to_string(),
                    Provenance::auto(format!(
                        "{} cores / 4, clamped to 1..{MAX_CONCURRENT_THREADS}",
                        resources.cores
                    )),
                ),
            ));
        }
    }

    GcTuning {
        plan,
        trigger,
        delegated,
        mmtk_auto,
        mmtk_explicit,
        resources: *resources,
        warnings,
    }
}

fn resolve_delegated(
    flags: &Flags,
    env: &dyn EnvSource,
    plan: PlanSelector,
    profile: &PlanProfile,
    resources: &Resources,
    warnings: &mut Vec<String>,
) -> DelegatedTuning {
    let raw_of = |id: FlagId| env.var(env_name(id)).unwrap_or_default().trim().to_string();
    let capy = |id: FlagId| Provenance::CapyEnv {
        var: env_name(id),
        raw: raw_of(id),
    };
    let preset = flags
        .explicit(FlagId::gc_heuristic)
        .then(|| PolicySet::preset(flag_word(flags, FlagId::gc_heuristic)))
        .flatten();

    let explicit_trigger = if flags.explicit(FlagId::capy_gc_trigger) {
        if flags.explicit(FlagId::gc_trigger_policy)
            && flag_word(flags, FlagId::gc_trigger_policy)
                != flag_word(flags, FlagId::capy_gc_trigger)
        {
            warnings.push(format!(
                "CAPY_GC_TRIGGER_POLICY={} ignored: CAPY_GC_TRIGGER={} wins (CAPY_GC_TRIGGER_POLICY is a deprecated alias)",
                raw_of(FlagId::gc_trigger_policy),
                raw_of(FlagId::capy_gc_trigger)
            ));
        }
        Some(FlagId::capy_gc_trigger)
    } else if flags.explicit(FlagId::gc_trigger_policy) {
        Some(FlagId::gc_trigger_policy)
    } else {
        None
    };
    let mut capy_trigger = if let Some(id) = explicit_trigger {
        Tuned::new(
            TriggerPolicy::from_word(flag_word(flags, id)).unwrap_or(TriggerPolicy::Predictive),
            capy(id),
        )
    } else if let Some(preset) = preset {
        Tuned::new(preset.trigger, capy(FlagId::gc_heuristic))
    } else if let Some(trigger) = profile.capy_trigger {
        Tuned::new(trigger, Provenance::auto(format!("plan {plan:?}")))
    } else {
        Tuned::default(TriggerPolicy::Predictive)
    };
    if profile.self_paced {
        if let Some(id) = explicit_trigger {
            warnings.push(format!(
                "{}={} ignored: plan {plan:?} paces itself, capy adds no trigger (it still sizes the heap)",
                env_name(id),
                raw_of(id)
            ));
        }
        capy_trigger = Tuned::new(
            TriggerPolicy::Deferred,
            Provenance::auto(format!("plan {plan:?} paces itself")),
        );
    } else if capy_trigger.value == TriggerPolicy::Generational && !plan_is_generational(plan) {
        warnings.push(format!(
            "generational capy trigger needs the GenImmix, GenCopy or StickyImmix plan, not {plan:?}; using predictive"
        ));
        capy_trigger = Tuned::new(
            TriggerPolicy::Predictive,
            Provenance::auto("generational needs a generational plan"),
        );
    }

    let sizing = if flags.explicit(FlagId::gc_sizing) {
        Tuned::new(
            SizingPolicy::from_word(flag_word(flags, FlagId::gc_sizing))
                .unwrap_or(SizingPolicy::FreeTarget),
            capy(FlagId::gc_sizing),
        )
    } else if let Some(preset) = preset {
        Tuned::new(preset.sizing, capy(FlagId::gc_heuristic))
    } else {
        Tuned::default(SizingPolicy::FreeTarget)
    };
    let pacing = if flags.explicit(FlagId::gc_pacing) {
        Tuned::new(
            PacingPolicy::from_word(flag_word(flags, FlagId::gc_pacing))
                .unwrap_or(PacingPolicy::Off),
            capy(FlagId::gc_pacing),
        )
    } else if let Some(preset) = preset {
        Tuned::new(preset.pacing, capy(FlagId::gc_heuristic))
    } else {
        Tuned::default(PacingPolicy::Off)
    };

    let ram = resources.effective_ram();
    let max_heap = if flags.explicit(FlagId::gc_max_heap) {
        Tuned::new(
            flag_usize(flags, FlagId::gc_max_heap),
            capy(FlagId::gc_max_heap),
        )
    } else if let Some(ram) = ram {
        let ceiling = ram / 2;
        let floor = MAX_HEAP_FLOOR_BYTES.min(ceiling);
        Tuned::new(
            (ram / profile.max_ram_divisor).clamp(floor, ceiling.max(floor)),
            Provenance::auto(format!("RAM {} / {}", human(ram), profile.max_ram_divisor)),
        )
    } else {
        Tuned::default(DEFAULT_MAX_HEAP_BYTES)
    };
    let max = max_heap.value;
    let mut initial_heap = if flags.explicit(FlagId::gc_init_heap) {
        // An explicit zero means fixed at the maximum.
        let initial = match flag_usize(flags, FlagId::gc_init_heap) {
            0 => usize::MAX,
            initial => initial,
        };
        Tuned::new(initial, capy(FlagId::gc_init_heap))
    } else if let Some(ram) = ram {
        let floor = profile.init_floor.min(max);
        Tuned::new(
            (ram / INITIAL_HEAP_RAM_DIVISOR).clamp(floor, max.max(floor)),
            Provenance::auto(format!(
                "RAM / {INITIAL_HEAP_RAM_DIVISOR}, floor {}",
                human(profile.init_floor)
            )),
        )
    } else {
        Tuned::new(max / 4, Provenance::auto("max / 4"))
    };
    if initial_heap.value != usize::MAX && initial_heap.value > max {
        if initial_heap.from.is_explicit() {
            warnings.push(format!(
                "CAPY_GC_INIT_HEAP={} is above the maximum heap {}; using the maximum",
                raw_of(FlagId::gc_init_heap),
                human(max)
            ));
        }
        initial_heap.value = max;
    }

    let growth_free_percent = if flags.explicit(FlagId::gc_heap_growth_free_percent) {
        Tuned::new(
            flag_usize(flags, FlagId::gc_heap_growth_free_percent),
            capy(FlagId::gc_heap_growth_free_percent),
        )
    } else {
        match profile.low_core_growth_free_percent {
            Some(percent) if resources.cores <= 2 => Tuned::new(
                percent,
                Provenance::auto(format!("plan {plan:?} on {} cores", resources.cores)),
            ),
            _ if profile.growth_free_percent != DEFAULT_GROWTH_FREE_PERCENT => Tuned::new(
                profile.growth_free_percent,
                Provenance::auto(format!("plan {plan:?}")),
            ),
            _ => Tuned::default(DEFAULT_GROWTH_FREE_PERCENT),
        }
    };

    DelegatedTuning {
        capy_trigger,
        sizing,
        pacing,
        max_heap,
        initial_heap,
        growth_free_percent,
    }
}

pub(crate) fn build_builder(tuning: &GcTuning) -> MMTKBuilder {
    let mut builder = MMTKBuilder::new_no_env_vars();
    for (key, raw) in &tuning.mmtk_explicit {
        builder.options.set_from_string(key, raw);
    }
    builder.options.plan.set(tuning.plan.value);
    builder.options.gc_trigger.set(tuning.trigger.value);
    for (key, tuned) in &tuning.mmtk_auto {
        builder.options.set_from_string(key, &tuned.value);
    }
    builder
}

pub(crate) fn effective_max_heap_bytes(tuning: &GcTuning) -> usize {
    match &tuning.delegated {
        Some(delegated) => delegated.max_heap.value,
        None => tuning.trigger.value.max_heap_size(),
    }
}

pub(crate) fn render(tuning: &GcTuning) -> String {
    fn memory(value: Option<usize>) -> String {
        value.map_or_else(|| "none".to_string(), human)
    }
    let resources = &tuning.resources;
    let mut out = String::new();
    let _ = writeln!(
        out,
        ";; capy gc: resources ram={} cgroup={} available={} cores={}",
        memory(resources.physical_ram),
        memory(resources.cgroup_limit),
        memory(resources.available_ram),
        resources.cores
    );
    let _ = writeln!(
        out,
        ";; capy gc: plan={:?} [{}]",
        tuning.plan.value,
        tuning.plan.from.describe()
    );
    let _ = writeln!(
        out,
        ";; capy gc: trigger={:?} [{}]",
        tuning.trigger.value,
        tuning.trigger.from.describe()
    );
    match &tuning.delegated {
        Some(delegated) => {
            let _ = writeln!(
                out,
                ";; capy gc: capy-trigger={} [{}] sizing={} [{}] pacing={} [{}]",
                delegated.capy_trigger.value,
                delegated.capy_trigger.from.describe(),
                delegated.sizing.value,
                delegated.sizing.from.describe(),
                delegated.pacing.value,
                delegated.pacing.from.describe()
            );
            let _ = writeln!(
                out,
                ";; capy gc: heap max={} [{}] initial={} [{}] growth-free={}% [{}]",
                human(delegated.max_heap.value),
                delegated.max_heap.from.describe(),
                human(delegated.initial_heap.value),
                delegated.initial_heap.from.describe(),
                delegated.growth_free_percent.value,
                delegated.growth_free_percent.from.describe()
            );
        }
        None => {
            let _ = writeln!(
                out,
                ";; capy gc: capy triggers off (MMTk trigger is not Delegated); statistics still recorded"
            );
        }
    }
    for (key, tuned) in &tuning.mmtk_auto {
        let _ = writeln!(
            out,
            ";; capy gc: mmtk {key}={} [{}]",
            tuned.value,
            tuned.from.describe()
        );
    }
    if !tuning.mmtk_explicit.is_empty() {
        let items: Vec<String> = tuning
            .mmtk_explicit
            .iter()
            .map(|(key, raw)| format!("MMTK_{}={raw}", key.to_uppercase()))
            .collect();
        let _ = writeln!(out, ";; capy gc: mmtk explicit: {}", items.join(" "));
    }
    out
}

static TUNING: OnceLock<GcTuning> = OnceLock::new();

pub(crate) fn current() -> &'static GcTuning {
    TUNING.get_or_init(|| resolve(&ProcessEnv, &Resources::detect()))
}
