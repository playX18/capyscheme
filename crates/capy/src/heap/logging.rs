use std::{
    ffi::OsStr,
    fmt,
    io::Write,
    sync::{
        Mutex, OnceLock,
        atomic::{AtomicBool, Ordering},
    },
    time::{Duration, Instant},
};

use mmtk::MMTKBuilder;

use crate::{
    heap::{MMTK, mm::MemoryManager},
    utils::{
        FormattedSize,
        flags::{self, FlagId},
    },
};

const GC_LOG_FILTER: &str = "capy::gc=debug";
const GC_TRACE_LOG_FILTER: &str = "mmtk=trace,capy::gc=trace";
pub(crate) const JIT_LOG_TARGET: &str = "capy::jit";
/// A child of [`JIT_LOG_TARGET`] so `CAPY_JIT_LOG_RESUME` can raise it alone.
pub(crate) const JIT_RESUME_LOG_TARGET: &str = "capy::jit::resume";
pub(crate) const IC_LOG_TARGET: &str = "capy::ic";
pub(crate) const SHARE_LOG_TARGET: &str = "capy::share";
pub(crate) const DUMP_LOG_TARGET: &str = "capy::dump";
pub(crate) const BOOT_LOG_TARGET: &str = "capy::boot";
pub(crate) const GC_LOG_TARGET: &str = "capy::gc";
/// Target of the `*_STATS` exit reporters, which span several modules.
pub(crate) const STATS_LOG_TARGET: &str = "capy::stats";

/// These stand in for `RUST_LOG` so the flags work on their own.
fn flag_directives() -> Vec<(&'static str, log::LevelFilter)> {
    let mut out = Vec::new();
    if flags::jit_log_resume() {
        out.push((JIT_LOG_TARGET, log::LevelFilter::Info));
        out.push((JIT_RESUME_LOG_TARGET, log::LevelFilter::Trace));
    }
    if flags::jit_log_verbose() {
        out.push((JIT_LOG_TARGET, log::LevelFilter::Debug));
    } else if flags::jit_log() {
        out.push((JIT_LOG_TARGET, log::LevelFilter::Info));
    }
    if flags::ic_log() {
        out.push((IC_LOG_TARGET, log::LevelFilter::Info));
    }
    if flags::share_dump() {
        out.push((SHARE_LOG_TARGET, log::LevelFilter::Trace));
    }
    if stats_logging_requested() {
        out.push((STATS_LOG_TARGET, log::LevelFilter::Info));
    }
    out
}

fn stats_logging_requested() -> bool {
    flags::jit_stats()
        || flags::template_alloc_stats()
        || flags::template_bail_stats()
        || flags::template_op_stats()
        || flags::prim_stats()
}

/// Raises (never lowers) the max level, for emitters whose gate is only known when they
/// fire: the static filters were built before it could be evaluated.
pub(crate) fn ensure_max_level(level: log::LevelFilter) {
    if log::max_level() < level {
        log::set_max_level(level);
    }
}
static GC_LOGGING_ENABLED: AtomicBool = AtomicBool::new(false);
static GC_LOG_STATE: OnceLock<Mutex<GcLogState>> = OnceLock::new();

#[derive(Default)]
struct GcLogState {
    collection: u64,
    pause_started_at: Option<Instant>,
    used_before: usize,
    kind: String,
}

pub(crate) fn args_request_gc_logging<I, S>(args: I) -> bool
where
    I: IntoIterator<Item = S>,
    S: AsRef<OsStr>,
{
    let mut args = args.into_iter();
    let _program = args.next();

    for arg in args {
        let arg = arg.as_ref();
        if arg == OsStr::new("--") {
            break;
        }
        if arg == OsStr::new("--log-trace") {
            return true;
        }
    }

    false
}

fn rust_log_mentions_mmtk() -> bool {
    flags::rust_log().is_some_and(|rust_log| {
        rust_log.split(',').any(|part| {
            let part = part.trim();
            part == "mmtk" || part.starts_with("mmtk=")
        })
    })
}

fn parse_log_filters(builder: &mut env_logger::Builder) {
    // Unmatched targets are denied, so runtime-gated modules need a directive. These come
    // first so an explicit `RUST_LOG` module directive wins; a blanket level does not.
    builder.filter_module(GC_LOG_TARGET, log::LevelFilter::Debug);
    builder.filter_module("capy::heap::logging", log::LevelFilter::Info);
    builder.filter_module(DUMP_LOG_TARGET, log::LevelFilter::Info);
    builder.filter_module(BOOT_LOG_TARGET, log::LevelFilter::Error);
    // The template image failing to generate means no JIT; that has to be visible by default.
    builder.filter_module(
        "capy::runtime::codegen::template_image",
        log::LevelFilter::Error,
    );

    let gc_trace = process_args_request_gc_logging();
    if gc_trace {
        builder.parse_filters(GC_TRACE_LOG_FILTER);
    } else if flags::is_set(FlagId::rust_log) {
        match flags::rust_log() {
            // `RUST_LOG=""` silences everything but explicit module directives.
            None => {
                builder.parse_filters("mmtk=off");
            }
            Some(rust_log) => {
                let filter = if rust_log_mentions_mmtk() {
                    rust_log.to_owned()
                } else {
                    format!("{rust_log},mmtk=off")
                };
                builder.parse_filters(&filter);
            }
        }
    } else {
        builder.parse_filters(GC_LOG_FILTER);
    }

    // An explicit `RUST_LOG` replaces the flag-driven directives.
    if !flags::is_set(FlagId::rust_log) {
        for (target, level) in flag_directives() {
            builder.filter_module(target, level);
        }
    }
}

pub(crate) fn init_rust_logger() {
    let rust_log_is_set = flags::is_set(FlagId::rust_log);
    let gc_trace = process_args_request_gc_logging();
    let mmtk_explicit = rust_log_mentions_mmtk();

    let mut builder = env_logger::Builder::new();
    parse_log_filters(&mut builder);
    if !gc_trace && !mmtk_explicit {
        builder.filter_module("mmtk", log::LevelFilter::Off);
    }
    let initialized = builder
        .format(move |buf, record| {
            if !gc_trace
                && !mmtk_explicit
                && (record.target().starts_with("mmtk")
                    || record.module_path().is_some_and(|m| m.starts_with("mmtk")))
            {
                return Ok(());
            }
            writeln!(
                buf,
                "{}",
                format_log_line(record.level(), record.target(), record.args())
            )
        })
        .try_init()
        .is_ok();

    if initialized
        && !rust_log_is_set
        && !gc_logging_enabled()
        && !gc_trace
        && flag_directives().is_empty()
        && flags::profile_out().is_none()
        && flags::parse_errors().is_empty()
    {
        log::set_max_level(log::LevelFilter::Off);
    }

    if initialized && !flags::parse_errors().is_empty() {
        for error in flags::parse_errors() {
            log::warn!("{error}");
        }
        log::warn!("hint: run `capy --help-flags` to list all flags");
    }
}

pub(crate) fn mmtk_builder() -> MMTKBuilder {
    let tuning = super::tuning::current();
    for warning in &tuning.warnings {
        eprintln!(";; capy: gc: warning: {warning}");
    }
    if flags::gc_tune_log() {
        eprint!("{}", super::tuning::render(tuning));
    }
    let mut builder = super::tuning::build_builder(tuning);

    if process_args_request_gc_logging() || flags::gc_log() {
        set_gc_logging_enabled(true);
        builder.options.count_live_bytes_in_gc.set(true);
    }

    builder
}

pub(crate) fn gc_logging_enabled() -> bool {
    GC_LOGGING_ENABLED.load(Ordering::Relaxed)
}

pub(crate) fn set_gc_logging_enabled(enabled: bool) {
    GC_LOGGING_ENABLED.store(enabled, Ordering::Relaxed);

    if enabled {
        ensure_max_level(log::LevelFilter::Debug);
    } else if !flags::is_set(FlagId::rust_log) {
        log::set_max_level(log::LevelFilter::Off);
    }
}

pub(crate) fn gc_pause_started(mmtk: &MMTK<MemoryManager>) {
    let mut state = gc_log_state().lock().expect("lock should not be poisoned");
    state.collection = state.collection.saturating_add(1);
    state.pause_started_at = Some(Instant::now());
    state.used_before = mmtk::memory_manager::used_bytes(mmtk);
    state.kind = pause_kind(mmtk);
}

fn pause_kind(mmtk: &MMTK<MemoryManager>) -> String {
    let plan = mmtk.get_plan();
    if let Some(concurrent) = plan.concurrent() {
        return concurrent
            .current_pause()
            .map_or_else(|| "?".to_string(), |p| format!("{p:?}"));
    }
    match plan.generational() {
        Some(g) if g.is_current_gc_nursery() => "Nursery".to_string(),
        Some(_) => "Full".to_string(),
        None => "Full".to_string(),
    }
}

pub(crate) fn log_gc_completed(mmtk: &MMTK<MemoryManager>) {
    let (collection, pause, used_before, kind) = {
        let mut state = gc_log_state().lock().expect("lock should not be poisoned");
        let pause = state
            .pause_started_at
            .take()
            .map(|started_at| started_at.elapsed())
            .unwrap_or_default();
        (state.collection, pause, state.used_before, state.kind.clone())
    };

    let used_after = mmtk::memory_manager::used_bytes(mmtk);
    let phases = mmtk::memory_manager::take_pause_phases(mmtk);
    let time_to_yield_ms = phases
        .iter()
        .find(|(n, _)| n == "time_to_yield")
        .map_or(0.0, |p| p.1);
    let record = super::gcprof::PauseRecord {
        number: collection,
        kind,
        total_ms: time_to_yield_ms + pause.as_secs_f64() * 1000.0,
        time_to_yield_ms,
        used_before,
        used_after,
        phases,
        detail: super::gcprof::take_detail(),
        note: super::gcprof::take_weak_note(),
    };
    if gc_logging_enabled() || log::log_enabled!(target: GC_LOG_TARGET, log::Level::Info) {
        log::info!(target: GC_LOG_TARGET, "{}", record.format());
    }
    super::gcprof::push_record(record);

    if !gc_logging_enabled() {
        return;
    }

    let free = mmtk::memory_manager::free_bytes(mmtk);

    log::info!(
        target: GC_LOG_TARGET,
        "{}",
        gc_summary_message(collection, pause, used_before, used_after, free)
    );

    for (space_name, stats) in mmtk::memory_manager::live_bytes_in_last_gc(mmtk) {
        log::info!(
            target: GC_LOG_TARGET,
            "{}",
            gc_space_message(space_name, stats)
        );
    }
}

fn process_args_request_gc_logging() -> bool {
    args_request_gc_logging(std::env::args_os())
}

pub(crate) fn format_log_line(
    level: log::Level,
    module: &str,
    message: impl fmt::Display,
) -> String {
    if module.is_empty() {
        format!(";; {level}: {message}")
    } else {
        format!(";; {level}({module}): {message}")
    }
}

pub(crate) fn format_gc_summary_line(
    collection: u64,
    pause: Duration,
    used_before: usize,
    used_after: usize,
    free: usize,
) -> String {
    format_log_line(
        log::Level::Info,
        GC_LOG_TARGET,
        gc_summary_message(collection, pause, used_before, used_after, free),
    )
}

fn gc_summary_message(
    collection: u64,
    pause: Duration,
    used_before: usize,
    used_after: usize,
    free: usize,
) -> String {
    let freed = used_before.saturating_sub(used_after);
    let total = used_after.saturating_add(free);
    format!(
        "GC #{}: pause={}, heap={} -> {}, freed={}, free={}, total={}",
        collection,
        format_duration(pause),
        FormattedSize(used_before),
        FormattedSize(used_after),
        FormattedSize(freed),
        FormattedSize(free),
        FormattedSize(total),
    )
}

fn gc_space_message(space_name: &str, stats: mmtk::LiveBytesStats) -> String {
    let live_percent = if stats.used_bytes == 0 {
        0.0
    } else {
        stats.live_bytes as f64 * 100.0 / stats.used_bytes as f64
    };

    format!(
        "GC space {}: live={}, used={} ({} pages, {:.1}% live)",
        space_name,
        FormattedSize(stats.live_bytes),
        FormattedSize(stats.used_bytes),
        stats.used_pages,
        live_percent,
    )
}

fn format_duration(duration: Duration) -> String {
    if duration < Duration::from_millis(1) {
        format!("{:.2}us", duration.as_nanos() as f64 / 1_000.0)
    } else if duration < Duration::from_secs(1) {
        format!("{:.2}ms", duration.as_secs_f64() * 1_000.0)
    } else {
        format!("{:.2}s", duration.as_secs_f64())
    }
}

fn gc_log_state() -> &'static Mutex<GcLogState> {
    GC_LOG_STATE.get_or_init(|| Mutex::new(GcLogState::default()))
}
