use crate::heap::object::builtin_class_ids;
use crate::prelude::*;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use crate::runtime::objectmodel::ephemeron::Ephemeron;
use crate::runtime::stats::{
    CompilationBreakdownPhase, begin_compilation_breakdown, end_compilation_breakdown,
    runtime_stats_enabled as stats_enabled, runtime_stats_snapshot, set_runtime_stats_enabled,
};

fn runtime_stats_breakdown_token<'gc>(ctx: MutationContext<'gc>, token: u64) -> Value<'gc> {
    if token == 0 {
        Value::new(false)
    } else {
        Number::from_u64(ctx, token).into_value(ctx)
    }
}

fn parse_runtime_stats_breakdown_token<'gc>(token: Value<'gc>) -> u64 {
    token
        .number()
        .and_then(|n| n.exact_integer_to_usize())
        .map(|n| n as u64)
        .unwrap_or(0)
}

#[scheme(path=capy)]
pub mod gc {
    #[scheme(name = "ephemeron?")]
    pub fn is_ephemeron(value: Value<'gc>) -> bool {
        value.is::<Ephemeron>()
    }

    /// Creates an SRFI-124 ephemeron; `key` must be heap-allocated. If the key becomes
    /// unreachable both fields turn `#f`, else `value` is traced; a value referring
    /// to the key does not keep it alive.
    #[scheme(name = "make-ephemeron")]
    pub fn make_ephemeron(key: Value<'gc>, value: Value<'gc>) -> Value<'gc> {
        if !key.is_cell() {
            return call.raise_error(
                "make-ephemeron",
                "ephemeron key must be a heap-allocated object",
                &[key],
            );
        }

        let ephemeron = Ephemeron { key, value };

        Value::from(ctx.allocate_with(ephemeron, builtin_header_word(builtin_class_ids::EPHEMERON)))
    }

    /// Returns key of the ephemeron. If the key is not reachable, returns #f.
    #[scheme(name = "ephemeron-key")]
    pub fn ephemeron_key(ephemeron: Gc<'gc, Ephemeron<'gc>>) -> Value<'gc> {
        if !ephemeron.key.is_cell() {
            return Value::new(false);
        }
        // SAFETY: The value has been type-checked, `as_cell_raw` returns a valid GC object
        unsafe {
            ctx.raw_weak_reference_load(ephemeron.key.as_cell_raw());
        }
        ephemeron.key
    }

    /// Returns value of the ephemeron. If the key is not reachable, returns #f.
    #[scheme(name = "ephemeron-datum")]
    pub fn ephemeron_datum(ephemeron: Gc<'gc, Ephemeron<'gc>>) -> Value<'gc> {
        if !ephemeron.value.is_cell() {
            // return value, not #f because value can be anything
            return ephemeron.value;
        }
        // SAFETY: `value` is a cell and we need to perform weak reference load.
        unsafe {
            ctx.raw_weak_reference_load(ephemeron.value.as_cell_raw());
        }

        ephemeron.value
    }

    /// A no-op required by SRFI-124: GC only happens between calls and continuation
    /// jumps, so a native procedure needs no reference barrier.
    #[scheme(name = "reference-barrier")]
    pub fn reference_barrier(_x: Value<'gc>) -> Value<'gc> {
        Value::undefined()
    }

    #[scheme(name = "gc-logging-enable!")]
    pub fn gc_logging_enable(enabled: bool) -> Value<'gc> {
        crate::heap::logging::set_gc_logging_enabled(enabled);
        Value::undefined()
    }

    #[scheme(name = "runtime-stats-enable!")]
    pub fn runtime_stats_enable(enabled: bool) -> Value<'gc> {
        set_runtime_stats_enabled(&ctx.state().stats, enabled);
        Value::undefined()
    }

    #[scheme(name = "runtime-stats-enabled?")]
    pub fn runtime_stats_enabled() -> bool {
        stats_enabled()
    }

    #[scheme(name = "runtime-stats-report")]
    pub fn runtime_stats_report() -> Value<'gc> {
        let Some(snapshot) = runtime_stats_snapshot(Some(&ctx.state().stats)) else {
            return Value::new(false);
        };

        Value::from(Str::new(ctx, snapshot.to_string(), true))
    }

    /// The most memory the process has had resident, in bytes. MMTk does not return pages to the
    /// system, so this is also about what the process holds now.
    #[scheme(name = "peak-resident-bytes")]
    pub fn peak_resident_bytes() -> Value<'gc> {
        let mut usage = std::mem::MaybeUninit::<libc::rusage>::zeroed();
        let ok = unsafe { libc::getrusage(libc::RUSAGE_SELF, usage.as_mut_ptr()) } == 0;
        let max = if ok {
            unsafe { usage.assume_init() }.ru_maxrss.max(0) as u64
        } else {
            0
        };
        let bytes = if cfg!(target_os = "macos") {
            max
        } else {
            max * 1024
        };
        Number::from_u64(ctx, bytes).into_value(ctx)
    }

    #[scheme(name = "collect-garbage-full")]
    pub fn collect_garbage_full() -> Value<'gc> {
        ctx.call_in_native(|| {
            crate::heap::mutator::user_collect_full_heap();
        });
        Value::new(true)
    }

    #[scheme(name = "gc-census")]
    pub fn gc_census(n: Option<usize>) -> Value<'gc> {
        use crate::heap::gcprof;
        let n = n.unwrap_or(30);
        // A concurrent plan may spend the first request finishing a cycle in progress.
        let rounds = if crate::heap::GC
            .get()
            .is_some_and(|gc| gc.mmtk.get_plan().concurrent().is_some())
        {
            2
        } else {
            1
        };
        for _ in 0..rounds {
            gcprof::census_begin();
            ctx.call_in_native(|| {
                crate::heap::mutator::user_collect_full_heap();
            });
        }
        let rows = gcprof::census_end();
        let used = crate::heap::GC
            .get()
            .map(|gc| crate::heap::mmtk::memory_manager::used_bytes(&gc.mmtk))
            .unwrap_or(0);
        let total_objects: u64 = rows.iter().map(|r| r.1).sum();
        let total_bytes: u64 = rows.iter().map(|r| r.2).sum();
        let table = crate::runtime::objectmodel::class::class_table(ctx);
        let mut out = Value::null();
        for (class, count, bytes) in rows.iter().take(n).rev() {
            let name = crate::heap::object::ClassId::new(*class)
                .and_then(|id| table.lookup(id))
                .map(|d| d.name().to_string())
                .unwrap_or_else(|| format!("class#{class}"));
            let name: Value<'gc> = Str::new(ctx, &name, true).into();
            let row = crate::vector!(ctx, name, *count, *bytes);
            out = Value::cons(ctx, Value::from(row), out);
        }
        let head = crate::vector!(ctx, total_objects, total_bytes, used as u64);
        Value::cons(ctx, Value::from(head), out)
    }

    #[scheme(name = "gc-pause-history")]
    pub fn gc_pause_history(reset: Option<bool>) -> Value<'gc> {
        let records = crate::heap::gcprof::history_snapshot(reset.unwrap_or(false));
        let mut out = Value::null();
        for r in records.iter().rev() {
            let kind: Value<'gc> = Str::new(ctx, &r.kind, true).into();
            let line: Value<'gc> = Str::new(ctx, r.format(), true).into();
            let row = crate::vector!(
                ctx,
                r.number,
                kind,
                r.total_ms,
                r.time_to_yield_ms,
                r.used_before as u64,
                r.used_after as u64,
                line
            );
            out = Value::cons(ctx, Value::from(row), out);
        }
        out
    }

    #[scheme(name = "gc-statistics")]
    pub fn gc_statistics() -> Value<'gc> {
        let used = crate::heap::GC
            .get()
            .map(|gc| crate::heap::mmtk::memory_manager::used_bytes(&gc.mmtk))
            .unwrap_or(0);
        let (collections, bytes, reclaimed, gc_cpu_ms, gc_real_ms) =
            crate::runtime::gc_stats::snapshot(used);
        let vector = crate::vector!(
            ctx,
            collections as u64,
            bytes as u64,
            reclaimed as u64,
            gc_cpu_ms,
            gc_real_ms,
            ctx.allocated_bytes() as u64
        );
        Value::from(vector)
    }

    #[scheme(name = "%runtime-stats-begin-compilation")]
    pub fn runtime_stats_begin_compilation() -> Value<'gc> {
        ctx.stats.start_compilation();
        Value::undefined()
    }

    #[scheme(name = "%runtime-stats-end-compilation")]
    pub fn runtime_stats_end_compilation() -> Value<'gc> {
        ctx.stats.end_compilation();
        Value::undefined()
    }

    #[scheme(name = "%runtime-stats-begin-reader")]
    pub fn runtime_stats_begin_reader() -> Value<'gc> {
        let token = begin_compilation_breakdown(CompilationBreakdownPhase::Reader);
        runtime_stats_breakdown_token(ctx, token)
    }

    #[scheme(name = "%runtime-stats-end-reader")]
    pub fn runtime_stats_end_reader(token: Value<'gc>) -> Value<'gc> {
        end_compilation_breakdown(parse_runtime_stats_breakdown_token(token));
        Value::undefined()
    }

    #[scheme(name = "%runtime-stats-begin-psyntax")]
    pub fn runtime_stats_begin_psyntax() -> Value<'gc> {
        let token = begin_compilation_breakdown(CompilationBreakdownPhase::Psyntax);
        runtime_stats_breakdown_token(ctx, token)
    }

    #[scheme(name = "%runtime-stats-end-psyntax")]
    pub fn runtime_stats_end_psyntax(token: Value<'gc>) -> Value<'gc> {
        end_compilation_breakdown(parse_runtime_stats_breakdown_token(token));
        Value::undefined()
    }
}
