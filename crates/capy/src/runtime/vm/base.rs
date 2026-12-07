use std::sync::atomic::{AtomicI32, Ordering};

use crate::heap::{Gc, barrier};

use crate::{
    fluid,
    prelude::*,
    runtime::{
        MutationContext,
        objectmodel::{Boxed, Closure, Str, Symbol, Tuple, Value},
        prelude::*,
        variable::Variable,
    },
};

fluid!(
    pub program_arguments_fluid = Value::null();
);

/// Current log level: 0 - none, 1 - error, 2 - warn, 3 - info, 4 - debug, 5 - trace.
static LOG_LEVEL: AtomicI32 = AtomicI32::new(0);

pub fn scm_log_level<'gc>(_ctx: MutationContext<'gc>) -> i32 {
    LOG_LEVEL.load(Ordering::Relaxed)
}

/// Monotonic real time in milliseconds since the first call in the process.
pub(crate) fn real_time_ms() -> u64 {
    static START: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
    let start = START.get_or_init(std::time::Instant::now);
    start.elapsed().as_millis() as u64
}

/// Process CPU time (user + system) in milliseconds.
pub(crate) fn cpu_time_ms() -> u64 {
    let mut ts: libc::timespec = unsafe { std::mem::zeroed() };
    if unsafe { libc::clock_gettime(libc::CLOCK_PROCESS_CPUTIME_ID, &mut ts) } != 0 {
        return 0;
    }
    (ts.tv_sec as u64) * 1000 + (ts.tv_nsec as u64) / 1_000_000
}

/// One field of `uname(2)`, or `None` when the call fails.
fn uname_field(field: impl Fn(&libc::utsname) -> &[libc::c_char]) -> Option<String> {
    // SAFETY: `utsname` is plain data, and `uname` fills it in when it returns 0.
    let mut u: libc::utsname = unsafe { std::mem::zeroed() };
    if unsafe { libc::uname(&mut u) } != 0 {
        return None;
    }
    // SAFETY: on success every field is a NUL-terminated string within its array.
    let s = unsafe { std::ffi::CStr::from_ptr(field(&u).as_ptr()) };
    Some(s.to_string_lossy().into_owned())
}

/// The value of `key` in a procedure property list, `#f` when absent.
pub(crate) fn property_of<'gc>(mut list: Value<'gc>, key: Value<'gc>) -> Value<'gc> {
    while list.is_pair() {
        let entry = list.car();
        if entry.is_pair() && entry.car().bits() == key.bits() {
            return entry.cdr();
        }
        list = list.cdr();
    }
    Value::new(false)
}

fn bump_setter_epoch<'gc>(ctx: MutationContext<'gc>) {
    let epoch = ctx.globals().setter_epoch();
    epoch.set(ctx, Value::new(epoch.get().as_int32().wrapping_add(1)));
}

#[scheme(path=capy)]
pub mod base_ops {
    #[scheme(name = "implementation-version")]
    pub fn implementation_version() -> Value<'gc> {
        let version = env!("CARGO_PKG_VERSION");
        let version = Str::new(ctx, version, true);
        version.into()
    }

    #[scheme(name = "implementation-name")]
    pub fn implementation_name() -> Value<'gc> {
        Str::new(ctx, "CapyScheme", true).into()
    }

    /// The architecture the runtime was compiled for, as Rust names it
    /// (`aarch64`, `x86_64`, ...).
    #[scheme(name = "cpu-architecture")]
    pub fn cpu_architecture() -> Value<'gc> {
        Str::new(ctx, std::env::consts::ARCH, true).into()
    }

    /// The kernel name from `uname` (`Darwin`, `Linux`, ...), or #f.
    #[scheme(name = "os-name")]
    pub fn os_name() -> Value<'gc> {
        match super::uname_field(|u| &u.sysname) {
            Some(s) => Str::new(ctx, &s, true).into(),
            None => Value::new(false),
        }
    }

    /// The kernel release from `uname`, or #f.
    #[scheme(name = "os-version")]
    pub fn os_version() -> Value<'gc> {
        match super::uname_field(|u| &u.release) {
            Some(s) => Str::new(ctx, &s, true).into(),
            None => Value::new(false),
        }
    }

    #[scheme(name = "native-endianness")]
    pub fn native_endianness() -> Value<'gc> {
        let endian = if cfg!(target_endian = "little") {
            "little"
        } else {
            "big"
        };

        ctx.intern(endian)
    }

    #[scheme(name = "host-arch")]
    pub fn host_target() -> Value<'gc> {
        let target = Str::new(ctx, std::env::consts::ARCH, true);
        target.into()
    }

    #[scheme(name = "host-os")]
    pub fn host_os() -> Value<'gc> {
        let os = Str::new(ctx, std::env::consts::OS, true);
        os.into()
    }

    #[scheme(name = "host-family")]
    pub fn host_family() -> Value<'gc> {
        let family = Str::new(ctx, std::env::consts::FAMILY, true);
        family.into()
    }

    #[scheme(name = "host-triple")]
    pub fn host_triple() -> Value<'gc> {
        let triple = format!(
            "{}-{}-{}",
            std::env::consts::ARCH,
            std::env::consts::OS,
            std::env::consts::FAMILY
        );
        let triple = Str::new(ctx, &triple, true);
        triple.into()
    }

    #[scheme(name = "dll-suffix")]
    pub fn dll_suffix() -> Value<'gc> {
        let suffix = std::env::consts::DLL_SUFFIX;
        let suffix = Str::new(ctx, suffix, true);
        suffix.into()
    }

    #[scheme(name = "dll-prefix")]
    pub fn dll_prefix() -> Value<'gc> {
        let prefix = std::env::consts::DLL_PREFIX;
        let prefix = Str::new(ctx, prefix, true);
        prefix.into()
    }

    /// The path of the running executable, or #f when the OS does not say.
    #[scheme(name = "executable-path")]
    pub fn executable_path() -> Value<'gc> {
        match std::env::current_exe() {
            Ok(path) => Str::new(ctx, path.to_string_lossy(), true).into(),
            Err(_) => Value::new(false),
        }
    }

    #[scheme(name = "procedure?")]
    pub fn is_procedure(v: Value<'gc>) -> Value<'gc> {
        Value::new(v.is::<Closure>())
    }

    #[scheme(name = "program-arguments")]
    pub fn program_arguments() -> Value<'gc> {
        program_arguments_fluid(ctx).get(ctx)
    }

    #[scheme(name = "set-program-arguments!")]
    pub fn set_program_arguments(args: Value<'gc>) -> Value<'gc> {
        if !args.is_list() {
            return call.wrong_argument_violation(
                "set-program-arguments!",
                "expected a list",
                Some(args),
                Some(1),
                1,
                &[args],
            );
        }
        program_arguments_fluid(ctx).set(ctx, args);
        args
    }

    #[scheme(name = "set-log-level!")]
    pub fn set_log_level(level: i32) -> () {
        LOG_LEVEL.store(level, Ordering::Relaxed);
    }

    #[scheme(name = "log-level")]
    pub fn log_level() -> Value<'gc> {
        Value::new(scm_log_level(ctx))
    }

    #[scheme(name = "eof-object")]
    pub fn eof_object() -> Value<'gc> {
        Value::eof()
    }

    #[scheme(name = "%exit")]
    pub fn exit(code: Value<'gc>) -> () {
        let code = if code.is_int32() { code.as_int32() } else { -1 };

        // Teardown runs on this worker. Withdraw it from the collector first:
        // it cannot reach a safepoint while `process::exit` runs, and a
        // collection that starts now must not wait for it.
        #[cfg(all(not(windows), any(target_arch = "x86_64", target_arch = "aarch64")))]
        crate::runtime::codegen::recorder::finish(ctx);
        crate::heap::sync::thread::Thread::begin_process_exit();
        std::process::exit(code);
    }

    #[scheme(name = "%return-error")]
    pub fn return_error(err: Value<'gc>) -> () {
        call.err(err);
    }

    #[scheme(name = "values")]
    pub fn values(args: &'gc [Value<'gc>]) -> &'gc [Value<'gc>] {
        args
    }

    #[scheme(name = "not")]
    pub fn not(v: Value<'gc>) -> Value<'gc> {
        Value::new(v == Value::new(false))
    }

    /// Calls `thunk`; the active exception handler is resolved from continuation marks
    /// (see `exception-handler-key`).
    #[scheme(name = "%with-handler")]
    pub fn with_exception_handler(
        _handler: Value<'gc>,
        thunk: Value<'gc>,
    ) -> Result<Value<'gc>, Value<'gc>> {
        call.tail(thunk, &[]);
        Err(Value::undefined())
    }

    #[scheme(name = "%raise")]
    pub fn raise(e: Value<'gc>) -> () {
        let handler = ctx.exception_handler().unwrap_or_else(|| {
            PROCEDURES
                .fetch(ctx)
                .register_static_closure(
                    ctx,
                    crate::runtime::vm::default_exception_handler as _,
                    Value::new(false),
                )
                .into()
        });
        call.tail(handler, &[e]);
    }

    #[scheme(name = "gensym")]
    pub fn gensym(prefix: Option<Value<'gc>>) -> Value<'gc> {
        let prefix = if let Some(p) = prefix {
            if !p.is::<Str>() && !p.is::<Symbol>() {
                return call.wrong_argument_violation(
                    "gensym",
                    "expected a symbol or string as prefix",
                    Some(p),
                    Some(1),
                    1,
                    &[p],
                );
            }
            Some(ctx.str(&p.to_string()).downcast::<Str>())
        } else {
            None
        };
        let sym = Symbol::gensym(ctx, prefix);
        sym.into()
    }

    #[scheme(name = "values-list")]
    pub fn values_list(lst: Value<'gc>) -> () {
        if !lst.is_list() {
            call.wrong_argument_violation(
                "values-list",
                "expected a list",
                Some(lst),
                Some(1),
                1,
                &[lst],
            );
            return;
        }
        let mut values = Vec::new();
        let mut walk = lst;
        while walk.is_pair() {
            values.push(walk.car());
            walk = walk.cdr();
        }

        call.values(&values);
    }

    #[scheme(name = "delete!")]
    pub fn delete(item: Value<'gc>, lst: Value<'gc>) -> Value<'gc> {
        if !lst.is_list() {
            return call.wrong_argument_violation(
                "delete!",
                "expected a list",
                Some(lst),
                Some(2),
                2,
                &[item, lst],
            );
        }

        lst.destructive_delete(ctx, item)
    }

    #[scheme(name = "unspecified")]
    pub fn unspecified() -> Value<'gc> {
        Value::undefined()
    }

    #[scheme(name = "unspecified?")]
    pub fn is_unspecified(v: Value<'gc>) -> bool {
        v == Value::undefined()
    }

    #[scheme(name = "procedure-properties")]
    pub fn procedure_metadata(proc: Gc<'gc, Closure<'gc>>) -> Value<'gc> {
        proc.meta.get()
    }

    /// `(procedure-property proc key)`: the value of `key` in the procedure's
    /// property list, `#f` when absent.
    #[scheme(name = "procedure-property")]
    pub fn procedure_property(proc: Gc<'gc, Closure<'gc>>, key: Value<'gc>) -> Value<'gc> {
        super::property_of(proc.meta.get(), key)
    }

    /// `(procedure-arity-mask proc)`: bit `n` set for `n` arguments (negative: `k` or more).
    /// `#f` for non-closures, `case-lambda`, or a mask that does not fit a fixnum.
    #[scheme(name = "procedure-arity-mask")]
    pub fn procedure_arity_mask(proc: Value<'gc>) -> Value<'gc> {
        if !proc.is::<Closure>() {
            return Value::new(false);
        }
        let closure: Gc<'gc, Closure<'gc>> = proc.downcast();
        let code_block = closure.code_block;
        if code_block.is_native() {
            // the closure of a native takes any number of arguments, its arity is in its properties
            return super::property_of(closure.meta.get(), ctx.intern("arity-mask"));
        }
        let arity = code_block.arity;
        if arity.is_multi() {
            return Value::new(false);
        }
        let fixed = arity.fixed_arity();
        if fixed >= 30 {
            return Value::new(false);
        }
        let mask = if arity.is_variadic() {
            -(1i32 << fixed)
        } else {
            1i32 << fixed
        };
        Value::new(mask)
    }

    #[scheme(name = "set-procedure-properties!")]
    pub fn set_procedure_metadata(proc: Gc<'gc, Closure<'gc>>, meta: Value<'gc>) -> Value<'gc> {
        let key = ctx.intern("setter");
        let before = super::property_of(proc.meta.get(), key);
        let wproc = Gc::write(ctx, proc);
        barrier::field!(wproc, Closure, meta).unlock().set(meta);
        if super::property_of(meta, key) != before {
            super::bump_setter_epoch(ctx);
        }
        crate::runtime::watchpoint::grace(ctx, meta)
    }

    /// Called after a `setter` property was changed in place: code that folded one is stale.
    #[scheme(name = "%setter-changed!")]
    pub fn setter_changed() -> Value<'gc> {
        super::bump_setter_epoch(ctx);
        crate::runtime::watchpoint::grace(ctx, Value::void())
    }

    #[scheme(name = "make-uuid")]
    pub fn make_uuid() -> Value<'gc> {
        let uuid = uuid::Uuid::new_v4();
        Str::new(ctx, uuid.to_string(), true).into()
    }

    #[scheme(name = "compile-barrier-kind")]
    pub fn compile_barrier_kind() -> Value<'gc> {
        let live = ctx.barrier();
        let kind = crate::heap::plans::compile_barrier_artifact_kind(live);
        Str::new(ctx, kind, true).into()
    }

    #[scheme(name = "compile-barrier-kind!")]
    pub fn compile_barrier_kind_set(kind: Value<'gc>) -> () {
        if !kind.is::<Str>() && !kind.is::<Symbol>() {
            call.wrong_argument_violation(
                "compile-barrier-kind!",
                "expected a string or symbol (nobarrier, objbarrier, satbbarrier, or cardbarrier)",
                Some(kind),
                Some(1),
                1,
                &[kind],
            );
            return;
        }
        let name = kind.to_string();
        match crate::heap::plans::parse_barrier_artifact_kind(name.trim()) {
            Some(barrier) => {
                crate::heap::plans::set_compile_barrier_override(Some(barrier));
            }
            None => {
                call.wrong_argument_violation(
                    "compile-barrier-kind!",
                    "expected nobarrier, objbarrier, satbbarrier, or cardbarrier",
                    Some(kind),
                    Some(1),
                    1,
                    &[kind],
                );
            }
        }
    }

    #[scheme(name = "boolean=?")]
    pub fn boolean_eq(a: bool, b: bool, rest: &'gc [Value<'gc>]) -> Value<'gc> {
        for v in rest.iter() {
            if !v.is_bool() {
                return call.wrong_argument_violation(
                    "boolean=?",
                    "expected a boolean",
                    Some(*v),
                    None,
                    rest.len() + 2,
                    [Value::new(a), Value::new(b)]
                        .iter()
                        .chain(rest)
                        .cloned()
                        .collect::<Vec<_>>()
                        .as_slice(),
                );
            }
            if v.as_bool() != a {
                return false.into();
            }
        }
        (a == b).into()
    }

    #[scheme(name = "variable?")]
    pub fn is_variable(v: Value<'gc>) -> Value<'gc> {
        Value::new(v.is::<Variable>())
    }

    #[scheme(name = "box?")]
    pub fn is_box(v: Value<'gc>) -> bool {
        v.is::<Boxed>()
    }

    #[scheme(name = "box")]
    pub fn make_box(value: Value<'gc>) -> Gc<'gc, Boxed<'gc>> {
        Boxed::new(ctx, value)
    }

    #[scheme(name = "unbox")]
    pub fn unbox(boxed: Gc<'gc, Boxed<'gc>>) -> Value<'gc> {
        boxed.get()
    }

    #[scheme(name = "set-box!")]
    pub fn set_box(boxed: Gc<'gc, Boxed<'gc>>, value: Value<'gc>) -> Value<'gc> {
        barrier::field!(Gc::write(ctx, boxed), Boxed, val)
            .unlock()
            .set(value);
        Value::undefined()
    }

    #[scheme(name = "symbol=?")]
    fn symbol_eq(a: Value<'gc>, b: Value<'gc>, rest: &'gc [Value<'gc>]) -> Value<'gc> {
        if !a.is::<Symbol>() {
            return call.wrong_argument_violation(
                "symbol=?",
                "expected a symbol",
                Some(a),
                Some(1),
                2,
                &[a, b],
            );
        }
        if !b.is::<Symbol>() {
            return call.wrong_argument_violation(
                "symbol=?",
                "expected a symbol",
                Some(b),
                Some(2),
                2,
                &[a, b],
            );
        }
        if rest.is_empty() {
            return Value::new(a == b);
        }

        let eq = a == b;
        for &sym in rest {
            if !eq {
                return Value::new(false);
            }
            if !sym.is::<Symbol>() {
                return call.wrong_argument_violation(
                    "symbol=?",
                    "expected a symbol",
                    Some(sym),
                    None,
                    rest.len() + 2,
                    [a, b]
                        .iter()
                        .chain(rest)
                        .cloned()
                        .collect::<Vec<_>>()
                        .as_slice(),
                );
            }

            if sym != a {
                return Value::new(false);
            }
        }

        Value::new(true)
    }
    #[scheme(name = "microsecond")]
    pub fn microsecond() -> u128 {
        unsafe {
            let mut tv: std::mem::MaybeUninit<libc::timeval> = std::mem::MaybeUninit::uninit();
            libc::gettimeofday(tv.as_mut_ptr(), std::ptr::null_mut());
            let tv = tv.assume_init();

            tv.tv_sec as u128 * 1_000_000 + tv.tv_usec as u128
        }
    }

    #[scheme(name = "%current-second")]
    pub fn current_second() -> f64 {
        unsafe {
            let mut tv: std::mem::MaybeUninit<libc::timeval> = std::mem::MaybeUninit::uninit();
            libc::gettimeofday(tv.as_mut_ptr(), std::ptr::null_mut());
            let tv = tv.assume_init();
            tv.tv_sec as f64 + tv.tv_usec as f64 / 1_000_000.0
        }
    }

    #[scheme(name = "real-time")]
    pub fn real_time() -> u128 {
        super::real_time_ms() as u128
    }

    #[scheme(name = "cpu-time")]
    pub fn cpu_time() -> u128 {
        super::cpu_time_ms() as u128
    }

    #[scheme(name = "tuple-size")]
    pub fn tuple_size(t: Gc<'gc, Tuple<'gc>>) -> usize {
        t.len()
    }

    #[scheme(name = "tuple-set!")]
    pub fn tuple_set(t: Gc<'gc, Tuple<'gc>>, i: usize, v: Value<'gc>) -> Value<'gc> {
        if i >= t.len() {
            return call.wrong_argument_violation(
                "tuple-set!",
                "index out of bounds",
                Some(i.into_value(ctx)),
                Some(2),
                3,
                &[t.into(), i.into_value(ctx), v],
            );
        }

        Gc::write(ctx, t)[i].unlock().set(v);
        Value::undefined()
    }

    #[scheme(name = "tuple-ref")]
    pub fn tuple_ref(t: Gc<'gc, Tuple<'gc>>, i: usize) -> Value<'gc> {
        if i >= t.len() {
            return call.wrong_argument_violation(
                "tuple-ref",
                "index out of bounds",
                Some(i.into_value(ctx)),
                Some(2),
                2,
                &[t.into(), i.into_value(ctx)],
            );
        }

        t[i].get()
    }

    #[scheme(name = "tuple?")]
    pub fn is_tuple(v: Value<'gc>) -> bool {
        v.is::<Tuple>()
    }

    #[scheme(name = "eof-object?")]
    pub fn is_eof_object(v: Value<'gc>) -> bool {
        v.is_eof()
    }

    #[scheme(name = "make-weak-mapping")]
    pub fn make_weak_mapping(key: Value<'gc>, value: Value<'gc>) -> Value<'gc> {
        if !key.is_cell() {
            return call.wrong_argument_violation(
                "make-weak-mapping",
                "expected a heap-allocated object as key",
                Some(key),
                Some(1),
                2,
                &[key, value],
            );
        }
        let wmap = WeakMapping::new(ctx, key, value);
        Value::new(wmap)
    }

    #[scheme(name = "weak-mapping?")]
    pub fn is_weak_mapping(v: Value<'gc>) -> bool {
        v.is::<WeakMapping>()
    }

    #[scheme(name = "weak-mapping-value")]
    pub fn weak_mapping_value(wm: Gc<'gc, WeakMapping<'gc>>) -> Value<'gc> {
        wm.value(ctx)
    }

    #[scheme(name = "weak-mapping-key")]
    pub fn weak_mapping_key(wm: Gc<'gc, WeakMapping<'gc>>) -> Value<'gc> {
        wm.key(ctx)
    }

    #[scheme(name = "collect-garbage")]
    pub fn collect_garbage() -> Value<'gc> {
        ctx.call_in_native(|| {
            let _ = crate::heap::mutator::user_collect_garbage();
        });
        Value::new(true)
    }
}

pub fn init_base<'gc>(ctx: MutationContext<'gc>) {
    base_ops::register(ctx);

    // `std::env::args()` panics on an argument that is not UTF-8.
    let args = std::env::args_os().rev().fold(Value::null(), |acc, arg| {
        let arg = arg.to_string_lossy();
        Value::cons(ctx, Str::new(ctx, &*arg, true).into(), acc)
    });

    program_arguments_fluid(ctx).set(ctx, args);
}
