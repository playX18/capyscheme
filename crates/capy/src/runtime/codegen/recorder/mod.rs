//! The recorder: a file of what the JIT did while a program ran, written when `CAPY_RECORD` or
//! `--record` names it and read after the program exits.
//!
//! A recording is a sequence of chunks, each a frame of the datum wire (see [`datum`]) of the form
//! `(KIND KEY ...)`, then an index of the chunks and the index offset. A run that crashed has no
//! index and is read up to its last whole chunk. Past the size limit only remarks, counts and the
//! index are written. Every hook starts with [`on`], a load of one flag.
//!
//! Chunk kinds:
//! - `session`: the process and the tiering settings.
//! - `module`: a source file with its sha-256.
//! - `procedure`: name, label, owner library (`#f` for a program), source span and frame size.
//! - `bytecode`: bytecode, pool and the runtime's listing of it.
//! - `code`: one installed unit (KEY is the procedure): machine code as installed, its data
//!   ranges and address-to-source rows.
//! - `remarks`: `(remark SEQ MS KIND PROC PC SPAN ALIST)` decisions of the tiers, in order.
//! - `feedback`: type feedback and call targets of a procedure at tier-up and at exit.
//! - `gc` and `samples`: pause times and profile stacks.
//! - `counts`: procedure heat, code sizes and decision totals at exit.
//! - `index`: `((KIND KEY OFFSET) ...)`, followed by its own offset as eight big-endian bytes.

pub(crate) mod datum;
pub(crate) mod describe;

use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::{BufWriter, Write};
use std::sync::atomic::{AtomicBool, Ordering::Relaxed};
use std::sync::{Mutex, MutexGuard, OnceLock};
use std::time::Instant;

use sha2::{Digest, Sha256};

use self::datum::Datum;
use self::describe::{AddrRow, Span, span_datum};
use super::unit::{CodeUnit, DeoptPoint, Tier};
use crate::heap::collection::Visitor;
use crate::heap::global::Global;
use crate::heap::weak::Weak;
use crate::heap::{Gc, Trace};
use crate::runtime::MutationContext;
use crate::runtime::objectmodel::{CodeBlock, Value};
use crate::runtime::objectmodel::proc::{procedure_label, procedure_name};
use crate::utils::flags;

static ON: AtomicBool = AtomicBool::new(false);

/// Whether a recording is being written.
#[inline(always)]
pub(crate) fn on() -> bool {
    ON.load(Relaxed)
}

/// A remark's kind, the first field after its sequence number and time.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub(crate) enum Kind {
    TierUp,
    NotCompiled,
    Inlined,
    NotInlined,
    Speculation,
    Deopt,
    Invalidated,
    Osr,
}

impl Kind {
    fn name(self) -> &'static str {
        match self {
            Kind::TierUp => "tier-up",
            Kind::NotCompiled => "not-compiled",
            Kind::Inlined => "inlined",
            Kind::NotInlined => "not-inlined",
            Kind::Speculation => "speculation",
            Kind::Deopt => "deopt",
            Kind::Invalidated => "invalidated",
            Kind::Osr => "osr",
        }
    }
}

/// Why a procedure got no code at a tier, as the compiler decided it.
pub(crate) enum NotCompiled<'a> {
    OverCodeBudget,
    PastLimit(usize),
    FilteredOut,
    KeepsFrames,
    OverBlockLimit {
        bytes: usize,
        limit: usize,
    },
    /// A build that failed with the compiler's message.
    Bailout(&'a str),
    OverCompileTime(usize),
    InstallFailed(&'a str),
    Evicted,
}

impl NotCompiled<'_> {
    fn parts(&self) -> (&'static str, Vec<(&'static str, Datum)>) {
        match self {
            NotCompiled::OverCodeBudget => ("over-code-budget", vec![]),
            NotCompiled::PastLimit(limit) => {
                ("past-jit-limit", vec![("limit", Datum::int(*limit))])
            }
            NotCompiled::FilteredOut => ("filtered-out", vec![]),
            NotCompiled::KeepsFrames => ("compiled-for-debugging", vec![]),
            NotCompiled::OverBlockLimit { bytes, limit } => (
                "over-block-limit",
                vec![("bytes", Datum::int(*bytes)), ("limit", Datum::int(*limit))],
            ),
            NotCompiled::Bailout(message) => (
                "bailout",
                vec![
                    ("message", Datum::str(*message)),
                    (
                        "bailout",
                        Datum::str(crate::runtime::codegen::jit::config::bailout_reason(
                            message,
                        )),
                    ),
                ],
            ),
            NotCompiled::OverCompileTime(ms) => {
                ("over-compile-budget", vec![("limit-ms", Datum::int(*ms))])
            }
            NotCompiled::InstallFailed(message) => {
                ("install-failed", vec![("message", Datum::str(*message))])
            }
            NotCompiled::Evicted => ("evicted", vec![]),
        }
    }
}

/// Why an installed unit was retired.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Invalidation {
    ExitBudget,
    Reload,
    ColdGeneric,
    Assumption,
    Lazy,
}

impl Invalidation {
    fn name(self) -> &'static str {
        match self {
            Invalidation::ExitBudget => "exit-budget",
            Invalidation::Reload => "reload",
            Invalidation::ColdGeneric => "cold-generic",
            Invalidation::Assumption => "assumption-broken",
            Invalidation::Lazy => "lazy-exit",
        }
    }
}

/// The weak list of the procedures the recorder named, so their heat can be read at exit.
struct Blocks<'gc>(Mutex<Vec<(u32, Weak<'gc, CodeBlock<'gc>>)>>);

// SAFETY: the list is only touched under its own lock, or by the collector with the world
// stopped.
unsafe impl Send for Blocks<'_> {}
unsafe impl Sync for Blocks<'_> {}

unsafe impl<'gc> Trace for Blocks<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor<'_>) {
        visitor.register_for_weak_processing();
    }

    unsafe fn process_weak_refs(&mut self, weak_processor: &mut crate::heap::WeakProcessor) {
        self.0
            .get_mut()
            .unwrap_or_else(|e| e.into_inner())
            .retain_mut(|(_, block)| {
                weak_processor.process_weak(block);
                !block.is_broken()
            });
    }
}

type RootedBlocks = crate::Rootable!(Blocks<'_>);
static BLOCKS: OnceLock<Global<RootedBlocks>> = OnceLock::new();

type Throttled = (Kind, u32, u32, String);

struct Sink {
    file: BufWriter<File>,
    written: u64,
    limit: u64,
    index: Vec<(&'static str, Option<u32>, u64)>,
    closed: bool,
}

impl Sink {
    fn put(&mut self, kind: &'static str, key: Option<u32>, rest: Vec<Datum>, heavy: bool) {
        if self.closed || (heavy && self.written > self.limit) {
            return;
        }
        let mut items = vec![Datum::Sym(kind), Datum::opt(key.map(Datum::from))];
        items.extend(rest);
        let frame = Datum::List(items).frame();
        if self.file.write_all(&frame).is_err() {
            self.closed = true;
            return;
        }
        self.index.push((kind, key, self.written));
        self.written += frame.len() as u64;
    }
}

struct State {
    sink: Sink,
    started: Instant,
    seq: u64,
    procs: HashMap<usize, u32>,
    modules: HashSet<String>,
    pending: Vec<Datum>,
    counts: HashMap<Throttled, u64>,
    gc: Vec<(u64, u64)>,
    installs: [u64; 2],
}

static STATE: Mutex<Option<State>> = Mutex::new(None);

fn state() -> MutexGuard<'static, Option<State>> {
    STATE
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

const REMARKS_PER_CHUNK: usize = 256;

/// Opens the recording `CAPY_RECORD` names. Once, before the first tier-up.
pub(crate) fn start() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| {
        let Some(path) = flags::record() else {
            return;
        };
        let file = match File::create(path) {
            Ok(file) => file,
            Err(err) => {
                log::warn!("cannot write the recording {}: {err}", path.display());
                return;
            }
        };
        let mut sink = Sink {
            file: BufWriter::with_capacity(1 << 16, file),
            written: 0,
            limit: flags::record_limit() as u64,
            index: Vec::new(),
            closed: false,
        };
        sink.put("session", None, vec![session()], false);
        *state() = Some(State {
            sink,
            started: Instant::now(),
            seq: 0,
            procs: HashMap::new(),
            modules: HashSet::new(),
            pending: Vec::new(),
            counts: HashMap::new(),
            gc: Vec::new(),
            installs: [0; 2],
        });
        ON.store(true, Relaxed);
        // SAFETY: registering a callback has no preconditions.
        unsafe {
            libc::atexit(close_at_exit);
        }
    });
}

fn session() -> Datum {
    let unix_ms = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |elapsed| elapsed.as_millis() as u64);
    Datum::alist(vec![
        ("pid", Datum::from(u64::from(std::process::id()))),
        ("started", Datum::from(unix_ms)),
        ("arch", Datum::str(std::env::consts::ARCH)),
        ("os", Datum::str(std::env::consts::OS)),
        (
            "args",
            Datum::List(std::env::args().map(Datum::str).collect()),
        ),
        ("jit-threshold", Datum::int(flags::jit_threshold())),
        ("opt-threshold", Datum::int(flags::jit_opt_threshold())),
        ("workers", Datum::int(flags::jit_workers())),
        ("limit", Datum::int(flags::record_limit())),
    ])
}

impl State {
    fn ms(&self) -> u64 {
        self.started.elapsed().as_millis() as u64
    }

    fn proc_id<'gc>(&mut self, ctx: MutationContext<'gc>, block: Gc<'gc, CodeBlock<'gc>>) -> u32 {
        let entry = block.entrypoint.as_usize();
        if let Some(&id) = self.procs.get(&entry) {
            return id;
        }
        let id = self.procs.len() as u32;
        self.procs.insert(entry, id);
        let blocks = BLOCKS.get_or_init(|| Global::new(Blocks(Mutex::new(Vec::new()))));
        blocks
            .fetch(ctx)
            .0
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push((id, Gc::downgrade(block)));
        let span = describe::definition_span(block);
        if let Some(span) = &span {
            self.note_module(&span.file);
        }
        self.sink.put(
            "procedure",
            Some(id),
            vec![Datum::alist(vec![
                ("name", Datum::opt(procedure_name(block).map(Datum::str))),
                ("label", Datum::str(procedure_label(block))),
                (
                    "owner",
                    if block.library == Value::new(false) {
                        Datum::Bool(false)
                    } else {
                        Datum::str(describe::written(block.library))
                    },
                ),
                ("source", span_datum(span)),
                ("frame-size", Datum::from(block.frame_size)),
            ])],
            false,
        );
        self.sink
            .put("bytecode", Some(id), vec![describe::bytecode(block)], true);
        id
    }

    fn note_module(&mut self, file: &str) {
        if !self.modules.insert(file.to_string()) {
            return;
        }
        let (hash, size) = match std::fs::read(file) {
            Ok(bytes) => (
                Datum::str(hex(&Sha256::digest(&bytes))),
                Datum::int(bytes.len()),
            ),
            Err(_) => (Datum::Bool(false), Datum::Bool(false)),
        };
        self.sink.put(
            "module",
            None,
            vec![Datum::alist(vec![
                ("file", Datum::str(file)),
                ("sha256", hash),
                ("size", size),
            ])],
            false,
        );
    }

    fn flush_remarks(&mut self) {
        if self.pending.is_empty() {
            return;
        }
        let remarks = std::mem::take(&mut self.pending);
        self.sink
            .put("remarks", None, vec![Datum::List(remarks)], false);
    }

    fn flush_gc(&mut self) {
        if self.gc.is_empty() {
            return;
        }
        let pauses = std::mem::take(&mut self.gc);
        let pauses = pauses
            .into_iter()
            .map(|(at, pause)| Datum::Pair(Box::new((Datum::from(at), Datum::from(pause)))))
            .collect();
        self.sink.put("gc", None, vec![Datum::List(pauses)], false);
    }

    /// Adds a remark, unless `throttle` names a decision that already recurred: those are
    /// written when their count reaches a power of two, with the count.
    #[allow(clippy::too_many_arguments)]
    fn remark<'gc>(
        &mut self,
        ctx: MutationContext<'gc>,
        kind: Kind,
        block: Gc<'gc, CodeBlock<'gc>>,
        pc: Option<u32>,
        throttle: Option<&str>,
        mut fields: Vec<(&'static str, Datum)>,
    ) {
        let proc = self.proc_id(ctx, block);
        if let Some(reason) = throttle {
            let count = self
                .counts
                .entry((kind, proc, pc.unwrap_or(u32::MAX), reason.to_string()))
                .or_insert(0);
            *count += 1;
            if !count.is_power_of_two() {
                return;
            }
            fields.push(("count", Datum::from(*count)));
        }
        let span = pc.and_then(|pc| describe::span_at(block, pc as usize));
        let compile = COMPILE.with(|scope| scope.get());
        if let Some(id) = compile {
            fields.push(("compile", Datum::int(id)));
        }
        let seq = self.seq;
        self.seq += 1;
        let ms = self.ms();
        self.pending.push(Datum::List(vec![
            Datum::Sym("remark"),
            Datum::from(seq),
            Datum::from(ms),
            Datum::Sym(kind.name()),
            Datum::from(proc),
            Datum::opt(pc.map(Datum::from)),
            span_datum(span),
            Datum::alist(fields),
        ]));
        if self.pending.len() >= REMARKS_PER_CHUNK {
            self.flush_remarks();
        }
    }
}

fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write;
    bytes.iter().fold(String::new(), |mut out, byte| {
        let _ = write!(out, "{byte:02x}");
        out
    })
}

thread_local! {
    static COMPILE: Cell<Option<usize>> = const { Cell::new(None) };
    static NOTED: RefCell<HashSet<(Kind, u32, String)>> = RefCell::new(HashSet::new());
}

/// The compile in progress on this thread, so its remarks name it and a site noted twice
/// while it builds is noted once.
pub(crate) struct CompileScope;

pub(crate) fn compiling(id: usize) -> Option<CompileScope> {
    if !on() {
        return None;
    }
    COMPILE.with(|scope| scope.set(Some(id)));
    NOTED.with(|noted| noted.borrow_mut().clear());
    Some(CompileScope)
}

impl Drop for CompileScope {
    fn drop(&mut self) {
        COMPILE.with(|scope| scope.set(None));
    }
}

fn first_in_compile(kind: Kind, pc: u32, key: &str) -> bool {
    COMPILE.with(|scope| scope.get().is_none())
        || NOTED.with(|noted| noted.borrow_mut().insert((kind, pc, key.to_string())))
}

fn with_state(f: impl FnOnce(&mut State)) {
    if let Some(state) = state().as_mut() {
        f(state);
    }
}

pub(crate) fn tier_up<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    tier: Tier,
    heat: u32,
    threshold: u32,
    id: usize,
) {
    with_state(|state| {
        state.remark(
            ctx,
            Kind::TierUp,
            block,
            None,
            None,
            vec![
                ("tier", Datum::Sym(tier.name())),
                ("reason", Datum::Sym("threshold")),
                ("heat", Datum::from(heat)),
                ("threshold", Datum::from(threshold)),
                ("unit", Datum::int(id)),
            ],
        );
        state.feedback(ctx, block, "tier-up");
    });
}

impl State {
    fn feedback<'gc>(
        &mut self,
        ctx: MutationContext<'gc>,
        block: Gc<'gc, CodeBlock<'gc>>,
        when: &'static str,
    ) {
        let id = self.proc_id(ctx, block);
        let procs = &self.procs;
        let rows = describe::feedback(block, &|callee| {
            procs.get(&callee.entrypoint.as_usize()).copied()
        });
        let heat = describe::heat(block);
        let ms = self.ms();
        self.sink.put(
            "feedback",
            Some(id),
            vec![Datum::alist(vec![
                ("at", Datum::Sym(when)),
                ("ms", Datum::from(ms)),
                ("heat", Datum::from(heat)),
                ("sites", rows),
            ])],
            true,
        );
    }
}

pub(crate) fn not_compiled<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    tier: Tier,
    why: NotCompiled<'_>,
) {
    let (reason, mut fields) = why.parts();
    fields.insert(0, ("reason", Datum::Sym(reason)));
    fields.insert(0, ("tier", Datum::Sym(tier.name())));
    with_state(|state| state.remark(ctx, Kind::NotCompiled, block, None, Some(reason), fields));
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn inlined<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    pc: usize,
    callee: &str,
    size: usize,
    hits: u32,
    depth: u32,
    native: bool,
) {
    if !first_in_compile(Kind::Inlined, pc as u32, callee) {
        return;
    }
    with_state(|state| {
        state.remark(
            ctx,
            Kind::Inlined,
            block,
            Some(pc as u32),
            None,
            vec![
                ("callee", Datum::str(callee)),
                ("size", Datum::int(size)),
                ("hits", Datum::from(hits)),
                ("depth", Datum::from(depth)),
                ("native", Datum::from(native)),
            ],
        );
    });
}

/// A call site left a call. `reason` is the inliner's own classification and `why` its message.
pub(crate) fn not_inlined<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    pc: usize,
    callee: Option<&str>,
    reason: &'static str,
    why: &str,
) {
    if !first_in_compile(Kind::NotInlined, pc as u32, why) {
        return;
    }
    with_state(|state| {
        state.remark(
            ctx,
            Kind::NotInlined,
            block,
            Some(pc as u32),
            None,
            vec![
                ("reason", Datum::Sym(reason)),
                ("why", Datum::str(why)),
                ("callee", Datum::opt(callee.map(Datum::str))),
            ],
        );
    });
}

/// Tier 2 lowered the arithmetic at `pc` by what it observed.
pub(crate) fn speculate_arith<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    pc: usize,
    word: Option<u32>,
    plan: &'static str,
) {
    if !first_in_compile(Kind::Speculation, pc as u32, plan) {
        return;
    }
    let (lhs, rhs) = match word {
        Some(word) => {
            let (lhs, rhs, _) = describe::arith_observed(word);
            (lhs, rhs)
        }
        None => (Datum::List(vec![]), Datum::List(vec![])),
    };
    with_state(|state| {
        state.remark(
            ctx,
            Kind::Speculation,
            block,
            Some(pc as u32),
            None,
            vec![
                ("on", Datum::Sym("arith")),
                ("plan", Datum::Sym(plan)),
                ("lhs", lhs),
                ("rhs", rhs),
            ],
        );
    });
}

pub(crate) fn speculate_target<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    pc: usize,
    target: &str,
    hits: u32,
) {
    if !first_in_compile(Kind::Speculation, pc as u32, target) {
        return;
    }
    with_state(|state| {
        state.remark(
            ctx,
            Kind::Speculation,
            block,
            Some(pc as u32),
            None,
            vec![
                ("on", Datum::Sym("call-target")),
                ("target", Datum::str(target)),
                ("hits", Datum::from(hits)),
            ],
        );
    });
}

pub(crate) fn osr<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    pc: u32,
    reason: &'static str,
) {
    with_state(|state| {
        state.remark(
            ctx,
            Kind::Osr,
            block,
            Some(pc),
            Some(reason),
            vec![("reason", Datum::Sym(reason))],
        );
    });
}

/// An exit of Tier 2 code. `block` is the procedure of the unit and `innermost` the one whose
/// bytecode the guard guards (the same unless the guard is in inlined code).
#[allow(clippy::too_many_arguments)]
pub(crate) fn deopt<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    innermost: Gc<'gc, CodeBlock<'gc>>,
    unit: usize,
    point: &DeoptPoint,
    exits_at_pc: u32,
    speculation_blocked: bool,
    invalidated: bool,
) {
    let guard = point.guard.as_str();
    let outcome = if invalidated {
        "invalidated"
    } else if speculation_blocked {
        "respecialise"
    } else {
        "continue"
    };
    let mut fields = vec![
        ("failed-guard", Datum::Sym(guard)),
        ("reason", Datum::Sym(guard)),
        ("unit", Datum::int(unit)),
        ("exits", Datum::from(exits_at_pc)),
        ("outcome", Datum::Sym(outcome)),
    ];
    let site = point.inlined.map(|site| site.call_pc);
    if let Some(call_pc) = site {
        fields.push(("call-pc", Datum::from(call_pc)));
    }
    with_state(|state| {
        let root = state.proc_id(ctx, block);
        fields.push(("root", Datum::from(root)));
        let key = format!("{guard}/{root}/{}", site.unwrap_or(u32::MAX));
        state.remark(
            ctx,
            Kind::Deopt,
            innermost,
            Some(point.guard_pc),
            Some(&key),
            fields,
        );
    });
}

pub(crate) fn invalidated<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    unit: usize,
    why: Invalidation,
) {
    with_state(|state| {
        state.remark(
            ctx,
            Kind::Invalidated,
            block,
            None,
            None,
            vec![
                ("reason", Datum::Sym(why.name())),
                ("unit", Datum::int(unit)),
            ],
        );
    });
}

/// A collection paused the program for `pause_ms`.
pub(crate) fn gc_pause(pause_ms: u64) {
    with_state(|state| {
        let at = state.ms();
        state.gc.push((at, pause_ms));
        if state.gc.len() >= REMARKS_PER_CHUNK {
            state.flush_gc();
        }
    });
}

/// A unit was installed: its machine code as it is now, with `rows` mapping it to source.
/// `codes` are the procedures its rows and return sites name, by `AddrRow::code`.
pub(crate) fn installed<'gc>(
    ctx: MutationContext<'gc>,
    block: Gc<'gc, CodeBlock<'gc>>,
    unit: &CodeUnit,
    codes: &[Gc<'gc, CodeBlock<'gc>>],
    rows: &[AddrRow],
) {
    with_state(|state| {
        let proc = state.proc_id(ctx, block);
        let tier = unit.tier;
        let slot = match tier {
            Tier::Baseline => 0,
            _ => 1,
        };
        state.installs[slot] += 1;
        let code_ids: Vec<u32> = codes.iter().map(|code| state.proc_id(ctx, *code)).collect();
        let mut spans: Vec<Span> = Vec::new();
        let mut span_index: HashMap<Span, usize> = HashMap::new();
        let row_data: Vec<Datum> = rows
            .iter()
            .map(|row| {
                let span = row.span.as_ref().map(|span| {
                    *span_index.entry(span.clone()).or_insert_with(|| {
                        spans.push(span.clone());
                        spans.len() - 1
                    })
                });
                Datum::Vector(vec![
                    Datum::int(row.offset),
                    Datum::opt(code_ids.get(row.code as usize).copied().map(Datum::from)),
                    Datum::from(row.pc),
                    Datum::opt(span.map(Datum::int)),
                ])
            })
            .collect();
        // SAFETY: the unit owns the image, and executable memory stays readable while it lives.
        let bytes = unsafe {
            std::slice::from_raw_parts(unit.image.base().to_ptr::<u8>(), unit.image.code_size())
        }
        .to_vec();
        let data = unit
            .listing
            .data
            .iter()
            .map(|range| Datum::Pair(Box::new((Datum::int(range.offset), Datum::int(range.len)))))
            .collect();
        let returns = unit
            .opt
            .as_ref()
            .map(|opt| {
                opt.return_sites
                    .iter()
                    .map(|site| {
                        let mut row = vec![Datum::from(site.offset)];
                        row.extend(site.frames.iter().map(|frame| {
                            let owner = unit.opt.as_ref().map(|opt| &opt.code_slots);
                            let index = owner
                                .and_then(|slots| slots.iter().position(|&s| s == frame.code_slot));
                            Datum::Pair(Box::new((
                                Datum::opt(
                                    index
                                        .and_then(|index| code_ids.get(index).copied())
                                        .map(Datum::from),
                                ),
                                Datum::from(frame.pc),
                            )))
                        }));
                        Datum::List(row)
                    })
                    .collect()
            })
            .unwrap_or_default();
        let ms = state.ms();
        state.sink.put(
            "code",
            Some(proc),
            vec![Datum::alist(vec![
                ("unit", Datum::int(unit.id)),
                ("tier", Datum::Sym(tier.name())),
                ("ms", Datum::from(ms)),
                ("base", Datum::int(unit.image.base().as_usize())),
                ("entry", Datum::int(unit.entry.as_usize())),
                ("code-start", Datum::int(unit.listing.code_start)),
                ("slows-start", Datum::int(unit.listing.slows_start)),
                ("code-end", Datum::int(unit.listing.code_end)),
                ("bytes", Datum::Bytes(bytes)),
                ("data", Datum::List(data)),
                (
                    "codes",
                    Datum::List(code_ids.into_iter().map(Datum::from).collect()),
                ),
                (
                    "spans",
                    Datum::Vector(spans.iter().map(Span::datum).collect()),
                ),
                ("rows", Datum::List(row_data)),
                ("returns", Datum::List(returns)),
            ])],
            true,
        );
    });
}

/// Finishes the recording at exit, while the heap can still be read: heat and feedback of
/// the procedures that are alive, the totals, the profile, and the index.
pub(crate) fn finish<'gc>(ctx: MutationContext<'gc>) {
    if !on() {
        return;
    }
    let mut guard = state();
    let Some(state) = guard.as_mut() else {
        return;
    };
    let live: Vec<(u32, Gc<'gc, CodeBlock<'gc>>)> = BLOCKS
        .get()
        .map(|blocks| {
            blocks
                .fetch(ctx)
                .0
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .iter()
                .filter_map(|(id, weak)| weak.upgrade(ctx).map(|block| (*id, block)))
                .collect()
        })
        .unwrap_or_default();
    let mut procedures = Vec::new();
    for (id, block) in live {
        state.feedback(ctx, block, "exit");
        let unit_bytes = |image: Option<Gc<'gc, crate::runtime::objectmodel::CodeImage<'gc>>>| {
            image
                .and_then(CodeUnit::of_image)
                .map_or(0, |unit| unit.bytes)
        };
        procedures.push(Datum::alist(vec![
            ("proc", Datum::from(id)),
            ("heat", Datum::from(describe::heat(block))),
            (
                "baseline-bytes",
                Datum::int(unit_bytes(block.machine.get())),
            ),
            (
                "optimized-bytes",
                Datum::int(unit_bytes(
                    block.optimized.load(std::sync::atomic::Ordering::Acquire),
                )),
            ),
            (
                "state",
                Datum::str(format!("{:?}", block.opt_state()).to_lowercase()),
            ),
        ]));
    }
    close(state, procedures);
    drop(guard);
}

fn close(state: &mut State, procedures: Vec<Datum>) {
    if state.sink.closed {
        return;
    }
    state.flush_remarks();
    state.flush_gc();
    let mut totals: Vec<(Throttled, u64)> =
        state.counts.iter().map(|(k, v)| (k.clone(), *v)).collect();
    totals.sort();
    let decisions = totals
        .into_iter()
        .map(|((kind, proc, pc, reason), count)| {
            Datum::List(vec![
                Datum::Sym(kind.name()),
                Datum::from(proc),
                Datum::opt((pc != u32::MAX).then(|| Datum::from(pc))),
                Datum::str(reason),
                Datum::from(count),
            ])
        })
        .collect();
    let folded = crate::runtime::profile::folded();
    if !folded.is_empty() {
        let stacks = folded
            .into_iter()
            .map(|(stack, count)| Datum::Pair(Box::new((Datum::from(count), Datum::str(stack)))))
            .collect();
        state
            .sink
            .put("samples", None, vec![Datum::List(stacks)], true);
    }
    let ms = state.ms();
    let installs = state.installs;
    state.sink.put(
        "counts",
        None,
        vec![Datum::alist(vec![
            ("ms", Datum::from(ms)),
            ("baseline-installs", Datum::from(installs[0])),
            ("optimized-installs", Datum::from(installs[1])),
            ("bytes-written", Datum::from(state.sink.written)),
            ("procedures", Datum::List(procedures)),
            ("decisions", Datum::List(decisions)),
        ])],
        false,
    );
    let index = Datum::List(
        state
            .sink
            .index
            .iter()
            .map(|(kind, key, offset)| {
                Datum::List(vec![
                    Datum::Sym(kind),
                    Datum::opt(key.map(Datum::from)),
                    Datum::from(*offset),
                ])
            })
            .collect(),
    );
    let at = state.sink.written;
    state.sink.put("index", None, vec![index], false);
    let _ = state.sink.file.write_all(&at.to_be_bytes());
    let _ = state.sink.file.flush();
    state.sink.closed = true;
    ON.store(false, Relaxed);
}

extern "C" fn close_at_exit() {
    if let Some(state) = state().as_mut() {
        close(state, Vec::new());
    }
}
