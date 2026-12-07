
use std::sync::{
    Mutex, OnceLock,
    atomic::{AtomicBool, AtomicU64, Ordering::Relaxed},
};
use std::time::Instant;

#[derive(Clone, Copy)]
#[repr(usize)]
pub enum Phase {
    BlockMutators,
    FlushTlabs,
    RootsMutator,
    RootsOopStorage,
    RootsMigrate,
    RootsFinalizers,
    RootsThreads,
    RootsVirtualThreads,
    RootsGlobalRegistry,
    WeakRefs,
    Finalizers,
    Constraints,
    Resume,
    WeakObjects,
    WeakRoots,
}

const NAMES: [&str; 15] = [
    "block_mutators",
    "flush_tlabs",
    "roots_mutator(cpu)",
    "roots_oop_storage",
    "roots_migrate",
    "roots_finalizers",
    "roots_threads",
    "roots_vthreads",
    "roots_global_registry",
    "weak_refs",
    "finalizers",
    "constraints",
    "resume",
    "weak_objects_ms",
    "weak_roots_ms",
];

static NANOS: [AtomicU64; NAMES.len()] = [const { AtomicU64::new(0) }; NAMES.len()];

pub struct Timer(Phase, Instant);

impl Drop for Timer {
    fn drop(&mut self) {
        NANOS[self.0 as usize].fetch_add(self.1.elapsed().as_nanos() as u64, Relaxed);
    }
}

pub fn time(phase: Phase) -> Timer {
    Timer(phase, Instant::now())
}

#[derive(Clone, Debug)]
pub struct PauseRecord {
    pub number: u64,
    pub kind: String,
    pub total_ms: f64,
    pub time_to_yield_ms: f64,
    pub used_before: usize,
    pub used_after: usize,
    pub phases: Vec<(String, f64)>,
    pub detail: Vec<(&'static str, f64)>,
    pub note: String,
}

const HISTORY_CAP: usize = 200_000;
static HISTORY: OnceLock<Mutex<Vec<PauseRecord>>> = OnceLock::new();

fn history() -> &'static Mutex<Vec<PauseRecord>> {
    HISTORY.get_or_init(|| Mutex::new(Vec::new()))
}

pub fn push_record(record: PauseRecord) {
    let mut h = history().lock().unwrap();
    if h.len() < HISTORY_CAP {
        h.push(record);
    }
}

pub fn history_snapshot(reset: bool) -> Vec<PauseRecord> {
    let mut h = history().lock().unwrap();
    if reset { std::mem::take(&mut *h) } else { h.clone() }
}

static WEAK_COUNT: AtomicU64 = AtomicU64::new(0);

static WEAK_NOTE: Mutex<String> = Mutex::new(String::new());

pub fn note_weak_holders(holders: impl Iterator<Item = crate::heap::object::GcObject>) {
    let mut counts: std::collections::HashMap<u32, u64> = std::collections::HashMap::new();
    let mut total = 0u64;
    for obj in holders {
        *counts.entry(obj.class_id().bits()).or_default() += 1;
        total += 1;
    }
    WEAK_COUNT.store(total, Relaxed);
    let mut v: Vec<_> = counts.into_iter().collect();
    v.sort_by_key(|e| std::cmp::Reverse(e.1));
    let note = v
        .iter()
        .take(3)
        .map(|(c, n)| {
            let name = crate::heap::object::ClassId::new(*c)
                .and_then(crate::runtime::objectmodel::class::primitive_layout_hooks_for_class_id)
                .map_or_else(|| format!("class{c}"), |h| h.type_name().to_string());
            format!("{name}x{n}")
        })
        .collect::<Vec<_>>()
        .join(",");
    *WEAK_NOTE.lock().unwrap() = note;
}

pub fn take_weak_note() -> String {
    std::mem::take(&mut *WEAK_NOTE.lock().unwrap())
}

pub fn take_detail() -> Vec<(&'static str, f64)> {
    let weak = WEAK_COUNT.swap(0, Relaxed);
    let head = (weak != 0).then_some(("weak_objects", weak as f64));
    head.into_iter().chain(NAMES
        .iter()
        .enumerate()
        .filter_map(|(i, name)| {
            let ns = NANOS[i].swap(0, Relaxed);
            (ns != 0).then_some((*name, ns as f64 / 1e6))
        }))
        .collect()
}

impl PauseRecord {
    pub fn format(&self) -> String {
        use std::fmt::Write;
        let mut s = format!(
            "GC pause #{} kind={} total={:.2}ms ttsp={:.2}ms used={}MiB->{}MiB stages[",
            self.number,
            self.kind,
            self.total_ms,
            self.time_to_yield_ms,
            self.used_before >> 20,
            self.used_after >> 20
        );
        for (i, (n, ms)) in self.phases.iter().enumerate() {
            if n == "time_to_yield" {
                continue;
            }
            let _ = write!(s, "{}{}={:.2}", if i > 1 { " " } else { "" }, n, ms);
        }
        s.push_str("] vm[");
        for (i, (n, ms)) in self.detail.iter().enumerate() {
            let _ = write!(s, "{}{}={:.2}", if i > 0 { " " } else { "" }, n, ms);
        }
        s.push(']');
        if !self.note.is_empty() {
            let _ = write!(s, " weak_holders[{}]", self.note);
        }
        s
    }
}


const CENSUS_CLASSES: usize = 1 << 16;
static CENSUS_ON: AtomicBool = AtomicBool::new(false);
static CENSUS: OnceLock<Box<[AtomicU64]>> = OnceLock::new();

fn census_table() -> &'static [AtomicU64] {
    CENSUS.get_or_init(|| {
        (0..CENSUS_CLASSES * 2)
            .map(|_| AtomicU64::new(0))
            .collect::<Vec<_>>()
            .into_boxed_slice()
    })
}

#[inline(always)]
pub fn census_active() -> bool {
    CENSUS_ON.load(Relaxed)
}

#[inline(never)]
pub fn census_count(object: crate::heap::object::GcObject) {
    let class = (object.class_id().bits() as usize).min(CENSUS_CLASSES - 1);
    let bytes = object_bytes(object);
    let t = census_table();
    t[class * 2].fetch_add(1, Relaxed);
    t[class * 2 + 1].fetch_add(bytes as u64, Relaxed);
}

fn object_bytes(object: crate::heap::object::GcObject) -> usize {
    use mmtk::vm::ObjectModel;
    <crate::heap::mm::MemoryManager as mmtk::vm::VMBinding>::VMObjectModel::get_current_size(
        object.to_object_reference().unwrap(),
    )
}

pub fn census_begin() {
    for a in census_table() {
        a.store(0, Relaxed);
    }
    CENSUS_ON.store(true, Relaxed);
}

pub fn census_end() -> Vec<(u32, u64, u64)> {
    CENSUS_ON.store(false, Relaxed);
    let t = census_table();
    let mut out = Vec::new();
    for class in 0..CENSUS_CLASSES {
        let n = t[class * 2].load(Relaxed);
        if n != 0 {
            out.push((class as u32, n, t[class * 2 + 1].load(Relaxed)));
        }
    }
    out.sort_by_key(|e| std::cmp::Reverse(e.2));
    out
}
