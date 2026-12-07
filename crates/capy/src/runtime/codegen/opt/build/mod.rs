//! Bytecode to SSA.

mod arith;
mod bits;
pub(crate) mod calls;
mod generics;
pub(crate) mod inline;
mod instance;
pub mod liveness;
mod object;
pub mod profile;
mod records;
mod scheme_records;
mod text;

use crate::runtime::codegen::opt::{HashMap, HashSet};
use crate::runtime::interp::profile::ValueShape;
use cranelift_entity::{EntityList, EntityRef};
use std::mem::{offset_of, size_of};

use crate::bytecode::def::{
    Instruction, MV_ERROR, OpGetSlot, OpPutSlot, switch_table_is_dense, switch_table_len,
};
use crate::heap::Gc;
use crate::runtime::MutationContext;
use crate::runtime::codegen::import::Section;
use crate::runtime::codegen::jit::config::opt;
use crate::runtime::codegen::opt::ir::frame_state::{
    CallSite, FrameState, FrameStateData, ReturnedValues,
};
use crate::runtime::codegen::opt::ir::func::{
    Block, BranchHint, CaseClause, Func, OsrEntry, RestInfo, Value, ValueDef, reverse_postorder,
};
use crate::runtime::codegen::opt::ir::inst::{
    Cmp, Constant, Edge, EffectFlags, Effects, Helper, Inst, MemoryRegion, Op, PrimRef, Repr,
    ReturnValues, SwitchDensity, Terminator,
};
use crate::runtime::codegen::opt::ir::types::{ClassRef, CodeRef, CodeSource, Type};
use crate::runtime::codegen::opt::ir::verify::verify;
use crate::runtime::objectmodel::{CodeBlock, CodeBuffer, EnvRecord, Value as SchemeValue};
use crate::runtime::prims::calls::PRIM_ARITY;
use crate::runtime::prims::def::Primitive;
use crate::utils::flags;
use liveness::Liveness;

/// The arguments of the `apply` site being lowered, which the registers do not
/// hold: reading register `start + i` gives `values[i]`.
struct ApplySite {
    start: u32,
    values: Vec<Value>,
    /// A call of the procedure `apply`, not of the site's callee.
    opaque: bool,
}

/// An argument of an inlined method body the call site knows.
#[derive(Clone, Copy)]
enum KnownArg<'gc> {
    Const(SchemeValue<'gc>),
    Class(u32),
}

type Regs = Vec<Option<Value>>;

/// Lowers `code_block`'s bytecode to SSA. `late` names call sites whose callee an
/// optimized earlier build found, to inline as if their profile named it.
pub fn build<'gc>(
    mutation: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    root_closure: Option<Gc<'gc, crate::runtime::objectmodel::proc::Closure<'gc>>>,
    late: std::rc::Rc<inline::LateTargets<'gc>>,
) -> Result<Func<'gc>, String> {
    let buffer = code_block.buffer;
    // Blocked pcs, where speculation failed too often, stay on baseline.
    let blocked = |pc: usize| code_block.speculation_blocked(pc as u32);
    let config = opt();
    let root_value = SchemeValue::from(code_block);
    // The requesting closure's free variables, when it instantiates this block.
    let free_cells: Vec<SchemeValue<'gc>> = match root_closure {
        Some(closure)
            if SchemeValue::from(crate::runtime::objectmodel::proc::Closure::code_block(
                closure,
            )) == root_value
                && code_block
                    .watch_invalidations
                    .load(std::sync::atomic::Ordering::Relaxed)
                    == 0 =>
        {
            (0..closure.nfree)
                .map(|index| crate::runtime::objectmodel::proc::Closure::free_get(closure, index))
                .collect()
        }
        _ => Vec::new(),
    };
    let label = crate::runtime::objectmodel::proc::procedure_label(code_block);
    let inline = || {
        let mut cx = inline::InlineCx::root(true, true, root_value);
        cx.hints = late.clone();
        cx
    };

    let mut func = Builder::new(
        mutation,
        code_block.frame_size,
        &buffer,
        &blocked,
        true,
        true,
        true,
        true,
        inline(),
        true,
        &free_cells,
        &label,
        None,
    )?
    .run()?;
    prune_checks(&mut func);
    if config.lazy_deopt {
        drop_lazy_checks(&mut func);
    }
    func.spec_blocked = code_block.blocked_pcs().into_iter().collect();

    if config.dump.iter().any(|stage| stage == "build") {
        dump(&func, &label);
    }
    verify(&func)
        .map_err(|errors| format!("builder produced invalid IR: {}", errors.join("; ")))?;

    Ok(func)
}

fn prune_checks(func: &mut Func) {
    let no_deps =
        func.deps.is_empty() && func.class_deps.is_empty() && func.generic_deps.is_empty();
    let osr_checks = std::mem::take(&mut func.osr_checks);
    let cell_checks = std::mem::take(&mut func.cell_checks);
    let mut dead = HashSet::default();
    for data in func.blocks.values() {
        for &inst in &data.insts {
            if func.insts[inst].op != Op::CheckNotInvalid || osr_checks.contains(&inst) {
                continue;
            }
            let needed = !no_deps
                && cell_checks
                    .get(&inst)
                    .is_none_or(|cell| func.deps.iter().any(|dep| dep.variable == *cell));
            if !needed {
                dead.insert(inst);
            }
        }
    }
    if dead.is_empty() {
        return;
    }
    for block in func.blocks.keys().collect::<Vec<_>>() {
        func.blocks[block].insts.retain(|inst| !dead.contains(inst));
    }
    // A frame no instruction names would still keep its registers from being scalar
    // replaced.
    for inst in dead {
        if let Some(frame) = func.insts[inst].frame {
            func.frames[frame].registers.clear();
        }
    }
}

/// An instruction's effect on unit invalidation, for [`drop_lazy_checks`].
#[derive(Clone, Copy, PartialEq, Eq)]
enum FirePoint {
    No,
    /// May invalidate the unit and leaves lazily if it did (shadowed return point,
    /// yieldpoint slow path, variable-write helper).
    Lazy,
    Eager,
}

fn fire_point(func: &Func, inst: Inst) -> FirePoint {
    use crate::runtime::codegen::opt::ir::frame_state::ReturnedValues;
    let data = &func.insts[inst];
    let variable_set = matches!(data.op, Op::CallHelper(helper)
        if helper == Helper::VariableSet.helper_ref());
    if !variable_set && may_collect(data.op) && func.depends_on_records() {
        return FirePoint::Eager;
    }
    match data.op {
        Op::CallKnown(..) | Op::CallGeneric(_) => {
            let returns_here = data.frame.is_some_and(|frame| {
                matches!(
                    func.frames[frame].returned,
                    Some(ReturnedValues { count: None, .. })
                )
            });
            if returns_here {
                FirePoint::Lazy
            } else {
                FirePoint::Eager
            }
        }
        Op::Safepoint => FirePoint::Lazy,
        Op::CallHelper(helper) if helper == Helper::VariableSet.helper_ref() => FirePoint::Lazy,
        Op::CallPrim { prim, .. }
            if Primitive::from_id(prim.index() as u16) == Some(Primitive::VariableSet) =>
        {
            FirePoint::Eager
        }
        _ => FirePoint::No,
    }
}

fn may_collect(op: Op) -> bool {
    matches!(op, Op::CallHelper(_) | Op::CallPrim { .. })
        || op.effects().flags.contains(EffectFlags::ALLOCATES) && !op.is_call()
}

/// Removes `CheckNotInvalid` guards that lazy deopt makes redundant. A check
/// stays if anything since the previous one may invalidate without leaving by
/// itself. OSR entry checks stay: they guard the transfer.
fn drop_lazy_checks(func: &mut Func) {
    if !func.may_invalidate() {
        return;
    }
    let mut preds: cranelift_entity::SecondaryMap<Block, Vec<Block>> =
        cranelift_entity::SecondaryMap::new();
    for (block, data) in func.blocks.iter() {
        if let Some(term) = &data.term {
            for edge in term.edges() {
                if !preds[edge.block].contains(&block) {
                    preds[edge.block].push(block);
                }
            }
        }
    }
    let mut position: HashMap<Inst, (Block, usize)> = HashMap::default();
    for (block, data) in func.blocks.iter() {
        for (index, &inst) in data.insts.iter().enumerate() {
            position.insert(inst, (block, index));
        }
    }
    /// Blocks a single check's walk visits before it keeps the check.
    const WALK_LIMIT: usize = 256;
    let checks: Vec<Inst> = position
        .keys()
        .copied()
        .filter(|&inst| {
            func.insts[inst].op == Op::CheckNotInvalid && !func.osr_checks.contains(&inst)
        })
        .collect();
    let mut dead = HashSet::default();
    for check in checks {
        let (block, index) = position[&check];
        let mut covered = true;
        let mut seen: HashSet<Block> = HashSet::default();
        let mut work: Vec<(Block, usize)> = vec![(block, index)];
        let mut visited = 0;
        'walk: while let Some((block, end)) = work.pop() {
            visited += 1;
            if visited > WALK_LIMIT {
                covered = false;
                break;
            }
            for &inst in func.blocks[block].insts[..end].iter().rev() {
                if func.insts[inst].op == Op::CheckNotInvalid {
                    continue 'walk;
                }
                if fire_point(func, inst) == FirePoint::Eager {
                    covered = false;
                    break 'walk;
                }
            }
            for &pred in &preds[block] {
                if seen.insert(pred) {
                    work.push((pred, func.blocks[pred].insts.len()));
                }
            }
        }
        if covered {
            dead.insert(check);
        }
    }
    if dead.is_empty() {
        return;
    }
    for block in func.blocks.keys().collect::<Vec<_>>() {
        func.blocks[block].insts.retain(|inst| !dead.contains(inst));
    }
    for inst in dead {
        if let Some(frame) = func.insts[inst].frame {
            func.frames[frame].registers.clear();
        }
    }
}

fn dump(func: &Func, label: &str) {
    let text = func.to_string();
    let Some(dir) = flags::jit_dump_dir() else {
        crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
        log::info!(target: crate::heap::logging::DUMP_LOG_TARGET, "{label}\n{text}");
        return;
    };
    let name = format!(
        "opt-build-{:04}-{}.ir",
        super::next_dump_id(),
        super::file_safe(label)
    );
    let written =
        std::fs::create_dir_all(dir).and_then(|()| std::fs::write(dir.join(&name), &text));
    if let Err(err) = written {
        crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
        log::warn!(
            target: crate::heap::logging::DUMP_LOG_TARGET,
            "cannot write IR dump to {}: {err}",
            dir.display()
        );
    }
}

fn root() -> CodeRef {
    CodeRef::new(0)
}

fn bytecode_returns_one_value(code: &[u8]) -> bool {
    let mut pc = 0;
    while pc < code.len() {
        let Some((ins, _, len)) = Instruction::decode_slice(code, pc) else {
            return false;
        };
        pc += len;
        match ins {
            Instruction::OpReturnValues(op) if op.count.0 != 1 => return false,
            Instruction::OpTailCall(_) | Instruction::OpTailApply(_) => return false,
            _ => {}
        }
    }
    true
}

fn env_slot_word(index: u32) -> u32 {
    (offset_of!(EnvRecord<'static>, slots) / size_of::<usize>()) as u32 + index
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Fire<'gc> {
    No,
    Any,
    /// This variable's dependency only; the check stays if the unit has it.
    Cell(SchemeValue<'gc>),
}

impl<'gc> Fire<'gc> {
    fn join(self, other: Fire<'gc>) -> Fire<'gc> {
        match (self, other) {
            (Fire::No, other) | (other, Fire::No) => other,
            (Fire::Cell(a), Fire::Cell(b)) if a == b => Fire::Cell(a),
            _ => Fire::Any,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Arith {
    Add,
    Sub,
    Mul,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Flow {
    Next,
    Terminated,
}

/// State a call followed by `return_point_forward` leaves for later return points.
#[derive(Clone, Copy)]
struct PendingMv {
    mv_pc: usize,
    base: u32,
    result: Value,
    /// Whether one value continues in Tier 2, which needs an entry taking exactly one.
    continues: bool,
}

#[derive(Clone, Copy)]
enum ResultSite {
    /// A plain call: the result goes to `dst`; `base` is where a deopt on return
    /// puts the callee's values.
    Normal { dst: u32, base: u32 },
    /// With `return_point_forward`: the result lands in `r[base + 2]`.
    Forward {
        first_value: u32,
        mv_pc: usize,
        base: u32,
        continues: bool,
    },
    Taken {
        first_value: u32,
        mv_pc: usize,
        base: u32,
        values: ReturnValues,
        wants_list: bool,
    },
}

#[derive(Clone, Copy, Debug)]
struct CaseRow {
    min: u32,
    max: u32,
    target: usize,
    /// The clause's frame size (the max is the block's `frame_size`).
    frame: u32,
    /// A variadic clause's `(count register, rest-area base)`.
    rest: Option<(u32, u32)>,
}

fn case_rows(buffer: &CodeBuffer<'_>) -> Option<Vec<CaseRow>> {
    let code = buffer.code();
    let (Instruction::OpEnterCase(op), _, _) = Instruction::decode_slice(code, 0)? else {
        return None;
    };
    let pool = buffer.pool();
    let table = op.table.0 as usize;
    let count = *pool.get(table)? as usize;
    let mut rows = Vec::with_capacity(count);
    for row in 0..count {
        let at = table + 1 + row * 6;
        let min = *pool.get(at)?;
        let max = *pool.get(at + 1)?;
        let disp = *pool.get(at + 2)? as i32;
        let frame = *pool.get(at + 3)?;
        let rest_base = *pool.get(at + 4)?;
        let rest_cnt = *pool.get(at + 5)?;
        let target = usize::try_from(disp as i64).ok()?;
        let rest =
            (rest_base != crate::bytecode::def::CASE_NO_REST).then_some((rest_cnt, rest_base));
        rows.push(CaseRow {
            min,
            max,
            target,
            frame,
            rest,
        });
    }
    Some(rows)
}

/// Whether `argc` arguments may jump straight to `code_block`'s compiled entry:
/// matching fixed arity, rest args with enough, or a first-matching fixed clause.
fn direct_arity_matches(code_block: &CodeBlock<'_>, argc: u32) -> bool {
    if !code_block.arity.is_multi() {
        if !code_block.arity.is_variadic() {
            return code_block.arity.fixed_arity() == argc as usize;
        }
        let code = code_block.buffer.code();
        let Some((Instruction::OpEnterRest(op), _, _)) = Instruction::decode_slice(code, 0) else {
            return false;
        };
        return argc as usize >= op.required.0 as usize;
    }
    let code = code_block.buffer.code();
    let Some((Instruction::OpEnterCase(op), _, _)) = Instruction::decode_slice(code, 0) else {
        return false;
    };
    let pool = code_block.buffer.pool();
    let table = op.table.0 as usize;
    let Some(&count) = pool.get(table) else {
        return false;
    };
    for row in 0..count as usize {
        let at = table + 1 + row * 6;
        let (Some(&min), Some(&max)) = (pool.get(at), pool.get(at + 1)) else {
            return false;
        };
        if argc >= min && argc <= max {
            // The first matching row is the one the dispatch takes.
            return min == max;
        }
    }
    false
}

struct Builder<'s, 'gc> {
    ctx: MutationContext<'gc>,
    /// Variable cell names of the root registry for the JIT log, filled lazily.
    var_names: Option<std::collections::HashMap<u64, String>>,
    /// The variable cell each folded constant was read from, so a log line
    /// about a call through it can name the global.
    folded_from: HashMap<Value, SchemeValue<'gc>>,
    buffer: &'s CodeBuffer<'gc>,
    code: &'s [u8],
    live: Liveness,
    func: Func<'gc>,
    is_case: bool,
    /// The block the build enters: 0, or the start of the selected `case-lambda` clause.
    entry_block: usize,
    case_rows: Vec<CaseRow>,
    /// Per clause: code range `[start, end)` and rest info (shared pseudo register).
    case_ranges: Vec<(usize, usize, Option<RestInfo>)>,
    ir_block: Vec<Option<Block>>,
    /// Each block's parameter registers; `None` inherits its single predecessor's.
    param_regs: Vec<Option<Vec<u32>>>,
    single_pred: Vec<usize>,
    out_states: Vec<Option<Regs>>,
    /// The argument count of the entry, which a self tail call must match.
    argc: Option<u32>,
    /// The return point the last call expects, which must lower next.
    pending_return: Option<usize>,
    rest: Option<RestInfo>,
    /// The shared pseudo register of a `case-lambda`'s variadic clauses.
    rest_reg: Option<u32>,
    /// The multiple-value entry of the last call, when it is followed by a
    /// `return_point_forward`.
    pending_mv: Option<PendingMv>,
    /// The entry and count of a call whose `ReturnValues::Take` return left
    /// its values in `r[base + 2..]`, for the `return_point_values` there.
    mv_taken: Option<(usize, u32)>,
    /// What a `ReturnValues::TakeRest` call read out of the callee frame, for
    /// the `return_point_values_rest` entry that follows: the extra count,
    /// and the list of the extras when the entry's `values_rest` wants one.
    mv_rest: Option<(Value, Option<Value>)>,
    /// Whether each code block this build called directly returns exactly one
    /// value on every path (see [`returns_one_value`]).
    single_valued: HashMap<CodeRef, bool>,
    /// The list of the extras, between the rest entry and its `values_rest`.
    rest_list: Option<Value>,
    /// A `CheckNotInvalid` owed to the instructions that last returned
    /// `Flow::Next` but could not emit it yet, because a frame resuming there
    /// would miss the extras that only the `values-rest` after it stores.
    check_owed: Fire<'gc>,
    /// Whether the unit has to allow for record migration, read once so that
    /// its dependencies and its checks agree.
    record_tracking: bool,
    /// Blocks only a multiple-value return reaches, or the forward of a call that
    /// deopts on a blocked entry; not part of the IR.
    mv_only: HashSet<usize>,
    cur: Block,
    state: Regs,
    pc: usize,
    /// The pc and registers before a tail call's moves wrote register 1, while the
    /// rest are lowered. See [`Self::frame`].
    tail_setup: Option<(usize, Regs)>,
    apply: Option<ApplySite>,
    blocked: &'s dyn Fn(usize) -> bool,
    /// Whether `variable-ref` of a constant variable folds its value.
    fold: bool,
    check_invalid: bool,
    /// Check only after operations that can fire a dependency's watchpoint
    /// (the `fold_guards` policy).
    fold_guards: bool,
    /// Whether a write to a known variable needs a guard only if the unit depends on
    /// it. False in callee builds, which cannot see the caller's dependencies.
    track_cells: bool,
    /// The inlining this build is part of.
    inline: inline::InlineCx<'gc>,
    /// Whether the function may be entered in the middle of a loop. A
    /// callee spliced into another function may not.
    osr: bool,
    /// Root closure's free variables at build time, empty if unknown or a callee
    /// build. See `fold_free_variable`.
    free_cells: &'s [SchemeValue<'gc>],
    /// The entry closure's SSA value; a `load.free` folds only through this value.
    entry_closure: Option<Value>,
    /// `name at file:line:col` of this build's procedure, for log lines.
    label: &'s str,
    /// Predecessors per liveness block, for forwarding uniform join parameters.
    preds: Vec<Vec<usize>>,
    /// Free variables of a callee build's one known closure, so `free-ref` through
    /// the entry closure is a constant. See [`Self::known_free_ref`].
    known_free: Vec<SchemeValue<'gc>>,
    /// The call site of the generic being lowered, where its method bodies may inline.
    generic_site: Option<generics::GenericSite>,
    /// Stubs of `get_slot` sites with a custom slot protocol, with the class id each saw.
    protocol_stubs: Vec<(usize, u32)>,
    /// The method body `try_inline` splices in place of the profiled callee, and its arguments.
    inline_body: Option<(SchemeValue<'gc>, Vec<Value>)>,
    /// The argument count of the call an inlined body is built for.
    known_argc: Option<u32>,
    /// The cursor an inlined body is entered with, and the dependency that keeps it current.
    known_lead: Option<(
        SchemeValue<'gc>,
        crate::runtime::codegen::opt::ir::func::GenericDep<'gc>,
    )>,
    /// What the site knows of an inlined body's arguments after the lead.
    known_args: Vec<Option<KnownArg<'gc>>>,
    /// Parameter values of an inlined body that are known instances of a class id.
    known_classes: Vec<(Value, u32)>,
    /// The values an inlined body returned to a site that takes values.
    inlined_parts: Vec<Value>,
    /// Frame to deopt with in place of a branch or `eq?` that may belong to an
    /// inline record test (see `scheme_records.rs`).
    cond_frames: HashMap<Value, FrameState>,
    /// Blocks that call an error or slow-path procedure, or call something
    /// whose single result is dead. Paths into them are cold.
    cold_blocks: HashSet<Block>,
    cold_edges: HashSet<(Block, Block)>,
    /// Loop header parameters and the value each always equals, when an OSR
    /// entry keeps the parameter in the IR (see [`Self::resolved`]).
    aliases: HashMap<Value, Value>,
    /// The return point of a call to a procedure that never returns (see
    /// [`Builder::note_cold_call`]), lowered next.
    noreturn_at: Option<usize>,
}

/// Executions of a conditional jump before its profile gives the branch a probability.
const MIN_BRANCH_SAMPLES: u64 = 16;

/// Executions before an arm that never ran is cold.
const MIN_COLD_ARM_SAMPLES: u64 = 64;

/// The most extra arguments a scalar-mode variadic procedure takes by value.
const MAX_REST_SCALARS: u32 = 3;

/// `Some(n)` when the body reads extras only by constant index below `n`, never
/// builds the rest list, and the first `n` extras sit below the spill slots, so
/// the entry can still read them after storing parameters.
fn scalar_rest(code: &[u8], frame_size: usize, required: u32, cnt: u32) -> Option<u32> {
    let mut count = 0u32;
    let mut pc = 0;
    while let Some((ins, _, len)) = Instruction::decode_slice(code, pc) {
        match ins {
            Instruction::OpRestList(op) if op.cnt.0 == cnt => return None,
            Instruction::OpRestRef(op) if op.cnt.0 == cnt => count = count.max(op.index.0 + 1),
            _ => {}
        }
        pc += len;
    }
    if count == 0 || count > MAX_REST_SCALARS {
        return None;
    }
    let first = 2 + required as usize;
    let window = first..first + count as usize;
    if window.end > frame_size {
        return None;
    }
    Some(count)
}

impl<'s, 'gc> Builder<'s, 'gc> {
    fn new(
        ctx: MutationContext<'gc>,
        frame_size: u32,
        buffer: &'s CodeBuffer<'gc>,
        blocked: &'s dyn Fn(usize) -> bool,
        fold: bool,
        check_invalid: bool,
        fold_guards: bool,
        track_cells: bool,
        inline: inline::InlineCx<'gc>,
        osr: bool,
        free_cells: &'s [SchemeValue<'gc>],
        label: &'s str,
        clause: Option<usize>,
    ) -> Result<Self, String> {
        let frame_size = frame_size as usize;
        if frame_size < 2 {
            return Err(format!(
                "frame of {frame_size} slots has no closure register"
            ));
        }
        let code = buffer.code();
        let live = Liveness::compute(code, buffer.pool(), frame_size)?;
        let nblocks = live.blocks().len();

        let case_rows = case_rows(buffer);
        let is_case = case_rows.is_some();
        let case_rows = case_rows.unwrap_or_default();
        // All variadic clauses share one pseudo register past the frame.
        let rest_reg = (is_case && case_rows.iter().any(|row| row.rest.is_some()))
            .then_some(frame_size as u32);
        let rest = if is_case {
            None
        } else {
            match Instruction::decode_slice(code, 0) {
                Some((Instruction::OpEnterRest(op), _, _)) => {
                    if op.cnt.0 as usize >= frame_size || op.base.0 as usize >= frame_size {
                        return Err("enter_rest names a register outside the frame".to_string());
                    }
                    Some(RestInfo {
                        required: op.required.0,
                        cnt: op.cnt.0,
                        base: op.base.0,
                        reg: frame_size as u32,
                        scalars: scalar_rest(code, frame_size, op.required.0, op.cnt.0),
                    })
                }
                _ => None,
            }
        };
        // Clause code is concatenated in table order.
        let mut case_ranges = Vec::with_capacity(case_rows.len());
        for (index, row) in case_rows.iter().enumerate() {
            let end = case_rows
                .get(index + 1)
                .map_or(code.len(), |next| next.target);
            if end <= row.target {
                return Err("case-lambda clause targets are not in source order".to_string());
            }
            let rest = row.rest.map(|(cnt, base)| RestInfo {
                required: row.min,
                cnt,
                base,
                reg: rest_reg.unwrap_or(frame_size as u32),
                scalars: None,
            });
            case_ranges.push((row.target, end, rest));
        }
        let clause_at = |pc: usize| {
            case_ranges
                .iter()
                .position(|(start, end, _)| pc >= *start && pc < *end)
        };
        let mut mv_only = HashSet::default();
        for block in live.blocks().iter() {
            if let Some((Instruction::OpReturnPointForward(_), _, len)) =
                Instruction::decode_slice(code, block.start)
            {
                let entry = block.start + len;
                let call = live
                    .blocks()
                    .iter()
                    .find(|prev| prev.end == block.start)
                    .and_then(|prev| {
                        let mut pc = prev.start;
                        let mut last = None;
                        while pc < prev.end {
                            last = Some(pc);
                            pc += Instruction::decode_slice(code, pc)?.2;
                        }
                        last
                    });
                // A blocked entry's call deopts first, so neither forward nor entry is reached.
                if (blocked(entry) || call.is_some_and(&blocked))
                    && let Some(index) = live.block_at(block.start)
                {
                    mv_only.insert(index);
                }
            }
        }
        let entry_block = match clause {
            Some(index) => {
                let target = case_rows
                    .get(index)
                    .ok_or("the case-lambda has no such clause")?
                    .target;
                live.block_at(target)
                    .ok_or("a case-lambda clause starts no block")?
            }
            None => 0,
        };
        let order = lowering_order(&live, &mv_only, entry_block);
        let mut reachable = vec![false; nblocks];
        for &block in &order {
            reachable[block] = true;
        }
        let mut preds = vec![Vec::new(); nblocks];
        for &block in &order {
            for &succ in &live.blocks()[block].successors {
                if !mv_only.contains(&succ) {
                    preds[succ].push(block);
                }
            }
        }

        let mut func = Func::new();
        func.label = label.to_string();
        let mut ir_block = vec![None; nblocks];
        let mut param_regs = vec![None; nblocks];
        let mut single_pred = vec![0; nblocks];
        for block in 0..nblocks {
            if !reachable[block] {
                continue;
            }
            // A case-lambda's block 0 is the dispatch, built from the clause table.
            if is_case && block == 0 {
                continue;
            }
            let start = live.blocks()[block].start;
            let clause = if is_case { clause_at(start) } else { None };
            let clause_rest = clause.and_then(|index| case_ranges[index].2);
            let body_rest = if is_case { clause_rest } else { rest };
            let clause_entry = clause.is_some_and(|index| start == case_ranges[index].0);
            // The entry and clause entries have synthetic predecessors, so take parameters.
            let joins = clause_entry || block == 0 || preds[block].len() > 1;
            let ir = func.new_block();
            ir_block[block] = Some(ir);
            if joins {
                let mut regs: Vec<u32> = live
                    .live_in(block)
                    .iter()
                    .map(|r| r as u32)
                    .filter(|&r| body_rest.is_none_or(|rest| r < rest.base))
                    .collect();
                if !regs.contains(&1) {
                    regs.push(1);
                }
                if let Some(rest) = body_rest {
                    // The entry glue defines the count and rest vector.
                    if block == 0 && !regs.contains(&rest.cnt) {
                        regs.push(rest.cnt);
                    }
                    regs.extend(rest.reg..rest.reg + rest.width());
                }
                regs.sort_unstable();
                for _ in &regs {
                    func.append_param(ir, Type::Any);
                }
                param_regs[block] = Some(regs);
            } else {
                single_pred[block] = preds[block][0];
            }
        }

        let entry = func.entry;
        if is_case && clause.is_none() {
            let mut union: Vec<u32> = Vec::new();
            for (index, (start, _, rest)) in case_ranges.iter().enumerate() {
                let block = live
                    .block_at(*start)
                    .ok_or_else(|| format!("case-lambda clause {index} starts no block"))?;
                let regs = param_regs[block]
                    .as_ref()
                    .ok_or("a case-lambda clause entry takes no parameters")?;
                for &reg in regs {
                    if Some(reg) != rest.map(|rest| rest.reg) && !union.contains(&reg) {
                        union.push(reg);
                    }
                }
                let _ = rest;
            }
            union.sort_unstable();
            func.entry_regs = union;
            if let Some(rest_reg) = rest_reg {
                func.entry_regs.push(rest_reg);
            }
            for _ in 0..func.entry_regs.len() {
                func.append_param(entry, Type::Any);
            }
            let selector = func.append_param(entry, Type::Int32);
            func.entry_selector = Some(selector);
            func.rest_reg = rest_reg;

            let entry_regs = func.entry_regs.clone();
            let entry_params = func.params(entry).to_vec();
            let value_of = |reg: u32| {
                let index = entry_regs
                    .iter()
                    .position(|&r| r == reg)
                    .expect("a clause register is an entry parameter");
                entry_params[index]
            };
            let mut cases = Vec::with_capacity(case_ranges.len());
            let mut default = None;
            for (index, (start, end, clause_rest)) in case_ranges.iter().enumerate() {
                let block = live
                    .block_at(*start)
                    .ok_or_else(|| format!("case-lambda clause {index} starts no block"))?;
                let ir = ir_block[block]
                    .ok_or_else(|| format!("case-lambda clause {index} is unreachable"))?;
                let mut params = param_regs[block].clone().unwrap_or_default();
                let rest_reg = clause_rest.map(|rest| rest.reg);
                if rest_reg.is_some() {
                    params.retain(|&reg| Some(reg) != rest_reg);
                }
                let mut args: Vec<Value> = params.iter().map(|&reg| value_of(reg)).collect();
                if let Some(rest_reg) = rest_reg {
                    args.push(value_of(rest_reg));
                }
                func.case_clauses.push(CaseClause {
                    selector: index as u32,
                    min: case_rows[index].min,
                    max: case_rows[index].max,
                    start: *start as u32,
                    end: *end as u32,
                    block: ir,
                    regs: params,
                    rest: *clause_rest,
                });
                let edge = func.edge(ir, &args);
                if default.is_none() {
                    default = Some(edge);
                }
                cases.push((index as i32, edge));
            }
            let default = default.ok_or("a case-lambda has no clauses")?;
            func.set_terminator(
                entry,
                Terminator::Switch {
                    value: selector,
                    cases,
                    default,
                    density: SwitchDensity::Dense { min: 0 },
                },
            );
        } else {
            let body = ir_block[entry_block].ok_or("the first block is unreachable")?;
            let regs = param_regs[entry_block].clone().unwrap_or_default();
            for _ in &regs {
                func.append_param(entry, Type::Any);
            }
            let args = func.params(entry).to_vec();
            let edge = func.edge(body, &args);
            func.set_terminator(entry, Terminator::Jump(edge));
            func.entry_regs = regs.to_vec();
        }
        // A selected clause is built as a plain procedure of its own.
        func.rest = match clause {
            Some(index) => case_ranges[index].2,
            None => rest,
        };
        func.checks_invalid = check_invalid;

        Ok(Builder {
            ctx,
            buffer,
            code,
            live,
            func,
            is_case,
            entry_block,
            case_rows,
            case_ranges,
            ir_block,
            param_regs,
            single_pred,
            out_states: vec![None; nblocks],
            argc: None,
            rest,
            rest_reg,
            pending_return: None,
            pending_mv: None,
            mv_taken: None,
            mv_rest: None,
            single_valued: HashMap::default(),
            rest_list: None,
            check_owed: Fire::No,
            record_tracking: crate::runtime::record_migrate::enabled(),
            mv_only,
            cur: entry,
            state: Vec::new(),
            pc: 0,
            tail_setup: None,
            apply: None,
            blocked,
            fold,
            check_invalid,
            fold_guards,
            track_cells,
            inline,
            osr,
            free_cells,
            entry_closure: None,
            label,
            var_names: None,
            folded_from: HashMap::default(),
            preds,
            known_free: Vec::new(),
            generic_site: None,
            protocol_stubs: Vec::new(),
            inline_body: None,
            known_lead: None,
            known_argc: None,
            known_args: Vec::new(),
            known_classes: Vec::new(),
            inlined_parts: Vec::new(),
            cond_frames: HashMap::default(),
            cold_blocks: HashSet::default(),
            cold_edges: HashSet::default(),
            aliases: HashMap::default(),
            noreturn_at: None,
        })
    }

    /// Registers in the state: the frame plus the rest vector's pseudo register.
    fn state_len(&self) -> usize {
        let width = match self.rest {
            Some(rest) => rest.width() as usize,
            None => usize::from(self.rest_reg.is_some()),
        };
        self.live.frame_size() + width
    }

    fn run(mut self) -> Result<Func<'gc>, String> {
        for block in lowering_order(&self.live, &self.mv_only, self.entry_block) {
            if self.is_case && block == 0 {
                continue;
            }
            self.lower_block(block)?;
        }
        self.speculate_records();
        self.func.cold_blocks = std::mem::take(&mut self.cold_blocks);
        // Per-clause OSR is not implemented for multi-entry blocks.
        if self.osr && !self.is_case {
            self.add_osr_entries()?;
        }
        Ok(self.func)
    }

    /// Names a join parameter by the value every incoming edge passes, if uniform.
    /// Back edges pass registers the loop never writes unchanged; written registers
    /// keep the parameter. The IR parameter stays for simplify to remove.
    fn forward_join_params(&mut self, block: usize, ir: Block) {
        let Some(regs) = self.param_regs[block].clone() else {
            return;
        };
        if self.preds[block].len() < 2 {
            return;
        }
        // An unlowered predecessor is a back edge.
        let loop_header = self.preds[block]
            .iter()
            .any(|&pred| self.out_states[pred].is_none());
        let mut body: Vec<usize> = Vec::new();
        if loop_header {
            let mut seen = vec![false; self.live.blocks().len()];
            seen[block] = true;
            body.push(block);
            let mut work: Vec<usize> = self.preds[block]
                .iter()
                .copied()
                .filter(|&pred| self.out_states[pred].is_none())
                .collect();
            while let Some(at) = work.pop() {
                if std::mem::replace(&mut seen[at], true) {
                    continue;
                }
                body.push(at);
                work.extend(self.preds[at].iter().copied());
            }
        }
        let written_later = |this: &Self, reg: u32| {
            body.iter()
                .any(|&other| this.live.defs(other).contains(reg as usize))
        };
        let params = self.func.params(ir).to_vec();
        let mut incoming: Vec<Option<Value>> = vec![None; params.len()];
        let mut agree = vec![true; params.len()];
        let mut edges = 0usize;
        for data in self.func.blocks.values() {
            let Some(term) = &data.term else {
                continue;
            };
            for edge in term.edges() {
                if edge.block != ir {
                    continue;
                }
                edges += 1;
                for (index, &arg) in self.func.edge_args(&edge).iter().enumerate() {
                    if index >= params.len() {
                        break;
                    }
                    match incoming[index] {
                        None => incoming[index] = Some(arg),
                        Some(seen) if seen == arg => {}
                        Some(_) => agree[index] = false,
                    }
                }
            }
        }
        if edges < if loop_header { 1 } else { 2 } {
            return;
        }
        for (index, &reg) in regs.iter().enumerate() {
            if loop_header && ((reg as usize) >= self.live.frame_size() || written_later(self, reg))
            {
                continue;
            }
            let Some(value) = incoming[index].filter(|_| agree[index]) else {
                continue;
            };
            if value == params[index] {
                continue;
            }
            // An OSR entry lacks the forward value, so the loop keeps the parameter.
            if loop_header && self.osr && !self.is_case {
                self.aliases.insert(params[index], value);
            } else if let Some(slot) = self.state.get_mut(reg as usize) {
                *slot = Some(value);
            }
        }
    }

    /// `value`, or what a loop header parameter always equals. Analysis only: the IR
    /// must keep using `value`.
    fn resolved(&self, mut value: Value) -> Value {
        for _ in 0..8 {
            match self.aliases.get(&value) {
                Some(&next) => value = next,
                None => break,
            }
        }
        value
    }

    fn starts_at_loop_hint(&self, block: usize) -> bool {
        let start = self.live.blocks()[block].start;
        matches!(
            Instruction::decode_slice(self.code, start),
            Some((Instruction::OpLoopHint(_), _, _))
        )
    }

    /// Adds an OSR entry per reachable loop header: a block with the header's
    /// parameters, selected by a `Switch` at the function entry so every block stays
    /// dominated by the entry.
    fn add_osr_entries(&mut self) -> Result<(), String> {
        let headers: Vec<usize> = (1..self.live.blocks().len())
            .filter(|&block| {
                self.ir_block[block].is_some()
                    && self.param_regs[block].is_some()
                    && self.starts_at_loop_hint(block)
            })
            .collect();
        // An OSR entry would have to rebuild the rest vector from the frame.
        if headers.is_empty() || self.rest.is_some() {
            return Ok(());
        }
        if headers.len() > i32::MAX as usize {
            return Err("too many loops for OSR".to_string());
        }
        let entry = self.func.entry;
        let body = self.ir_block[0].ok_or("the first block is unreachable")?;
        let mut regs = self.func.entry_regs.clone();
        for &header in &headers {
            for &reg in self.param_regs[header].as_deref().unwrap_or_default() {
                if !regs.contains(&reg) {
                    regs.push(reg);
                    self.func.append_param(entry, Type::Any);
                }
            }
        }
        let selector = self.func.append_param(entry, Type::Int32);
        let entry_params = self.func.params(entry).to_vec();
        let value_of = |reg: u32| {
            let index = regs
                .iter()
                .position(|&r| r == reg)
                .expect("a loop register is an entry parameter");
            entry_params[index]
        };

        let body_regs = self.func.entry_regs.clone();
        let body_args: Vec<Value> = body_regs.iter().map(|&reg| value_of(reg)).collect();
        let body_edge = self.func.edge(body, &body_args);
        let mut cases = Vec::with_capacity(headers.len());
        for (k, &header) in headers.iter().enumerate() {
            let header_regs = self.param_regs[header].clone().unwrap_or_default();
            let header_ir = self.ir_block[header].ok_or("a loop header is unreachable")?;
            let osr = self.func.new_block();
            for _ in &header_regs {
                self.func.append_param(osr, Type::Any);
            }
            let osr_params = self.func.params(osr).to_vec();
            // A baseline frame at the loop hint lets representation selection deopt a guard
            // on the OSR edge. `CheckNotInvalid` carries it and rejects invalid units.
            if let Some(closure) = header_regs.iter().position(|&reg| reg == 1) {
                let pc = self.live.blocks()[header].start as u32;
                let registers = header_regs
                    .iter()
                    .copied()
                    .zip(osr_params.iter().copied())
                    .collect();
                let frame = self.func.push_frame(FrameStateData {
                    stores: Vec::new(),
                    code: root(),
                    pc,
                    closure: osr_params[closure],
                    registers,
                    parent: None,
                    call_base: None,
                    returned: None,
                    rest: None,
                    inline_site: None,
                    virtuals: Vec::new(),
                });
                self.func
                    .push_inst(osr, Op::CheckNotInvalid, &[], None, Some(frame));
                if let Some(&check) = self.func.blocks[osr].insts.last() {
                    self.func.osr_checks.insert(check);
                }
            }
            let jump = self.func.edge(header_ir, &osr_params);
            self.func.set_terminator(osr, Terminator::Jump(jump));
            let args: Vec<Value> = header_regs.iter().map(|&reg| value_of(reg)).collect();
            let edge = self.func.edge(osr, &args);
            cases.push((k as i32 + 1, edge));
            self.func.osr.push(OsrEntry {
                block: osr,
                header: header_ir,
                pc: self.live.blocks()[header].start as u32,
                regs: header_regs,
                selector: k as u32 + 1,
            });
        }
        self.func.set_terminator(
            entry,
            Terminator::Switch {
                value: selector,
                cases,
                default: body_edge,
                // OSR selectors need not be contiguous, so use the search form.
                density: SwitchDensity::Sparse,
            },
        );
        self.func.entry_regs = regs;
        self.func.entry_selector = Some(selector);
        Ok(())
    }

    fn lower_block(&mut self, block: usize) -> Result<(), String> {
        let ir = self.ir_block[block].ok_or_else(|| format!("block {block} is unreachable"))?;
        self.cur = ir;
        self.state = match &self.param_regs[block] {
            Some(regs) => {
                let mut state = vec![None; self.state_len()];
                for (&reg, &value) in regs.iter().zip(self.func.params(ir)) {
                    state[reg as usize] = Some(value);
                }
                state
            }
            None => {
                let pred = self.single_pred[block];
                self.out_states[pred]
                    .clone()
                    .ok_or_else(|| format!("block {pred} was not lowered before block {block}"))?
            }
        };
        let start = self.live.blocks()[block].start;
        let entry_like =
            block == self.entry_block || self.case_ranges.iter().any(|(s, _, _)| *s == start);
        if !entry_like {
            self.forward_join_params(block, ir);
        }
        if entry_like {
            // Only a `load.free` through this value can fold a global.
            self.entry_closure = self.state.get(1).copied().flatten();
        }
        if block == self.entry_block
            && let Some((lead, _)) = self.known_lead
        {
            let lead = self.value_const(lead);
            if let Some(slot) = self.state.get_mut(2) {
                *slot = Some(lead);
            }
        }
        if block == self.entry_block {
            for (index, arg) in std::mem::take(&mut self.known_args).into_iter().enumerate() {
                let reg = 3 + index;
                match arg {
                    None => {}
                    Some(KnownArg::Const(value)) => {
                        let value = self.value_const(value);
                        if let Some(slot) = self.state.get_mut(reg) {
                            *slot = Some(value);
                        }
                    }
                    Some(KnownArg::Class(class)) => {
                        if let Some(&Some(value)) = self.state.get(reg) {
                            self.known_classes.push((value, class));
                        }
                    }
                }
            }
        }

        let (start, end) = (
            self.live.blocks()[block].start,
            self.live.blocks()[block].end,
        );
        let mut pc = start;
        let mut terminated = false;
        self.tail_setup = None;
        while pc < end {
            let (ins, _, len) = Instruction::decode_slice(self.code, pc)
                .ok_or_else(|| format!("undecodable instruction at pc {pc}"))?;
            self.pc = pc;
            self.note_tail_setup(&ins, pc);
            let flow = self.lower(&ins, pc, len)?;
            pc += len;
            if flow == Flow::Terminated {
                if pc != end {
                    return Err(self.error(
                        "a terminator is not the last instruction of its block".to_string(),
                    ));
                }
                terminated = true;
            }
        }
        if !terminated {
            if end >= self.code.len() {
                return Err(format!("code falls off the end at pc {end}"));
            }
            let edge = self.edge_to(end)?;
            self.func.set_terminator(self.cur, Terminator::Jump(edge));
        }
        self.out_states[block] = Some(self.state.clone());
        Ok(())
    }

    /// Lowers one instruction and checks the invalid word after anything that can
    /// fire a watchpoint the unit depends on.
    fn lower(&mut self, ins: &Instruction, pc: usize, len: usize) -> Result<Flow, String> {
        let flow = self.lower_inner(ins, pc, len)?;
        if flow == Flow::Next
            && matches!(ins, Instruction::OpReturnPoint(_))
            && self.noreturn_at == Some(pc)
            && pc + len < self.code.len()
        {
            self.noreturn_at = None;
            // The callee should never return; if it does, deopt to baseline.
            let frame = self.frame(pc + len, pc + len)?;
            self.terminate(Terminator::Deopt {
                frame,
                unreached: false,
            });
            self.cur = self.func.new_block();
            self.func.set_terminator(self.cur, Terminator::Unreachable);
        }
        Ok(flow)
    }

    fn lower_inner(&mut self, ins: &Instruction, pc: usize, len: usize) -> Result<Flow, String> {
        let before = self.func.insts.len();
        let flow = self.lower_one(ins, pc, len)?;
        let mut owed = std::mem::replace(&mut self.check_owed, Fire::No);

        if self.record_tracking
            && self
                .func
                .insts
                .keys()
                .skip(before)
                .any(|inst| may_collect(self.func.insts[inst].op))
        {
            owed = owed.join(Fire::Any);
        }
        if flow == Flow::Next && self.rest_list.is_some() {
            // Rest extras reach a register only at the following `values-rest`, so the check
            // waits for it; resuming earlier would lose them.
            self.check_owed = owed.join(self.fire(ins));
            return Ok(flow);
        }
        if flow == Flow::Next && self.pending_return == Some(pc + len) {
            // Baseline runs a return point only in the callee frame it pops, so a frame
            // resuming there would pop the caller's own; the check follows the return point.
            self.check_owed = owed.join(self.fire(ins));
            return Ok(flow);
        }
        let fire = owed.join(self.fire(ins));
        if self.check_invalid && flow == Flow::Next && fire != Fire::No {
            // A loop hint resumes at itself, which only repeats a poll.
            let at = if matches!(ins, Instruction::OpLoopHint(_)) {
                pc
            } else {
                pc + len
            };
            // Under the guard policy, adjacent checks merge and the survivor covers both.
            if at < self.code.len() {
                match self.last_check() {
                    Some(last) if self.fold_guards => self.widen_check(last, fire),
                    _ => {
                        let frame = self.frame(at, at)?;
                        self.effect_op(Op::CheckNotInvalid, &[], Some(frame));
                        if let (Fire::Cell(cell), true, Some(&check)) = (
                            fire,
                            self.track_cells,
                            self.func.blocks[self.cur].insts.last(),
                        ) {
                            self.func.cell_checks.insert(check, cell);
                        }
                    }
                }
            }
        }
        Ok(flow)
    }

    /// The current block's last instruction, if it is a `CheckNotInvalid`.
    fn last_check(&self) -> Option<Inst> {
        self.func.blocks[self.cur]
            .insts
            .last()
            .copied()
            .filter(|&inst| self.func.insts[inst].op == Op::CheckNotInvalid)
    }

    fn widen_check(&mut self, check: Inst, fire: Fire<'gc>) {
        let Some(&cell) = self.func.cell_checks.get(&check) else {
            // Already needed whenever the unit has any dependency.
            return;
        };
        if fire != Fire::Cell(cell) {
            self.func.cell_checks.remove(&check);
        }
    }

    fn fire(&self, ins: &Instruction) -> Fire<'gc> {
        if !self.fold_guards {
            return if self.runs_other_code(ins) {
                Fire::Any
            } else {
                Fire::No
            };
        }
        let any = |fires: bool| if fires { Fire::Any } else { Fire::No };
        match ins {
            Instruction::OpReturnPoint(_) | Instruction::OpReturnPointValues(_) => Fire::Any,
            // Another thread may run and write a watched global.
            Instruction::OpLoopHint(_) => Fire::Any,
            Instruction::OpVariableSet(op) => self.written_variable(op.var.0),
            // A cache cell is a `Variable`; `cell-set!` fires its set too.
            Instruction::OpCellSet(op) => self.written_constant_cell(op.constant.0),
            Instruction::OpReturnPointValuesRest(_) => Fire::Any,
            Instruction::OpCallPrimitive0(op) => any(Self::prim_may_fire(op.primitive.0)),
            Instruction::OpCallPrimitive1(op) => any(Self::prim_may_fire(op.primitive.0)),
            Instruction::OpCallPrimitive2(op)
                if Primitive::from_id(op.primitive.0 as u16) == Some(Primitive::VariableSet) =>
            {
                self.written_variable(op.a.0)
            }
            Instruction::OpCallPrimitive2(op) => any(Self::prim_may_fire(op.primitive.0)),
            Instruction::OpCallPrimitive3(op) => any(Self::prim_may_fire(op.primitive.0)),
            Instruction::OpCallPrimitiveN(op) => any(Self::prim_may_fire(op.primitive.0)),
            _ => Fire::No,
        }
    }

    /// Only `variable-set!` stores a `Variable`; other primitives run no Scheme code
    /// and write no variable cell.
    fn prim_may_fire(prim: u32) -> bool {
        Primitive::from_id(prim as u16) == Some(Primitive::VariableSet)
    }

    /// What a write through pool cell `index` may invalidate.
    fn written_constant_cell(&self, index: u32) -> Fire<'gc> {
        if !self.track_cells {
            return Fire::Any;
        }
        let cell = self.buffer.constant(index as usize);
        if cell.is::<crate::runtime::variable::Variable>() {
            Fire::Cell(cell)
        } else {
            Fire::Any
        }
    }

    /// What a write through the cell in `reg` may invalidate: its own watchpoint if
    /// statically known, else any.
    fn written_variable(&self, reg: u32) -> Fire<'gc> {
        // A callee build lacks the caller's dependencies, so keeps the check.
        if !self.track_cells {
            return Fire::Any;
        }
        let Ok(var) = self.reg(reg) else {
            return Fire::Any;
        };
        match self.pool_constant(var) {
            Some(var) if var.is::<crate::runtime::variable::Variable>() => Fire::Cell(var),
            _ => Fire::Any,
        }
    }

    /// Conservative policy when `fold_guards` is false.
    fn runs_other_code(&self, ins: &Instruction) -> bool {
        matches!(
            ins,
            Instruction::OpReturnPoint(_)
                | Instruction::OpReturnPointValues(_)
                | Instruction::OpReturnPointValuesRest(_)
                | Instruction::OpCallPrimitive0(_)
                | Instruction::OpCallPrimitive1(_)
                | Instruction::OpCallPrimitive2(_)
                | Instruction::OpCallPrimitive3(_)
                | Instruction::OpCallPrimitiveN(_)
                | Instruction::OpVariableSet(_)
                | Instruction::OpCellSet(_)
                | Instruction::OpLoopHint(_)
        )
    }

    fn lower_one(&mut self, ins: &Instruction, pc: usize, len: usize) -> Result<Flow, String> {
        match ins {
            Instruction::OpNop(_) => Ok(Flow::Next),
            Instruction::OpTrap(_) => Err("a debugger's trap".to_string()),
            Instruction::OpEnter(op) => {
                if pc == 0 || self.case_ranges.iter().any(|(start, _, _)| *start == pc) {
                    self.argc = Some(op.argc.0);
                }
                Ok(Flow::Next)
            }
            // The dispatch is the entry's selector switch; no caller emits a nested one.
            Instruction::OpEnterCase(_) if pc == 0 => Ok(Flow::Next),
            Instruction::OpEnterCase(_) => {
                Err(self.unsupported(ins, "an enter_case that is not the procedure's entry"))
            }
            Instruction::OpReturnPoint(_) => {
                if self.pending_return.take() == Some(pc) {
                    Ok(Flow::Next)
                } else {
                    Err(self.unsupported(ins, "a return point that no call precedes"))
                }
            }

            Instruction::OpMove(op) => {
                let value = self.reg(op.src.0)?;
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpMoveTwo(op) => {
                let first = self.reg(op.src1.0)?;
                self.set(op.dst1.0, first)?;
                let second = self.reg(op.src2.0)?;
                self.set(op.dst2.0, second)?;
                Ok(Flow::Next)
            }
            Instruction::OpLoadConstant(op) => {
                let constant = self.constant(op.constant.0);
                let value = self.konst(constant);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpLoadImmediate(op) => {
                let value = self.bits(SchemeValue::from_i32(op.value.0).bits());
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpLoadRaw(op) => {
                let value = self.bits(op.bits.0 as u64);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpCellRef(op) => {
                // The constant is the cell itself, read or folded; its identity is baked into
                // the pool, so only the dependency is needed.
                if self.fold {
                    let cell = self.buffer.constant(op.constant.0 as usize);
                    if let Some(current) = self.foldable_value(cell)
                        && let Some(value) = self.folded_value(cell, current)
                    {
                        self.set(op.dst.0, value)?;
                        return Ok(Flow::Next);
                    }
                }
                let cell = self.konst(Constant::Pool {
                    code: root(),
                    index: op.constant.0,
                });
                let value = self.value_op(Op::LoadCell, &[cell], Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpCellSet(op) => {
                let cell = self.konst(Constant::Pool {
                    code: root(),
                    index: op.constant.0,
                });
                let value = self.reg(op.src.0)?;
                let frame = self.frame(pc, pc)?;
                self.variable_set(pc, cell, value, frame);
                Ok(Flow::Next)
            }
            Instruction::OpFreeRef(op) => {
                let closure = self.reg(1)?;
                if let Some(value) = self.known_free_ref(closure, op.index.0) {
                    self.set(op.dst.0, value)?;
                    return Ok(Flow::Next);
                }
                let value = self.value_op(
                    Op::LoadFree { index: op.index.0 },
                    &[closure],
                    Type::Any,
                    None,
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpClosureRef(op) => {
                let closure = self.reg(op.closure.0)?;
                if let Some(value) = self.known_free_ref(closure, op.index.0) {
                    self.set(op.dst.0, value)?;
                    return Ok(Flow::Next);
                }
                let value = self.value_op(
                    Op::LoadFree { index: op.index.0 },
                    &[closure],
                    Type::Any,
                    None,
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }

            Instruction::OpJump(_) => {
                let target = self.target(ins, pc)?;
                let edge = self.edge_to(target)?;
                self.terminate(Terminator::Jump(edge));
                Ok(Flow::Terminated)
            }
            Instruction::OpJumpIfTrue(op) => {
                let value = self.reg(op.cond.0)?;
                self.truth_jump(ins, pc, len, value, false)
            }
            Instruction::OpJumpIfFalse(op) => {
                let value = self.reg(op.cond.0)?;
                self.truth_jump(ins, pc, len, value, true)
            }
            Instruction::OpJumpIfNull(op) => {
                let value = self.reg(op.src.0)?;
                let null = self.bits(SchemeValue::VALUE_NULL as u64);
                let cond = self.value_op(Op::EqBits, &[value, null], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, true)
            }
            Instruction::OpJumpIfNotNull(op) => {
                let value = self.reg(op.src.0)?;
                let null = self.bits(SchemeValue::VALUE_NULL as u64);
                let cond = self.value_op(Op::EqBits, &[value, null], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, false)
            }
            Instruction::OpJumpIfUndefined(op) => {
                let value = self.reg(op.src.0)?;
                let undefined = self.undef();
                let cond = self.value_op(Op::EqBits, &[value, undefined], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, true)
            }
            Instruction::OpJumpIfNotUndefined(op) => {
                let value = self.reg(op.src.0)?;
                let undefined = self.undef();
                let cond = self.value_op(Op::EqBits, &[value, undefined], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, false)
            }
            Instruction::OpJumpIfPair(op) => {
                let value = self.reg(op.src.0)?;
                let cond = self.value_op(Op::TestPair, &[value], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, true)
            }
            Instruction::OpJumpIfNotPair(op) => {
                let value = self.reg(op.src.0)?;
                let cond = self.value_op(Op::TestPair, &[value], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, false)
            }
            Instruction::OpJumpIfFixnum(op) => {
                let value = self.reg(op.src.0)?;
                let cond = self.value_op(Op::TestInt32, &[value], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, true)
            }
            Instruction::OpJumpIfNotFixnum(op) => {
                let value = self.reg(op.src.0)?;
                let cond = self.value_op(Op::TestInt32, &[value], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, false)
            }
            Instruction::OpJumpIfEq(op) => {
                let (lhs, rhs) = (self.reg(op.lhs.0)?, self.reg(op.rhs.0)?);
                let cond = self.value_op(Op::EqBits, &[lhs, rhs], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, true)
            }
            Instruction::OpJumpIfNotEq(op) => {
                let (lhs, rhs) = (self.reg(op.lhs.0)?, self.reg(op.rhs.0)?);
                let cond = self.value_op(Op::EqBits, &[lhs, rhs], Type::Bool, None);
                self.cond_jump(ins, pc, len, cond, false)
            }

            Instruction::OpLoopHint(_) => {
                self.safepoint(pc)?;
                Ok(Flow::Next)
            }
            Instruction::OpCall(_)
                if self.unreached_call(pc)
                    && matches!(
                        Instruction::decode_slice(self.code, pc + len),
                        Some((Instruction::OpReturnPoint(_), _, _))
                    ) =>
            {
                self.unreached(pc, pc + len)
            }
            Instruction::OpTailCall(_) if self.unreached_call(pc) => {
                self.unreached(pc, pc)?;
                Ok(Flow::Terminated)
            }
            Instruction::OpCall(op) => {
                self.lower_call(ins, pc, len, op.base.0 + 1, op.base.0 + 2, op.argc.0, false)
            }
            Instruction::OpCallSelf(op) => {
                // In a multi-entry block the running closure is the clause, not the dispatched
                // group, so stay on baseline.
                if self.is_case {
                    return Err(self.unsupported(ins, "a self call in a case-lambda clause"));
                }
                self.lower_call(ins, pc, len, 1, op.base.0 + 2, op.argc.0, true)
            }
            Instruction::OpTailCall(op) => {
                self.lower_tail_call(pc, op.argc.0)?;
                Ok(Flow::Terminated)
            }
            Instruction::OpApply(op) => self.lower_apply(ins, pc, len, false, op.argc.0, op.base.0),
            Instruction::OpTailApply(op) => self.lower_apply(ins, pc, len, true, op.argc.0, 0),
            Instruction::OpTailCallSelf(op) => {
                // The entry runs again; a multi-entry block re-dispatches on the known `argc`.
                if self.is_case {
                    return Err(self.unsupported(ins, "a self tail call in a case-lambda clause"));
                }
                if self.argc != Some(op.argc.0) {
                    return Err(
                        self.unsupported(ins, "the argument count differs from the entry's")
                    );
                }
                calls::tail(true);
                self.safepoint(pc)?;
                let edge = self.edge_to(0)?;
                self.terminate(Terminator::Jump(edge));
                Ok(Flow::Terminated)
            }
            Instruction::OpReturn(op) => {
                let value = self.reg(op.src.0)?;
                self.terminate(Terminator::Return(value));
                Ok(Flow::Terminated)
            }
            Instruction::OpRaise(_) => {
                let frame = self.frame(pc, pc)?;
                self.terminate(Terminator::Deopt {
                    frame,
                    unreached: false,
                });
                Ok(Flow::Terminated)
            }

            Instruction::OpCallPrimitive0(op) => {
                self.lower_prim(ins, op.dst.0, op.primitive.0, &[])
            }
            Instruction::OpCallPrimitive1(op) => {
                self.lower_prim(ins, op.dst.0, op.primitive.0, &[op.a.0])
            }
            Instruction::OpCallPrimitive2(op) => {
                self.lower_prim(ins, op.dst.0, op.primitive.0, &[op.a.0, op.b.0])
            }
            Instruction::OpCallPrimitive3(op) => {
                self.lower_prim(ins, op.dst.0, op.primitive.0, &[op.a.0, op.b.0, op.c.0])
            }
            // Variadic arguments are packed above the frame for a returning helper.
            Instruction::OpCallPrimitiveN(op) => {
                let args: Vec<u32> = (op.first.0..op.first.0 + op.argc.0).collect();
                self.lower_prim(ins, op.dst.0, op.primitive.0, &args)
            }

            Instruction::OpCons(op) => {
                let (car, cdr) = (self.reg(op.car.0)?, self.reg(op.cdr.0)?);
                let value = self.value_op(Op::AllocPair, &[car, cdr], Type::Pair, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpEq(op) => {
                let (lhs, rhs) = (self.reg(op.lhs.0)?, self.reg(op.rhs.0)?);
                let flag = self.value_op(Op::EqBits, &[lhs, rhs], Type::Bool, None);
                self.note_record_cond(flag, pc)?;
                let value = self.bool_value(flag);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpNot(op) => {
                let src = self.reg(op.src.0)?;
                let flag = self.false_test(src);
                let value = self.bool_value(flag);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }

            Instruction::OpEnterRest(op) => match self.rest {
                Some(rest) if pc == 0 && op.cnt.0 == rest.cnt && op.base.0 == rest.base => {
                    Ok(Flow::Next)
                }
                _ => Err(self.unsupported(ins, "is not the first instruction")),
            },
            Instruction::OpReturnPointForward(_) => self.lower_forward(ins, pc, len),
            Instruction::OpReturnPointValues(op) => match self.pending_return.take() {
                Some(at)
                    if at == pc
                        && (op.nvals.0 == 1 || self.mv_taken.take() == Some((pc, op.nvals.0))) =>
                {
                    Ok(Flow::Next)
                }
                _ => Err(self.unsupported(ins, "is a multiple-value entry no call continues into")),
            },
            Instruction::OpReturnPointValuesRest(op) => {
                // Fixed values are in `r[base + 2..]`; the extra count goes to `frame`, as in
                // baseline.
                match self.pending_return.take() {
                    Some(at) if at == pc && self.mv_taken.take() == Some((pc, op.nvals.0)) => {
                        let (count, list) = self
                            .mv_rest
                            .take()
                            .ok_or_else(|| self.unsupported(ins, "has no extra count"))?;
                        self.set(op.frame.0, count)?;
                        self.rest_list = list;
                        Ok(Flow::Next)
                    }
                    _ => {
                        Err(self
                            .unsupported(ins, "is a multiple-value entry no call continues into"))
                    }
                }
            }
            Instruction::OpReturnValues(op) => {
                // One value is a plain return; other counts use the mv target. Runtime-owned
                // return addresses exit to baseline at `pc`.
                let count = op.count.0;
                if count == 1 {
                    let value = self.reg(2)?;
                    self.terminate(Terminator::Return(value));
                    return Ok(Flow::Terminated);
                }
                let mut values = Vec::with_capacity(count as usize);
                for i in 0..count {
                    values.push(self.reg(2 + i)?);
                }
                self.terminate(Terminator::ReturnMany { values });
                Ok(Flow::Terminated)
            }
            Instruction::OpRuntimeProcedure(op) => {
                let frame = self.frame(pc, pc)?;
                let id = self.value_op(
                    Op::Const(Constant::Int32(op.id.0 as i32)),
                    &[],
                    Type::Int32,
                    None,
                );
                let value = self.value_op(
                    Op::CallHelper(Helper::RuntimeProc.helper_ref()),
                    &[id],
                    Type::Any,
                    Some(frame),
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpClosure(op) => {
                let code = self.code_ref(op.constant.0);
                let undef = self.undef();
                let free = vec![undef; op.nfree.0 as usize];
                let value = self.value_op(
                    Op::AllocClosure(code),
                    &free,
                    Type::Closure(Some(code)),
                    None,
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpClosureEnv(op) => {
                if op.nfree.0 == 0 {
                    return Err(self.unsupported(ins, "has no free slot for its environment"));
                }
                let code = self.code_ref(op.constant.0);
                let env = self.reg(op.env.0)?;
                let undef = self.undef();
                let mut free = vec![env];
                free.resize(op.nfree.0 as usize, undef);
                let value = self.value_op(
                    Op::AllocClosure(code),
                    &free,
                    Type::Closure(Some(code)),
                    None,
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpClosureSet(op) => {
                let frame = self.frame(pc, pc)?;
                let closure = self.reg(op.closure.0)?;
                let closure = self.check_class(closure, ClassRef::CLOSURE, frame);
                let src = self.reg(op.src.0)?;
                self.write_barrier(closure, src);
                self.effect_op(Op::StoreFree { index: op.index.0 }, &[closure, src], None);
                Ok(Flow::Next)
            }
            Instruction::OpMakeEnv(op) => {
                let undef = self.undef();
                let slots = vec![undef; op.size.0 as usize];
                let value = self.value_op(Op::AllocEnv, &slots, Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpEnvRef(op) => {
                let field = env_slot_word(op.index.0);
                self.load_field(pc, op.dst.0, op.env.0, ClassRef::ENV_RECORD, field)
            }
            Instruction::OpEnvSet(op) => {
                let field = env_slot_word(op.index.0);
                self.store_field(pc, op.env.0, op.src.0, ClassRef::ENV_RECORD, field)
            }

            Instruction::OpAdd(op) => {
                self.arith_binary(pc, op.dst.0, op.lhs.0, op.rhs.0, Arith::Add)
            }
            Instruction::OpSub(op) => {
                self.arith_binary(pc, op.dst.0, op.lhs.0, op.rhs.0, Arith::Sub)
            }
            Instruction::OpMul(op) => {
                self.arith_binary(pc, op.dst.0, op.lhs.0, op.rhs.0, Arith::Mul)
            }
            Instruction::OpDiv(op) => self.divide_value(ins, pc, op.dst.0, op.lhs.0, op.rhs.0),
            Instruction::OpQuotient(op) => self.divide(
                ins,
                pc,
                op.dst.0,
                Primitive::Quotient,
                Op::QuotI32,
                op.lhs.0,
                op.rhs.0,
            ),
            Instruction::OpRemainder(op) => self.divide(
                ins,
                pc,
                op.dst.0,
                Primitive::Remainder,
                Op::RemI32,
                op.lhs.0,
                op.rhs.0,
            ),
            Instruction::OpModulo(op) => self.divide(
                ins,
                pc,
                op.dst.0,
                Primitive::Modulo,
                Op::ModI32,
                op.lhs.0,
                op.rhs.0,
            ),
            Instruction::OpLess(op) => {
                self.compare_value(pc, op.dst.0, Cmp::Lt, op.lhs.0, op.rhs.0)
            }
            Instruction::OpLessEqual(op) => {
                self.compare_value(pc, op.dst.0, Cmp::Le, op.lhs.0, op.rhs.0)
            }
            Instruction::OpNumberEqual(op) => {
                self.compare_value(pc, op.dst.0, Cmp::Eq, op.lhs.0, op.rhs.0)
            }
            Instruction::OpGreaterEqual(op) => {
                self.compare_value(pc, op.dst.0, Cmp::Ge, op.lhs.0, op.rhs.0)
            }
            Instruction::OpGreater(op) => {
                self.compare_value(pc, op.dst.0, Cmp::Gt, op.lhs.0, op.rhs.0)
            }
            Instruction::OpAddImmediate(op) => {
                let sum = self.add_immediate(pc, op.src.0, op.value.0)?;
                self.set(op.dst.0, sum)?;
                Ok(Flow::Next)
            }
            Instruction::OpAddImmediateMove(op) => {
                let sum = self.add_immediate(pc, op.src.0, op.value.0)?;
                self.set(op.tmp.0, sum)?;
                self.set(op.dst.0, sum)?;
                Ok(Flow::Next)
            }
            Instruction::OpAbs(op) => self.unary_prim(ins, pc, op.dst.0, Primitive::Abs, op.src.0),
            Instruction::OpSqrt(op) => {
                self.unary_prim(ins, pc, op.dst.0, Primitive::Sqrt, op.src.0)
            }
            Instruction::OpNegate(op) => self.negate(pc, op.dst.0, op.src.0),
            Instruction::OpJumpIfLess(op) => {
                self.compare_branch(ins, pc, len, Cmp::Lt, op.lhs.0, op.rhs.0, true)
            }
            Instruction::OpJumpIfNotLess(op) => {
                self.compare_branch(ins, pc, len, Cmp::Lt, op.lhs.0, op.rhs.0, false)
            }
            Instruction::OpJumpIfLessEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Le, op.lhs.0, op.rhs.0, true)
            }
            Instruction::OpJumpIfNotLessEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Le, op.lhs.0, op.rhs.0, false)
            }
            Instruction::OpJumpIfNumberEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Eq, op.lhs.0, op.rhs.0, true)
            }
            Instruction::OpJumpIfNotNumberEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Eq, op.lhs.0, op.rhs.0, false)
            }
            Instruction::OpJumpIfGreaterEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Ge, op.lhs.0, op.rhs.0, true)
            }
            Instruction::OpJumpIfNotGreaterEqual(op) => {
                self.compare_branch(ins, pc, len, Cmp::Ge, op.lhs.0, op.rhs.0, false)
            }
            Instruction::OpJumpIfGreater(op) => {
                self.compare_branch(ins, pc, len, Cmp::Gt, op.lhs.0, op.rhs.0, true)
            }
            Instruction::OpJumpIfNotGreater(op) => {
                self.compare_branch(ins, pc, len, Cmp::Gt, op.lhs.0, op.rhs.0, false)
            }

            Instruction::OpSwitchFixnum(op) => {
                let frame = self.frame(pc, pc)?;
                let src = self.reg(op.src.0)?;
                let key = self.value_op(Op::CheckInt32, &[src], Type::Int32, Some(frame));
                self.lower_int_switch(pc, op.table.0, key)
            }
            Instruction::OpSwitchChar(op) => {
                let frame = self.frame(pc, pc)?;
                let src = self.reg(op.src.0)?;
                let key = self.value_op(Op::CheckChar, &[src], Type::Int32, Some(frame));
                self.lower_int_switch(pc, op.table.0, key)
            }
            Instruction::OpSwitchSymbol(op) => {
                let frame = self.frame(pc, pc)?;
                let src = self.reg(op.src.0)?;
                let table = self.table_address(op.table.0);
                let entry = self.value_op(
                    Op::CallHelper(Helper::SwitchSymbol.helper_ref()),
                    &[src, table],
                    Type::Any,
                    Some(frame),
                );
                let key = self.value_op(Op::CheckInt32, &[entry], Type::Int32, Some(frame));
                self.lower_symbol_switch(pc, op.table.0, key)
            }

            Instruction::OpCar(op) => self.load_field(pc, op.dst.0, op.src.0, ClassRef::PAIR, 0),
            Instruction::OpCdr(op) => self.load_field(pc, op.dst.0, op.src.0, ClassRef::PAIR, 1),
            Instruction::OpSetCar(op) => {
                self.store_field(pc, op.pair.0, op.src.0, ClassRef::PAIR, 0)
            }
            Instruction::OpSetCdr(op) => {
                self.store_field(pc, op.pair.0, op.src.0, ClassRef::PAIR, 1)
            }

            Instruction::OpVectorRef(op) => {
                let frame = self.frame(pc, pc)?;
                let value = self.vector_ref(frame, op.vector.0, op.index.0)?;
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpVectorRefMul(op) => {
                let frame = self.frame(pc, pc)?;
                let value = self.vector_ref(frame, op.vector.0, op.index.0)?;
                self.set(op.vdst.0, value)?;
                let plan = self.arith_plan(pc);
                let (lhs, rhs) = (self.reg(op.lhs.0)?, self.reg(op.rhs.0)?);
                let product = self.binary_value(plan, Arith::Mul, lhs, rhs, frame);
                self.set(op.mdst.0, product)?;
                Ok(Flow::Next)
            }
            Instruction::OpVectorSet(op) => {
                let frame = self.frame(pc, pc)?;
                let vector = self.reg(op.vector.0)?;
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                let index = self.vector_index(frame, vector, op.index.0)?;
                let value = self.reg(op.src.0)?;
                self.write_barrier(vector, value);
                self.effect_op(Op::StoreElement, &[vector, index, value], None);
                Ok(Flow::Next)
            }
            Instruction::OpVectorLength(op) => {
                let frame = self.frame(pc, pc)?;
                let vector = self.reg(op.src.0)?;
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                let length = self.value_op(Op::VectorLength, &[vector], Type::Int32, Some(frame));
                let value = self.value_op(Op::Box(Repr::Int32), &[length], Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }

            Instruction::OpVariableRef(op) => {
                let var = self.reg(op.var.0)?;
                if let Some(value) = self.fold_variable(var) {
                    self.set(op.dst.0, value)?;
                    return Ok(Flow::Next);
                }
                if let Some(value) = self.fold_free_variable(pc, var)? {
                    self.set(op.dst.0, value)?;
                    return Ok(Flow::Next);
                }
                let frame = self.frame(pc, pc)?;
                let cell = self.check_class(var, ClassRef::VARIABLE, frame);
                let value = self.value_op(Op::LoadCell, &[cell], Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpVariableSet(op) => {
                let frame = self.frame(pc, pc)?;
                let var = self.reg(op.var.0)?;
                let cell = self.check_class(var, ClassRef::VARIABLE, frame);
                let value = self.reg(op.src.0)?;
                self.variable_set(pc, cell, value, frame);
                Ok(Flow::Next)
            }

            Instruction::OpGetSlot(op) if self.get_slot_warm(op) => self.lower_get_slot(pc, op),
            Instruction::OpGetSlot(op) if self.get_slot_protocol_class(op).is_some() => {
                self.lower_get_slot_protocol(pc, op)
            }
            Instruction::OpPutSlot(op) if self.put_slot_warm(op) => self.lower_put_slot(pc, op),
            Instruction::OpGetSlot(op) => {
                let frame = self.frame(pc, pc)?;
                let obj = self.reg(op.obj.0)?;
                let meta = self.metadata_address(|md| {
                    // SAFETY: the metadata area holds this opcode's entries.
                    unsafe { OpGetSlot::metadata_ptr(md, op.metadata_id) as u64 }
                });
                let value = self.value_op(
                    Op::CallHelper(Helper::GetSlot.helper_ref()),
                    &[obj, meta],
                    Type::Any,
                    Some(frame),
                );
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpPutSlot(op) => {
                let frame = self.frame(pc, pc)?;
                let obj = self.reg(op.obj.0)?;
                let src = self.reg(op.src.0)?;
                let meta = self.metadata_address(|md| {
                    // SAFETY: as for `OpGetSlot`.
                    unsafe { OpPutSlot::metadata_ptr(md, op.metadata_id) as u64 }
                });
                self.value_op(
                    Op::CallHelper(Helper::PutSlot.helper_ref()),
                    &[obj, src, meta],
                    Type::Any,
                    Some(frame),
                );
                Ok(Flow::Next)
            }
            Instruction::OpRestRef(op) => {
                let rest = self.rest_of(ins, op.cnt.0, Some(op.base.0))?;
                let frame = self.frame(pc, pc)?;
                if let Some(n) = rest.scalars {
                    // Past the count baseline raises from this pc, so deopt.
                    if op.index.0 >= n {
                        return Err(self.unsupported(ins, "reads past the scalar extras"));
                    }
                    let count = self.reg(op.cnt.0)?;
                    let count = self.value_op(Op::CheckInt32, &[count], Type::Int32, Some(frame));
                    let index = self.value_op(
                        Op::Const(Constant::Int32(op.index.0 as i32)),
                        &[],
                        Type::Int32,
                        None,
                    );
                    let past =
                        self.value_op(Op::CmpI32(Cmp::Le), &[count, index], Type::Bool, None);
                    self.deopt_if(past, frame);
                    let value = self.reg(rest.reg + op.index.0)?;
                    self.set(op.dst.0, value)?;
                    return Ok(Flow::Next);
                }
                let vector = self.reg(rest.reg)?;
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                // Out of range, baseline's `rest_ref` raises from this pc.
                let index = self.bits(SchemeValue::from_i32(op.index.0 as i32).bits());
                let index =
                    self.value_op(Op::CheckIndex, &[vector, index], Type::Int32, Some(frame));
                let value = self.value_op(Op::LoadElement, &[vector, index], Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpRestLen(op) => {
                self.rest_of(ins, op.cnt.0, None)?;
                let frame = self.frame(pc, pc)?;
                let count = self.reg(op.cnt.0)?;
                let count = self.value_op(Op::CheckInt32, &[count], Type::Int32, Some(frame));
                let skip = self.value_op(
                    Op::Const(Constant::Int32(op.skip.0 as i32)),
                    &[],
                    Type::Int32,
                    None,
                );
                let left = self.value_op(Op::SubI32Ovf, &[count, skip], Type::Int32, Some(frame));
                let value = self.value_op(Op::Box(Repr::Int32), &[left], Type::Any, None);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpRestNull(op) => {
                self.rest_of(ins, op.cnt.0, None)?;
                let count = self.reg(op.cnt.0)?;
                let skip = self.bits(SchemeValue::from_i32(op.skip.0 as i32).bits());
                let flag = self.value_op(Op::EqBits, &[count, skip], Type::Bool, None);
                let value = self.bool_value(flag);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpRestPair(op) => {
                self.rest_of(ins, op.cnt.0, None)?;
                let frame = self.frame(pc, pc)?;
                let count = self.reg(op.cnt.0)?;
                let count = self.value_op(Op::CheckInt32, &[count], Type::Int32, Some(frame));
                let skip = self.value_op(
                    Op::Const(Constant::Int32(op.skip.0 as i32)),
                    &[],
                    Type::Int32,
                    None,
                );
                let flag = self.value_op(Op::CmpI32(Cmp::Gt), &[count, skip], Type::Bool, None);
                let value = self.bool_value(flag);
                self.set(op.dst.0, value)?;
                Ok(Flow::Next)
            }
            Instruction::OpRestList(op) => {
                let rest = self.rest_of(ins, op.cnt.0, Some(op.base.0))?;
                let frame = self.frame(pc, pc)?;
                let vector = self.reg(rest.reg)?;
                // An inlined body's extras are the site's arguments, a known chain of pairs.
                if let Some(argc) = self.known_argc {
                    let (extras, skip) = (argc - rest.required, op.skip.0 as u32);
                    let mut list = self.bits(SchemeValue::VALUE_NULL as u64);
                    if skip < extras {
                        let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                        for index in (skip..extras).rev() {
                            let index = self.value_op(
                                Op::Const(Constant::Int32(index as i32)),
                                &[],
                                Type::Int32,
                                None,
                            );
                            let element =
                                self.value_op(Op::LoadElement, &[vector, index], Type::Any, None);
                            list = self.value_op(Op::AllocPair, &[element, list], Type::Pair, None);
                        }
                    }
                    self.set(op.dst.0, list)?;
                    return Ok(Flow::Next);
                }
                let skip = self.bits(SchemeValue::from_i32(op.skip.0 as i32).bits());
                let list = self.value_op(
                    Op::CallHelper(Helper::RestList.helper_ref()),
                    &[vector, skip],
                    Type::Any,
                    Some(frame),
                );
                self.set(op.dst.0, list)?;
                Ok(Flow::Next)
            }
            Instruction::OpValuesRest(op) => {
                match self.rest_list.take() {
                    Some(list) => {
                        self.set(op.base.0, list)?;
                        Ok(Flow::Next)
                    }
                    None => Err(self
                        .unsupported(ins, "follows no multiple-value entry that read its extras")),
                }
            }
        }
    }

    fn finish_value(&mut self, site: ResultSite, next: usize, value: Value) -> Result<(), String> {
        let ResultSite::Taken {
            first_value,
            mv_pc,
            base,
            values,
            wants_list,
        } = site
        else {
            return self.finish_result(site, next, value);
        };
        self.set_taken(first_value, value)?;
        if let ReturnValues::TakeRest(_) = values {
            let extra = self.const_i32(0);
            let list = wants_list.then(|| self.bits(SchemeValue::VALUE_NULL as u64));
            self.mv_rest = Some((extra, list));
        }
        self.pending_return = Some(next);
        self.pending_mv = Some(PendingMv {
            mv_pc,
            base,
            result: value,
            continues: true,
        });
        self.mv_taken = Some((mv_pc, 1));
        Ok(())
    }

    fn takes_one(site: ResultSite) -> bool {
        match site {
            ResultSite::Taken { values, .. } => {
                matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1))
            }
            _ => true,
        }
    }

    fn finish_result(&mut self, site: ResultSite, next: usize, value: Value) -> Result<(), String> {
        match site {
            ResultSite::Normal { dst, .. } => {
                self.set(dst, value)?;
                self.pending_return = Some(next);
            }
            ResultSite::Forward {
                first_value,
                mv_pc,
                base,
                continues,
            } => {
                self.set(first_value, value)?;
                self.pending_return = Some(next);
                self.pending_mv = Some(PendingMv {
                    mv_pc,
                    base,
                    result: value,
                    continues,
                });
            }
            ResultSite::Taken {
                first_value,
                mv_pc,
                base,
                values,
                wants_list,
            } => {
                if self.inlined_parts.first() == Some(&value) {
                    let parts = std::mem::take(&mut self.inlined_parts);
                    return self.finish_taken_value(site, next, parts[0], parts.get(1).copied());
                }
                let (count, rest) = match values {
                    ReturnValues::Take(count) => (count, false),
                    ReturnValues::TakeRest(count) => (count, true),
                    _ => return Err("a taken call site has no value count".to_string()),
                };
                let frame = self.frame(next, next)?;
                let mut first = None;
                for i in 0..count {
                    let read = self.value_op(Op::ReturnedValue(i), &[value], Type::Any, None);
                    self.set_taken(first_value + i, read)?;
                    first.get_or_insert(read);
                }
                if rest {
                    let extra =
                        self.value_op(Op::ReturnedCount(count), &[value], Type::Int32, None);
                    let list = wants_list.then(|| {
                        let from =
                            self.value_op(Op::ReturnedAddr(count), &[value], Type::Int64, None);
                        self.value_op(
                            Op::CallHelper(Helper::ValuesRest.helper_ref()),
                            &[from, extra],
                            Type::Any,
                            Some(frame),
                        )
                    });
                    self.mv_rest = Some((extra, list));
                }
                self.pending_return = Some(next);
                self.pending_mv = Some(PendingMv {
                    mv_pc,
                    base,
                    result: first.unwrap_or(value),
                    continues: true,
                });
                self.mv_taken = Some((mv_pc, count));
            }
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn apply_opaque(&self) -> bool {
        self.apply.as_ref().is_some_and(|site| site.opaque)
    }

    /// Elements of `list` if this block just allocated its pair chain for this site
    /// alone, so nothing can have changed them.
    fn known_list(&self, list: Value) -> Option<Vec<Value>> {
        const MAX_SPREAD: usize = 32;
        let block = &self.func.blocks[self.cur];
        let mut elems = Vec::new();
        let mut pairs = Vec::new();
        let mut current = list;
        loop {
            let ValueDef::Inst(inst) = self.func.value_def(current) else {
                return None;
            };
            match self.func.insts[inst].op {
                Op::Const(Constant::Bits(bits)) if bits == SchemeValue::VALUE_NULL as u64 => break,
                Op::AllocPair if block.insts.contains(&inst) => {
                    let args = self.func.args(inst);
                    elems.push(args[0]);
                    pairs.push(current);
                    current = args[1];
                    if elems.len() > MAX_SPREAD {
                        return None;
                    }
                }
                _ => return None,
            }
        }
        for &inst in &block.insts {
            let args = self.func.args(inst);
            for (index, &pair) in pairs.iter().enumerate() {
                let allowed = match self.func.insts[inst].result {
                    Some(result) if index > 0 && result == pairs[index - 1] => 1,
                    _ => 0,
                };
                let uses = args.iter().filter(|&&arg| arg == pair).count();
                if uses > allowed {
                    return None;
                }
            }
        }
        Some(elems)
    }

    /// Lowers `(apply f a ... lst)`; `argc` counts the list.
    fn lower_apply(
        &mut self,
        ins: &Instruction,
        pc: usize,
        len: usize,
        tail: bool,
        argc: u32,
        base: u32,
    ) -> Result<Flow, String> {
        let callee_reg = if tail { 1 } else { base + 1 };
        let first_arg = callee_reg + 1;
        let fixed = argc - 1;
        let callee = self.reg(callee_reg)?;
        let fixed_args = self.regs(first_arg..first_arg + fixed)?;
        let list = self.reg(first_arg + fixed)?;

        // Known elements make a direct, inlinable call.
        if !(self.blocked)(pc)
            && let Some(elems) = self.known_list(list)
        {
            let mut args = fixed_args.clone();
            args.extend(elems);
            let argc = args.len() as u32;
            let frame = self.frame(pc, pc)?;
            self.check_class(callee, ClassRef::CLOSURE, frame);
            self.apply = Some(ApplySite {
                start: first_arg,
                values: args,
                opaque: false,
            });
            let flow = if tail {
                self.lower_tail_call(pc, argc).map(|()| Flow::Terminated)
            } else {
                self.lower_call(ins, pc, len, callee_reg, first_arg, argc, false)
            };
            self.apply = None;
            return flow;
        }

        // Otherwise call the `apply` procedure, which raises what the site would.
        let Some(apply) = self.ctx.try_hook(crate::runtime::hooks::Hook::Apply) else {
            return Err(self.unsupported(ins, "the runtime has no apply hook"));
        };
        let apply = self.value_const(apply);
        let mut values = vec![apply, callee];
        values.extend(fixed_args);
        values.push(list);
        if tail {
            let frame = self.frame(pc, pc)?;
            let args = EntityList::from_slice(&values[1..], &mut self.func.pool);
            self.terminate(Terminator::TailCall {
                callee: apply,
                args,
                frame,
                check: None,
            });
            return Ok(Flow::Terminated);
        }
        let opaque_argc = values.len() as u32 - 1;
        self.apply = Some(ApplySite {
            start: callee_reg,
            values,
            opaque: true,
        });
        let flow = self.lower_call(ins, pc, len, callee_reg, first_arg, opaque_argc, false);
        self.apply = None;
        flow
    }

    #[allow(clippy::too_many_arguments)]
    fn lower_call(
        &mut self,
        ins: &Instruction,
        pc: usize,
        len: usize,
        callee_reg: u32,
        first_arg: u32,
        argc: u32,
        self_call: bool,
    ) -> Result<Flow, String> {
        let next = pc + len;
        calls::site(self_call);
        let (dst, values, point_len, point_base) = match Instruction::decode_slice(self.code, next)
        {
            Some((Instruction::OpReturnPoint(point), _, point_len)) => {
                let values = if point.mv.0 == MV_ERROR {
                    ReturnValues::Error
                } else {
                    ReturnValues::Ignore
                };
                (point.dst.0, values, point_len, point.frame.0)
            }
            Some((Instruction::OpReturnPointForward(forward), _, forward_len)) => {
                return self.lower_forward_call(
                    ins,
                    pc,
                    len,
                    forward.frame.0,
                    forward_len,
                    callee_reg,
                    first_arg,
                    argc,
                    self_call,
                );
            }
            Some((other, _, _)) => {
                return Err(self.unsupported(
                    ins,
                    &format!(
                        "is followed by {}, which is not a return point",
                        opcode_name(&other)
                    ),
                ));
            }
            None => return Err(self.unsupported(ins, "is not followed by a return point")),
        };
        // The return point inherits the result only with a single predecessor.
        let point_block = self
            .live
            .block_at(next)
            .ok_or_else(|| self.unsupported(ins, "return point starts no block"))?;
        if self.param_regs[point_block].is_some() {
            return Err(self.unsupported(ins, "return point has several predecessors"));
        }
        self.note_cold_call(pc, callee_reg);

        if !self_call && !self.apply_opaque() {
            if let Some(flow) = self.try_record_call(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                ResultSite::Normal {
                    dst,
                    base: point_base,
                },
            )? {
                return Ok(flow);
            }
            if let Some(result) = self.try_instance_call(pc, callee_reg, first_arg, argc)? {
                self.set(dst, result)?;
                self.pending_return = Some(next);
                return Ok(Flow::Next);
            }
            if let Some(flow) = self.protocol_slot_call(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                values,
                ResultSite::Normal {
                    dst,
                    base: point_base,
                },
            )? {
                return Ok(flow);
            }
            if let Some(flow) = self.try_generic_call(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                values,
                ResultSite::Normal {
                    dst,
                    base: point_base,
                },
            )? {
                return Ok(flow);
            }
            let call_frame = self.return_point_frame(next, point_base)?;
            if let Some(result) = self.try_inline(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                (values, call_frame),
                false,
                false,
            )? {
                self.set(dst, result[0])?;
                self.pending_return = Some(next);
                return Ok(Flow::Next);
            }
        }
        // A self call inlines one level of the recursion; the copy's own
        // self calls stay calls.
        if self_call && !self.apply_opaque() {
            let call_frame = self.return_point_frame(next, point_base)?;
            if let Some(result) = self.try_inline(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                (values, call_frame),
                false,
                false,
            )? {
                self.set(dst, result[0])?;
                self.pending_return = Some(next);
                return Ok(Flow::Next);
            }
        }
        let mut operands = vec![self.reg(callee_reg)?];
        operands.extend(self.regs(first_arg..first_arg + argc)?);

        let frame = self.return_point_frame(next, point_base)?;

        let direct = if self_call {
            None
        } else {
            self.direct_callee(operands[0], argc)
                .or_else(|| self.direct_profile_callee(pc, operands[0], argc))
        };
        let direct = if self.apply_opaque() { None } else { direct };
        calls::call(self_call || direct.is_some());
        let op = if self_call {
            Op::CallKnown(root(), values)
        } else if let Some((code, checked)) = direct {
            operands[0] = checked;
            Op::CallKnown(code, values)
        } else {
            let Some(callee) = self.guard_callee(pc, Some(next), operands[0])? else {
                return Ok(Flow::Next);
            };
            operands[0] = callee;
            Op::CallGeneric(values)
        };
        let result = self.value_op(op, &operands, Type::Any, Some(frame));
        self.set(dst, result)?;
        self.pending_return = Some(next);
        self.speculate_return(next, next + point_len, result)?;
        Ok(Flow::Next)
    }

    /// Frame of the one call producing `site`'s result, as an ordinary call there
    /// gets, so the unit needs no check after it (see `drop_lazy_checks`).
    pub(super) fn site_call_frame(
        &mut self,
        site: ResultSite,
        next: usize,
    ) -> Result<FrameState, String> {
        match site {
            ResultSite::Normal { base, .. } => self.return_point_frame(next, base),
            ResultSite::Forward { mv_pc, base, .. } | ResultSite::Taken { mv_pc, base, .. } => {
                let frame = self.frame(mv_pc, next)?;
                self.func.frames[frame].returned = Some(ReturnedValues {
                    base,
                    point: next as u32,
                    count: None,
                });
                Ok(frame)
            }
        }
    }

    fn return_point_frame(&mut self, point: usize, base: u32) -> Result<FrameState, String> {
        let frame = self.frame(point, point)?;
        self.func.frames[frame].returned = Some(ReturnedValues {
            base,
            point: point as u32,
            count: None,
        });
        Ok(frame)
    }

    /// Speculates on what the return point before `after` saw returned.
    fn speculate_return(&mut self, point: usize, after: usize, value: Value) -> Result<(), String> {
        let shape = profile::return_shape(self.buffer, point);
        if matches!(
            shape,
            ValueShape::Never | ValueShape::Bool | ValueShape::Number | ValueShape::Mixed
        ) || (self.blocked)(after)
        {
            return Ok(());
        }
        let frame = self.frame(after, after)?;
        match shape {
            ValueShape::Fixnum => {
                self.value_op(Op::CheckInt64, &[value], Type::Int64, Some(frame));
            }
            ValueShape::Flonum => {
                self.value_op(Op::CheckDouble, &[value], Type::Double, Some(frame));
            }
            ValueShape::Class(class) => {
                self.check_class(value, ClassRef::from_class_id(class.bits()), frame);
            }
            _ => {}
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn lower_forward_call(
        &mut self,
        ins: &Instruction,
        pc: usize,
        len: usize,
        base: u32,
        forward_len: usize,
        callee_reg: u32,
        first_arg: u32,
        argc: u32,
        self_call: bool,
    ) -> Result<Flow, String> {
        self.note_cold_call(pc, callee_reg);
        let next = pc + len;
        let mv_pc = next + forward_len;
        // A blocked entry leaves the call on baseline; code after the deopt is dead.
        if (self.blocked)(mv_pc) || (self.blocked)(pc) {
            let frame = self.frame(pc, pc)?;
            self.terminate(Terminator::Deopt {
                frame,
                unreached: false,
            });
            return Ok(Flow::Terminated);
        }
        let shape = forward_entry(self.code, mv_pc).ok_or_else(|| {
            self.unsupported(ins, "has no multiple-value entry after its forward")
        })?;
        if shape.frame != base {
            return Err(self.unsupported(ins, "has a multiple-value entry with another frame base"));
        }
        let first_value = base + 2;
        let mode = if shape.rest {
            ReturnValues::TakeRest(shape.nvals)
        } else if shape.nvals != 1 {
            ReturnValues::Take(shape.nvals)
        } else {
            ReturnValues::Forward
        };
        let taking = mode != ReturnValues::Forward;
        // A taken value may fall past the frame (`set_taken`); a forwarded one must not.
        if !taking && first_value as usize >= self.live.frame_size() {
            return Err(self.unsupported(ins, "has no frame slot for its first returned value"));
        }

        let wants_list = shape.rest && {
            let entry_len = Instruction::decode_slice(self.code, mv_pc).map_or(0, |(_, _, n)| n);
            match Instruction::decode_slice(self.code, mv_pc + entry_len) {
                Some((Instruction::OpValuesRest(op), _, _)) if op.base.0 == base => {
                    if op.from.0 != shape.nvals {
                        return Err(
                            self.unsupported(ins, "has extras that start past its fixed values")
                        );
                    }
                    true
                }
                _ => false,
            }
        };
        let point_block = self
            .live
            .block_at(next)
            .ok_or_else(|| self.unsupported(ins, "return point starts no block"))?;
        if self.param_regs[point_block].is_some() {
            return Err(self.unsupported(ins, "return point has several predecessors"));
        }

        if !self_call && !self.apply_opaque() && taking && shape.nvals >= 1 {
            let site = ResultSite::Taken {
                first_value,
                mv_pc,
                base,
                values: mode,
                wants_list,
            };
            if let Some(flow) = self.try_record_call(pc, next, callee_reg, first_arg, argc, site)? {
                return Ok(flow);
            }
            if let Some(flow) =
                self.try_generic_call(pc, next, callee_reg, first_arg, argc, mode, site)?
            {
                return Ok(flow);
            }
        }
        if !self_call && !self.apply_opaque() && !taking {
            let site = ResultSite::Forward {
                first_value,
                mv_pc,
                base,
                continues: shape.nvals == 1,
            };
            if let Some(flow) = self.try_record_call(pc, next, callee_reg, first_arg, argc, site)? {
                return Ok(flow);
            }
            if let Some(flow) = self.try_generic_call(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                ReturnValues::Forward,
                site,
            )? {
                return Ok(flow);
            }
            if let Some(result) = self.try_instance_call(pc, callee_reg, first_arg, argc)? {
                self.set(first_value, result)?;
                self.pending_return = Some(next);
                self.pending_mv = Some(PendingMv {
                    mv_pc,
                    base,
                    result,
                    continues: shape.nvals == 1,
                });
                return Ok(Flow::Next);
            }
        }
        // A self call inlines one level of the recursion; the copy's own
        // self calls stay calls.
        if !self.apply_opaque() && !taking {
            let call_frame = self.frame(mv_pc, next)?;
            self.func.frames[call_frame].returned = Some(ReturnedValues {
                base,
                point: next as u32,
                count: None,
            });
            let inlined = self.try_inline(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                (ReturnValues::Forward, call_frame),
                false,
                false,
            )?;
            if let Some(result) = inlined {
                let result = result[0];
                self.set(first_value, result)?;
                self.pending_return = Some(next);
                self.pending_mv = Some(PendingMv {
                    mv_pc,
                    base,
                    result,
                    continues: shape.nvals == 1,
                });
                return Ok(Flow::Next);
            }
        }
        if !self.apply_opaque() && taking {
            let call_frame = self.frame(mv_pc, next)?;
            self.func.frames[call_frame].returned = Some(ReturnedValues {
                base,
                point: next as u32,
                count: None,
            });
            let inlined = self.try_inline(
                pc,
                next,
                callee_reg,
                first_arg,
                argc,
                (mode, call_frame),
                wants_list,
                false,
            )?;
            if let Some(results) = inlined {
                let count = shape.nvals as usize;
                for (i, &value) in results.iter().take(count).enumerate() {
                    self.set_taken(first_value + i as u32, value)?;
                }
                if shape.rest {
                    self.mv_rest = Some((results[count], wants_list.then(|| results[count + 1])));
                }
                let result = match results.first() {
                    Some(&value) if count > 0 => value,
                    _ => self.undef(),
                };
                self.pending_return = Some(next);
                self.pending_mv = Some(PendingMv {
                    mv_pc,
                    base,
                    result,
                    continues: true,
                });
                self.mv_taken = Some((mv_pc, shape.nvals));
                return Ok(Flow::Next);
            }
        }

        let mut operands = vec![self.reg(callee_reg)?];
        operands.extend(self.regs(first_arg..first_arg + argc)?);

        let direct = if self_call || self.apply_opaque() {
            None
        } else {
            self.direct_callee(operands[0], argc)
                .or_else(|| self.direct_profile_callee(pc, operands[0], argc))
        };

        calls::call(self_call || direct.is_some());

        let known = if self_call {
            Some(root())
        } else {
            direct.map(|(code, _)| code)
        };

        if taking
            && shape.nvals == 1
            && !wants_list
            && let Some(code) = known
            && self.returns_one_value(code)
        {
            let frame = self.return_point_frame(next, base)?;
            let op = Op::CallKnown(code, ReturnValues::Error);
            if let Some((_, checked)) = direct {
                operands[0] = checked;
            }
            let result = self.value_op(op, &operands, Type::Any, Some(frame));
            let site = ResultSite::Taken {
                first_value,
                mv_pc,
                base,
                values: mode,
                wants_list: false,
            };
            self.finish_taken_value(site, next, result, None)?;
            return Ok(Flow::Next);
        }

        let frame = self.frame(mv_pc, next)?;
        self.func.frames[frame].returned = Some(ReturnedValues {
            base,
            point: next as u32,
            count: None,
        });
        let op = if self_call {
            Op::CallKnown(root(), mode)
        } else if let Some((code, checked)) = direct {
            operands[0] = checked;
            Op::CallKnown(code, mode)
        } else {
            let Some(callee) = self.guard_callee(pc, None, operands[0])? else {
                return Ok(Flow::Terminated);
            };
            operands[0] = callee;
            Op::CallGeneric(mode)
        };
        let result = self.value_op(op, &operands, Type::Any, Some(frame));

        if taking {
            // Read the callee-frame values before anything reuses it.
            let count = shape.nvals;
            for i in 0..count {
                let value = self.value_op(Op::ReturnedValue(i), &[result], Type::Any, None);
                self.set_taken(first_value + i, value)?;
            }
            if shape.rest {
                let extra = self.value_op(Op::ReturnedCount(count), &[result], Type::Int32, None);
                let list = if wants_list {
                    let from = self.value_op(Op::ReturnedAddr(count), &[result], Type::Int64, None);
                    let list = self.value_op(
                        Op::CallHelper(Helper::ValuesRest.helper_ref()),
                        &[from, extra],
                        Type::Any,
                        Some(frame),
                    );
                    Some(list)
                } else {
                    None
                };
                self.mv_rest = Some((extra, list));
            }
            self.pending_return = Some(next);
            self.pending_mv = Some(PendingMv {
                mv_pc,
                base,
                result,
                continues: true,
            });
            self.mv_taken = Some((mv_pc, count));
            return Ok(Flow::Next);
        }
        self.set(first_value, result)?;
        self.pending_return = Some(next);
        self.pending_mv = Some(PendingMv {
            mv_pc,
            base,
            result,
            continues: shape.nvals == 1,
        });
        Ok(Flow::Next)
    }

    fn lower_forward(&mut self, ins: &Instruction, pc: usize, len: usize) -> Result<Flow, String> {
        let pending = match (self.pending_return.take(), self.pending_mv.take()) {
            (Some(at), Some(pending)) if at == pc && pending.mv_pc == pc + len => pending,
            _ => return Err(self.unsupported(ins, "is a forward no call precedes")),
        };
        if pending.continues {
            self.pending_return = Some(pending.mv_pc);
            return Ok(Flow::Next);
        }
        let frame = self.frame(pending.mv_pc, pc)?;
        let data = &mut self.func.frames[frame];
        data.returned = Some(ReturnedValues {
            base: pending.base,
            point: pc as u32,
            count: Some(1),
        });
        let slot = pending.base + 2;
        match data.registers.binary_search_by_key(&slot, |&(reg, _)| reg) {
            Ok(index) => data.registers[index].1 = pending.result,
            Err(index) => data.registers.insert(index, (slot, pending.result)),
        }
        self.terminate(Terminator::Deopt {
            frame,
            unreached: false,
        });
        Ok(Flow::Terminated)
    }

    fn rest_of(&self, ins: &Instruction, cnt: u32, base: Option<u32>) -> Result<RestInfo, String> {
        let rest = self.rest.or_else(|| {
            self.case_ranges
                .iter()
                .find(|(start, end, _)| self.pc >= *start && self.pc < *end)
                .and_then(|(_, _, rest)| *rest)
        });
        match rest {
            Some(rest) if rest.cnt == cnt && base.is_none_or(|base| base == rest.base) => Ok(rest),
            _ => Err(self.unsupported(ins, "reads a rest area the entry did not make")),
        }
    }

    fn code_ref(&mut self, pool_index: u32) -> CodeRef {
        let source = CodeSource::Pool(pool_index);
        if let Some((code, _)) = self.func.codes.iter().find(|(_, s)| **s == source) {
            return code;
        }
        self.func.codes.push(source)
    }

    /// For a callee known from a folded global.
    fn code_ref_value(&mut self, value: SchemeValue<'gc>) -> CodeRef {
        if self.inline.chain.last() == Some(&value) {
            return root();
        }
        let source = CodeSource::Heap(value);
        if let Some((code, _)) = self.func.codes.iter().find(|(_, s)| **s == source) {
            return code;
        }
        self.func.codes.push(source)
    }

    fn returns_one_value(&mut self, code: CodeRef) -> bool {
        if let Some(&known) = self.single_valued.get(&code) {
            return known;
        }
        let single = match self.func.codes.get(code).copied() {
            Some(CodeSource::Root) => bytecode_returns_one_value(self.code),
            Some(CodeSource::Pool(index)) => {
                let value = self.buffer.constant(index as usize);
                Self::heap_returns_one_value(value)
            }
            Some(CodeSource::Heap(value)) => Self::heap_returns_one_value(value),
            None => false,
        };
        self.single_valued.insert(code, single);
        single
    }

    fn heap_returns_one_value(value: SchemeValue<'gc>) -> bool {
        value.is::<CodeBlock<'gc>>()
            && bytecode_returns_one_value(value.downcast::<CodeBlock<'gc>>().buffer.code())
    }

    fn direct_callee(&mut self, callee: Value, argc: u32) -> Option<(CodeRef, Value)> {
        let ValueDef::Inst(inst) = self.func.value_def(callee) else {
            return None;
        };
        let Op::Const(Constant::Table(slot)) = self.func.insts[inst].op else {
            return None;
        };
        let value = *self.func.heap_constants.get(slot as usize - 1)?;
        if !value.is::<crate::runtime::objectmodel::proc::Closure>() {
            return None;
        }
        let closure = value.downcast::<crate::runtime::objectmodel::proc::Closure>();
        let code_block = crate::runtime::objectmodel::proc::Closure::code_block(closure);
        if code_block.kind != crate::runtime::objectmodel::CodeBlockKind::Bytecode
            || !direct_arity_matches(&code_block, argc)
        {
            return None;
        }
        let code = self.code_ref_value(SchemeValue::from(code_block));
        let frame = self.frame(self.pc, self.pc).ok()?;
        let checked = self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        Some((code, checked))
    }

    fn direct_profile_callee(
        &mut self,
        pc: usize,
        callee: Value,
        argc: u32,
    ) -> Option<(CodeRef, Value)> {
        let code_block = match profile::call_shape(self.buffer, pc) {
            Some(profile::CallShape::Mono(Some(target))) => target.callee,
            _ => return None,
        };
        if code_block.kind != crate::runtime::objectmodel::proc::CodeBlockKind::Bytecode
            || !direct_arity_matches(&code_block, argc)
        {
            return None;
        }
        let code = self.code_ref_value(SchemeValue::from(code_block));
        let frame = self.frame(self.pc, self.pc).ok()?;
        let checked = self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        Some((code, checked))
    }

    fn check_class(&mut self, value: Value, class: ClassRef, frame: FrameState) -> Value {
        self.value_op(
            Op::CheckClass(class),
            &[value],
            Type::Heap(class),
            Some(frame),
        )
    }

    fn prim_call(
        &mut self,
        ins: &Instruction,
        prim: Primitive,
        args: &[Value],
        frame: FrameState,
    ) -> Result<Value, String> {
        if let Some(why) = direct_prim_error(prim.id() as u32, args.len()) {
            return Err(self.unsupported(ins, &why));
        }
        let op = Op::CallPrim {
            prim: PrimRef::new(prim.id() as usize),
            effects: prim_effects(prim.id() as u32),
        };
        Ok(self.value_op(op, args, Type::Any, Some(frame)))
    }

    /// A watched variable deopts, unless that keeps happening: then the store
    /// calls the helper, which fires the watchpoints.
    fn variable_set(&mut self, pc: usize, cell: Value, value: Value, frame: FrameState) {
        if (self.blocked)(pc) {
            let _ = self.value_op(
                Op::CallHelper(Helper::VariableSet.helper_ref()),
                &[cell, value],
                Type::Any,
                Some(frame),
            );
            return;
        }
        self.effect_op(Op::CheckUnwatched, &[cell], Some(frame));
        self.write_barrier(cell, value);
        self.effect_op(Op::StoreCell, &[cell, value], None);
    }

    /// The barrier before a store of `value` into `obj`. A store of an immediate creates no
    /// pointer, so the generational and card barriers can skip it. The SATB barrier cannot:
    /// it must record the value the store overwrites, or the concurrent marker may never see
    /// an object the mutator moved elsewhere (`(let ([old (vector-ref v i)]) (vector-set! v i
    /// #f) old)` frees `old`).
    fn write_barrier(&mut self, obj: Value, value: Value) {
        if !crate::runtime::codegen::gc::GcPlanInfo::get().barrier_covers_overwritten()
            && let ValueDef::Inst(inst) = self.func.value_def(value)
            && matches!(
                self.func.insts[inst].op,
                Op::BoolToValue
                    | Op::Box(Repr::Int32)
                    | Op::Box(Repr::Double)
                    | Op::Const(Constant::Bits(_))
            )
        {
            return;
        }
        self.effect_op(Op::WriteBarrier, &[obj, value], None);
    }

    fn binary_prim(
        &mut self,
        ins: &Instruction,
        pc: usize,
        dst: u32,
        prim: Primitive,
        lhs: u32,
        rhs: u32,
    ) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let (lhs, rhs) = (self.reg(lhs)?, self.reg(rhs)?);
        let value = self.prim_call(ins, prim, &[lhs, rhs], frame)?;
        self.set(dst, value)?;
        Ok(Flow::Next)
    }

    /// `dst = prim(src)`.
    fn unary_prim(
        &mut self,
        ins: &Instruction,
        pc: usize,
        dst: u32,
        prim: Primitive,
        src: u32,
    ) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let src = self.reg(src)?;

        if prim == Primitive::Sqrt {
            let value = self.flonum_sqrt_fast(src, frame);
            self.set(dst, value)?;
            return Ok(Flow::Next);
        }
        let value = self.prim_call(ins, prim, &[src], frame)?;
        self.set(dst, value)?;
        Ok(Flow::Next)
    }

    /// `dst = obj[field]`, where `obj` must be an instance of `class`.
    fn load_field(
        &mut self,
        pc: usize,
        dst: u32,
        obj: u32,
        class: ClassRef,
        field: u32,
    ) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let obj = self.reg(obj)?;
        let obj = self.check_class(obj, class, frame);
        let value = self.value_op(
            Op::Load {
                field,
                region: MemoryRegion::of_field(class, field),
            },
            &[obj],
            Type::Any,
            None,
        );
        self.set(dst, value)?;
        Ok(Flow::Next)
    }

    /// `obj[field] = src`, where `obj` must be an instance of `class`.
    fn store_field(
        &mut self,
        pc: usize,
        obj: u32,
        src: u32,
        class: ClassRef,
        field: u32,
    ) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let obj = self.reg(obj)?;
        let obj = self.check_class(obj, class, frame);
        let value = self.reg(src)?;
        self.write_barrier(obj, value);
        self.effect_op(
            Op::Store {
                field,
                region: MemoryRegion::of_field(class, field),
            },
            &[obj, value],
            None,
        );
        Ok(Flow::Next)
    }

    fn vector_index(
        &mut self,
        frame: FrameState,
        vector: Value,
        index: u32,
    ) -> Result<Value, String> {
        let index = self.reg(index)?;
        Ok(self.value_op(Op::CheckIndex, &[vector, index], Type::Int32, Some(frame)))
    }

    fn vector_ref(&mut self, frame: FrameState, vector: u32, index: u32) -> Result<Value, String> {
        let vector = self.reg(vector)?;
        let vector = self.check_class(vector, ClassRef::VECTOR, frame);
        let index = self.vector_index(frame, vector, index)?;
        Ok(self.value_op(Op::LoadElement, &[vector, index], Type::Any, None))
    }

    fn table_address(&mut self, pool_index: u32) -> Value {
        self.konst(Constant::Block {
            code: root(),
            section: Section::Pool,
            offset: 4 * pool_index as i32,
        })
    }

    fn metadata_address(&mut self, entry: impl FnOnce(*mut u8) -> u64) -> Value {
        let md = self.buffer.metadata();
        let offset = entry(md) as usize - md as usize;
        self.konst(Constant::Block {
            code: root(),
            section: Section::Metadata,
            offset: offset as i32,
        })
    }

    fn lower_symbol_switch(&mut self, pc: usize, table: u32, key: Value) -> Result<Flow, String> {
        let (default, entries) = self.symbol_switch_table(pc, table as usize)?;
        let default = self.edge_to(default)?;
        let mut cases = Vec::with_capacity(entries.len());
        for (index, target) in entries.into_iter().enumerate() {
            cases.push((index as i32, self.edge_to(target)?));
        }
        self.terminate(Terminator::Switch {
            value: key,
            cases,
            default,
            density: SwitchDensity::Dense { min: 0 },
        });
        Ok(Flow::Terminated)
    }

    fn symbol_switch_table(&self, pc: usize, table: usize) -> Result<(usize, Vec<usize>), String> {
        let pool = self.buffer.pool();
        let word = |index: usize| -> Result<u32, String> {
            pool.get(index)
                .copied()
                .ok_or_else(|| self.error(format!("switch table at word {index} is past the pool")))
        };
        let target = |disp: u32| -> Result<usize, String> {
            usize::try_from(pc as i64 + disp as i32 as i64)
                .map_err(|_| self.error("switch displacement leaves the code".to_string()))
        };
        let default = target(word(table)?)?;
        let count = word(table + 1)? as usize;
        let mut entries = Vec::with_capacity(count);
        for entry in 0..count {
            entries.push(target(word(table + 4 + 3 * entry + 2)?)?);
        }
        Ok((default, entries))
    }

    fn lower_int_switch(&mut self, pc: usize, table: u32, key: Value) -> Result<Flow, String> {
        let (default, cases, density) = self.int_switch_table(pc, table as usize)?;
        let default = self.edge_to(default)?;
        let mut edges = Vec::with_capacity(cases.len());
        for (case, target) in cases {
            edges.push((case, self.edge_to(target)?));
        }
        self.terminate(Terminator::Switch {
            value: key,
            cases: edges,
            default,
            density,
        });
        Ok(Flow::Terminated)
    }

    fn int_switch_table(
        &self,
        pc: usize,
        table: usize,
    ) -> Result<(usize, Vec<(i32, usize)>, SwitchDensity), String> {
        let pool = self.buffer.pool();
        let word = |index: usize| -> Result<u32, String> {
            pool.get(index)
                .copied()
                .ok_or_else(|| self.error(format!("switch table at word {index} is past the pool")))
        };
        let target = |disp: u32| -> Result<usize, String> {
            usize::try_from(pc as i64 + disp as i32 as i64)
                .map_err(|_| self.error("switch displacement leaves the code".to_string()))
        };
        let default = target(word(table)?)?;
        let count = word(table + 1)?;
        let mut cases = Vec::new();

        let density = if switch_table_is_dense(count) {
            let span = switch_table_len(count);
            let min = word(table + 2)? as i32;
            for index in 0..span {
                let disp = word(table + 3 + index)?;
                cases.push((min.wrapping_add(index as i32), target(disp)?));
            }
            SwitchDensity::Dense { min }
        } else {
            for case in 0..count as usize {
                let key = word(table + 2 + 2 * case)? as i32;
                let disp = word(table + 3 + 2 * case)?;
                cases.push((key, target(disp)?));
            }
            SwitchDensity::Sparse
        };
        Ok((default, cases, density))
    }

    fn lower_prim(
        &mut self,
        ins: &Instruction,
        dst: u32,
        prim: u32,
        args: &[u32],
    ) -> Result<Flow, String> {
        if let Some(why) = direct_prim_error(prim, args.len()) {
            return Err(self.unsupported(ins, &why));
        }
        let operands = self.regs_of(args)?;
        let frame = self.frame(self.pc, self.pc)?;
        if args.len() == 1 && Primitive::from_id(prim as u16) == Some(Primitive::VariableBound) {
            let result = self.variable_bound(operands[0], frame);
            self.set(dst, result)?;
            return Ok(Flow::Next);
        }
        if args.len() == 2 && Primitive::from_id(prim as u16) == Some(Primitive::VariableSet) {
            let cell = self.check_class(operands[0], ClassRef::VARIABLE, frame);
            self.variable_set(self.pc, cell, operands[1], frame);
            let result = self.undef();
            self.set(dst, result)?;
            return Ok(Flow::Next);
        }
        if let Some(result) = self.inline_prim(prim, &operands, frame) {
            self.set(dst, result)?;
            return Ok(Flow::Next);
        }
        let op = Op::CallPrim {
            prim: PrimRef::new(prim as usize),
            effects: prim_effects(prim),
        };
        let result = self.value_op(op, &operands, Type::Any, Some(frame));
        self.set(dst, result)?;
        Ok(Flow::Next)
    }

    fn inline_prim(&mut self, prim: u32, operands: &[Value], frame: FrameState) -> Option<Value> {
        use Primitive as P;
        let prim = Primitive::from_id(prim as u16)?;
        if let Some(value) = self.inline_bits_prim(prim, operands, frame) {
            return Some(value);
        }
        let flag = |this: &mut Self, flag: Value| this.bool_value(flag);
        Some(match (prim, operands) {
            (P::Unspec, []) => self.undef(),
            (P::IsNull, &[x]) => {
                let null = self.bits(SchemeValue::VALUE_NULL as u64);
                let test = self.value_op(Op::EqBits, &[x, null], Type::Bool, None);
                flag(self, test)
            }
            (P::IsEofObject, &[x]) => {
                let eof = self.bits(SchemeValue::VALUE_EOF as u64);
                let test = self.value_op(Op::EqBits, &[x, eof], Type::Bool, None);
                flag(self, test)
            }
            (P::IsUnspecified, &[x]) => {
                let undef = self.undef();
                let test = self.value_op(Op::EqBits, &[x, undef], Type::Bool, None);
                flag(self, test)
            }
            (P::IsEq, &[x, y]) => {
                let test = self.value_op(Op::EqBits, &[x, y], Type::Bool, None);
                self.note_record_cond_at(test, frame);
                flag(self, test)
            }
            (P::Not, &[x]) => {
                let test = self.false_test(x);
                flag(self, test)
            }
            (P::IsPair, &[x]) => {
                let test = self.value_op(Op::TestPair, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsFixnum, &[x]) => {
                let test = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsFlonum, &[x]) => {
                let test = self.value_op(Op::TestDouble, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsHeapObject, &[x]) => {
                let test = self.value_op(Op::TestHeap, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsVariable, &[x]) => self.class_predicate(x, ClassRef::VARIABLE),
            (P::IsProcedure, &[x]) => self.class_predicate(x, ClassRef::CLOSURE),
            (P::IsVector, &[x]) => self.class_predicate(x, ClassRef::VECTOR),
            (P::IsSymbol, &[x]) => self.class_predicate(x, ClassRef::SYMBOL),
            (P::IsString, &[x]) => self.class_predicate(x, ClassRef::STRING),
            (P::IsTuple, &[x]) => self.class_predicate(x, ClassRef::TUPLE),
            (P::MakeVector, [size]) | (P::MakeVector, [size, _]) => {
                let fill = match operands.get(1) {
                    Some(&fill) => fill,
                    None => self.undef(),
                };
                if let Some(n) = self.func.fixnum_constant(*size) {
                    if !(0..=MAX_INLINE_VECTOR as i32).contains(&n) {
                        return None;
                    }
                    let elements = vec![fill; n as usize];
                    self.value_op(Op::AllocVector, &elements, Type::Vector, None)
                } else {
                    self.value_op(
                        Op::AllocVectorFill,
                        &[*size, fill],
                        Type::Vector,
                        Some(frame),
                    )
                }
            }
            (P::List, elements) if elements.len() <= 32 => {
                let mut list = self.bits(SchemeValue::VALUE_NULL as u64);
                for &element in elements.iter().rev() {
                    list = self.value_op(Op::AllocPair, &[element, list], Type::Pair, None);
                }
                list
            }
            (P::Vector, elements) if elements.len() <= MAX_INLINE_VECTOR => {
                self.value_op(Op::AllocVector, elements, Type::Vector, None)
            }
            (P::Length, &[list]) => self.value_op(
                Op::CallHelper(Helper::Length.helper_ref()),
                &[list],
                Type::Any,
                Some(frame),
            ),

            (P::IsBoolean, &[x]) => {
                let test = self.value_op(Op::TestBoolean, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsChar, &[x]) => {
                let test = self.value_op(Op::TestChar, &[x], Type::Bool, None);
                flag(self, test)
            }
            (P::IsNumber, &[x]) => {
                let test = self.value_op(Op::TestNumber, &[x], Type::Bool, None);
                flag(self, test)
            }

            (P::IsExact, &[x]) => {
                let yes = self.bits(SchemeValue::VALUE_TRUE as u64);
                let no = self.bits(SchemeValue::VALUE_FALSE as u64);
                self.fixnum_or_flonum_answer(P::IsExact, x, yes, no, frame)
            }
            (P::IsInexact, &[x]) => {
                let yes = self.bits(SchemeValue::VALUE_TRUE as u64);
                let no = self.bits(SchemeValue::VALUE_FALSE as u64);
                self.fixnum_or_flonum_answer(P::IsInexact, x, no, yes, frame)
            }
            (P::IsExactInteger, &[x]) => {
                let yes = self.bits(SchemeValue::VALUE_TRUE as u64);
                let no = self.bits(SchemeValue::VALUE_FALSE as u64);
                self.fixnum_or_flonum_answer(P::IsExactInteger, x, yes, no, frame)
            }

            (P::IsInteger, &[x]) => {
                let (join, result) = self.join_block(Type::Any);
                let slow = self.func.new_block();
                let yes = self.func.new_block();
                let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
                self.branch_to(is_fixnum, yes, slow);
                self.cur = yes;
                let true_value = self.bits(SchemeValue::VALUE_TRUE as u64);
                self.jump_with(join, &[true_value]);
                self.cur = slow;
                let value = self.prim_value(P::IsInteger, &[x], frame);
                self.jump_with(join, &[value]);
                self.cur = join;
                result
            }

            (P::ExactToInexact, &[x]) => {
                let (join, result) = self.join_block(Type::Any);
                let maybe_flonum = self.func.new_block();
                let slow = self.func.new_block();
                let fixnum = self.func.new_block();
                let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
                self.branch_to(is_fixnum, fixnum, maybe_flonum);
                self.cur = fixnum;
                let raw = self.value_op(Op::Unbox(Repr::Int32), &[x], Type::Int32, None);
                let converted = self.value_op(Op::Int32ToDouble, &[raw], Type::Double, None);
                let boxed = self.value_op(Op::Box(Repr::Double), &[converted], Type::Any, None);
                self.jump_with(join, &[boxed]);
                self.cur = maybe_flonum;
                let double = self.func.new_block();
                let is_double = self.value_op(Op::TestDouble, &[x], Type::Bool, None);
                self.branch_to(is_double, double, slow);
                self.cur = double;
                self.jump_with(join, &[x]);
                self.cur = slow;
                let value = self.prim_value(P::ExactToInexact, &[x], frame);
                self.jump_with(join, &[value]);
                self.cur = join;
                result
            }

            (P::IsEqv, &[x, y]) => {
                let (join, result) = self.join_block(Type::Any);
                let same = self.func.new_block();
                let different = self.func.new_block();
                let equal = self.value_op(Op::EqBits, &[x, y], Type::Bool, None);
                self.branch_to(equal, same, different);
                self.cur = same;
                let yes = self.bits(SchemeValue::VALUE_TRUE as u64);
                self.jump_with(join, &[yes]);
                self.cur = different;

                let check_y = self.func.new_block();
                let slow = self.func.new_block();
                let no = self.func.new_block();
                let x_char = self.value_op(Op::TestChar, &[x], Type::Bool, None);
                self.branch_to(x_char, no, check_y);
                self.cur = check_y;
                let y_char = self.value_op(Op::TestChar, &[y], Type::Bool, None);
                self.branch_to(y_char, no, slow);
                self.cur = no;
                let falsy = self.bits(SchemeValue::VALUE_FALSE as u64);
                self.jump_with(join, &[falsy]);
                self.cur = slow;
                let value = self.prim_value(P::IsEqv, &[x, y], frame);
                self.jump_with(join, &[value]);
                self.cur = join;
                result
            }

            (P::Floor, &[x]) => self.float_round_fast(P::Floor, Op::FloorF64, x, frame),
            (P::Ceiling, &[x]) => self.float_round_fast(P::Ceiling, Op::CeilingF64, x, frame),
            (P::Truncate, &[x]) => self.float_round_fast(P::Truncate, Op::TruncateF64, x, frame),

            (P::CharToInteger, &[x]) => {
                let code = self.value_op(Op::CheckChar, &[x], Type::Int32, Some(frame));
                self.value_op(Op::Box(Repr::Int32), &[code], Type::Any, None)
            }

            (P::TupleRef, &[tuple, index]) => {
                let tuple = self.check_class(tuple, ClassRef::TUPLE, frame);
                let index =
                    self.value_op(Op::CheckIndex, &[tuple, index], Type::Int32, Some(frame));
                self.value_op(Op::LoadElement, &[tuple, index], Type::Any, None)
            }
            (P::TupleSize, &[tuple]) => {
                let tuple = self.check_class(tuple, ClassRef::TUPLE, frame);
                let len = self.value_op(Op::VectorLength, &[tuple], Type::Int32, Some(frame));
                self.value_op(Op::Box(Repr::Int32), &[len], Type::Any, None)
            }
            (P::TupleSet, &[tuple, index, value]) => {
                let tuple = self.check_class(tuple, ClassRef::TUPLE, frame);
                let index =
                    self.value_op(Op::CheckIndex, &[tuple, index], Type::Int32, Some(frame));
                self.write_barrier(tuple, value);
                self.effect_op(Op::StoreElement, &[tuple, index, value], None);
                self.undef()
            }

            (P::Car, &[pair]) => {
                let pair = self.check_class(pair, ClassRef::PAIR, frame);
                self.value_op(
                    Op::Load {
                        field: 0,
                        region: MemoryRegion::Car,
                    },
                    &[pair],
                    Type::Any,
                    None,
                )
            }
            (P::Cdr, &[pair]) => {
                let pair = self.check_class(pair, ClassRef::PAIR, frame);
                self.value_op(
                    Op::Load {
                        field: 1,
                        region: MemoryRegion::Cdr,
                    },
                    &[pair],
                    Type::Any,
                    None,
                )
            }

            (P::VectorRef, &[vector, index]) => {
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                let index =
                    self.value_op(Op::CheckIndex, &[vector, index], Type::Int32, Some(frame));
                self.value_op(Op::LoadElement, &[vector, index], Type::Any, None)
            }
            (P::VectorSet, &[vector, index, value]) => {
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                let index =
                    self.value_op(Op::CheckIndex, &[vector, index], Type::Int32, Some(frame));
                self.write_barrier(vector, value);
                self.effect_op(Op::StoreElement, &[vector, index, value], None);
                self.undef()
            }
            (P::VectorLength, &[vector]) => {
                let vector = self.check_class(vector, ClassRef::VECTOR, frame);
                let len = self.value_op(Op::VectorLength, &[vector], Type::Int32, Some(frame));
                self.value_op(Op::Box(Repr::Int32), &[len], Type::Any, None)
            }

            (P::Sqrt, &[x]) => self.flonum_sqrt_fast(x, frame),

            (P::BytevectorLength, &[bv]) => {
                let bv = self.check_bytevector(bv, frame);
                let len = self.value_op(Op::VectorLength, &[bv], Type::Int32, Some(frame));
                self.value_op(Op::Box(Repr::Int32), &[len], Type::Any, None)
            }
            (P::BytevectorU8Ref, &[bv, index]) => {
                let bv = self.check_bytevector(bv, frame);
                let index = self.value_op(Op::CheckIndex, &[bv, index], Type::Int32, Some(frame));
                let byte = self.value_op(Op::LoadBytevectorU8, &[bv, index], Type::Int32, None);
                self.value_op(Op::Box(Repr::Int32), &[byte], Type::Any, None)
            }
            (P::BvU8Set, &[bv, index, value]) => {
                let bv = self.check_bytevector(bv, frame);
                let index = self.value_op(Op::CheckIndex, &[bv, index], Type::Int32, Some(frame));
                let value = self.check_u8(value, frame);
                self.effect_op(Op::StoreBytevectorU8, &[bv, index, value], None);
                self.undef()
            }

            (P::StringLength, &[x]) => {
                let string = self.check_class(x, ClassRef::STRING, frame);
                let len = self.value_op(
                    Op::Load {
                        field: (crate::runtime::sabi::STRING_LENGTH / 8) as u32,
                        region: MemoryRegion::Heap,
                    },
                    &[string],
                    Type::Int32,
                    None,
                );
                self.value_op(Op::Box(Repr::Int32), &[len], Type::Any, None)
            }

            (P::StringRef, &[x, index]) => {
                let string = self.check_class(x, ClassRef::STRING, frame);
                let index = self.value_op(
                    Op::CheckStringIndex,
                    &[string, index],
                    Type::Int32,
                    Some(frame),
                );
                self.value_op(Op::StringRef, &[string, index], Type::Any, Some(frame))
            }

            (P::StringSet, &[x, index, value]) => {
                let string = self.check_class(x, ClassRef::STRING, frame);
                let index = self.value_op(
                    Op::CheckStringIndex,
                    &[string, index],
                    Type::Int32,
                    Some(frame),
                );
                self.value_op(
                    Op::CallHelper(Helper::StringSet.helper_ref()),
                    &[string, index, value],
                    Type::Any,
                    Some(frame),
                )
            }

            (P::FxAdd, &[a, b]) => self.fx_arith(P::FxAdd, Op::AddI32Ovf, a, b, frame),
            (P::FxSub, &[a, b]) => self.fx_arith(P::FxSub, Op::SubI32Ovf, a, b, frame),
            (P::FxMul, &[a, b]) => self.fx_arith(P::FxMul, Op::MulI32Ovf, a, b, frame),
            (P::FxEq, &[a, b]) => self.fx_compare(P::FxEq, Cmp::Eq, a, b, frame),
            (P::FxLt, &[a, b]) => self.fx_compare(P::FxLt, Cmp::Lt, a, b, frame),
            (P::FxLe, &[a, b]) => self.fx_compare(P::FxLe, Cmp::Le, a, b, frame),
            (P::FxGt, &[a, b]) => self.fx_compare(P::FxGt, Cmp::Gt, a, b, frame),
            (P::FxGe, &[a, b]) => self.fx_compare(P::FxGe, Cmp::Ge, a, b, frame),
            (P::FxZero, &[x]) => self.fx_predicate(P::FxZero, Cmp::Eq, x, frame),
            (P::FxPositive, &[x]) => self.fx_predicate(P::FxPositive, Cmp::Gt, x, frame),
            (P::FxNegative, &[x]) => self.fx_predicate(P::FxNegative, Cmp::Lt, x, frame),
            (P::IsZero, &[x]) => self.number_zero_fast(P::IsZero, x, frame),
            (P::IsEven, &[x]) => self.number_parity_fast(P::IsEven, x, frame),
            (P::IsOdd, &[x]) => self.number_parity_fast(P::IsOdd, x, frame),
            _ => return None,
        })
    }

    fn prim_value(&mut self, prim: Primitive, args: &[Value], frame: FrameState) -> Value {
        let op = Op::CallPrim {
            prim: PrimRef::new(prim.id() as usize),
            effects: prim_effects(prim.id() as u32),
        };
        self.value_op(op, args, Type::Any, Some(frame))
    }

    fn const_i32(&mut self, value: i32) -> Value {
        self.value_op(Op::Const(Constant::Int32(value)), &[], Type::Int32, None)
    }

    /// `fx+`, `fx-` and `fx*` on two fixnums
    fn fx_arith(
        &mut self,
        prim: Primitive,
        op: Op,
        a: Value,
        b: Value,
        frame: FrameState,
    ) -> Value {
        if self.may_speculate() {
            let raw_a = self.fixnum_operand(a, frame);
            let raw_b = self.fixnum_operand(b, frame);
            let value = self.value_op(op, &[raw_a, raw_b], Type::Int32, Some(frame));
            return self.value_op(Op::Box(Repr::Int32), &[value], Type::Any, None);
        }
        let (join, result) = self.join_block(Type::Any);
        let test_b = self.func.new_block();
        let ok = self.func.new_block();
        let slow = self.func.new_block();
        let a_ok = self.value_op(Op::TestInt32, &[a], Type::Bool, None);
        self.branch_to(a_ok, test_b, slow);
        self.cur = test_b;
        let b_ok = self.value_op(Op::TestInt32, &[b], Type::Bool, None);
        self.branch_to(b_ok, ok, slow);
        self.cur = ok;
        let raw_a = self.value_op(Op::Unbox(Repr::Int32), &[a], Type::Int32, None);
        let raw_b = self.value_op(Op::Unbox(Repr::Int32), &[b], Type::Int32, None);
        let value = self.value_op(op, &[raw_a, raw_b], Type::Int32, Some(frame));
        let boxed = self.value_op(Op::Box(Repr::Int32), &[value], Type::Any, None);
        self.jump_with(join, &[boxed]);
        self.cur = slow;
        let fallback = self.prim_value(prim, &[a, b], frame);
        self.jump_with(join, &[fallback]);
        self.cur = join;
        result
    }

    /// The R6RS `fx=?` family: both operands fixnums, compare, box the flag.
    fn fx_compare(
        &mut self,
        prim: Primitive,
        cmp: Cmp,
        a: Value,
        b: Value,
        frame: FrameState,
    ) -> Value {
        if self.may_speculate() {
            let raw_a = self.value_op(Op::CheckInt64, &[a], Type::Int64, Some(frame));
            let raw_b = self.value_op(Op::CheckInt64, &[b], Type::Int64, Some(frame));
            let test = self.value_op(Op::CmpI64(cmp), &[raw_a, raw_b], Type::Bool, None);
            return self.bool_value(test);
        }
        let (join, result) = self.join_block(Type::Any);
        let test_b = self.func.new_block();
        let ok = self.func.new_block();
        let slow = self.func.new_block();
        let a_ok = self.value_op(Op::TestInt32, &[a], Type::Bool, None);
        self.branch_to(a_ok, test_b, slow);
        self.cur = test_b;
        let b_ok = self.value_op(Op::TestInt32, &[b], Type::Bool, None);
        self.branch_to(b_ok, ok, slow);
        self.cur = ok;
        let raw_a = self.value_op(Op::Unbox(Repr::Int32), &[a], Type::Int32, None);
        let raw_b = self.value_op(Op::Unbox(Repr::Int32), &[b], Type::Int32, None);
        let test = self.value_op(Op::CmpI32(cmp), &[raw_a, raw_b], Type::Bool, None);
        let flag = self.bool_value(test);
        self.jump_with(join, &[flag]);
        self.cur = slow;
        let fallback = self.prim_value(prim, &[a, b], frame);
        self.jump_with(join, &[fallback]);
        self.cur = join;
        result
    }

    /// `fxzero?`, `fxpositive?` and `fxnegative?`
    fn fx_predicate(&mut self, prim: Primitive, cmp: Cmp, x: Value, frame: FrameState) -> Value {
        if self.may_speculate() {
            let raw = self.value_op(Op::CheckInt64, &[x], Type::Int64, Some(frame));
            let zero = self.const_i64(0);
            let test = self.value_op(Op::CmpI64(cmp), &[raw, zero], Type::Bool, None);
            return self.bool_value(test);
        }
        let (join, result) = self.join_block(Type::Any);
        let ok = self.func.new_block();
        let slow = self.func.new_block();
        let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
        self.branch_to(is_fixnum, ok, slow);
        self.cur = ok;
        let raw = self.value_op(Op::Unbox(Repr::Int32), &[x], Type::Int32, None);
        let zero = self.const_i32(0);
        let test = self.value_op(Op::CmpI32(cmp), &[raw, zero], Type::Bool, None);
        let flag = self.bool_value(test);
        self.jump_with(join, &[flag]);
        self.cur = slow;
        let fallback = self.prim_value(prim, &[x], frame);
        self.jump_with(join, &[fallback]);
        self.cur = join;
        result
    }

    fn number_zero_fast(&mut self, prim: Primitive, x: Value, frame: FrameState) -> Value {
        let (join, result) = self.join_block(Type::Any);
        let maybe_double = self.func.new_block();
        let fixnum = self.func.new_block();
        let double = self.func.new_block();
        let slow = self.func.new_block();
        let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
        self.branch_to(is_fixnum, fixnum, maybe_double);
        self.cur = fixnum;
        let raw = self.value_op(Op::Unbox(Repr::Int32), &[x], Type::Int32, None);
        let zero = self.const_i32(0);
        let test = self.value_op(Op::CmpI32(Cmp::Eq), &[raw, zero], Type::Bool, None);
        let flag = self.bool_value(test);
        self.jump_with(join, &[flag]);
        self.cur = maybe_double;
        let is_double = self.value_op(Op::TestDouble, &[x], Type::Bool, None);
        self.branch_to(is_double, double, slow);
        self.cur = double;
        let raw = self.value_op(Op::Unbox(Repr::Double), &[x], Type::Double, None);
        let zero = self.value_op(
            Op::Const(Constant::Double(0.0f64.to_bits())),
            &[],
            Type::Double,
            None,
        );
        let test = self.value_op(Op::CmpF64(Cmp::Eq), &[raw, zero], Type::Bool, None);
        let flag = self.bool_value(test);
        self.jump_with(join, &[flag]);
        self.cur = slow;
        let fallback = self.prim_value(prim, &[x], frame);
        self.jump_with(join, &[fallback]);
        self.cur = join;
        result
    }

    /// Fixnum remainder cannot overflow, so the guard never fires. Other integers,
    /// including flonum ones, take the primitive.
    fn number_parity_fast(&mut self, prim: Primitive, x: Value, frame: FrameState) -> Value {
        let (join, result) = self.join_block(Type::Any);
        let fixnum = self.func.new_block();
        let slow = self.func.new_block();
        let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
        self.branch_to(is_fixnum, fixnum, slow);
        self.cur = fixnum;
        let raw = self.value_op(Op::Unbox(Repr::Int32), &[x], Type::Int32, None);
        let two = self.const_i32(2);
        let rem = self.value_op(Op::RemI32, &[raw, two], Type::Int32, Some(frame));
        let zero = self.const_i32(0);
        let cmp = if prim == Primitive::IsEven {
            Cmp::Eq
        } else {
            Cmp::Ne
        };
        let test = self.value_op(Op::CmpI32(cmp), &[rem, zero], Type::Bool, None);
        let flag = self.bool_value(test);
        self.jump_with(join, &[flag]);
        self.cur = slow;
        let fallback = self.prim_value(prim, &[x], frame);
        self.jump_with(join, &[fallback]);
        self.cur = join;
        result
    }

    fn fixnum_or_flonum_answer(
        &mut self,
        prim: Primitive,
        x: Value,
        fixnum: Value,
        flonum: Value,
        frame: FrameState,
    ) -> Value {
        let (join, result) = self.join_block(Type::Any);
        let maybe_flonum = self.func.new_block();
        let slow = self.func.new_block();
        let fix = self.func.new_block();
        let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
        self.branch_to(is_fixnum, fix, maybe_flonum);
        self.cur = fix;
        self.jump_with(join, &[fixnum]);
        self.cur = maybe_flonum;
        let fl = self.func.new_block();
        let is_flonum = self.value_op(Op::TestDouble, &[x], Type::Bool, None);
        self.branch_to(is_flonum, fl, slow);
        self.cur = fl;
        self.jump_with(join, &[flonum]);
        self.cur = slow;
        let value = self.prim_value(prim, &[x], frame);
        self.jump_with(join, &[value]);
        self.cur = join;
        result
    }

    /// A fixnum is its own answer, a flonum rounds with `op`, else the primitive.
    fn float_round_fast(&mut self, prim: Primitive, op: Op, x: Value, frame: FrameState) -> Value {
        let (join, result) = self.join_block(Type::Any);
        let maybe_flonum = self.func.new_block();
        let slow = self.func.new_block();
        let fixnum = self.func.new_block();
        let is_fixnum = self.value_op(Op::TestInt32, &[x], Type::Bool, None);
        self.branch_to(is_fixnum, fixnum, maybe_flonum);
        self.cur = fixnum;
        self.jump_with(join, &[x]);
        self.cur = maybe_flonum;
        let double = self.func.new_block();
        let is_double = self.value_op(Op::TestDouble, &[x], Type::Bool, None);
        self.branch_to(is_double, double, slow);
        self.cur = double;
        let raw = self.value_op(Op::Unbox(Repr::Double), &[x], Type::Double, None);
        let rounded = self.value_op(op, &[raw], Type::Double, None);
        let boxed = self.value_op(Op::Box(Repr::Double), &[rounded], Type::Any, None);
        self.jump_with(join, &[boxed]);
        self.cur = slow;
        let value = self.prim_value(prim, &[x], frame);
        self.jump_with(join, &[value]);
        self.cur = join;
        result
    }

    /// A non-flonum deopts, so baseline's `sqrt` handles it, errors included.
    fn flonum_sqrt_fast(&mut self, x: Value, frame: FrameState) -> Value {
        let raw = self.value_op(Op::CheckDouble, &[x], Type::Double, Some(frame));
        let root = self.value_op(Op::SqrtF64, &[raw], Type::Double, None);
        self.value_op(Op::Box(Repr::Double), &[root], Type::Any, None)
    }

    /// Either bytevector class; others deopt as the primitive would raise.
    fn check_bytevector(&mut self, value: Value, frame: FrameState) -> Value {
        self.value_op(Op::CheckBytevector, &[value], Type::Bytevector, Some(frame))
    }

    /// A fixnum in `0..=255` as int32; else deopt.
    fn check_u8(&mut self, value: Value, frame: FrameState) -> Value {
        let raw = self.value_op(Op::CheckInt32, &[value], Type::Int32, Some(frame));
        let zero = self.value_op(Op::Const(Constant::Int32(0)), &[], Type::Int32, None);
        let negative = self.value_op(Op::CmpI32(Cmp::Lt), &[raw, zero], Type::Bool, None);
        self.deopt_if(negative, frame);
        let limit = self.value_op(Op::Const(Constant::Int32(256)), &[], Type::Int32, None);
        let too_big = self.value_op(Op::CmpI32(Cmp::Ge), &[raw, limit], Type::Bool, None);
        self.deopt_if(too_big, frame);
        raw
    }

    /// `#t` when `x` is a heap object of `class`, else `#f`. Total.
    fn class_predicate(&mut self, x: Value, class: ClassRef) -> Value {
        let test = self.value_op(Op::TestClass(class), &[x], Type::Bool, None);
        self.bool_value(test)
    }

    /// `variable-bound?` inline: class check (deopting), car against undefined.
    fn variable_bound(&mut self, var: Value, frame: FrameState) -> Value {
        let cell = self.check_class(var, ClassRef::VARIABLE, frame);
        let value = self.value_op(Op::LoadCell, &[cell], Type::Any, None);
        let undef = self.undef();
        let unbound = self.value_op(Op::EqBits, &[value, undef], Type::Bool, None);
        let unbound_value = self.value_op(Op::BoolToValue, &[unbound], Type::Any, None);
        let bound = self.false_test(unbound_value);
        self.value_op(Op::BoolToValue, &[bound], Type::Any, None)
    }

    /// Branches on register `value`'s truth, taken when false if `when_false`.
    fn truth_jump(
        &mut self,
        ins: &Instruction,
        pc: usize,
        len: usize,
        value: Value,
        when_false: bool,
    ) -> Result<Flow, String> {
        if let Some(flag) = self.bool_source(value) {
            return self.cond_jump(ins, pc, len, flag, !when_false);
        }
        let is_false = self.false_test(value);
        self.cond_jump(ins, pc, len, is_false, when_false)
    }

    /// The flag that `value` boxes, if `value` is the result of
    /// [`Op::BoolToValue`].
    fn bool_source(&self, value: Value) -> Option<Value> {
        match self.func.value_def(value) {
            ValueDef::Inst(inst) if self.func.insts[inst].op == Op::BoolToValue => {
                Some(self.func.args(inst)[0])
            }
            _ => None,
        }
    }

    fn bool_value(&mut self, flag: Value) -> Value {
        self.value_op(Op::BoolToValue, &[flag], Type::Any, None)
    }

    /// Ends the block with a branch taken when `cond` is `taken_when`; the other arm
    /// is the next instruction.
    fn cond_jump(
        &mut self,
        ins: &Instruction,
        pc: usize,
        len: usize,
        cond: Value,
        taken_when: bool,
    ) -> Result<Flow, String> {
        let target = self.target(ins, pc)?;
        let fallthrough = pc + len;
        let (then_pc, otherwise_pc) = if taken_when {
            (target, fallthrough)
        } else {
            (fallthrough, target)
        };
        self.note_record_cond(cond, pc)?;
        let then = self.edge_to(then_pc)?;
        let otherwise = self.edge_to(otherwise_pc)?;
        self.note_branch_profile(pc, taken_when, [(then, then_pc), (otherwise, otherwise_pc)]);
        self.terminate(Terminator::Branch {
            cond,
            then,
            otherwise,
        });
        Ok(Flow::Terminated)
    }

    /// Records the profiled split of the branch at `pc` ending the current block, and marks
    /// an arm that never ran cold when it has no other way in. `arms` are the `then` and
    /// `otherwise` edges with their pcs.
    fn note_branch_profile(&mut self, pc: usize, taken_when: bool, arms: [(Edge, usize); 2]) {
        let Some((taken, not_taken)) = profile::branch_counts(self.buffer, pc) else {
            return;
        };
        let counts = if taken_when {
            [taken, not_taken]
        } else {
            [not_taken, taken]
        };
        let total = u64::from(taken) + u64::from(not_taken);
        let [(then, _), (otherwise, _)] = arms;
        if total < MIN_BRANCH_SAMPLES || then.block == otherwise.block {
            return;
        }
        self.func.branch_hints.insert(
            self.cur,
            BranchHint {
                then: then.block,
                otherwise: otherwise.block,
                then_prob: (counts[0] as f32 + 0.5) / (total as f32 + 1.0),
            },
        );
        if total < MIN_COLD_ARM_SAMPLES {
            return;
        }
        for ((edge, arm_pc), count) in arms.into_iter().zip(counts) {
            if count == 0 {
                self.cold_edges.insert((self.cur, edge.block));
            }
            let sole_entry = self
                .live
                .block_at(arm_pc)
                .is_some_and(|block| self.preds[block].len() == 1);
            if count == 0 && sole_entry {
                self.cold_blocks.insert(edge.block);
            }
        }
    }

    /// Whether the call at `pc` never ran though its function is hot.
    fn unreached_call(&self, pc: usize) -> bool {
        self.inline.depth == 0 && !(self.blocked)(pc) && profile::call_never_ran(self.buffer, pc)
    }

    /// Leaves for baseline, which profiles the path; the exit recompiles the unit.
    fn unreached(&mut self, pc: usize, next: usize) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        self.terminate(Terminator::Deopt {
            frame,
            unreached: true,
        });
        if next == pc {
            return Ok(Flow::Terminated);
        }
        self.cur = self.func.new_block();
        self.func.set_terminator(self.cur, Terminator::Unreachable);
        self.pending_return = Some(next);
        Ok(Flow::Next)
    }

    fn safepoint(&mut self, pc: usize) -> Result<(), String> {
        let frame = self.frame(pc, pc)?;
        self.effect_op(Op::Safepoint, &[], Some(frame));
        Ok(())
    }

    fn target(&self, ins: &Instruction, pc: usize) -> Result<usize, String> {
        let offset = ins
            .jump_offset()
            .ok_or_else(|| self.unsupported(ins, "has no jump target"))?;
        usize::try_from(pc as i64 + offset as i64)
            .map_err(|_| self.unsupported(ins, "jumps before the code"))
    }

    fn edge_to(&mut self, target: usize) -> Result<Edge, String> {
        let block = self
            .live
            .block_at(target)
            .ok_or_else(|| self.error(format!("jump to pc {target}, which starts no block")))?;
        let ir = self.ir_block[block]
            .ok_or_else(|| self.error(format!("jump to unreachable block {block}")))?;
        let mut args = Vec::new();
        if let Some(regs) = self.param_regs[block].clone() {
            for reg in regs {
                args.push(self.value_or_undef(reg));
            }
        }
        Ok(self.func.edge(ir, &args))
    }

    fn pool_constant(&self, value: Value) -> Option<SchemeValue<'gc>> {
        let ValueDef::Inst(inst) = self.func.value_def(value) else {
            return None;
        };
        match self.func.insts[inst].op {
            Op::Const(Constant::Pool { code, index }) if code == root() => {
                Some(self.buffer.constant(index as usize))
            }
            _ => None,
        }
    }

    /// `name in (library)` for a variable cell, else its printed form.
    fn variable_label(&mut self, variable: SchemeValue<'gc>) -> String {
        let names = self.var_names.get_or_insert_with(|| {
            crate::runtime::linklet::root_registry(self.ctx).variable_names()
        });
        names
            .get(&variable.bits())
            .cloned()
            .unwrap_or_else(|| format!("{variable}"))
    }

    /// Free variable `index` of a callee build's known entry closure, as a constant.
    /// Free variables are written only during construction.
    fn known_free_ref(&mut self, closure: Value, index: u32) -> Option<Value> {
        if self.known_free.is_empty() || Some(closure) != self.entry_closure {
            return None;
        }
        let value = *self.known_free.get(index as usize)?;
        Some(self.value_const(value))
    }

    /// The constant cell `var` names, from the pool or table.
    fn variable_constant(&self, var: Value) -> Option<SchemeValue<'gc>> {
        let var = self.resolved(var);
        if let Some(value) = self.pool_constant(var) {
            return Some(value);
        }
        let ValueDef::Inst(inst) = self.func.value_def(var) else {
            return None;
        };
        match self.func.insts[inst].op {
            Op::Const(Constant::Table(slot)) => self
                .func
                .heap_constants
                .get(slot as usize - 1)
                .copied()
                .filter(|value| value.is::<crate::runtime::variable::Variable>()),
            _ => None,
        }
    }

    fn fold_variable(&mut self, var: Value) -> Option<Value> {
        if !self.fold {
            return None;
        }
        let variable = self.variable_constant(var)?;
        let current = self.foldable_value(variable)?;
        self.folded_value(variable, current)
    }

    /// The fold value of a bound, unfired variable; [`folded_value`](Self::folded_value)
    /// registers the dependency, after any guard.
    fn foldable_value(&self, variable: SchemeValue<'gc>) -> Option<SchemeValue<'gc>> {
        if !variable.is::<crate::runtime::variable::Variable>() {
            return None;
        }
        let variable_ref = variable.downcast::<crate::runtime::variable::Variable>();
        let current = variable_ref.get();
        if current == SchemeValue::undefined() {
            return None;
        }
        if let Some(set) = variable_ref.watch.get()
            && set.is_invalid()
        {
            return None;
        }
        // A hot cell would change mid-compile or soon after, so keep live loads.
        if variable_ref.is_hot() {
            return None;
        }
        Some(current)
    }

    /// Records a dependency and returns the constant; `None` if this build already
    /// folded the cell to another value.
    fn folded_value(
        &mut self,
        variable: SchemeValue<'gc>,
        current: SchemeValue<'gc>,
    ) -> Option<Value> {
        let dep = crate::runtime::codegen::opt::ir::func::GlobalDep {
            variable,
            value: current,
        };
        match self.func.deps.iter().find(|d| d.variable == dep.variable) {
            Some(old) if old.value != dep.value => return None,
            Some(_) => {}
            None => {
                if log::log_enabled!(target: crate::heap::logging::JIT_LOG_TARGET, log::Level::Info)
                {
                    let name = self.variable_label(variable);
                    log::info!(
                        target: crate::heap::logging::JIT_LOG_TARGET,
                        "  opt: folded variable {name} = {} in {}",
                        inline::value_label(current),
                        self.label
                    );
                }
                self.func.deps.push(dep)
            }
        }
        let value = self.value_const(current);
        self.folded_from.insert(value, variable);
        Some(value)
    }

    /// Folds a global read through entry-closure free variable `index`, guarded by
    /// comparing the cell (other closures of this code may differ), with a load on
    /// mismatch.
    fn fold_free_variable(&mut self, pc: usize, var: Value) -> Result<Option<Value>, String> {
        // Free slots differ per clause and `free_cells` is one clause's, so leave
        // multi-clause loads unfolded.
        if !self.fold || self.inline.depth != 0 || self.is_case {
            return Ok(None);
        }
        let ValueDef::Inst(inst) = self.func.value_def(self.resolved(var)) else {
            return Ok(None);
        };
        let (index, closure) = match self.func.insts[inst].op {
            Op::LoadFree { index } => {
                let args = self.func.args(inst);
                (index, args.first().copied())
            }
            _ => return Ok(None),
        };
        if closure != self.entry_closure {
            return Ok(None);
        }
        let Some(&cell) = self.free_cells.get(index as usize) else {
            return Ok(None);
        };
        let Some(current) = self.foldable_value(cell) else {
            return Ok(None);
        };
        // Record descriptors and procedures help only as plain constants, so a cell
        // mismatch (rare) deopts, unless that already fired too often at this pc.
        let identity = current.is::<crate::runtime::record::Rtd>()
            || current.is::<crate::runtime::objectmodel::Closure>();
        if identity && !(self.blocked)(pc) {
            let frame = self.frame(pc, pc)?;
            let expected = self.value_const(cell);
            let same = self.value_op(Op::EqBits, &[var, expected], Type::Bool, None);
            self.guard_true(same, frame);
            if let Some(value) = self.folded_value(cell, current) {
                return Ok(Some(value));
            }
            let cell_value = self.check_class(var, ClassRef::VARIABLE, frame);
            let loaded = self.value_op(Op::LoadCell, &[cell_value], Type::Any, None);
            return Ok(Some(loaded));
        }
        // A mismatch falls back to a load, not a deopt: another closure reads its own
        // cell. Only the folded path registers the dependency.
        let frame = self.frame(pc, pc)?;
        let expected = self.value_const(cell);
        let same = self.value_op(Op::EqBits, &[var, expected], Type::Bool, None);
        let folded_block = self.func.new_block();
        let load_block = self.func.new_block();
        let join = self.func.new_block();
        let result = self.func.append_param(join, Type::Any);
        let then = self.func.edge(folded_block, &[]);
        let otherwise = self.func.edge(load_block, &[]);
        self.terminate(Terminator::Branch {
            cond: same,
            then,
            otherwise,
        });
        // A folded procedure's paths must agree on the code block so inlined guards fold;
        // the load path checks it and deopts on mismatch.
        let folded_code = current
            .is::<crate::runtime::objectmodel::Closure>()
            .then(|| {
                let closure = crate::runtime::objectmodel::Closure::from_value(current);
                self.code_for_heap(SchemeValue::from(
                    crate::runtime::objectmodel::Closure::code_block(closure),
                ))
            });
        self.cur = load_block;
        let cell_value = self.check_class(var, ClassRef::VARIABLE, frame);
        let loaded = self.value_op(Op::LoadCell, &[cell_value], Type::Any, None);
        let loaded = match folded_code {
            Some(code) => self.value_op(
                Op::CheckCode(code),
                &[loaded],
                Type::Closure(Some(code)),
                Some(frame),
            ),
            None => loaded,
        };
        let edge = self.func.edge(join, &[loaded]);
        self.terminate(Terminator::Jump(edge));
        self.cur = folded_block;
        // On dependency conflict the folded path also loads the cell.
        let folded = self.folded_value(cell, current);
        let value = match folded {
            Some(value) => value,
            None => {
                let frame = self.frame(pc, pc)?;
                let cell_value = self.check_class(var, ClassRef::VARIABLE, frame);
                let loaded = self.value_op(Op::LoadCell, &[cell_value], Type::Any, None);
                match folded_code {
                    Some(code) => self.value_op(
                        Op::CheckCode(code),
                        &[loaded],
                        Type::Closure(Some(code)),
                        Some(frame),
                    ),
                    None => loaded,
                }
            }
        };
        let edge = self.func.edge(join, &[value]);
        self.terminate(Terminator::Jump(edge));
        self.cur = join;
        Ok(Some(result))
    }

    /// An immediate, or a constant-table slot for a heap object.
    fn value_const(&mut self, value: SchemeValue<'gc>) -> Value {
        if !value.is_cell() {
            return self.bits(value.bits());
        }
        let slot = self.func.heap_constant(value);
        let ty = if value.is::<crate::runtime::objectmodel::Closure>() {
            // Type the constant with its code block so inlined-body guards fold.
            let closure = crate::runtime::objectmodel::Closure::from_value(value);
            let code = self.code_for_heap(SchemeValue::from(
                crate::runtime::objectmodel::Closure::code_block(closure),
            ));
            Type::Closure(Some(code))
        } else {
            Type::Any
        };
        self.value_op(Op::Const(Constant::Table(slot)), &[], ty, None)
    }

    fn reg(&self, r: u32) -> Result<Value, String> {
        if let Some(site) = &self.apply
            && r >= site.start
            && let Some(&value) = site.values.get((r - site.start) as usize)
        {
            return Ok(value);
        }
        self.state
            .get(r as usize)
            .copied()
            .flatten()
            .ok_or_else(|| self.error(format!("r{r} is read before it is written")))
    }

    fn regs(&self, range: std::ops::Range<u32>) -> Result<Vec<Value>, String> {
        range.map(|r| self.reg(r)).collect()
    }

    fn regs_of(&self, regs: &[u32]) -> Result<Vec<Value>, String> {
        regs.iter().map(|&r| self.reg(r)).collect()
    }

    fn set(&mut self, r: u32, value: Value) -> Result<(), String> {
        match self.state.get_mut(r as usize) {
            Some(slot) => {
                *slot = Some(value);
                Ok(())
            }
            None => Err(self.error(format!("r{r} is outside the frame"))),
        }
    }

    /// Binds a callee-frame value to `r`; values past the frame are never read.
    fn set_taken(&mut self, r: u32, value: Value) -> Result<(), String> {
        if r as usize >= self.state.len() {
            return Ok(());
        }
        self.set(r, value)
    }

    /// Register `r` or a placeholder, for joins where one path leaves it unset.
    fn value_or_undef(&mut self, r: u32) -> Value {
        match self.state.get(r as usize).copied().flatten() {
            Some(value) => value,
            None => self.undef(),
        }
    }

    /// Once a tail call's move writes register 1, frames would find the wrong code
    /// block, so frames up to the tail call resume at that first move; the moves are
    /// rerunnable. Any other instruction ends the window.
    fn note_tail_setup(&mut self, ins: &Instruction, pc: usize) {
        let writes_r1 = match ins {
            Instruction::OpMove(op) => op.dst.0 == 1,
            Instruction::OpMoveTwo(op) => op.dst1.0 == 1 || op.dst2.0 == 1,
            Instruction::OpLoadConstant(op) => op.dst.0 == 1,
            Instruction::OpLoadImmediate(op) => op.dst.0 == 1,
            Instruction::OpLoadRaw(op) => op.dst.0 == 1,
            Instruction::OpTailCall(_) | Instruction::OpTailApply(_) => return,
            _ => {
                self.tail_setup = None;
                return;
            }
        };
        if writes_r1 && self.tail_setup.is_none() {
            self.tail_setup = Some((pc, self.state.clone()));
        }
    }

    /// The frame for liveness at `live_pc` resuming at `state_pc`; see
    /// [`Self::note_tail_setup`].
    fn frame(&mut self, state_pc: usize, live_pc: usize) -> Result<FrameState, String> {
        // Frames hold bytecode registers, not `apply`'s spread arguments.
        let apply = self.apply.take();
        let frame = self.frame_with_setup(state_pc, live_pc);
        self.apply = apply;
        frame
    }

    fn frame_with_setup(&mut self, state_pc: usize, live_pc: usize) -> Result<FrameState, String> {
        let Some((at, regs)) = self.tail_setup.clone() else {
            return self.frame_here(state_pc, live_pc);
        };
        let current = std::mem::replace(&mut self.state, regs);
        let frame = self.frame_here(at, at);
        self.state = current;
        frame
    }

    fn frame_here(&mut self, state_pc: usize, live_pc: usize) -> Result<FrameState, String> {
        // Rest registers double as temporaries, so one written on this path is state.
        let rest = self.rest.or_else(|| {
            self.case_ranges
                .iter()
                .find(|(start, end, _)| live_pc >= *start && live_pc < *end)
                .and_then(|(_, _, rest)| *rest)
        });
        let live: Vec<u32> = self
            .live
            .live_at(live_pc)
            .ok_or_else(|| self.error(format!("no instruction at pc {live_pc}")))?
            .iter()
            .map(|r| r as u32)
            .filter(|&r| match rest {
                Some(rest) if r >= rest.base => {
                    self.state.get(r as usize).copied().flatten().is_some()
                }
                _ => true,
            })
            .collect();
        let closure = self.reg(1)?;
        let mut registers = Vec::with_capacity(live.len() + 1);
        for reg in live {
            let value = self.value_or_undef(reg);
            registers.push((reg, value));
        }
        if let Some(rest) = rest {
            for reg in rest.reg..rest.reg + rest.width() {
                registers.push((reg, self.reg(reg)?));
            }
        }
        Ok(self.func.push_frame(FrameStateData {
            stores: Vec::new(),
            code: root(),
            pc: state_pc as u32,
            closure,
            registers,
            parent: None,
            call_base: None,
            returned: None,
            rest,
            inline_site: None,
            virtuals: Vec::new(),
        }))
    }

    fn constant(&self, index: u32) -> Constant {
        let value = self.buffer.constant(index as usize);
        if value.is_cell() {
            Constant::Pool {
                code: root(),
                index,
            }
        } else {
            Constant::Bits(value.bits())
        }
    }

    fn bits(&mut self, bits: u64) -> Value {
        self.konst(Constant::Bits(bits))
    }

    fn undef(&mut self) -> Value {
        self.bits(SchemeValue::VALUE_UNDEFINED as u64)
    }

    fn false_test(&mut self, value: Value) -> Value {
        let false_value = self.bits(SchemeValue::VALUE_FALSE as u64);
        self.value_op(Op::EqBits, &[value, false_value], Type::Bool, None)
    }

    fn konst(&mut self, constant: Constant) -> Value {
        self.value_op(Op::Const(constant), &[], Type::Any, None)
    }

    fn terminate(&mut self, term: Terminator) {
        self.func.set_terminator(self.cur, term);
    }

    fn value_op(&mut self, op: Op, args: &[Value], ty: Type, frame: Option<FrameState>) -> Value {
        self.func
            .push_inst(self.cur, op, args, Some(ty), frame)
            .expect("an operation with a result returns one")
    }

    fn effect_op(&mut self, op: Op, args: &[Value], frame: Option<FrameState>) {
        self.func.push_inst(self.cur, op, args, None, frame);
    }

    fn unsupported(&self, ins: &Instruction, why: &str) -> String {
        self.error(format!("{} {why}", opcode_name(ins)))
    }

    fn error(&self, message: String) -> String {
        format!("pc {}: {message}", self.pc)
    }
}

const MAX_INLINE_VECTOR: usize = 16;

/// Most extras passed to an inlined variadic callee; deopt writes them past its
/// frame, which the prologue reserves.
pub(crate) const MAX_INLINED_EXTRAS: u32 = 8;

/// The most arguments a direct primitive wrapper takes.
const MAX_DIRECT_PRIM_ARGS: usize = 3;

const MAX_PACKED_PRIM_ARGS: usize = 32;

/// A primitive runs no Scheme code and writes no variable cell, except
/// `variable-set!`. Hash and fluid primitives are leaf helpers (no `MAY_CALL`),
/// so `passes/pea.rs` need not materialize objects around them.
fn prim_effects(prim: u32) -> Effects {
    use crate::runtime::codegen::opt::ir::inst::{EffectFlags, MemoryRanges, SemanticEffects};
    match Primitive::from_id(prim as u16) {
        Some(Primitive::VariableSet) => Effects::for_call(),
        Some(Primitive::HashRef2 | Primitive::HashRef3 | Primitive::HashContains) => {
            Effects::read(MemoryRegion::Heap, SemanticEffects::UNKNOWN).checked()
        }
        Some(Primitive::HashPlain) => Effects::read(MemoryRegion::Heap, SemanticEffects::UNKNOWN),
        Some(Primitive::HashPut | Primitive::HashTrySet) => Effects {
            flags: EffectFlags::CONTROL_DEPENDENT
                .union(EffectFlags::READS_MUTABLE)
                .union(EffectFlags::MAY_RAISE)
                .union(EffectFlags::ALLOCATES),
            depends_on: SemanticEffects::UNKNOWN,
            causes: SemanticEffects::UNKNOWN.union(SemanticEffects::TYPE_CHECK),
            reads: MemoryRanges::region(MemoryRegion::Heap),
            writes: MemoryRanges::region(MemoryRegion::Heap),
        },
        Some(Primitive::FluidRef) => {
            Effects::read(MemoryRegion::Runtime, SemanticEffects::FLUID).checked()
        }
        Some(Primitive::FluidSet) => Effects {
            flags: EffectFlags::CONTROL_DEPENDENT
                .union(EffectFlags::READS_MUTABLE)
                .union(EffectFlags::MAY_RAISE)
                .union(EffectFlags::ALLOCATES),
            depends_on: SemanticEffects::FLUID,
            causes: SemanticEffects::FLUID.union(SemanticEffects::TYPE_CHECK),
            reads: MemoryRanges::region(MemoryRegion::Runtime),
            writes: MemoryRanges::region(MemoryRegion::Runtime),
        },
        _ => Effects::for_primitive(),
    }
}

/// Why `prim` cannot use its direct wrapper with `argc` arguments, or `None`.
/// Variadic primitives use the packed slow path.
fn direct_prim_error(prim: u32, argc: usize) -> Option<String> {
    let name = Primitive::from_id(prim as u16)
        .map_or_else(|| format!("primitive {prim}"), |p| p.name().to_string());
    match PRIM_ARITY.get(prim as usize) {
        None => Some(format!("calls {name}, which is not a primitive")),
        // A variadic primitive takes any count through the packed helper.
        Some(&arity) if arity < 0 => (argc > MAX_PACKED_PRIM_ARGS).then(|| {
            format!("passes {argc} arguments to {name}, and a packed call takes at most {MAX_PACKED_PRIM_ARGS}")
        }),
        Some(_) if argc > MAX_DIRECT_PRIM_ARGS => Some(format!(
            "passes {argc} arguments to {name}, and a direct wrapper takes at most {MAX_DIRECT_PRIM_ARGS}"
        )),
        Some(&arity) if arity as usize != argc => Some(format!(
            "passes {argc} arguments to {name}, which takes {arity}"
        )),
        Some(_) => None,
    }
}

/// The blocks reachable from the entry without entering `skip`, in reverse
/// postorder.
fn lowering_order(live: &Liveness, skip: &HashSet<usize>, entry: usize) -> Vec<usize> {
    let blocks = live.blocks();
    let mut visited = vec![false; blocks.len()];
    reverse_postorder(
        entry,
        |block: usize| {
            let succs = blocks[block].successors.iter().copied();
            succs.filter(move |succ| !skip.contains(succ))
        },
        |block| !std::mem::replace(&mut visited[block], true),
    )
}

struct ForwardEntry {
    nvals: u32,
    rest: bool,
    frame: u32,
}

fn forward_entry(code: &[u8], pc: usize) -> Option<ForwardEntry> {
    match Instruction::decode_slice(code, pc)? {
        (Instruction::OpReturnPointValues(op), _, _) => Some(ForwardEntry {
            nvals: op.nvals.0,
            rest: false,
            frame: op.frame.0,
        }),
        (Instruction::OpReturnPointValuesRest(op), _, _) => Some(ForwardEntry {
            nvals: op.nvals.0,
            rest: true,
            frame: op.frame.0,
        }),
        _ => None,
    }
}

fn opcode_name(ins: &Instruction) -> String {
    format!("{ins:?}")
        .chars()
        .take_while(|c| c.is_alphanumeric() || *c == '_')
        .collect()
}

#[cfg(test)]
mod hash_fluid_effects_tests {
    use super::*;
    use crate::runtime::codegen::opt::ir::inst::EffectFlags;

    /// The hash and fluid helpers never call Scheme, so a `CallPrim` of
    /// one is not a continuation hazard for escape analysis.
    #[test]
    fn hash_and_fluid_prims_do_not_call() {
        for prim in [
            Primitive::HashRef2,
            Primitive::HashRef3,
            Primitive::HashContains,
            Primitive::HashPut,
            Primitive::HashTrySet,
            Primitive::HashPlain,
            Primitive::FluidRef,
            Primitive::FluidSet,
        ] {
            let effects = prim_effects(prim.id() as u32);
            assert!(
                !effects.flags.contains(EffectFlags::MAY_CALL),
                "{prim:?} must not be marked MAY_CALL"
            );
        }
    }

    /// Mutating helpers must write; readers must not.
    #[test]
    fn writers_write_and_readers_do_not() {
        for prim in [
            Primitive::HashRef2,
            Primitive::HashContains,
            Primitive::HashPlain,
            Primitive::FluidRef,
        ] {
            assert!(prim_effects(prim.id() as u32).writes.is_empty(), "{prim:?}");
        }
        for prim in [
            Primitive::HashPut,
            Primitive::HashTrySet,
            Primitive::FluidSet,
        ] {
            assert!(
                !prim_effects(prim.id() as u32).writes.is_empty(),
                "{prim:?}"
            );
        }
    }
}
