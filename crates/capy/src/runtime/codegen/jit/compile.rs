//! The tier-up driver and the compiler.

use std::collections::HashMap;
use std::io;
use std::sync::atomic::Ordering::{AcqRel, Acquire, Relaxed, Release};

use bytecodegen::OperandWidth;
use onlineasm::Label;

use super::super::addr::BytecodePc;
use super::super::emission::{Emission, Layout, Linked};
use super::super::image::LoadedImage;
use super::super::import::{BlockAddrs, ImportKey, RuntimeSym};
use super::super::lazy::ErasedCell;
use super::super::lazy::edge::encode_jump;
use super::super::masm::{HeaderTarget, Livemask, Masm, SymbolKind, TOPLINK_TO_IMAGE_START};
use super::super::opt::OptimizingCompiler;
use super::super::recorder::{self, Invalidation, NotCompiled, describe::AddrRow};
use super::super::template::emit;
use super::super::template_image::{declare_slow_paths, ensure_loaded};
use super::super::unit::{Annotation, CodeUnit, Listing, OptInfo, PublishedCode, Tier};
use super::config::{Bisect, COMPILES, OPT_BUILD_FAILURES, OPT_INSTALLS, bisect};
use super::context::{DecodedInstruction, JitTemplateContext, ProcTargets, ProfileSpec};
use super::entry::emit_optimized_redirect;
use super::registry::{DataRange, InstructionRange, NEXT_ID, ResumeTable};
use crate::bytecode::def::{self, MV_ERROR, OpcodeId};
use crate::heap::{Gc, barrier};
use crate::runtime::MutationContext;
use crate::runtime::code_memory::code_memory;
use crate::runtime::gdb_jit::{self, SourceLine};
use crate::runtime::objectmodel::{CodeBlock, CodeBuffer, CodeImage, Value};
use crate::runtime::sabi::{self, RpCompactHeader};
use crate::utils::flags;
use mmtk::util::Address;

pub(crate) fn compile_allowed<'gc>(
    ctx: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    partition: super::super::cache::Partition,
) -> bool {
    // Promotion asks this on every hot call, so the label is built only for a
    // refusal that is logged.
    let label = || crate::runtime::objectmodel::proc::procedure_label(code_block);
    let tier = match partition {
        super::super::cache::Partition::Optimizing => Tier::Optimizing,
        _ => Tier::Baseline,
    };
    let refuse = |why: NotCompiled<'_>| {
        if recorder::on() {
            recorder::not_compiled(ctx, code_block, tier, why);
        }
    };

    if partition == super::super::cache::Partition::Optimizing
        && crate::runtime::objectmodel::proc::DebugInfo::keeps_frames(code_block)
    {
        refuse(NotCompiled::KeepsFrames);
        return false;
    }

    if !super::super::cache::admit(partition, 0) {
        log::info!(target: crate::heap::logging::JIT_LOG_TARGET, "skip {} (over the code budget)", label());
        refuse(NotCompiled::OverCodeBudget);

        return false;
    }
    match bisect(NEXT_ID.load(Relaxed), || {
        code_block.metadata.get().to_string()
    }) {
        Bisect::Allowed => true,
        Bisect::PastLimit(limit) => {
            log::info!(
                target: crate::heap::logging::JIT_LOG_TARGET,
                "skip {} (past CAPY_JIT_LIMIT={limit})",
                label()
            );
            refuse(NotCompiled::PastLimit(limit));

            false
        }
        Bisect::FilteredOut => {
            log::info!(target: crate::heap::logging::JIT_LOG_TARGET, "jit: skip {} (filtered out)", label());
            refuse(NotCompiled::FilteredOut);

            false
        }
    }
}

pub(crate) fn log_tier_up_request<'gc>(
    ctx: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    tier: Tier,
    heat: u32,
    threshold: u32,
    id: usize,
) {
    if recorder::on() {
        recorder::tier_up(ctx, code_block, tier, heat, threshold, id);
    }
    let label = crate::runtime::objectmodel::proc::procedure_label(code_block);
    log::info!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "tier-up {label} (heat={heat} threshold={threshold})"
    );
    log::info!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "#{id}: {label} ({} bytes of bytecode)",
        code_block.code().len()
    );

    if log::log_enabled!(target: crate::heap::logging::JIT_LOG_TARGET, log::Level::Debug) {
        let code = code_block.code();
        let mut pc = 0;
        while let Some((instruction, _, len)) = def::Instruction::decode_slice(code, pc) {
            log::debug!(target: crate::heap::logging::JIT_LOG_TARGET, "  {pc:4}: {instruction:?}");
            pc += len;
            if pc >= code.len() {
                break;
            }
        }
    }
}

/// The live mask of return point `mask` (an aux-pool entry: bit `j` for
/// `fp[j]`, bits 0 and 1 unused) in header form: bit `i` for `fp[i + 1]`,
/// the closure always live.
fn header_mask(pool: &[u32], mask: u32) -> Vec<u64> {
    // A pool entry's first word counts the words that follow.
    let entry = &pool[mask as usize..];
    let nwords = entry[0] as usize;
    let mut bits = vec![1u64];
    for (word, &word_bits) in entry[1..=nwords].iter().enumerate() {
        let mut word_bits = word_bits;
        if word == 0 {
            word_bits &= !0b11;
        }
        while word_bits != 0 {
            let slot = word * 32 + word_bits.trailing_zeros() as usize;
            let bit = slot - 1;
            if bits.len() <= bit / 64 {
                bits.resize(bit / 64 + 1, 0);
            }
            bits[bit / 64] |= 1 << (bit % 64);
            word_bits &= word_bits - 1;
        }
    }
    bits
}

fn bit_length(bits: &[u64]) -> usize {
    bits.iter()
        .enumerate()
        .rev()
        .find(|(_, word)| **word != 0)
        .map_or(0, |(index, word)| {
            index * 64 + 64 - word.leading_zeros() as usize
        })
}

fn is_return_point(op: OpcodeId) -> bool {
    matches!(op, OpcodeId::OpReturnPoint | OpcodeId::OpReturnPointForward)
}

fn next_may_elide(op: OpcodeId) -> bool {
    !matches!(op, OpcodeId::OpRestRef | OpcodeId::OpReturnPoint)
}

fn falls_through(instructions: &[(usize, OpcodeId, OperandWidth, usize)], index: usize) -> bool {
    let (pc, op, _, len) = instructions[index];
    match instructions.get(index + 1) {
        Some((next_pc, next_op, _, _)) => {
            *next_pc == pc + len && !is_return_point(*next_op) && next_may_elide(op)
        }
        None => false,
    }
}

pub(crate) struct CompileRequest<'a, 'gc> {
    pub(crate) code: &'a [u8],
    pub(crate) md: Address,
    pub(crate) pool: &'a [u32],
    /// The procedure's `file:line:col` for the image symbol.
    pub(crate) label: Option<&'a str>,
    /// The procedure, rooted by the caller for the whole build.
    pub(crate) code_block: Gc<'gc, CodeBlock<'gc>>,
    /// The closure whose entry requested the compile, when known. Only
    /// Tier 2 reads it (to fold globals through its free variables).
    pub(crate) closure: Option<Gc<'gc, crate::runtime::objectmodel::proc::Closure<'gc>>>,
    pub(crate) mutation: MutationContext<'gc>,
}

pub(crate) trait TierCompiler: Send + Sync {
    fn tier(&self) -> Tier;

    fn build<'a, 'gc>(
        &self,
        req: &CompileRequest<'a, 'gc>,
        masm: &mut Masm,
    ) -> io::Result<Option<BuiltUnit<'gc>>>;
}

/// The baseline compiler. It uses the interpreter's templates with operands as
/// immediates and builds one image per procedure ([`build_image`]).
pub(crate) struct BaselineCompiler;

impl TierCompiler for BaselineCompiler {
    fn tier(&self) -> Tier {
        Tier::Baseline
    }

    fn build<'a, 'gc>(
        &self,
        req: &CompileRequest<'a, 'gc>,
        masm: &mut Masm,
    ) -> io::Result<Option<BuiltUnit<'gc>>> {
        build_image(
            req.mutation,
            masm,
            req.code_block,
            req.code,
            req.md,
            req.pool,
            req.label,
        )
    }
}

pub(crate) fn compiler_for(tier: Tier) -> Option<Box<dyn TierCompiler>> {
    match tier {
        Tier::Baseline => Some(Box::new(BaselineCompiler)),
        Tier::Optimizing => Some(Box::new(OptimizingCompiler)),
        Tier::Lbbv | Tier::Trace => None,
    }
}

/// Lost the race with a write to a folded global; not a compiler failure.
#[derive(Debug)]
struct FoldedGlobalChanged;

impl std::fmt::Display for FoldedGlobalChanged {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("a global that the unit folded changed during the compile")
    }
}

impl std::error::Error for FoldedGlobalChanged {}

/// Record the outcome of a Tier 2 build for `code_block`. A finished unit is
/// installed as the block's optimized code. Any other outcome leaves the
/// block on baseline code, and `Failed` is terminal.
pub(crate) fn finish_optimized<'gc>(
    mutator: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    id: usize,
    generation: super::super::install::Generation,
    result: Result<BuiltUnit<'gc>, ()>,
) {
    if code_block.optimized_before_reload() {
        let _ = code_block.abort_opt(generation);
        return;
    }
    let mut raced = false;
    let installed = match result {
        Ok(built) => install_optimized(mutator, code_block, built, id, generation).map_err(|err| {
            raced = err
                .get_ref()
                .is_some_and(|inner| inner.is::<FoldedGlobalChanged>());
            log::warn!(
                target: crate::heap::logging::JIT_LOG_TARGET,
                "job #{id} cannot install optimized code: {err}"
            );
            if recorder::on() {
                recorder::not_compiled(
                    mutator,
                    code_block,
                    Tier::Optimizing,
                    NotCompiled::InstallFailed(&err.to_string()),
                );
            }
        }),
        Err(()) => Err(()),
    };
    if installed.is_err() {
        // A failed build may be transient (install race, worker panic or eviction), so
        // retry up to `MAX_RECOMPILES` times before leaving the procedure on baseline.
        if flags::jit_stats() && !raced {
            OPT_BUILD_FAILURES.fetch_add(1, Relaxed);
        }
        let next = code_block.fail_opt(generation);
        log::warn!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            "job #{id}: optimized build failed; state {next:?}"
        );
    }
}

fn install_optimized<'gc>(
    mutator: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    built: BuiltUnit<'gc>,
    id: usize,
    generation: super::super::install::Generation,
) -> io::Result<()> {
    let BuiltUnit {
        tier,
        loaded,
        rows,
        entry_addr,
        cells,
        ranges,
        code_start,
        annotations,
        data,
        slows_start_off,
        end_off,
        owner_at,
        opt,
        constants,
        dependencies,
        class_dependencies,
        generic_dependencies,
        addr_rows,
    } = built;
    let opt: OptInfo = opt.ok_or_else(|| io::Error::other("an optimized build has no OptInfo"))?;
    let cold_generic = opt.generic_cold;
    // `invalidate` retargets the entry jump with one live store that cannot be undone, so every
    // condition it needs is checked here, before anything is published.
    {
        let entry = opt.entry_jump.get();
        let base = loaded.base();
        if encode_jump(base + opt.entry_jump, base + opt.reheal).is_none() {
            return Err(io::Error::other(
                "the re-heal stub is out of range of the entry jump",
            ));
        }
        if entry % 4 != 0 || entry + 4 > loaded.span().size() {
            return Err(io::Error::other(
                "the entry jump is not a patchable word of the unit",
            ));
        }
    }
    if code_block.machine.load(Acquire).is_none() {
        return Err(io::Error::other("no baseline unit to fall back to"));
    }
    let perf_start = loaded.base().as_usize() + code_start;
    let perf_end = loaded.base().as_usize() + end_off;
    let mut unit = CodeUnit::new(
        tier,
        loaded,
        entry_addr,
        ResumeTable::new(
            rows,
            cells,
            BlockAddrs {
                bytecode: code_block.buffer.entry() as usize,
                metadata: code_block.buffer.metadata() as usize,
                pool: code_block.buffer.pool().as_ptr() as usize,
            },
        ),
        id,
        Address::from_ptr(code_block.buffer.entry()),
        Listing {
            code_start,
            ranges,
            annotations,
            data,
            slows_start: slows_start_off,
            code_end: end_off,
        },
    );
    unit.generation = generation;
    unit.opt = Some(opt);

    for dependency in &dependencies {
        let variable = dependency
            .variable
            .downcast::<crate::runtime::variable::Variable>();
        if variable.get() != dependency.value {
            variable.mark_hot();
            return Err(io::Error::other(FoldedGlobalChanged));
        }
    }
    // The baseline image is read now, from the block that keeps it alive.
    let baseline = code_block
        .machine
        .get()
        .ok_or_else(|| io::Error::other("no baseline unit to fall back to"))?;
    let mut refs = Vec::with_capacity(constants.len() + 2);
    refs.push(Value::from(baseline));
    refs.extend(constants.iter().copied());
    refs.push(match code_block.optimized.load(Acquire) {
        Some(previous) if !flags::jit_stable_entry() => Value::from(previous),
        _ => Value::null(),
    });
    let owner = CodeImage::alloc(mutator, PublishedCode::Unit(unit), &refs);
    let unit = CodeUnit::of_image(owner).expect("an owner of a unit holds one");
    unit.resume.bind();
    let slot_addr = owner.address().as_usize() as u64;
    unit.image
        .patch_unpublished(owner_at, &slot_addr.to_ne_bytes())?;

    for dependency in &dependencies {
        let (variable, folded) = (dependency.variable, dependency.value);
        let variable = variable.downcast::<crate::runtime::variable::Variable>();

        if variable.get() != folded {
            variable.mark_hot();
            return Err(io::Error::other(FoldedGlobalChanged));
        }
        let set = variable.watch_set(mutator);
        let registered = crate::runtime::watchpoint::WatchpointSet::add(
            set,
            mutator,
            crate::runtime::watchpoint::Dependent::code(code_block, owner),
        );
        std::sync::atomic::fence(AcqRel);
        if !registered || variable.get() != folded {
            variable.mark_hot();
            return Err(io::Error::other(FoldedGlobalChanged));
        }
    }

    for dependency in &class_dependencies {
        let value = dependency.class;
        if dependency.kind == crate::runtime::codegen::opt::ir::func::ClassDepKind::Record {
            let Some(rtd) = value.try_as::<crate::runtime::record::Rtd>() else {
                return Err(io::Error::other(
                    "a record dependency is not a record type descriptor",
                ));
            };
            let set = crate::runtime::record::Rtd::watch_set(rtd, mutator);
            let registered = crate::runtime::watchpoint::WatchpointSet::add(
                set,
                mutator,
                crate::runtime::watchpoint::Dependent::code(code_block, owner),
            );
            std::sync::atomic::fence(AcqRel);
            if !registered || set.is_invalid() {
                return Err(io::Error::other(
                    "a record type that the unit specialized is being migrated",
                ));
            }
            continue;
        }
        let Some(class) = value.try_as::<crate::runtime::objectmodel::class::ClassDescriptor>()
        else {
            return Err(io::Error::other(
                "a class dependency is not a class descriptor",
            ));
        };
        let id = crate::heap::object::ClassId::new(dependency.id)
            .ok_or_else(|| io::Error::other("a class dependency names no class"))?;
        let current = crate::runtime::objectmodel::class::class_table(mutator).lookup(id);

        use crate::runtime::codegen::opt::ir::func::ClassDepKind;
        let stamp_now =
            |class: &crate::runtime::objectmodel::class::ClassDescriptor| match dependency.kind {
                ClassDepKind::Subtree => class.subclass_stamp(),
                ClassDepKind::Layout | ClassDepKind::Protocol(_) => class.layout_stamp(),
                ClassDepKind::Target => class.protocol_generation(),
                ClassDepKind::Record => unreachable!("handled above"),
            };
        // A protocol assumption has no stamp, so decide it again under the
        // current set, which a change replaces before any later fill reads it.
        let holds = |class| match dependency.kind {
            ClassDepKind::Protocol(op) => {
                crate::runtime::objectmodel::class::ic::protocol_is_plain(mutator, class, op)
            }
            ClassDepKind::Layout | ClassDepKind::Subtree | ClassDepKind::Target => true,
            ClassDepKind::Record => unreachable!("handled above"),
        };
        if current.map(|current| current.as_ptr()) != Some(class.as_ptr())
            || stamp_now(&class) != dependency.stamp
            || !holds(class)
        {
            return Err(io::Error::other(
                "a class that the unit specialized changed during the compile",
            ));
        }
        let set = match dependency.kind {
            ClassDepKind::Subtree => class.subclass_wp(),
            ClassDepKind::Layout => class.redefinition_wp(),
            ClassDepKind::Protocol(_) | ClassDepKind::Target => class.slot_protocol_wp(),
            ClassDepKind::Record => unreachable!("handled above"),
        };

        let registered = crate::runtime::watchpoint::WatchpointSet::add(
            set,
            mutator,
            crate::runtime::watchpoint::Dependent::code(code_block, owner),
        );
        std::sync::atomic::fence(AcqRel);
        if !registered || set.is_invalid() || stamp_now(&class) != dependency.stamp {
            return Err(io::Error::other(
                "a class that the unit specialized was redefined during the compile",
            ));
        }
    }

    for dependency in &generic_dependencies {
        let Some(generic) = crate::runtime::objectmodel::class::generic_descriptor_from_value(
            mutator,
            dependency.generic,
        ) else {
            return Err(io::Error::other(
                "a generic dependency is not a generic procedure",
            ));
        };
        let set = generic.change_wp();
        let registered = crate::runtime::watchpoint::WatchpointSet::add(
            set,
            mutator,
            crate::runtime::watchpoint::Dependent::code(code_block, owner),
        );
        std::sync::atomic::fence(AcqRel);
        if !registered || generic.epoch() != dependency.epoch || dependency.epoch & 1 == 1 {
            return Err(io::Error::other(
                "a generic the unit devirtualized changed during the compile",
            ));
        }
    }
    barrier::field!(Gc::write(mutator, code_block), CodeBlock, optimized)
        .atomic_swap(Some(owner), Release);
    code_block.entry.publish(unit.entry);
    if unit
        .opt
        .as_ref()
        .is_some_and(|opt| opt.invalid.load(Acquire) != 0)
    {
        if let Some(baseline) = code_block.baseline_entry.entry(Acquire) {
            let _ = code_block.entry.replace(unit.entry, baseline);
        } else {
            code_block.entry.reset_if(unit.entry);
        }
        return Err(io::Error::other(
            "the unit was invalidated while it was installed",
        ));
    }
    if !code_block.commit_opt(generation) {
        if let Some(baseline) = code_block.baseline_entry.entry(Acquire) {
            let _ = code_block.entry.replace(unit.entry, baseline);
        } else {
            code_block.entry.reset_if(unit.entry);
        }
        return Err(io::Error::other("the install was retired while it ran"));
    }

    if recorder::on() {
        let codes: Vec<Gc<'gc, CodeBlock<'gc>>> = unit
            .opt
            .as_ref()
            .map(|opt| {
                opt.code_slots
                    .iter()
                    .map(|&slot| {
                        owner
                            .ref_value(slot as usize)
                            .and_then(|value| value.try_as::<CodeBlock>())
                            .unwrap_or(code_block)
                    })
                    .collect()
            })
            .unwrap_or_default();
        recorder::installed(mutator, code_block, unit, &codes, &addr_rows);
    }
    super::super::image::publish_perf_map_range(
        &crate::runtime::objectmodel::proc::procedure_label(code_block),
        perf_start,
        perf_end,
    );
    if crate::runtime::profile::armed()
        && let Some(opt) = unit.opt.as_ref()
    {
        let base = unit.image.base().as_usize() as u64;
        let sites = crate::runtime::profile::maps::return_site_labels(&opt.return_sites, |slot| {
            owner
                .ref_value(slot as usize)
                .and_then(|value| value.try_as::<CodeBlock>())
        });
        crate::runtime::profile::maps::publish_optimized(
            base,
            perf_end as u64,
            crate::runtime::objectmodel::proc::procedure_name(code_block)
                .unwrap_or_else(|| String::from("<anonymous>")),
            sites,
        );
    }
    if flags::jit_stats() {
        COMPILES.fetch_add(1, Relaxed);
        OPT_INSTALLS.fetch_add(1, Relaxed);
    }
    log::info!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "#{id}: installed optimized code for {}",
        crate::runtime::objectmodel::proc::procedure_label(code_block)
    );
    log::debug!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "#{id}: {}: optimized entry at {:#x} ({} bytes)",
        crate::runtime::objectmodel::proc::procedure_label(code_block),
        unit.entry,
        unit.image.code_size()
    );
    if cold_generic {
        retire_cold_unit(mutator, code_block, owner);
    }
    Ok(())
}

/// Max cold-cache retirements per block.
pub(crate) const MAX_COLD_RETRIES: u32 = 6;

fn retire_cold_unit<'gc>(
    ctx: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    owner: Gc<'gc, CodeImage<'gc>>,
) {
    let retries = code_block.cold_retries.load(Relaxed);
    if retries >= MAX_COLD_RETRIES {
        return;
    }
    code_block.cold_retries.store(retries + 1, Relaxed);
    let _ = invalidate_optimized(ctx, code_block, owner, Invalidation::ColdGeneric);
}

pub(crate) fn invalidate_optimized<'gc>(
    ctx: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    owner: Gc<'gc, CodeImage<'gc>>,
    why: Invalidation,
) -> Option<super::super::install::Generation> {
    let unit = CodeUnit::of_image(owner)?;
    let opt = unit.opt.as_ref()?;

    if opt.invalid.load(Acquire) != 0 {
        return None;
    }
    opt.invalid.store(1, std::sync::atomic::Ordering::Release);
    if recorder::on() {
        recorder::invalidated(ctx, code_block, unit.id, why);
    }
    let generation = unit.generation;
    let mut retired = None;

    if code_block
        .optimized
        .load(Acquire)
        .map(|current| current.as_ptr())
        == Some(owner.as_ptr())
    {
        match code_block.baseline_entry.entry(Acquire) {
            Some(baseline) => {
                let _ = code_block.entry.replace(unit.entry, baseline);
            }
            None => code_block.entry.reset_if(unit.entry),
        }

        if flags::jit_stable_entry() {
            // A live frame may still run this image, and this may be its last
            // strong reference: concurrent marking has to see it first.
            Gc::write(ctx, code_block);
            let _ = code_block
                .optimized
                .compare_exchange(Some(owner), None, AcqRel, Acquire);
        }

        if code_block.retire_opt(generation) {
            retired = Some(generation);
        }
    }
    let base = unit.image.base();
    let word = encode_jump(base + opt.entry_jump, base + opt.reheal).expect(
        "checked when the unit was installed: the re-heal stub is within a jump of the entry",
    );
    let mut span = unit.image.span();
    // The one store that retargets the entry. A failure would leave the
    // entry running invalid code, so it is not recoverable.
    code_memory()
        .patch_live_u32(&mut span, opt.entry_jump.get(), word)
        .expect("checked when the unit was installed: the entry jump is a patchable word");
    retired
}

/// A compiled unit built by a [`TierCompiler`], awaiting [`attach`] on a mutator
/// thread. A unit with [`OptInfo`] is installed by `install_optimized` instead.
pub(crate) struct BuiltUnit<'gc> {
    pub(crate) tier: Tier,
    pub(crate) loaded: LoadedImage,
    pub(crate) rows: Vec<(BytecodePc, Address)>,
    pub(crate) entry_addr: Address,
    pub(crate) cells: Box<[ErasedCell]>,
    pub(crate) ranges: Vec<InstructionRange>,
    /// Image offset where the code starts, past the owner word.
    pub(crate) code_start: usize,
    /// LIR/IR comments at machine-code offsets, sorted by offset.
    pub(crate) annotations: Vec<Annotation>,
    pub(crate) data: Vec<DataRange>,
    pub(crate) slows_start_off: usize,
    pub(crate) end_off: usize,
    /// Image offset of the owner word, which [`attach`] patches.
    pub(crate) owner_at: usize,
    /// Tier 2 metadata, `None` for baseline units.
    pub(crate) opt: Option<OptInfo>,
    /// Constant-table values, in reference-slot order. Empty for baseline
    /// units.
    pub(crate) constants: Vec<Value<'gc>>,
    /// Watchpoint assumptions the install registers. Empty for baseline.
    pub(crate) dependencies: Vec<super::super::unit::Dependency<'gc>>,
    /// Class layout assumptions the install registers. Empty for baseline.
    pub(crate) class_dependencies: Vec<super::super::unit::ClassDependency<'gc>>,
    pub(crate) generic_dependencies: Vec<super::super::unit::GenericDependency<'gc>>,
    /// Machine-code offsets and the source they come from, kept only while recording.
    pub(crate) addr_rows: Vec<AddrRow>,
}

pub(crate) fn attach<'gc>(
    mutator: MutationContext<'gc>,
    buffer: Gc<'gc, CodeBuffer<'gc>>,
    built: BuiltUnit<'gc>,
    id: usize,
) -> io::Result<()> {
    super::super::reclaim::drain();
    let BuiltUnit {
        tier,
        loaded,
        rows,
        entry_addr,
        cells,
        ranges,
        code_start,
        annotations,
        data,
        slows_start_off,
        end_off,
        owner_at,
        opt,
        constants,
        dependencies,
        class_dependencies,
        generic_dependencies,
        addr_rows: _,
    } = built;
    debug_assert!(
        constants.is_empty()
            && dependencies.is_empty()
            && class_dependencies.is_empty()
            && generic_dependencies.is_empty(),
        "baseline units carry no constant table or watchpoint assumptions"
    );
    let block_addrs = BlockAddrs {
        bytecode: buffer.entry() as usize,
        metadata: buffer.metadata() as usize,
        pool: buffer.pool().as_ptr() as usize,
    };
    let mut unit = CodeUnit::new(
        tier,
        loaded,
        entry_addr,
        ResumeTable::new(rows, cells, block_addrs),
        id,
        Address::from_ptr(buffer.entry()),
        Listing {
            code_start,
            ranges,
            annotations,
            data,
            slows_start: slows_start_off,
            code_end: end_off,
        },
    );
    unit.opt = opt;

    // The owner holds the unit. Its slot never moves, and its address goes
    // into the code's header before the code is published.
    let owner = CodeImage::alloc(mutator, PublishedCode::Unit(unit), &[]);
    let unit = CodeUnit::of_image(owner).expect("an owner of a unit holds one");
    // The unit sits where it stays: its cells can point at its table.
    unit.resume.bind();
    let slot_addr = owner.address().as_usize() as u64;
    unit.image
        .patch_unpublished(owner_at, &slot_addr.to_ne_bytes())?;
    buffer.built.set(Gc::write(mutator, buffer), Some(owner));
    Ok(())
}

fn publish<'gc>(mutator: MutationContext<'gc>, code_block: Gc<'gc, CodeBlock<'gc>>) -> bool {
    let Some(owner) = code_block.buffer.built.get() else {
        return false;
    };
    let unit = CodeUnit::of_image(owner).expect("a built owner holds a unit");
    if crate::runtime::profile::armed() || flags::jit_gdb() {
        let base = unit.image.base().as_usize() as u64;
        crate::runtime::profile::maps::publish_jit(
            base,
            base.wrapping_add(unit.listing.code_end as u64),
            unit.listing.slows_start as u32,
            unit.listing
                .ranges
                .iter()
                .map(|range| (range.offset as u32, range.pc as u32))
                .collect(),
            unit.constant_pointer.as_usize() as u64,
            code_block.srcmap.get(),
            code_block.metadata.get(),
        );
    }
    barrier::field!(Gc::write(mutator, code_block), CodeBlock, machine)
        .atomic_swap(Some(owner), Release);
    // Publish the resume table before the entry: a resume that observes the
    // entry then always finds the table.
    code_block.baseline_entry.publish(unit.entry);
    code_block.entry.publish(unit.entry);
    if flags::jit_stats() {
        COMPILES.fetch_add(1, Relaxed);
    }
    if recorder::on() {
        let rows = recorder::describe::baseline_rows(code_block, &unit.listing.ranges);
        recorder::installed(mutator, code_block, unit, &[code_block], &rows);
    }
    super::dump::maybe_dump(code_block);
    true
}

pub(crate) fn poison(code_block: Gc<'_, CodeBlock<'_>>) {
    code_block.entry.poison();
}

/// Take the right to install `code_block`'s attached code, once.
fn claim_install(code_block: Gc<'_, CodeBlock<'_>>) -> bool {
    code_block.commit_baseline(code_block.install.generation())
}

/// Install the code attached to `code_block`'s buffer if the compile is done,
/// without blocking. Returns whether the block has code now or is marked never
/// to get any.
pub(crate) fn install<'gc>(
    mutator: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
) -> bool {
    if code_block.entry.is_decided(Acquire) {
        return true;
    }
    let buffer = code_block.buffer;
    if buffer.build_failed.load(Acquire) {
        poison(code_block);
        return true;
    }
    if buffer.built.is_none() || !claim_install(code_block) {
        return code_block.entry.is_decided(Acquire);
    }
    if !publish(mutator, code_block) {
        poison(code_block);
    }
    true
}

/// Compile `code_block` on the calling thread and install its code. Returns
/// `Ok` without compiling when the procedure already has code, is marked
/// never to get any, or has a compile pending elsewhere.
pub fn compile<'gc>(
    mutator: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
) -> io::Result<()> {
    if code_block.entry.is_decided(Acquire) || !claim_compile(code_block) {
        return Ok(());
    }
    let id = NEXT_ID.fetch_add(1, Relaxed);
    let result = compile_claimed(mutator, code_block, &BaselineCompiler, id);
    if result.is_err() {
        poison(code_block);
    }
    result
}

/// Take the right to compile `code_block`: one claim per procedure, held
/// until its code is installed. A second image would replace the first's
/// owner while closures healed to the first still jump into it.
pub(crate) fn claim_compile(code_block: Gc<'_, CodeBlock<'_>>) -> bool {
    code_block.claim_baseline_compile().is_some()
}

/// Build, attach and install `code_block`'s code on the calling thread.
/// The caller holds the compile claim. An `Err` leaves the block unbuilt
/// for the caller to poison.
pub(crate) fn compile_claimed<'gc>(
    mutator: MutationContext<'gc>,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    compiler: &dyn TierCompiler,
    id: usize,
) -> io::Result<()> {
    // Compiled code jumps into the interpreter image.
    if ensure_loaded().is_none() {
        return Err(io::Error::other("no interpreter image to jump into"));
    }
    let buffer = code_block.buffer;
    let label = Some(crate::runtime::objectmodel::proc::procedure_label(
        code_block,
    ));
    let request = CompileRequest {
        code: code_block.code(),
        md: Address::from_ptr(buffer.metadata()),
        pool: buffer.pool(),
        label: label.as_deref(),
        code_block,
        closure: None,
        mutation: mutator,
    };
    let mut masm = Masm::new();
    let Some(built) = compiler.build(&request, &mut masm)? else {
        // Over the per-block limit: never retry.
        poison(code_block);
        return Ok(());
    };
    attach(mutator, buffer, built, id)?;
    if claim_install(code_block) && !publish(mutator, code_block) {
        poison(code_block);
    }
    Ok(())
}

/// Build (but do not publish) the image for live code
fn build_image<'gc>(
    ctx: MutationContext<'gc>,
    masm: &mut Masm,
    code_block: Gc<'gc, CodeBlock<'gc>>,
    code: &[u8],
    md: Address,
    pool: &[u32],
    label: Option<&str>,
) -> std::io::Result<Option<BuiltUnit<'gc>>> {
    let entry = code.as_ptr();
    let constant_pointer = Address::from_ptr(entry);
    let display = label.unwrap_or("<unknown procedure>");

    log::debug!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "{display}: pool={} words",
        pool.len()
    );

    let mut instructions = Vec::new();
    let mut pc = 0;
    while pc < code.len() {
        // SAFETY: the code was verified when it was loaded.
        let (width, op, _) = unsafe { def::decode_header(entry.add(pc)) };
        let len = unsafe { def::instruction_size(entry.add(pc)) };
        instructions.push((pc, op, width, len));
        pc += len;
    }

    masm.reset();
    masm.bind_block(entry as usize, md.as_usize());
    let paths = declare_slow_paths(masm);
    let start = masm.label();
    masm.bind(start);
    // The chunk header: the owner import, filled at publish.
    masm.import_inline(ImportKey::Owner);

    let redirect = masm.label();
    masm.bind(redirect);
    let mut emission = Emission::default();
    if flags::jit_gdb() {
        // Debuggers take the code up to the next row for the prologue.
        masm.map_source(redirect, SourceLine::definition(code_block));
    }
    emit_optimized_redirect(masm, redirect);
    let labels: HashMap<usize, Label> = instructions
        .iter()
        .map(|(pc, ..)| (*pc, masm.label()))
        .collect();
    let &(first_pc, first_op, first_width, first_len) = instructions
        .first()
        .expect("a procedure compiles at least one instruction");
    // SAFETY: `first_pc` is a decoded instruction start within the code.
    let first_ip = unsafe { entry.add(first_pc) };
    let mut context = JitTemplateContext::new(
        DecodedInstruction {
            op: first_op,
            width: first_width,
            ip: first_ip,
            len: first_len,
            entry,
            constant_pointer: constant_pointer.as_usize(),
            md: md.as_usize(),
        },
        ProcTargets::new(labels, falls_through(&instructions, 0)),
        ProfileSpec,
        &mut emission,
        paths,
    );
    for (index, &(pc, op, width, len)) in instructions.iter().enumerate() {
        let label = context.label_at(pc);
        let fallthrough = falls_through(&instructions, index);
        // SAFETY: `pc` is a decoded instruction start within the code.
        let ip = unsafe { entry.add(pc) };
        // SAFETY: `ip` is the instruction at `pc`.
        let operands = unsafe { def::decode_header(ip).2 };
        let return_point = match op {
            OpcodeId::OpReturnPoint => {
                // SAFETY: `operands` points at this `return-point`'s operands.
                let (instruction, _) =
                    unsafe { def::OpReturnPoint::decode_from_ptr(operands, width) };
                Some((
                    instruction.frame.0,
                    instruction.mask.0,
                    instruction.mv.0 == MV_ERROR,
                    None,
                ))
            }
            OpcodeId::OpReturnPointForward => {
                // SAFETY: `operands` points at this `return-point-forward`'s operands.
                let (instruction, _) =
                    unsafe { def::OpReturnPointForward::decode_from_ptr(operands, width) };
                // Any count but one goes on to the `retpt_mv*` after it.
                Some((
                    instruction.frame.0,
                    instruction.mask.0,
                    false,
                    Some(pc + len),
                ))
            }
            _ => None,
        };
        match return_point {
            Some((frame, mask, values_error, mv)) => {
                let bits = header_mask(pool, mask);
                let length = bit_length(&bits);
                let frame = frame as usize;
                if mv.is_none()
                    && frame <= sabi::COMPACT_FRAME_MAX_WORDS
                    && length < 63 - sabi::COMPACT_FRAME_MASK_OFFSET as usize
                {
                    masm.emit_rp_compact_header_at(
                        label,
                        RpCompactHeader::new(
                            TOPLINK_TO_IMAGE_START,
                            values_error,
                            frame,
                            bits[0] as usize,
                        ),
                    );
                } else {
                    let livemask = if length < 63 {
                        Livemask::Word(sabi::livemask_fixnum(bits[0] as usize))
                    } else {
                        let mut words = vec![bits.len() as u64];
                        words.extend_from_slice(&bits);
                        masm.embed_mask(&words)
                    };
                    let target = match mv {
                        Some(pc) => HeaderTarget::Label(context.label_at(pc)),
                        None if values_error => HeaderTarget::Runtime(RuntimeSym::ValuesError),
                        None => HeaderTarget::Label(label),
                    };
                    masm.emit_rp_header_at(
                        label,
                        target,
                        livemask,
                        TOPLINK_TO_IMAGE_START,
                        (frame * 8) as isize,
                    );
                }
            }
            None => masm.bind(label),
        }
        // An instruction without a source goes on with the line before it.
        if flags::jit_gdb()
            && let Some(source) = SourceLine::of(code_block, pc)
        {
            masm.map_source(label, Some(source));
        }
        // Reposition at every instruction so the body treats all of them the
        // same. The first reposition is a no-op, because the context starts there.
        context.set_instruction(
            DecodedInstruction {
                op,
                width,
                ip,
                len,
                entry,
                constant_pointer: constant_pointer.as_usize(),
                md: md.as_usize(),
            },
            fallthrough,
        );
        emit::emit_template(masm, &mut context, op);
    }
    let labels = context.into_targets().into_labels();
    // The deferred slow/taken blocks, in template order: every fast path
    // above falls through to the next instruction.
    let slows_start = masm.label();
    masm.bind(slows_start);
    if flags::jit_gdb() {
        // A deferred block belongs to the instruction it was deferred by.
        masm.map_source(slows_start, None);
        for (label, pc) in emission.deferred_pcs(entry) {
            masm.map_source(label, SourceLine::of(code_block, pc));
        }
    }
    emission.emit_deferred(masm, paths);
    let end = masm.label();
    masm.bind(end);
    masm.cfi_region(start, end, sabi::SCHEME_ENTRY_CFA_OFFSET as u32);

    let name = if flags::jit_gdb() {
        gdb_jit::symbol_name(code_block)
    } else {
        format!("jit:{}", display.replace(char::is_whitespace, "_"))
    };
    // The chunk starts with data, which a debugger must not put a breakpoint on.
    masm.define_symbol(&name, redirect, end, SymbolKind::Function);

    let image = masm.finish().map_err(std::io::Error::other)?;
    // Over the per-block limit: build nothing, the caller poisons the block
    // so it never retries. Silent like the other limit skips, only the log
    // names it.
    let bytes = image.finished.data().len();
    let block_limit = flags::jit_max_code_per_block();
    if bytes > block_limit {
        log::info!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            "{display} exceeds the per-block code limit ({bytes} > {block_limit} bytes)"
        );

        if recorder::on() {
            recorder::not_compiled(
                ctx,
                code_block,
                Tier::Baseline,
                NotCompiled::OverBlockLimit {
                    bytes,
                    limit: block_limit,
                },
            );
        }

        return Ok(None);
    }
    // The last poll is done. Link takes the code memory lock.
    let pcs: Vec<usize> = instructions.iter().map(|&(pc, ..)| pc).collect();
    let Linked {
        loaded,
        offsets,
        cells,
        data,
        ranges,
        slows_start_off,
        end_off,
        entry_off,
        owner_at,
        ..
    } = emission.link(
        image,
        &Layout {
            labels: &labels,
            pcs: &pcs,
            slows_start,
            end,
            entry: Some(redirect),
        },
        &super::super::import::block_resolver(
            vec![super::super::import::BlockAddrs {
                bytecode: entry as usize,
                metadata: md.as_usize(),
                pool: pool.as_ptr() as usize,
            }],
            None,
            None,
        ),
    )?;
    let base = loaded.base();

    log::debug!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "{display}: sites={}",
        cells.len()
    );

    let rows: Vec<(BytecodePc, Address)> = offsets
        .iter()
        .map(|(pc, offset)| {
            (
                BytecodePc::new(*pc).expect("bytecode fits in u32"),
                base + *offset,
            )
        })
        .collect();
    let entry_addr = base + entry_off.expect("a baseline unit names its entry");

    log::info!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "{display}: loaded {bytes} bytes"
    );
    log::debug!(
        target: crate::heap::logging::JIT_LOG_TARGET,
        "{display}: base={base}, entry={entry_addr}"
    );
    if log::log_enabled!(target: crate::heap::logging::JIT_LOG_TARGET, log::Level::Debug) {
        let mut sorted = rows.clone();
        sorted.sort();
        log::debug!(target: crate::heap::logging::JIT_LOG_TARGET, "{display}: labels={sorted:x?}")
    }

    Ok(Some(BuiltUnit {
        tier: Tier::Baseline,
        loaded,
        rows,
        entry_addr,
        cells,
        code_start: ranges.first().map_or(0, |range| range.offset),
        ranges,
        annotations: Vec::new(),
        data,
        slows_start_off,
        end_off,
        owner_at,
        opt: None,
        constants: Vec::new(),
        dependencies: Vec::new(),
        class_dependencies: Vec::new(),
        generic_dependencies: Vec::new(),
        addr_rows: Vec::new(),
    }))
}
