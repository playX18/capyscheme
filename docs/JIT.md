# JIT

The JIT lives in `crates/capy/src/runtime/codegen/`.

There are two tiers. The baseline tier is the template JIT. Tier 2 (`codegen/opt/`) is the optimizing compiler. It builds an SSA form of a hot procedure, runs optimization passes over it, and emits code.

## Baseline pipeline

The baseline JIT compiles one procedure at a time, straight from its bytecode:

1. `build_image` (`jit/compile.rs`) decodes each instruction of the
   `CodeBuffer`.
2. `CompiledContext` (`jit/context.rs`) turns operands into immediates and
   sends control flow through `Targets`.
3. `emit_template` (`template/emit/`) emits one template per opcode into an
   `Emission` (`emission.rs`). The `Emission` collects the deferred slow
   blocks, relocations and pending lazy cells.
4. `emit_deferred`, `finish` and `Emission::link` load the code through
   `CodeMemory` and resolve the relocations. The result is a `BuiltUnit`.
5. `publish` (`jit/compile.rs`) sets the owner slot, registers the unit and
   builds the `ResumeTable`. The finished `CodeUnit` (`unit.rs`) is held
   inline by a heap `CodeImage`.

There are two ways to compile. With `CAPY_JIT_WORKERS=0`, `compile_with` builds and publishes on the requesting mutator. Otherwise the request goes to a worker (`jit/worker.rs`, `submit`), which runs `TierCompiler::build`. A mutator later calls `try_install`, which installs the finished unit through `publish`. Only whole-procedure compiles go through the worker. Lazy hits always materialize on the hitting mutator.

Machine code is allocated through `CodeMemory` (`runtime/code_memory.rs`),
which wraps asmkit's `JitAllocator`. Patching live code goes through the same
type.

## Optimizing tier

Tier 2 lives in `crates/capy/src/runtime/codegen/opt/`. `OptimizingCompiler`
(`opt/mod.rs`) implements `TierCompiler`, so publishing and compiling work the same
way as in baseline.

### When a procedure reaches Optimizing JIT

- A procedure first runs in baseline. Its heat reaches `CAPY_JIT_THRESHOLD`
  (default 100) on entries and back-edges, and baseline code is installed.
- `request_optimized` then queues a Tier 2 compile once the
  block's `hot_count` reaches `CAPY_JIT_OPT_THRESHOLD` (default 1000). 
- Tier 2 is in the tier set unless `CAPY_OPT_JIT=0`.
- A procedure that deoptimizes is limited by the exit profile
  (`runtime/code/exits.rs`). Four deopts at one pc
  (`SPECULATION_EXIT_LIMIT`) stop the next compile from speculating there.
  Sixty-four deopts of one installed unit (`INVALIDATE_AFTER`) invalidate it.

### Optimizing compiler pipeline

1. **Build** (`build/`). Bytecode becomes a `Func` (`ir/func.rs`). Block
   parameters carry the registers that are live on entry
   (`build/liveness.rs`). Each instruction that can deopt, and each call, gets a
   `FrameState` (`ir/frame_state.rs`) that references the bytecode frames to rebuild.
   Speculation comes from the profile words (`build/profile.rs`). Each
   arithmetic site gets a plan (`build/arith.rs`), and each call site uses its
   recorded callees (`build/calls.rs`). Inlining is in `build/inline.rs`; a
   recursive call, self calls included, inlines one level when it is not a
   tail call and the body is at most 48 instructions. When the passes show
   that a call the build kept calls a closure the function allocates, the
   function is built and optimized once more with that site inlined
   (`CAPY_OPT_LATE_INLINE`, default on). Record
   accessors and generic dispatch are devirtualized in `build/records.rs` and
   `build/generics.rs`. A `set!` of a variable or cell is a
   `check.unwatched` guard and a plain store, so it clobbers only that cell;
   it falls back to the runtime call where the exit profile blocked the
   guard. Firing a watchpoint clears the variable's set, so stores take the
   fast path again until a unit folds the variable once more.
2. **Passes** (`passes/`). See the next section.
3. **Constants** (`constants.rs`). The constant table and code slots of the unit.
4. **Lower** (`lir/`). SSA becomes architecture-neutral LIR on virtual
   registers. Each value has a `VRepr` that fixes its class (GPR or FPR) and
   whether a stack map has it. `lir/schedule.rs` places each pure value in
   the block with the lowest loop depth that its uses allow.
5. **Register allocation** (`regalloc/`). The allocator is chosen by
   `CAPY_OPT_REGALLOC`. It is either linear scan (Wimmer and Franz, with lifetime holes and
   interval splitting) or a greedy allocator based on JSC and LLVM.
6. **Layout** (`passes/layout.rs`). Runs only with `CAPY_OPT_LAYOUT`. Without
   it, blocks stay in reverse postorder.
7. **Emit** (`emit/`, `emit/x64.rs`, `emit/aarch64.rs`). The `onlineasm!` macro generates the function
   prologue, the blocks in allocation order, then the slow paths and deopt code.
8. **Deopt** (`deopt/`). A failed guard jumps to its exit. Exits with the
   same frame, guard kind, guard pc, locations and remat table share one
   deopt point and its stub. A point's `pc` is where the interpreter resumes;
   its `guard_pc` is the bytecode whose check failed, which the exit profile
   and speculation blocking count. Before rebuilding frames, deopt makes the
   point's pending stores (see `sink`). Deopt code saves
   the registers and calls `capy_opt_deopt` (`deopt/runtime.rs`). That function
   rebuilds the baseline frames, including inlined callees and objects that
   scalar replacement removed, and returns the baseline resume address.


### Fixpoint

`passes::run` (`passes/mod.rs`) runs the passes repeatedly until nothing changes. Each function gets a budget of `DEFAULT_GAS` work units (400,000). Each pass is charged for the instructions and blocks it visits. When the budget runs out, the driver stops optimizing. A branch or switch on a constant that the last round left is folded afterwards, since lowering gives a boolean constant no raw register.

### Passes

Constants live at the front of the entry block, one per constant and type (`passes/consts.rs`, applied after building and after every pass). They dominate every use and no loop contains one, so invariance, entry frames and hoisting need no case for them. Lowering rebuilds each constant where it is used, so none lives across a call: an immediate in every block that uses it, a table or pool constant (a load) once per loop nest, in the nearest dominator outside the loop.

The passes run in this order. "always" means the pass has no toggle and runs on
every compile. "off" means the flag defaults to 0, and the pass does nothing
until the flag is set.

| Pass | When | What it does |
|---|---|---|
| `simplify` | always | Constant folding on raw bits, branch folding, trivial block parameters, block merging. |
| `range` | always | Forward interval analysis on `Int32`/`Int64`. Proves guards succeed, branches constant, and checked i64 arithmetic cannot overflow. |
| `typeprop` | always | Removes redundant guards along the dominator tree. A `CheckInt32` under a `TestInt32` branch becomes a plain unbox. |
| `ce` | `CAPY_OPT_CE` (default on) | Conditional elimination on stamps (`ir/stamp.rs`): a value's set of kinds (fixnum, pair, `'()`, closure, ...) and its exact class or closure code. An optimistic fixpoint joins the stamps of each block parameter's edges, so a parameter fed `'()` and a pair is a list. A walk of the dominator tree narrows a tested value on both arms of its branch and after each check, folds type and `eq?` tests, and drops the checks it proves. With `CAPY_OPT_JOIN_DUP` (default on) it then copies a small join that ends in a branch onto each edge whose arguments decide that branch, when no value of the join is read past it. |
| `gvn` | always | Dominator-scoped value numbering of pure values and guards. Commutative integer, bitwise and equality operations number in either operand order. Also forwards loads past non-clobbering code in an extended basic block. |
| `devirt` | always | Turns a `CallGeneric` on a closure with known code into a `CallKnown`. The return policy is kept. |
| `peel` | always | Copies the first iteration of a loop out of it when its guards test loop-invariant values. `typeprop` and `gvn` then remove the in-loop guards, and `licm` can hoist the loads. |
| `licm` | always; `CAPY_OPT_SPEC_HOIST` (off) also hoists guards out of conditional blocks | Moves invariant pure operations, loads and header guards to a preheader. The innermost loop goes first, one move per step. |
| `version` | `CAPY_OPT_VERSION` (off) | Duplicates a loop behind a pure test on the invariant guards. The fast clone has no guards, and the original loop runs otherwise. |
| `unswitch` | `CAPY_OPT_UNSWITCH` (off) | Splits a loop on a loop-invariant branch into two clones, each with the branch folded to one arm. |
| `strength` | always | Multiplies by powers of two become shifts or adds. Quotient, remainder and modulo by constants fold, using range facts. |
| `repr` | always | Typed block parameters, so a loop-carried fixnum or flonum stays raw. A tagged value on an entry edge gets a guard there that deopts with the block's entry state (a loop header's poll frame), unless the exit profile has blocked speculation at that pc. Runs before `predicate`, which needs a raw counter, and before the unrollers, so they copy raw loops. Raw frame states. |
| `predicate` | `CAPY_OPT_PREDICATE` (default on) | In a counted loop over a vector or bytevector, replaces the per-iteration index checks with one test in the preheader. Runs before the unrollers. |
| `unroll` | always | Unrolls counted loops with a canonical `±1` counter: 4x for at most 24 hot instructions and an ordering test (`<`, `<=`, `>`, `>=`), else 2x. The header tests the first and last iteration of a group, and a group cut short runs one iteration through the last header copy. Calls may sit only in the builder's cold blocks. |
| `unroll_all` | `CAPY_OPT_UNROLL_ALL` (off) | Replicates small innermost loops that are not counted. |
| `forward` | always | Store-to-load forwarding within an extended basic block. Removes write barriers on objects allocated in the same block. |
| `carry` | `CAPY_OPT_CARRY` (default on) | In an innermost loop whose only write to a field, free variable or variable cell is a store every iteration, the value comes around in a header parameter: the preheader loads it (through a class-checked object defined before the loop, or behind a class test when the cell is untyped), each latch passes the last store, and the loads no store reaches read the parameter. The stores stay, so memory is current at deopts and exits. |
| `bce` | always | Drops bounds checks that a dominating `index < length` test and a non-negative counter prove. |
| `pea` | always | Partial escape analysis (Stadler et al., CGO 2014). Allocations that escape on some paths move to those paths, objects that never escape become their fields, and a `make-variable` box that does not escape becomes SSA values. Frame states name the removed objects, and deopt rebuilds them. |
| `dce` | always | Dead pure instructions and unreachable blocks. Values named by a live frame state stay live. |
| `strip` | `CAPY_OPT_STRIP_MINE` (default on) | Once, after the rounds. A counted loop without calls runs in chunks of `CAPY_OPT_STRIP_CHUNK` steps (1024) inside an outer loop that holds the safepoint poll. A loop that range facts bound to one chunk loses its poll. |
| `polls` | always | Once, after `strip`. Drops a poll whose block is not a loop header when the header of its innermost loop polls and no cycle through the block avoids that header, so the copies `peel`, `unroll` and `version` make poll once per trip. |
| `sink` | `CAPY_OPT_SINK` (default on) | Once, after `polls`. In an innermost loop without calls, a tagged field that `carry` passes in a header parameter is stored only on the exit edges. Every frame state in the loop lists the store as pending, with the value it has there, so a deopt makes it first. A loop that reads the field's region any other way, or whose exits join other edges, keeps its stores. |
| `fsa` | `CAPY_OPT_FSA` (default on) | Once, last. A guard reached from an earlier deopt point of the same bytecode frame, with no call, fence or write to an existing object between them on any path, resumes at that point's state: the interpreter runs the bytecodes in between again. States never cross a loop header, and an earlier state may keep at most two values alive that the guard's own does not. |

Loads and stores name a memory region (`MemoryRegion` in `ir/inst.rs`), and a write kills only loads of the regions it writes. A constant-index vector or record element and a field at the same word are one slot to `forward` and `carry`. Pair `car` and `cdr`, vector elements, bytevector contents and closure free variables are regions of their own. Free variables are written only while their closure is built, so calls do not clobber them, and immutable record fields load from the fixed region.


## Template contexts

A template is generic over `TemplateContext`, which combines
four traits (`template/mod.rs`):

- `Operands`: where values come from (registers, constants, metadata).
- `Flow`: `next`, `jump`, `branch_if`, calls and returns.
- `Slow`: where slow blocks go (`control`, `slow_entry`, `slow_site`).
- `Speculation`: codegen-time decisions. `arith_site` returns an `ArithSpec`,
  `profiling` and `link_checks` say whether to emit profile and link code,
  and `known`/`refine` are the LBBV type hooks (no-ops for now).

The template interpreter (`interp/template_interp.rs`) implements the four
traits directly. The JIT uses `CompiledContext<'e, T: Targets, S: SpecSource>`
(`jit/context.rs`), which implements them through two parameters:

| Context | `Targets` | `SpecSource` | Used for |
|---|---|---|---|
| `JitTemplateContext` | `ProcTargets` (label per pc, deferred slows) | `ProfileSpec` (live profile) | the baseline procedure |
| `StubContext` | `OriginExits` (absolute addresses via the origin resume table, inline slows) | `FixedSpec` (the shape being generated) | arithmetic stubs |

`Targets::target` maps a bytecode pc to a `Target`: `Label` (inside the
image being built), `Absolute` (a known machine address), or `Edge` (a
label of a lazy edge). `Targets::placement` returns `Deferred` (slow blocks
at the end, so fast paths fall through) or `Inline`.

## Multiple-values returns

A return of any count but one decodes the header of the return address
(`Masm::emit_mv_jump` / `emit_mv_target`) and jumps.

| Header | Target |
|---|---|
| full | the mv return address at `ra - 32` |
| compact | `ra` itself, or the `values_error` stub when the values-error bit is set |


## Lazy edges

A lazy edge is a label that generated code jumps to when a fast path fails
or a block has not been compiled yet. Each edge has a cell. The cell holds the
behavior of the edge (a `Lazy`) and the address the edge jumps through.

### The `Lazy` trait

`lazy/mod.rs` defines:

```rust
pub(crate) trait Lazy: Sized + Send + Sync + 'static {
    const NAME: &'static str;
    fn pc(&self) -> usize;                 // bytecode offset, for logs
    fn ip(&self) -> Ip;                    // bytecode address the hit stages in PC
    fn log_context(&self) -> String { String::new() }
    fn hit<'gc>(&self, cx: &mut HitCx<'gc>) -> *const u8 {
        cx.materialize_and_enter(self)     // default
    }
    fn materialize<'gc>(&self, cx: &mut MaterializeCx<'gc>) -> Materialize;
}
```

`materialize` runs under the cell's lock, with the cell in state `Slow` or
`Specialized`. It returns one of:

- `Materialize::Code { again }`: code was installed with
  `MaterializeCx::install`. `again: true` moves the cell to `Specialized`,
  where a miss in the new code comes back to the same cell. `again: false`
  moves it to `Full`, where a miss is a plain call into Rust.
- `Materialize::Sticky(reason)`: never generate for this cell. The cell
  moves to `Sticky`.
- `Materialize::Later`: a budget or a transient condition. The cell stays as
  it is, and the next hit tries again.

`MaterializeCx::fail(err)` logs the error and makes the cell sticky.

The default `hit` calls `materialize_and_enter`, which continues at the new
code. It panics if `materialize` did not leave the cell `Specialized` or
`Full`. A lazy whose `materialize` can return `Sticky` or `Later` must
override `hit` and continue somewhere else. `ArithSite` does this: it runs
the generic operation, materializes, and resumes past the instruction.

### Cell states

`CellState` (`lazy/mod.rs`):

- `Slow`: the hit block, nothing generated yet.
- `Specialized`: generated code that still misses back to the cell.
- `Full`: terminal code. A miss is a plain call into Rust.
- `Sticky`: the hit block, forever.

Hits are never generated on a worker. A frame is waiting on them.

A cell moves from `Slow` to `Specialized` to `Full` through `materialize`.
It can move to `Sticky` from any of them. Misses from `Specialized` code
return to the cell. A miss from `Full` code is a call to Rust.

### Declaring an edge

`Lazies` declares an edge. It has one method for an existing label and one
that makes the label:

```rust
pub(crate) trait Lazies {
    fn edge_at<T: Lazy>(&mut self, masm: &mut Masm, label: Label, kind: EdgeKind, value: T);
    fn edge<T: Lazy>(&mut self, masm: &mut Masm, kind: EdgeKind, value: T) -> Label;
}
```

It is implemented twice:

- `Emission` (before load): the cell is pending and its address is a
  `Reloc::Cell`, filled in by `Emission::link`.
- `MaterializeCx` (after load): the cell is pushed into the unit's
  `CellArena` now, and its address is baked into the code.

Because `MaterializeCx` implements `Lazies`, code materialized from an edge can declare edges of its own. A `Targets` implementation can declare an edge too.

### Hits

The hit block (`emit_hit_block`, `lazy/edge.rs`) stores the bytecode address
in `PC`, passes the cell in the second C argument, and calls
`capy_lazy_hit`. That entry rebuilds the mutator from `th`, reads the
cell's vtable, and calls `Lazy::hit` through `HitCx`. `HitCx::materialize`
checks the cell's state, takes the cell's `try_lock`, checks
`LIVE_CODE_BYTES` against `max_code()`, and then calls `materialize`. A
`Code` result stores the new entry in `cell.target`, sets the state, and
calls `resolve_direct`.

## Edge kinds

`EdgeKind` (`lazy/edge.rs`) has two variants.

### Indirect

`move SITE_TMP, cell; jmp [SITE_TMP]`. The jump reads `cell.target`, which
starts at the edge's hit block and is then set to generated code. Repatching
writes data, not code, so any number of threads can be inside the edge while
it changes. Use it for an edge that can be retargeted more than once:
arithmetic sites, inline caches, side exits, and any `Specialized` code.

### Direct

At the edge label there is one patch-aligned `jmp rel32` (x86-64) or `b imm26`
(AArch64) to a local thunk. The thunk is an indirect edge.

When the cell gets its code, `resolve_direct` does two things:

1. It writes `cell.target`. Any thread already in the thunk, or one that
   read the old jump, reaches the new code through the thunk.
2. It asks `direct_patch_policy` whether to rewrite the jump. The policy
   patches only `Full` code, only when the jump field is 4-byte aligned, and
   only when the target is in range: +-2 GB for `jmp rel32`, +-128 MB for
   `b imm26`. The rewrite is one atomic 4-byte store through
   `CodeMemory::patch_live_u32`, which flushes the icache.

An out-of-range target is expected, since allocator blocks can land anywhere.
The jump then stays on the thunk, which is always correct and only slower. A
failed patch logs a warning and keeps the thunk. It never fails the resolve.

A `Direct` edge pays off only if its cell reaches `Full`. A cell that stays
`Specialized` keeps its thunk forever.

## Adding a lazy kind

A lazy kind is one `impl Lazy`. This example is only an illustration:

```rust
pub(crate) struct Example {
    pc: usize,
    ip: Ip,
}

impl Lazy for Example {
    const NAME: &'static str = "example";

    fn pc(&self) -> usize {
        self.pc
    }

    fn ip(&self) -> Ip {
        self.ip
    }

    fn materialize<'gc>(&self, cx: &mut MaterializeCx<'gc>) -> Materialize {
        let mut masm = Masm::new();
        let start = masm.label();
        masm.bind(start);
        // Emit the code for this state. Declare further edges with cx.edge(..).
        onlineasm!(*masm.assembler(); move t0, 1; ret;);
        match cx.install(masm, "example", start) {
            Ok(_) => Materialize::Code { again: false },
            Err(err) => cx.fail(err),
        }
    }
}
```

To declare the edge, call `Lazies::edge` on the `Emission` while emitting
the enclosing code, or on `MaterializeCx` while materializing another lazy:

```rust
let slow = em.edge(masm, EdgeKind::Indirect, Example { pc, ip });
```


## Adding a template context

Two routes, depending on what differs.

If the new context only changes how a pc becomes a target and where slow
blocks go, implement `Targets` and `SpecSource`, then use
`CompiledContext<'e, T, S>`. `ProcTargets` and `OriginExits` are the two
examples. `SpecSource::arith_site` gives the `ArithSpec` for a site.

If the context needs different operand or control handling, implement the
four traits directly, as `InterpreterTemplateContext` does. A template bound by
`C: TemplateContext` then works with the new context without changes.

`Speculation` has default methods for `arith_site`, `profiling`,
`link_checks`, `known` and `refine`.



## Environment variables

- `CAPY_JIT=0` turns the JIT off. Any other value leaves it on.
- `CAPY_JIT_THRESHOLD=n`: entries or back-edges before a procedure compiles
  at baseline. Default 100.
- `CAPY_JIT_ENTRY_HEAT=n` and `CAPY_JIT_LOOP_HEAT=n`: the heat each procedure
  entry and each loop back-edge adds in baseline code. Defaults 25 and 1.
- `CAPY_JIT_WORKERS=n`: tier-up worker threads. Default 1. `0` compiles on the
  requesting thread.
- `CAPY_JIT_LOG=1`: the decision log. Its target is `capy::jit`. The resume trace goes to `capy::jit::resume`.
- `CAPY_JIT_LOG_VERBOSE=1`: adds bulky per-procedure detail (bytecode dump,
  full address maps, control-flow trace) to the decision log.
- `CAPY_JIT_LOG_RESUME=1`: log every resume into compiled code.
- `CAPY_JIT_STATS=1`: compile, resume and slow-path counters, printed at exit.
- `CAPY_JIT_DUMP_DIR=path`: write each compiled procedure's listing and ELF.
- `CAPY_JIT_MAX_CODE=bytes|max`: stop tier-up past this much live code.
- `CAPY_JIT_MAX_CODE_PER_BLOCK=bytes|max`: procedures whose image is larger
  stay interpreted.
- `CAPY_JIT_LIMIT=n` compiles only the first `n` procedures.
- `CAPY_JIT_FILTER=name` compiles only procedures whose metadata mentions `name`.

### Tier 2 variables

Defaults are in `utils/flags.rs`.

- `CAPY_OPT_JIT=0` turns Tier 2 off. Default 1.
- `CAPY_JIT_OPT_THRESHOLD=n`: hot count before a baseline procedure is queued for
  Tier 2. Default 1000.
- `CAPY_OPT_VERSION`, `CAPY_OPT_UNSWITCH`,
  `CAPY_OPT_SPEC_HOIST`, `CAPY_OPT_LAYOUT`, `CAPY_OPT_GENERICS`,
  `CAPY_OPT_LAZY`: off by default. See the pass and option tables above.
- `CAPY_OPT_LAZY_CALLS`, `CAPY_OPT_LAZY_SLOTS`, `CAPY_OPT_LAZY_RECORDS`,
  `CAPY_OPT_LAZY_GENERICS`: on by default. They apply only with `CAPY_OPT_LAZY`.
- `CAPY_OPT_PREDICATE`, `CAPY_OPT_STRIP_MINE`: bounds-check predication and loop strip mining. On by
  default. `CAPY_OPT_STRIP_CHUNK=n` sets the steps between two polls (default 1024).
- `CAPY_OPT_UNROLL_ALL`: replicate small non-counted innermost loops. Off by default.
- `CAPY_OPT_CE`, `CAPY_OPT_JOIN_DUP`, `CAPY_OPT_LATE_INLINE`: conditional
  elimination, join duplication and late inlining. On by default.
- `CAPY_OPT_CARRY`: loop-carried reads of stored slots. On by default.
- `CAPY_OPT_SINK`: store sinking out of loops without calls. On by default.
- `CAPY_OPT_FSA`: guards resume at the last state before them. On by default.
- `CAPY_OPT_VERIFY=1`: verify the IR after every pass. Always on in debug builds. The IR after
  building and after the pipeline, and the LIR after lowering, are verified in every build.
- `CAPY_OPT_REGALLOC=kind[,kind...]`: the register allocator, `LSRA` or `Greedy`.
- `CAPY_OPT_DUMP=stage,...`: write the IR of each named stage to
  `CAPY_JIT_DUMP_DIR`.
- `CAPY_OPT_ANNOTATE=1`: keep the per-instruction text for annotated listings.
- `CAPY_OPT_STRESS_DEOPT=n`: deopt at every n-th guard. Default 0 (off).
- `CAPY_OPT_MAX_SPILLS=n` and `CAPY_OPT_MAX_UNIT_INSTRS=n`: install limits for a
  unit. Default 0 (no limit).
- `CAPY_OPT_ALIGN=loop64`: alignment of loop heads in emitted code.
- `CAPY_JIT_STATS=1` also prints a `tier 2 stats` line at exit: installs,
  entries, deopt exits, OSR transfers, remat objects and build failures.

