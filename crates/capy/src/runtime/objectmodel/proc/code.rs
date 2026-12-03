use super::*;
use crate::bytecode::def;
use crate::heap::Space;
use crate::heap::Trace;
use crate::runtime::code::ExitProfile;
use crate::runtime::codegen::addr::{CodeEntry, CodeState};
use crate::runtime::codegen::install::{Generation, InstallState, Phase};
use crate::runtime::codegen::stubs::CallIcStub;
use crate::runtime::codegen::unit::{CodeUnit, PublishedCode};
use crate::runtime::interp::profile::GcCell;
use mmtk::util::Address;
use std::cell::UnsafeCell;
use std::sync::Mutex;
use std::sync::atomic::{AtomicBool, AtomicPtr, AtomicU32, Ordering};

/// GC owner of one piece of native code: ties the [`PublishedCode`] to reachability.
/// An unreachable image is not resurrected; the collector takes the native part
/// ([`reclaim`](crate::runtime::codegen::reclaim)) and a mutator drops it.
#[repr(C)]
pub struct CodeImage<'gc> {
    /// The image as a value, at offset 0 so the image address names this slot. The stack
    /// walker visits it to keep the image alive while a frame runs its code.
    owner: UnsafeCell<Value<'gc>>,
    nrefs: u32,
    /// Boxed for a stable address: unit cells point into it (`ResumeTable::bind`) and it
    /// outlives the image until drained. Null once the collector took it.
    native: AtomicPtr<PublishedCode>,
    /// Inline references: [0] is an optimized unit's baseline image, the last the previous
    /// optimized image, the rest constants. Generated code reads them through the image.
    refs: [UnsafeCell<Value<'gc>>; 0],
}

// SAFETY: the native part is written before publication, then only read, except the
// single `detach` by the collector. This is where native code types are asserted Send.
unsafe impl Send for CodeImage<'_> {}
unsafe impl Sync for CodeImage<'_> {}

extern "C" fn trace_code_image(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `obj` is a `CodeImage` whose references were initialized by `alloc`.
    unsafe {
        obj.to_address().as_mut_ref::<CodeImage>().trace(visitor);
    }
}

// SAFETY: the owner slot and inline references are the only heap references.
unsafe impl<'gc> Trace for CodeImage<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        // SAFETY: the owner and the first `nrefs` trailing words are initialized.
        unsafe {
            visitor.trace(&mut *self.owner.get());
            for index in 0..self.nrefs as usize {
                visitor.trace(&mut *self.refs_base().add(index));
            }
        }
    }
}

extern "C" fn process_weak_code_image(_obj: GcObject, _weak_processor: &mut WeakProcessor) {}

extern "C" fn compute_code_image_size(obj: GcObject) -> usize {
    // SAFETY: `obj` is a `CodeImage`; `nrefs` is written before it is reachable.
    unsafe { CodeImage::size_for(obj.to_address().as_ref::<CodeImage>().nrefs as usize) }
}

impl<'gc> CodeImage<'gc> {
    pub const HOOKS: AllocationHooks = AllocationHooks {
        alignment: align_of::<CodeImage>(),
        compute_alignment: None,
        instance_size: size_of::<CodeImage>(),
        compute_size: Some(compute_code_image_size),
        trace: trace_code_image,
        weak_proc: process_weak_code_image,
        type_name: "code-image",
    };

    fn size_for(nrefs: usize) -> usize {
        size_of::<Self>() + nrefs * size_of::<Value>()
    }

    fn refs_base(&self) -> *mut Value<'gc> {
        self.refs.as_ptr().cast::<Value<'gc>>().cast_mut()
    }

    /// Byte offset of reference `index` from the image address.
    pub(crate) const fn ref_offset(index: usize) -> usize {
        std::mem::offset_of!(CodeImage<'static>, refs) + index * size_of::<Value>()
    }

    pub(crate) fn alloc(
        ctx: MutationContext<'gc>,
        native: PublishedCode,
        refs: &[Value<'gc>],
    ) -> Gc<'gc, Self> {
        let size = Self::size_for(refs.len());
        // SAFETY: `size` bytes in the non-moving large object space, fully initialized
        // before use; no trace can happen before the next safepoint.
        let image = unsafe {
            let object = ctx.allocate_raw(
                size,
                8,
                builtin_header_word(builtin_class_ids::CODE_IMAGE),
                Space::Los,
            );
            let this = object.to_address().as_mut_ref::<Self>();
            std::ptr::addr_of_mut!(this.nrefs)
                .write(u32::try_from(refs.len()).expect("too many references in a code image"));
            std::ptr::addr_of_mut!(this.native)
                .write(AtomicPtr::new(Box::into_raw(Box::new(native))));
            let base = this.refs_base();
            for (index, value) in refs.iter().enumerate() {
                base.add(index).write(*value);
            }
            let image: Gc<'gc, Self> = Gc::from_gc_object(object);
            std::ptr::addr_of_mut!(this.owner).write(UnsafeCell::new(Value::from(image)));
            // Not a nursery object, so the stored references must be remembered.
            ctx.remember_new_object(object);
            image
        };
        ctx.finalizers()
            .register_reclaim(&crate::runtime::codegen::reclaim::DEAD_IMAGES, image);
        image
    }

    /// Generated code keeps this in its owner word. Images never move.
    pub(crate) fn address(&self) -> Address {
        Address::from_ref(self)
    }

    pub(crate) fn ref_value(&self, index: usize) -> Option<Value<'gc>> {
        // SAFETY: in bounds by the check, initialized by `alloc`.
        (index < self.nrefs as usize).then(|| unsafe { *self.refs_base().add(index) })
    }

    /// Always `Some` for a reachable image: the collector detaches only unreachable ones,
    /// which are not resurrected. `None` is for the collector's view of a dead image.
    fn native(&self) -> Option<&PublishedCode> {
        // SAFETY: a `Box` leaked by `alloc`, or null; freed only after `detach`,
        // which a reachable image never sees.
        unsafe { self.native.load(Ordering::Acquire).as_ref() }
    }

    pub(crate) fn unit(&self) -> Option<&CodeUnit> {
        match self.native()? {
            PublishedCode::Unit(unit) => Some(unit),
            PublishedCode::Stub(_) => None,
        }
    }

    pub(crate) fn stub(&self) -> Option<&CallIcStub> {
        match self.native()? {
            PublishedCode::Stub(stub) => Some(stub),
            PublishedCode::Unit(_) => None,
        }
    }

    pub(crate) fn nrefs(&self) -> usize {
        self.nrefs as usize
    }

    /// # Safety
    ///
    /// The running collection found the image unreachable and does not resurrect it.
    pub(crate) unsafe fn detach(&self) -> Option<Box<PublishedCode>> {
        let native = self.native.swap(std::ptr::null_mut(), Ordering::AcqRel);
        // SAFETY: leaked by `alloc`, and taken once by the swap above.
        (!native.is_null()).then(|| unsafe { Box::from_raw(native) })
    }
}

// SAFETY: `CLASS_IDS` matches the header written by `alloc`.
unsafe impl<'gc> ClassTagged for CodeImage<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CODE_IMAGE];
    const TYPE_NAME: &'static str = "code-image";
}

/// Instructions and constants of one code block, low to high addresses:
/// ```text
/// | header: nconsts:u32, ncode:u32 (bytes), npool:u32 (words), mdsize:u32 (bytes) |
/// | metadata area (mdsize bytes)   |  data[0] <- md_ptr (null if mdsize == 0)
/// | const[nconsts-1] ... const[0]  |  const[0] at entry - 24
/// | pool_ptr: *const u32           |  entry - 16 (raw, NOT traced)
/// | md_ptr: *mut u8                |  entry - 8  (raw, NOT traced)
/// | code bytes                     |  entry == constant_pointer
/// | pad to 4, aux pool (npool u32) |  <- pool_ptr
/// ```
/// Constant `i` is `constant_pointer.sub(3 + i)`. Both raw pointers point into this
/// non-moving object, so they never need updating.
#[repr(C)]
pub struct CodeBuffer<'gc> {
    pub nconsts: u32,
    pub ncode: u32,
    pub npool: u32,
    pub mdsize: u32,
    /// A failed background compile; never retried. Set by the worker, read by the installer.
    pub build_failed: AtomicBool,
    /// Compiled code not yet installed by any code block, or the installed one.
    pub built: GcCell<CodeImage<'static>>,
    _marker: std::marker::PhantomData<&'gc ()>,
    data: [u64; 0],
}

extern "C" fn trace_code_buffer(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `new` initialized the first `nconsts` data words and, via
    // `MetadataLayout::init`, the metadata area.
    unsafe {
        let buffer = obj.to_address().as_mut_ref::<CodeBuffer>();
        buffer.built.trace(visitor);
        let consts = buffer.consts_base();
        for index in 0..buffer.nconsts as usize {
            visitor.trace(&mut *consts.add(index));
        }
        if buffer.mdsize > 0 {
            let md = buffer.metadata();
            macro_rules! trace_metadata {
                ($(($Op:ident, $Meta:ident, $kind:expr, { $($field:ident : $ty:ty),* })),* $(,)?) => {
                    $(
                        let count = def::metadata_count(md, $kind);
                        for id in 0..count {
                            let entry = &mut *def::$Op::metadata_ptr(md, def::MetadataId(id));
                            $( entry.$field.trace(visitor); )*
                        }
                    )*
                };
            }
            def::for_each_metadata!(trace_metadata);
        }
    }
}

extern "C" fn process_weak_code_buffer(_obj: GcObject, _weak_processor: &mut WeakProcessor) {}

extern "C" fn compute_code_buffer_size(obj: GcObject) -> usize {
    // SAFETY: `obj` is a `CodeBuffer`; counts are written before it is reachable.
    unsafe {
        let buffer = obj.to_address().as_ref::<CodeBuffer>();
        CodeBuffer::payload_size(
            buffer.nconsts as usize,
            buffer.ncode as usize,
            buffer.npool as usize,
            buffer.mdsize as usize,
        )
    }
}

impl<'gc> CodeBuffer<'gc> {
    pub const HOOKS: AllocationHooks = AllocationHooks {
        alignment: align_of::<CodeBuffer>(),
        compute_alignment: None,
        instance_size: size_of::<CodeBuffer>(),
        compute_size: Some(compute_code_buffer_size),
        trace: trace_code_buffer,
        weak_proc: process_weak_code_buffer,
        type_name: "code-buffer",
    };

    fn payload_size(nconsts: usize, ncode: usize, npool: usize, mdsize: usize) -> usize {
        8 * nconsts + 16 + (ncode.next_multiple_of(4) + 4 * npool).next_multiple_of(8) + mdsize
    }

    pub fn new(
        ctx: MutationContext<'gc>,
        code: &[u8],
        pool: &[u32],
        consts: &[Value<'gc>],
        md: &def::MetadataLayout,
    ) -> Gc<'gc, Self> {
        assert!(md.align <= 8, "metadata alignment exceeds 8");

        let mdsize = md.size.next_multiple_of(8);
        let nconsts = u32::try_from(consts.len()).expect("too many constants in a code block");
        let ncode = u32::try_from(code.len()).expect("code block is too large");
        let npool = u32::try_from(pool.len()).expect("aux pool is too large");
        let size =
            size_of::<Self>() + Self::payload_size(consts.len(), code.len(), pool.len(), mdsize);
        // SAFETY: `size` bytes; counts are written before anything can trace the object
        // and every data word is initialized below.
        unsafe {
            let object = ctx.allocate_raw(
                size,
                8,
                builtin_header_word(builtin_class_ids::CODE_BUFFER),
                Space::NonMoving,
            );
            let this = object.to_address().as_mut_ref::<Self>();
            this.nconsts = nconsts;
            this.ncode = ncode;
            this.npool = npool;
            this.mdsize = u32::try_from(mdsize).expect("metadata area is too large");
            std::ptr::addr_of_mut!(this.build_failed).write(AtomicBool::new(false));
            std::ptr::addr_of_mut!(this.built).write(GcCell::default());
            let md_ptr = this.data.as_mut_ptr().cast::<u8>();
            let data = this.consts_base().cast::<u64>();
            for (index, value) in consts.iter().enumerate() {
                data.add(consts.len() - 1 - index)
                    .cast::<Value>()
                    .write(*value);
            }
            let entry = data.add(consts.len()).add(2) as *mut u8;
            let code_padded = code.len().next_multiple_of(4);
            let pool_ptr = entry.add(code_padded) as *mut u32;
            let payload_end = entry.add((code_padded + 4 * pool.len()).next_multiple_of(8));
            (entry.sub(16) as *mut *const u32).write(pool_ptr);
            (entry.sub(8) as *mut *mut u8).write(if mdsize == 0 {
                std::ptr::null_mut()
            } else {
                md_ptr
            });
            std::ptr::copy_nonoverlapping(code.as_ptr(), entry, code.len());
            std::ptr::write_bytes(entry.add(code.len()), 0, code_padded - code.len());
            std::ptr::copy_nonoverlapping(pool.as_ptr(), pool_ptr, pool.len());
            let pool_end = pool_ptr.add(pool.len()) as *mut u8;
            std::ptr::write_bytes(pool_end, 0, payload_end.offset_from(pool_end) as usize);
            if md.size > 0 {
                md.init(md_ptr);
                Self::bind_call_links(md_ptr, md_ptr as usize - object.to_address().as_usize());
                std::ptr::write_bytes(md_ptr.add(md.size), 0, mdsize - md.size);
            }
            let buffer: Gc<'gc, Self> = Gc::from_gc_object(object);
            // Not a nursery object, so the stored constants must be remembered.
            ctx.remember_new_object(object);
            buffer
        }
    }

    /// Tells each call link its offset from the buffer start.
    ///
    /// # Safety: `md` was just initialized by `MetadataLayout::init`.
    unsafe fn bind_call_links(md: *mut u8, md_offset: usize) {
        macro_rules! bind {
            ($($Op:ident),*) => {$(
                for id in 0..def::metadata_count(md, def::$Op::METADATA_KIND) {
                    let entry = def::$Op::metadata_ptr(md, def::MetadataId(id));
                    (*entry).link.bind_buffer(entry as usize - md as usize + md_offset);
                }
            )*};
        }
        // SAFETY: each id is below the kind's count, so it names an entry.
        unsafe {
            bind!(
                OpCall,
                OpTailCall,
                OpCallSelf,
                OpTailCallSelf,
                OpApply,
                OpTailApply
            );
        }
    }

    pub fn entry(&self) -> *const u8 {
        // SAFETY: the data area holds `nconsts` values, two pointers, then the code.
        unsafe {
            self.consts_base()
                .add(self.nconsts as usize + 2)
                .cast::<u8>()
        }
    }

    fn consts_base(&self) -> *mut Value<'gc> {
        // SAFETY: the metadata area (`mdsize` bytes) precedes the constants.
        unsafe {
            self.data
                .as_ptr()
                .cast::<u8>()
                .add(self.mdsize as usize)
                .cast::<Value<'gc>>()
                .cast_mut()
        }
    }

    pub fn code(&self) -> &[u8] {
        // SAFETY: `ncode` instruction bytes follow the entry.
        unsafe { std::slice::from_raw_parts(self.entry(), self.ncode as usize) }
    }

    pub fn pool(&self) -> &[u32] {
        // SAFETY: `npool` words follow the code, 4-aligned.
        unsafe {
            let entry = self.entry();
            let code_padded = (self.ncode as usize).next_multiple_of(4);
            std::slice::from_raw_parts(entry.add(code_padded).cast::<u32>(), self.npool as usize)
        }
    }

    pub fn metadata(&self) -> *mut u8 {
        // SAFETY: the pointer below the entry was written by `new`.
        unsafe { *(self.entry().sub(8) as *const *mut u8) }
    }

    /// The buffer holding the metadata area at `md` (a constant offset; it never moves).
    /// # Safety
    /// `md` is a non-null initialized metadata area of a `CodeBuffer` that outlives `'gc`.
    pub unsafe fn md_buffer(md: *const u8) -> Gc<'gc, Self> {
        // SAFETY: by the contract above the area is `data[0]` of a live buffer.
        unsafe {
            let addr = md.sub(std::mem::offset_of!(Self, data)) as usize;
            Gc::from_gc_object(GcObject::from_address(Address::from_usize(addr)))
        }
    }

    /// Inverse of [`Self::md_buffer`].
    pub fn metadata_area(&self) -> *mut u8 {
        // SAFETY: `data` is in bounds of the allocation.
        unsafe { (self as *const Self as *mut u8).add(std::mem::offset_of!(Self, data)) }
    }

    pub fn constant_slot(&self, index: usize) -> *mut Value<'gc> {
        debug_assert!(index < self.nconsts as usize, "constant index out of range");
        // SAFETY: bounds checked above, constants are stored in reverse.
        unsafe { self.consts_base().add(self.nconsts as usize - 1 - index) }
    }

    pub fn constant(&self, index: usize) -> Value<'gc> {
        // SAFETY: `constant_slot` returns an initialized slot.
        unsafe { *self.constant_slot(index) }
    }

    pub fn contains(&self, ip: *const u8) -> bool {
        let start = self.entry();
        // SAFETY: one-past-the-end pointer of the same allocation.
        let end = unsafe { start.add(self.ncode as usize) };
        ip >= start && ip < end
    }
}

unsafe impl<'gc> ClassTagged for CodeBuffer<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CODE_BUFFER];

    const TYPE_NAME: &'static str = "code-buffer";
}

struct NativeBufferRoot<'gc> {
    buffer: Gc<'gc, CodeBuffer<'gc>>,
}

unsafe impl<'gc> Trace for NativeBufferRoot<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        visitor.trace(&mut self.buffer);
    }

    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut WeakProcessor) {}
}

type RootedNativeBuffer = crate::Rootable!(NativeBufferRoot<'_>);
static NATIVE_BUFFER: std::sync::OnceLock<crate::heap::Global<RootedNativeBuffer>> =
    std::sync::OnceLock::new();

pub struct CodeBlock<'gc> {
    /// Bytecode entry; under the template interpreter `Closure::code` is the machine entry.
    pub entrypoint: Address,
    pub kind: CodeBlockKind,
    pub arity: CodeArity,
    pub flags: CodeBlockFlags,
    /// In slots: registers plus the header and arguments of the largest call made.
    pub frame_size: u32,
    pub metadata: Lock<Value<'gc>>,
    /// The name of the library the procedure was compiled in, as the expander named it, or
    /// `#f` for a program. Equal names within one loaded file are one object.
    pub library: Value<'gc>,
    pub buffer: Gc<'gc, CodeBuffer<'gc>>,
    /// `#(#spans #(runs...))` (see [`pack_srcmap`]) or `#f`. Span ids count from 1 (0 = none);
    /// runs are `(start len flags id)` fixnum quadruples, disjoint and increasing.
    pub srcmap: Lock<Value<'gc>>,
    /// Current best compiled entry. Published with Release after the owner and resume table
    /// are set; CASed back to baseline when an optimized unit retires.
    pub entry: CodeEntry,
    /// Set once. With `CAPY_JIT_STABLE_ENTRY`, `closure.code` is healed to this redirect so a
    /// cached closure never names a retirable unit.
    pub baseline_entry: CodeEntry,
    /// Keeps the baseline code alive.
    pub machine: Lock<Option<Gc<'gc, CodeImage<'gc>>>>,
    /// Entry and back-edge heat. Bumped by a plain load/add/store: lost updates only delay tier-up.
    pub hot_count: AtomicU32,
    /// Retirements for cold generic calls (see `MAX_COLD_RETRIES`); each doubles the heat needed.
    pub cold_retries: AtomicU32,
    /// Tier, install generation and recompile count. Commit and retire are generation-checked,
    /// so a late transition from an old unit is a no-op.
    pub(crate) install: InstallState,
    /// Keeps the optimized code alive; traced like [`machine`](Self::machine).
    pub optimized: Lock<Option<Gc<'gc, CodeImage<'gc>>>>,
    /// Deopt counts per pc and speculation bits; holds no GC references, so untraced.
    pub(crate) exits: Mutex<ExitProfile>,
    /// Watchpoint invalidations. A block whose fold keeps firing is rebuilt without
    /// free-variable folds instead of recompiling on every call.
    pub watch_invalidations: AtomicU32,
    /// Replaced by a reload; old closures still run it.
    retired: AtomicBool,
    /// Epoch of the penalties above, see [`refresh_for_reload`](Self::refresh_for_reload).
    reload_epoch: AtomicU32,
    /// Epoch under which the last Tier 2 compile was claimed.
    opt_epoch: AtomicU32,
}

fn code_block_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::CODE_BLOCK)
}

pub struct CodeBlockInit<'a, 'gc> {
    pub code: &'a [u8],
    pub pool: &'a [u32],
    pub metadata: def::MetadataLayout,
    pub constants: &'a [Value<'gc>],
    pub arity: CodeArity,
    pub frame_size: u32,
    pub info: Value<'gc>,
    pub srcmap: Value<'gc>,
}

impl<'gc> CodeBlock<'gc> {
    fn normalize_metadata(metadata: Value<'gc>) -> Value<'gc> {
        if metadata == Value::new(false) {
            Value::null()
        } else {
            metadata
        }
    }

    pub fn new_bytecode(ctx: MutationContext<'gc>, init: CodeBlockInit<'_, 'gc>) -> Gc<'gc, Self> {
        let buffer = CodeBuffer::new(ctx, init.code, init.pool, init.constants, &init.metadata);
        let (info, library) = split_library(ctx, init.info);
        if crate::runtime::profile::armed() {
            crate::runtime::profile::maps::publish_interp(
                buffer.entry() as u64,
                init.code,
                init.srcmap,
                info,
            );
        }
        let code_block = ctx.allocate_with(
            Self {
                entrypoint: Address::from_ptr(buffer.entry()),
                kind: CodeBlockKind::Bytecode,
                arity: init.arity,
                flags: CodeBlockFlags::empty(),
                frame_size: init.frame_size,
                metadata: Lock::new(Self::normalize_metadata(info)),
                library,
                buffer,
                srcmap: Lock::new(init.srcmap),
                entry: CodeEntry::new(),
                baseline_entry: CodeEntry::new(),
                machine: Lock::new(None),
                hot_count: AtomicU32::new(0),
                cold_retries: AtomicU32::new(0),
                install: InstallState::new(),
                optimized: Lock::new(None),
                exits: Mutex::new(ExitProfile::default()),
                watch_invalidations: AtomicU32::new(0),
                retired: AtomicBool::new(false),
                reload_epoch: AtomicU32::new(0),
                opt_epoch: AtomicU32::new(0),
            },
            code_block_header_word(),
        );
        crate::runtime::debugger::note_code_block(ctx, code_block);
        code_block
    }

    /// Shared by natives. The Rust engine never runs it, but the template interpreter's
    /// `interpreter_enter` dispatches through it to the bail handler, so it holds one `nop`.
    fn native_buffer(ctx: MutationContext<'gc>) -> Gc<'gc, CodeBuffer<'gc>> {
        NATIVE_BUFFER
            .get_or_init(|| {
                let layout = def::MetadataLayout::new(&[0; def::NUM_METADATA_KINDS]);
                let nop = [def::OpcodeId::OpNop as u8];
                let buffer = CodeBuffer::new(ctx, &nop, &[], &[], &layout);
                crate::heap::Global::new(NativeBufferRoot { buffer })
            })
            .fetch(ctx)
            .buffer
    }

    pub fn new_native(
        ctx: MutationContext<'gc>,
        arity: CodeArity,
        is_cont: bool,
        metadata: Value<'gc>,
    ) -> Gc<'gc, Self> {
        let buffer = Self::native_buffer(ctx);
        ctx.allocate_with(
            Self {
                entrypoint: Address::from_ptr(buffer.entry()),
                kind: CodeBlockKind::NativeProc,
                arity,
                flags: if is_cont {
                    CodeBlockFlags::CONTINUATION
                } else {
                    CodeBlockFlags::empty()
                },
                frame_size: 0,
                metadata: Lock::new(Self::normalize_metadata(metadata)),
                library: Value::new(false),
                buffer,
                srcmap: Lock::new(Value::new(false)),
                entry: CodeEntry::new(),
                baseline_entry: CodeEntry::new(),
                machine: Lock::new(None),
                hot_count: AtomicU32::new(0),
                cold_retries: AtomicU32::new(0),
                install: InstallState::new(),
                optimized: Lock::new(None),
                exits: Mutex::new(ExitProfile::default()),
                watch_invalidations: AtomicU32::new(0),
                retired: AtomicBool::new(false),
                reload_epoch: AtomicU32::new(0),
                opt_epoch: AtomicU32::new(0),
            },
            code_block_header_word(),
        )
    }

    /// A code block for a procedure of no arguments that returns its own
    /// closure, for tests that need a bytecode procedure to exist.
    #[cfg(test)]
    pub fn new_for_tests(ctx: MutationContext<'gc>, metadata: Value<'gc>) -> Gc<'gc, Self> {
        use crate::bytecode::def::{Count, Instruction, OpEnter, OpReturn, Register};
        let code = def::encode_all(&[
            Instruction::OpEnter(OpEnter {
                argc: Count(0),
                frame: Count(3),
            }),
            Instruction::OpReturn(OpReturn { src: Register(1) }),
        ]);
        Self::new_bytecode(
            ctx,
            CodeBlockInit {
                code: &code,
                pool: &[],
                metadata: def::MetadataLayout::new(&[0; def::NUM_METADATA_KINDS]),
                constants: &[],
                arity: CodeArity::new(0),
                frame_size: 3,
                info: metadata,
                srcmap: Value::new(false),
            },
        )
    }

    pub fn is_native(&self) -> bool {
        self.kind == CodeBlockKind::NativeProc
    }

    /// Derived from the install word; `install.phase()` is authoritative.
    pub(crate) fn opt_state(&self) -> OptState {
        match self.install.phase() {
            Phase::NoCode | Phase::BaselineQueued | Phase::Baseline => OptState::None,
            Phase::OptQueued => OptState::Submitted,
            Phase::Opt => OptState::Installed,
            Phase::NotEntrant => OptState::Invalidated,
            Phase::Failed => OptState::Failed,
        }
    }

    pub(crate) fn claim_baseline_compile(&self) -> Option<Generation> {
        self.install.claim_baseline()
    }

    pub(crate) fn commit_baseline(&self, generation: Generation) -> bool {
        self.install.commit(generation)
    }

    /// Queues a baseline or invalidated block, returning the generation the caller owns.
    pub(crate) fn claim_opt_compile(&self) -> Option<Generation> {
        let generation = self.install.claim_opt()?;
        self.opt_epoch
            .store(crate::runtime::codegen::reload::epoch(), Ordering::Relaxed);
        Some(generation)
    }

    pub(crate) fn is_retired(&self) -> bool {
        self.retired.load(Ordering::Relaxed)
    }

    pub(crate) fn retire(&self) -> bool {
        self.retired.swap(true, Ordering::Relaxed)
    }

    pub(crate) fn optimized_before_reload(&self) -> bool {
        self.opt_epoch.load(Ordering::Relaxed) != crate::runtime::codegen::reload::epoch()
    }

    pub(crate) fn refresh_for_reload(&self) {
        let epoch = crate::runtime::codegen::reload::epoch();
        if self.reload_epoch.load(Ordering::Relaxed) == epoch
            || self.reload_epoch.swap(epoch, Ordering::Relaxed) == epoch
        {
            return;
        }
        self.install.forgive();
        self.cold_retries.store(0, Ordering::Relaxed);
        self.watch_invalidations.store(0, Ordering::Relaxed);
        *self.exits.lock().unwrap_or_else(|err| err.into_inner()) = ExitProfile::default();
    }

    /// False when the generation was retired while the install ran.
    pub(crate) fn commit_opt(&self, generation: Generation) -> bool {
        self.install.commit(generation)
    }

    /// Retiring an older generation is a no-op.
    pub(crate) fn retire_opt(&self, generation: Generation) -> bool {
        let retired = self.install.retire(generation);
        if retired {
            crate::runtime::codegen::cache::note_retire();
        }
        retired
    }

    /// A stale generation is a no-op, so an evicted job cannot release a newer claim.
    pub(crate) fn abort_opt(&self, generation: Generation) -> bool {
        self.install.abort(generation)
    }

    /// Counts against the recompile budget.
    pub(crate) fn fail_opt(&self, generation: Generation) -> OptState {
        match self.install.fail(generation) {
            Phase::Failed => OptState::Failed,
            _ => OptState::Invalidated,
        }
    }

    /// Returns the block to `Invalidated`, or `Failed` after `MAX_RECOMPILES`. A stale
    /// generation is a no-op, so an old unit's deopt cannot charge a newer install.
    pub(crate) fn note_recompile(&self, generation: Generation) -> OptState {
        match self.install.note_recompile(generation) {
            Phase::Failed => OptState::Failed,
            _ => OptState::Invalidated,
        }
    }

    pub(crate) fn blocked_pcs(&self) -> Vec<u32> {
        self.exits
            .lock()
            .unwrap_or_else(|err| err.into_inner())
            .blocked_pcs()
    }

    pub(crate) fn speculation_blocked(&self, pc: u32) -> bool {
        self.exits
            .lock()
            .unwrap_or_else(|err| err.into_inner())
            .speculation_blocked(pc)
    }

    pub(crate) fn has_baseline_entry(&self) -> bool {
        matches!(
            self.baseline_entry.load(Ordering::Acquire),
            CodeState::Entry(_)
        )
    }

    pub fn code(&self) -> &[u8] {
        self.buffer.code()
    }

    pub fn pc_of(&self, ip: *const u8) -> Option<usize> {
        if !self.buffer.contains(ip) {
            return None;
        }
        Some(ip as usize - self.buffer.entry() as usize)
    }

    /// Exact containment only, never the left neighbor; `None` for a gap or an absent map.
    pub fn source_at_exact(&self, pc: usize) -> Option<SpanHit<'gc>> {
        lookup_srcmap(self.srcmap.get(), pc)
    }
}

/// [`CodeBlock::source_at_exact`] on a raw srcmap value.
pub fn lookup_srcmap(map: Value<'_>, pc: usize) -> Option<SpanHit<'_>> {
    if !map.is::<Vector>() {
        return None;
    }
    let map = map.downcast::<Vector>();
    if map.len() != 2 {
        return None;
    }
    let spans = map[0].get();
    let runs = map[1].get();
    if !spans.is::<Vector>() || !runs.is::<Vector>() {
        return None;
    }
    let (spans, runs) = (spans.downcast::<Vector>(), runs.downcast::<Vector>());
    if runs.len() % 4 != 0 {
        return None;
    }
    let count = runs.len() / 4;
    let (mut lo, mut hi) = (0usize, count);
    while lo < hi {
        let mid = (lo + hi) / 2;
        let start = runs[mid * 4].get().int32()?;
        if (start as usize) <= pc {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    if lo == 0 {
        return None;
    }
    let base = (lo - 1) * 4;
    let (Some(start), Some(len), Some(flags), Some(id)) = (
        runs[base].get().int32(),
        runs[base + 1].get().int32(),
        runs[base + 2].get().int32(),
        runs[base + 3].get().int32(),
    ) else {
        return None;
    };
    if start < 0 || len <= 0 || pc >= start as usize + len as usize {
        return None;
    }
    let span = if id == 0 {
        Value::new(false)
    } else if id >= 1 && (id as usize) <= spans.len() {
        spans[id as usize - 1].get()
    } else {
        return None;
    };
    Some(SpanHit {
        span,
        flags: flags as u8,
    })
}

/// Builds the [`CodeBlock::srcmap`] shape. Span ids count from 1; id 0 with
/// [`SRC_FLAG_SYNTHETIC`] marks generated code that has no span.
pub fn pack_srcmap<'gc>(
    ctx: MutationContext<'gc>,
    spans: &[Value<'gc>],
    runs: &[(u32, u32, u8, u32)],
) -> Value<'gc> {
    let mut flat = Vec::with_capacity(runs.len() * 4);
    for (start, len, flags, id) in runs {
        flat.push(Value::new(*start as i32));
        flat.push(Value::new(*len as i32));
        flat.push(Value::new(*flags as i32));
        flat.push(Value::new(*id as i32));
    }
    Vector::from_slice(
        ctx,
        &[
            Vector::from_slice(ctx, spans).into(),
            Vector::from_slice(ctx, &flat).into(),
        ],
    )
    .into()
}

/// Srcmap run flag, shared with the FASL format and bytecode lowering: generated code
/// with no span, attributed to nothing.
pub const SRC_FLAG_SYNTHETIC: u8 = 0x01;
/// Hidden from debugger stepping; reserved, never set by lowering.
pub const SRC_FLAG_HIDDEN: u8 = 0x02;

/// The span (`#f` for synthetic runs) and the run's flags.
pub struct SpanHit<'gc> {
    pub span: Value<'gc>,
    pub flags: u8,
}

pub(crate) fn procedure_field<'gc>(
    code_block: Gc<'gc, CodeBlock<'gc>>,
    field: &str,
) -> Option<Value<'gc>> {
    metadata_field(code_block.metadata.get(), field)
}

/// Entries that are not pairs are skipped.
pub(crate) fn metadata_field<'gc>(metadata: Value<'gc>, field: &str) -> Option<Value<'gc>> {
    let mut rest = metadata;
    while rest.is_pair() {
        let entry = rest.car();
        if entry.is_pair() {
            let key = entry.car();
            if key.is::<Symbol>() && key.downcast::<Symbol>().as_str() == field {
                return Some(entry.cdr());
            }
        }
        rest = rest.cdr();
    }
    None
}

/// The `library` entry of a procedure's metadata, taken out of it: the metadata without the
/// entry, and the name (`#f` without one). The block keeps the name in its own field.
fn split_library<'gc>(ctx: MutationContext<'gc>, metadata: Value<'gc>) -> (Value<'gc>, Value<'gc>) {
    let mut before = Vec::new();
    let mut rest = metadata;
    while rest.is_pair() {
        let entry = rest.car();
        if entry.is_pair() {
            let key = entry.car();
            if key.is::<Symbol>() && key.downcast::<Symbol>().as_str() == "library" {
                let mut kept = rest.cdr();
                for earlier in before.into_iter().rev() {
                    kept = Value::cons(ctx, earlier, kept);
                }
                return (kept, entry.cdr());
            }
        }
        before.push(entry);
        rest = rest.cdr();
    }
    (metadata, Value::new(false))
}

/// The `-g` `debug` metadata `#(level stop-points)`, see `(core compiler bytecode lower)`.
#[derive(Clone, Copy)]
pub(crate) struct DebugInfo<'gc> {
    pub level: i32,
    /// `#((pc . #(variables mask)) ...)` by increasing pc; variables are `#(name register boxed?)`.
    /// `mask` is the pool index of the live registers where a breakpoint may be set, else `#f`.
    stops: Gc<'gc, Vector<'gc>>,
}

impl<'gc> DebugInfo<'gc> {
    pub(crate) fn of(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<Self> {
        let info = procedure_field(code_block, "debug")?.try_as::<Vector>()?;
        if info.len() != 2 {
            return None;
        }
        Some(Self {
            level: info[0].get().int32()?,
            stops: info[1].get().try_as::<Vector>()?,
        })
    }

    /// Debuggable code keeps its frame and variables, so no tier may reshape it.
    pub(crate) fn keeps_frames(code_block: Gc<'gc, CodeBlock<'gc>>) -> bool {
        Self::of(code_block).is_some_and(|info| info.level < 2)
    }

    /// `None` when `pc` is not a stop point.
    pub(crate) fn variables_at(&self, pc: u32) -> Option<Gc<'gc, Vector<'gc>>> {
        self.stop_at(pc).map(|(variables, _)| variables)
    }

    pub(crate) fn stop_at(&self, pc: u32) -> Option<(Gc<'gc, Vector<'gc>>, Option<u32>)> {
        let (mut low, mut high) = (0, self.stops.len());
        while low < high {
            let mid = low + (high - low) / 2;
            let (at, variables, mask) = self.stop(mid)?;
            match at.cmp(&pc) {
                std::cmp::Ordering::Less => low = mid + 1,
                std::cmp::Ordering::Greater => high = mid,
                std::cmp::Ordering::Equal => return Some((variables, mask)),
            }
        }
        None
    }

    pub(crate) fn stop_count(&self) -> usize {
        self.stops.len()
    }

    /// The mask index is present only where a breakpoint may be set.
    pub(crate) fn stop(&self, index: usize) -> Option<(u32, Gc<'gc, Vector<'gc>>, Option<u32>)> {
        let entry = self.stops[index].get();
        if !entry.is_pair() {
            return None;
        }
        let pc = u32::try_from(entry.car().int32()?).ok()?;
        let fields = entry.cdr().try_as::<Vector>()?;
        if fields.len() != 2 {
            return None;
        }
        let variables = fields[0].get().try_as::<Vector>()?;
        let mask = fields[1]
            .get()
            .int32()
            .and_then(|mask| u32::try_from(mask).ok());
        Some((pc, variables, mask))
    }
}

pub(crate) fn procedure_name<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<String> {
    let value = procedure_field(code_block, "name")?;
    if value.is::<Symbol>() {
        Some(value.downcast::<Symbol>().as_str().into_owned())
    } else if value.is::<Str>() {
        Some(value.downcast::<Str>().to_string())
    } else {
        None
    }
}

/// `file:line:col` from the `source` metadata.
pub(crate) fn procedure_span<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<String> {
    span_short(procedure_field(code_block, "source")?)
}

/// `name at file:line:col`, or whichever half exists, else a placeholder. Never an
/// address, which changes between runs.
pub(crate) fn procedure_label<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> String {
    match (procedure_name(code_block), procedure_span(code_block)) {
        (Some(name), Some(span)) => format!("{name} at {span}"),
        (Some(name), None) => name,
        (None, Some(span)) => format!("<anonymous> at {span}"),
        (None, None) => match code_block.kind {
            CodeBlockKind::NativeProc => "<native procedure>".to_string(),
            CodeBlockKind::Bytecode => "<unknown procedure>".to_string(),
        },
    }
}

/// `file:line:col` of a 9-vector span; lines print as stored (1-based).
pub fn span_short(span: Value<'_>) -> Option<String> {
    if !span.is::<Vector>() {
        return None;
    }
    let span = span.downcast::<Vector>();
    if span.len() < 3 {
        return None;
    }
    let (file, line, col) = (span[0].get(), span[1].get(), span[2].get());
    if !file.is::<Str>() || !line.is_int32() || !col.is_int32() {
        return None;
    }
    Some(format!(
        "{}:{}:{}",
        file.downcast::<Str>(),
        line.as_int32(),
        col.as_int32()
    ))
}

unsafe impl<'gc> ClassTagged for CodeBlock<'gc> {
    const CLASS_IDS: &'static [u32] = &[crate::heap::object::builtin_class_ids::CODE_BLOCK];

    const TYPE_NAME: &'static str = "code-block";
}

unsafe impl<'gc> Trace for CodeBlock<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        visitor.trace(&mut self.metadata);
        visitor.trace(&mut self.library);
        visitor.trace(&mut self.buffer);
        visitor.trace(&mut self.srcmap);
        visitor.trace(&mut self.machine);
        visitor.trace(&mut self.optimized);
    }

    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CodeArity(i32);

impl CodeArity {
    /// `case-lambda`: arities come from the clause table.
    pub const MULTI: i32 = i32::MIN;

    pub fn new(arity: i32) -> Self {
        Self(arity)
    }

    pub fn variadic(fixed_arity: usize) -> Self {
        Self(-((fixed_arity as i32) + 1))
    }

    pub fn is_multi(&self) -> bool {
        self.0 == Self::MULTI
    }

    pub fn is_variadic(&self) -> bool {
        self.0 < 0 && !self.is_multi()
    }

    pub fn fixed_arity(&self) -> usize {
        if self.is_multi() {
            0
        } else if self.is_variadic() {
            (-self.0 - 1) as usize
        } else {
            self.0 as usize
        }
    }

    pub fn raw(&self) -> i32 {
        self.0
    }
}

bitflags::bitflags! {
    pub struct CodeBlockFlags: u32 {
        const CONTINUATION = 1 << 0;

    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CodeBlockKind {
    Bytecode,
    /// The code is a shared stub.
    NativeProc,
}

/// Derived from [`InstallState`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub(crate) enum OptState {
    /// Never requested, or released.
    None = 0,
    /// Queued or running.
    Submitted = 1,
    Installed = 2,
    /// Waits for a recompile.
    Invalidated = 3,
    /// Tier 2 gave up.
    Failed = 4,
}
