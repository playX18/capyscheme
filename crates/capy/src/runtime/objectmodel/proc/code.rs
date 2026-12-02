//! Code blocks: the compiled form of one procedure.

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

/// The heap owner of one piece of native code. The machine code itself lives in executable memory
/// outside the heap (`CodeMemory`). This object holds everything native that
/// belongs to it ([`PublishedCode`]) and ties its lifetime to the collector: whatever
/// refers to the code (a `CodeBlock`, a call site, a frame running it) refers
/// to the image, and the collector finds the code dead when the image is
/// unreachable. The image is not resurrected for that. The collector takes
/// the native part out of the dead image
/// ([`reclaim`](crate::runtime::codegen::reclaim)) and a mutator drops it, so
/// dead code keeps none of its references alive.
#[repr(C)]
pub struct CodeImage<'gc> {
    /// The image itself, as a value. It sits at offset 0 so the address of the
    /// image is also the address of this slot. The stack walker visits it to
    /// keep the image alive while a frame runs its code (the image start word
    /// of generated code holds that address).
    owner: UnsafeCell<Value<'gc>>,
    /// Number of trailing references.
    nrefs: u32,
    /// The native part, in a `Box` so it has an address of its own, because the
    /// unit's cells point into it ([`ResumeTable::bind`]), and it outlives
    /// the image by the time between the collection that finds the image
    /// dead and the drain that drops it. Null once the collector took it.
    ///
    /// [`ResumeTable::bind`]: crate::runtime::codegen::jit::registry::ResumeTable::bind
    native: AtomicPtr<PublishedCode>,
    /// The references this image keeps alive, inline after the fixed part:
    /// index 0 is the baseline image of an optimized unit, the last one the
    /// previous optimized image, the ones between are its constants. Generated
    /// code reads them through the image, never through a copy of their
    /// address.
    refs: [UnsafeCell<Value<'gc>>; 0],
}

// SAFETY: the native part is written once before the image is published and is
// only read afterwards, apart from the single `detach` by the collector that
// found the image dead. This is the one place the native code types
// (`CodeUnit`, `CallIcStub`, ...) are asserted thread-safe.
unsafe impl Send for CodeImage<'_> {}
unsafe impl Sync for CodeImage<'_> {}

extern "C" fn trace_code_image(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `obj` is a `CodeImage` allocated by `CodeImage::alloc`, whose
    // `nrefs` references are initialized before it is reachable.
    unsafe {
        obj.to_address().as_mut_ref::<CodeImage>().trace(visitor);
    }
}

// SAFETY: visits the owner slot and every inline reference, and nothing else
// holds a heap reference.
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
    // SAFETY: `obj` is a `CodeImage`, `nrefs` is written before it is reachable.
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

    pub(crate) fn header_word() -> u64 {
        class_header_word(
            ClassId::new(builtin_class_ids::CODE_IMAGE).expect("builtin class id is nonzero"),
        )
    }

    fn size_for(nrefs: usize) -> usize {
        size_of::<Self>() + nrefs * size_of::<Value>()
    }

    fn refs_base(&self) -> *mut Value<'gc> {
        self.refs.as_ptr().cast::<Value<'gc>>().cast_mut()
    }

    /// The byte offset of reference `index` from the image's address, for
    /// code that loads it through the image.
    pub(crate) const fn ref_offset(index: usize) -> usize {
        std::mem::offset_of!(CodeImage<'static>, refs) + index * size_of::<Value>()
    }

    /// Allocate an image holding `native` and keeping `refs` alive.
    pub(crate) fn alloc(
        ctx: MutationContext<'gc>,
        native: PublishedCode,
        refs: &[Value<'gc>],
    ) -> Gc<'gc, Self> {
        let size = Self::size_for(refs.len());
        // SAFETY: the allocation is `size` bytes in the non-moving large
        // object space; every field and reference is initialized before the
        // image is used, and the collector cannot trace it before the
        // mutator's next safepoint.
        let image = unsafe {
            let object = ctx.allocate_raw(size, 8, Self::header_word(), Space::Los);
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
            // The image is not a nursery object, so the references just
            // stored have to be remembered.
            ctx.remember_new_object(object);
            image
        };
        ctx.finalizers()
            .register_reclaim(&crate::runtime::codegen::reclaim::DEAD_IMAGES, image);
        image
    }

    /// The address of the image, which generated code keeps in its owner
    /// word and loads constants through ([`Self::ref_offset`]). Images never
    /// move.
    pub(crate) fn address(&self) -> Address {
        Address::from_ref(self)
    }

    /// Reference `index`, as the collector last left it.
    pub(crate) fn ref_value(&self, index: usize) -> Option<Value<'gc>> {
        // SAFETY: in bounds by the check, initialized by `alloc`.
        (index < self.nrefs as usize).then(|| unsafe { *self.refs_base().add(index) })
    }

    /// The native part.
    ///
    /// A reference to the image proves the native part is there. The
    /// collector takes it only out of an image it found unreachable, which
    /// it does not resurrect. The same collection clears every weak
    /// reference to the image and frees it, so no reference to an image
    /// without its native part exists. `None` is for the collector's own
    /// view of a dead image.
    fn native(&self) -> Option<&PublishedCode> {
        // SAFETY: a `Box` leaked by `alloc`, or null. It is freed only
        // after `detach`, which a reachable image never sees.
        unsafe { self.native.load(Ordering::Acquire).as_ref() }
    }

    /// The compiled procedure this image owns, if it is one.
    pub(crate) fn unit(&self) -> Option<&CodeUnit> {
        match self.native()? {
            PublishedCode::Unit(unit) => Some(unit),
            PublishedCode::Stub(_) => None,
        }
    }

    /// The call IC stub this image owns, if it is one.
    pub(crate) fn stub(&self) -> Option<&CallIcStub> {
        match self.native()? {
            PublishedCode::Stub(stub) => Some(stub),
            PublishedCode::Unit(_) => None,
        }
    }

    /// Number of references this image keeps alive.
    pub(crate) fn nrefs(&self) -> usize {
        self.nrefs as usize
    }

    /// Takes the native part out of a dead image, once.
    ///
    /// # Safety
    ///
    /// The collector found the image unreachable in the collection that is
    /// running, and does not resurrect it.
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

/// Instruction stream and constant pool of one code block.
///
/// Layout, low to high addresses:
///
/// ```text
/// +-------------------------------+
/// | header: nconsts:u32           |
/// |         ncode:u32   (bytes)   |
/// |         npool:u32   (words)   |
/// |         mdsize:u32  (bytes)   |
/// +-------------------------------+  data[0]  <- md_ptr (null if mdsize == 0)
/// | metadata area (mdsize bytes)  |
/// +-------------------------------+
/// | const[nconsts-1]              |
/// | ...                           |
/// | const[0]                      |  entry - 24
/// | pool_ptr: *const u32          |  entry - 16   (raw address, NOT traced)
/// | md_ptr:   *mut u8             |  entry - 8    (raw address, NOT traced; null if mdsize == 0)
/// +-------------------------------+
/// | code bytes                    |  <- entry == constant_pointer
/// | pad to 4                      |
/// | aux pool (npool u32 words)    |  <- pool_ptr
/// +-------------------------------+
/// ```
///
/// `constant_pointer` (the interpreter register) is `entry` typed as `*const Value`.
/// Constant `i` is `constant_pointer.sub(3 + i)`. The pool pointer is
/// `*(constant_pointer.sub(2) as *const *const u32)`. The metadata pointer is
/// `*(constant_pointer.sub(1) as *const *mut u8)`. Both pointers point into the same
/// non-moving object, so they never need updating. The metadata area starts at `data[0]`,
/// so the buffer owning a metadata pointer is at a constant offset below it
/// ([`CodeBuffer::md_buffer`]).
#[repr(C)]
pub struct CodeBuffer<'gc> {
    pub nconsts: u32,
    /// Code bytes.
    pub ncode: u32,
    /// Aux pool words.
    pub npool: u32,
    /// Metadata area bytes.
    pub mdsize: u32,
    /// Whether the background compile of this code failed. The block is
    /// then never compiled. Set by the worker, read by the installer.
    pub build_failed: AtomicBool,
    /// The machine code a compile built for this code and no code block
    /// has installed yet, or the installed one.
    pub built: GcCell<CodeImage<'static>>,
    _marker: std::marker::PhantomData<&'gc ()>,
    data: [u64; 0],
}

extern "C" fn trace_code_buffer(obj: GcObject, visitor: &mut Visitor) {
    // SAFETY: `obj` is a `CodeBuffer` allocated by `CodeBuffer::new`, its
    // first `nconsts` data words are initialized values, and its metadata
    // area (if any) was initialized by `MetadataLayout::init`.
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
    // SAFETY: `obj` is a `CodeBuffer`, the counts are written before the
    // object is reachable.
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

fn code_buffer_header_word() -> u64 {
    class_header_word(
        ClassId::new(builtin_class_ids::CODE_BUFFER).expect("builtin class id is nonzero"),
    )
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

    /// Allocate a buffer holding `code`, `pool`, `consts` and a metadata area
    /// described by `md`.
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
        // SAFETY: the allocation is `size` bytes, the counts are written
        // before anything can trace the object, and every data word is
        // initialized below.
        unsafe {
            let object = ctx.allocate_raw(size, 8, code_buffer_header_word(), Space::NonMoving);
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
            // The buffer is not a nursery object, so the constants just
            // stored have to be remembered.
            ctx.remember_new_object(object);
            buffer
        }
    }

    /// Tells every call link in the area at `md` how far it sits from the
    /// buffer start, `md_offset` being the area's own offset.
    ///
    /// # Safety
    /// `md` was just initialized by `MetadataLayout::init`.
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

    /// Address of the first instruction.
    pub fn entry(&self) -> *const u8 {
        // SAFETY: the data area holds `nconsts` values, two pointers, then
        // the code.
        unsafe {
            self.consts_base()
                .add(self.nconsts as usize + 2)
                .cast::<u8>()
        }
    }

    /// Start of the constant words, just past the metadata area.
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

    /// The metadata area, or null when the code block has no metadata.
    pub fn metadata(&self) -> *mut u8 {
        // SAFETY: the pointer below the entry was written by `new`.
        unsafe { *(self.entry().sub(8) as *const *mut u8) }
    }

    /// The code buffer holding the metadata area at `md`, for the write
    /// barrier on cache fills. The area starts at the buffer's first data
    /// word and the buffer never moves, so this is a constant offset.
    ///
    /// # Safety
    ///
    /// `md` is a non-null area initialized by `MetadataLayout::init`
    /// inside a live `CodeBuffer` created by `new`, which outlives `'gc`.
    pub unsafe fn md_buffer(md: *const u8) -> Gc<'gc, Self> {
        // SAFETY: by the contract above the area is `data[0]` of a live buffer.
        unsafe {
            let addr = md.sub(std::mem::offset_of!(Self, data)) as usize;
            Gc::from_gc_object(GcObject::from_address(Address::from_usize(addr)))
        }
    }

    /// The metadata area of this buffer (the inverse of
    /// [`Self::md_buffer`]): its first data word.
    pub fn metadata_area(&self) -> *mut u8 {
        // SAFETY: `data` is the buffer's first data word, in bounds of the
        // allocation by construction.
        unsafe { (self as *const Self as *mut u8).add(std::mem::offset_of!(Self, data)) }
    }

    /// Slot of constant `index`.
    pub fn constant_slot(&self, index: usize) -> *mut Value<'gc> {
        debug_assert!(index < self.nconsts as usize, "constant index out of range");
        // SAFETY: bounds checked above, constants are stored in reverse.
        unsafe { self.consts_base().add(self.nconsts as usize - 1 - index) }
    }

    pub fn constant(&self, index: usize) -> Value<'gc> {
        // SAFETY: `constant_slot` returns an initialized slot.
        unsafe { *self.constant_slot(index) }
    }

    /// Whether `ip` points at an instruction of this buffer.
    pub fn contains(&self, ip: *const u8) -> bool {
        let start = self.entry();
        // SAFETY: one-past-the-end pointer of the same allocation.
        let end = unsafe { start.add(self.ncode as usize) };
        ip >= start && ip < end
    }
}

// SAFETY: CodeBuffer stores its class ID in the heap header selected at construction time.
unsafe impl<'gc> ClassTagged for CodeBuffer<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::CODE_BUFFER];

    const TYPE_NAME: &'static str = "code-buffer";
}

/// Root holder for the shared empty buffer behind native code blocks.
struct NativeBufferRoot<'gc> {
    buffer: Gc<'gc, CodeBuffer<'gc>>,
}

// SAFETY: the field is traced.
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
    /// Address of the entry instruction, the bytecode entry (`Closure::code`
    /// is the machine entry under the template interpreter).
    pub entrypoint: Address,
    pub kind: CodeBlockKind,
    pub arity: CodeArity,
    pub flags: CodeBlockFlags,
    /// Largest extent of a frame of this procedure, in slots: its registers
    /// plus the header and arguments of the largest call it makes.
    pub frame_size: u32,
    pub metadata: Lock<Value<'gc>>,
    pub buffer: Gc<'gc, CodeBuffer<'gc>>,
    /// Source locations: `#(#spans #(runs...))` (see [`pack_srcmap`]), or
    /// `#f` when stripped or absent. `spans` holds deduplicated span
    /// values (ids count from 1, id 0 means no span), `runs` holds
    /// `(start len flags id)` fixnum quadruples with disjoint,
    /// increasing byte-offset ranges.
    pub srcmap: Lock<Value<'gc>>,
    /// The single dispatch entry: the current best compiled entry, or none.
    /// Published with Release after the owner and the resume table are set,
    /// and CASed back to the baseline entry when an optimized unit retires.
    pub entry: CodeEntry,
    /// The baseline unit's entry, published once and never changed. With
    /// `CAPY_JIT_STABLE_ENTRY`, `closure.code` is healed to this redirect
    /// instead of an optimized entry, so a cached closure can never name a
    /// retirable unit.
    pub baseline_entry: CodeEntry,
    /// The owner of that code (`codegen/jit.rs`), if any: it keeps the code
    /// alive.
    pub machine: Lock<Option<Gc<'gc, CodeImage<'gc>>>>,
    /// Heat counted by the `enter`/`loop_hint` fast paths: one counter fed
    /// by entries and back-edges (HotSpot's summed semantics). The
    /// generated-code bump is a plain load/add/store, so lost updates
    /// under threads only delay tier-up.
    pub hot_count: AtomicU32,
    /// Retirements of this block's optimized code because a generic call
    /// stayed cold (see `MAX_COLD_RETRIES`). Each one doubles the heat the
    /// next optimizing compile waits for.
    pub cold_retries: AtomicU32,
    /// Which tier owns the current code, the install generation and the
    /// recompile count. Every commit and retire is generation-checked, so a
    /// late transition from an old unit is a no-op instead of a state
    /// overwrite.
    pub(crate) install: InstallState,
    /// The owner of the optimized code, if any: it keeps the code alive.
    /// Traced like [`machine`](Self::machine).
    pub optimized: Lock<Option<Gc<'gc, CodeImage<'gc>>>>,
    /// Deopt counts per pc, and the speculation bits the next compile reads.
    /// It holds no GC references, so the collector does not trace it.
    pub(crate) exits: Mutex<ExitProfile>,
    /// Times a watchpoint on a folded variable invalidated this block's
    /// optimized code. A block whose fold keeps firing (a per-call cell
    /// folded through a free slot, mutated by every call) is rebuilt
    /// without free-variable folds instead of recompiling on every call.
    pub watch_invalidations: AtomicU32,
    /// Whether a reload replaced this code. Old closures still run it.
    retired: AtomicBool,
    /// The reload epoch the penalties above belong to, see
    /// [`refresh_for_reload`](Self::refresh_for_reload).
    reload_epoch: AtomicU32,
    /// The reload epoch the last Tier 2 compile was claimed under.
    opt_epoch: AtomicU32,
}

fn code_block_header_word() -> u64 {
    class_header_word(
        ClassId::new(builtin_class_ids::CODE_BLOCK).expect("builtin class id is nonzero"),
    )
}

/// Everything needed to build a bytecode [`CodeBlock`].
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

    /// Build a code block for compiled bytecode.
    pub fn new_bytecode(ctx: MutationContext<'gc>, init: CodeBlockInit<'_, 'gc>) -> Gc<'gc, Self> {
        let buffer = CodeBuffer::new(ctx, init.code, init.pool, init.constants, &init.metadata);
        if crate::runtime::profile::armed() {
            crate::runtime::profile::maps::publish_interp(
                buffer.entry() as u64,
                init.code,
                init.srcmap,
                init.info,
            );
        }
        let code_block = ctx.allocate_with(
            Self {
                entrypoint: Address::from_ptr(buffer.entry()),
                kind: CodeBlockKind::Bytecode,
                arity: init.arity,
                flags: CodeBlockFlags::empty(),
                frame_size: init.frame_size,
                metadata: Lock::new(Self::normalize_metadata(init.info)),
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

    /// The shared buffer behind every native code block. Natives run on a Rust
    /// path chosen by closure kind, so the Rust engine never executes the entry
    /// address. The template interpreter's `interpreter_enter` still dispatches
    /// through it on its way to the bail handler, so the buffer holds one `nop`
    /// rather than no bytes at all.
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

    /// Build the code block of a native procedure or continuation.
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

    /// The Tier 2 state derived from the install word. Kept for readers that
    /// still match on `OptState`; `install.phase()` is authoritative.
    pub(crate) fn opt_state(&self) -> OptState {
        match self.install.phase() {
            Phase::NoCode | Phase::BaselineQueued | Phase::Baseline => OptState::None,
            Phase::OptQueued => OptState::Submitted,
            Phase::Opt => OptState::Installed,
            Phase::NotEntrant => OptState::Invalidated,
            Phase::Failed => OptState::Failed,
        }
    }

    /// Claim the one baseline compile of this block.
    pub(crate) fn claim_baseline_compile(&self) -> Option<Generation> {
        self.install.claim_baseline()
    }

    /// Publish a completed baseline install.
    pub(crate) fn commit_baseline(&self, generation: Generation) -> bool {
        self.install.commit(generation)
    }

    /// Move a block with baseline code, or with invalidated code, to the
    /// queued phase. Returns the install generation the caller owns, so the
    /// finished unit can only commit its own generation.
    pub(crate) fn claim_opt_compile(&self) -> Option<Generation> {
        let generation = self.install.claim_opt()?;
        self.opt_epoch
            .store(crate::runtime::codegen::reload::epoch(), Ordering::Relaxed);
        Some(generation)
    }

    /// Whether a reload replaced this code.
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

    /// Publish a completed Tier 2 install. False when the generation was
    /// retired while the install ran.
    pub(crate) fn commit_opt(&self, generation: Generation) -> bool {
        self.install.commit(generation)
    }

    /// Retire the installed Tier 2 unit of `generation`. A late retire of an
    /// older generation is a no-op.
    pub(crate) fn retire_opt(&self, generation: Generation) -> bool {
        let retired = self.install.retire(generation);
        if retired {
            crate::runtime::codegen::cache::note_retire();
        }
        retired
    }

    /// Release the claim of `generation` that will not run. A stale
    /// generation is a no-op, so an evicted job cannot release a newer claim.
    pub(crate) fn abort_opt(&self, generation: Generation) -> bool {
        self.install.abort(generation)
    }

    /// Count a failed build against the block's recompile budget.
    pub(crate) fn fail_opt(&self, generation: Generation) -> OptState {
        match self.install.fail(generation) {
            Phase::Failed => OptState::Failed,
            _ => OptState::Invalidated,
        }
    }

    /// Record one recompile of `generation`. The block goes back to
    /// `Invalidated`, to warm up for a recompile. Once `MAX_RECOMPILES` have
    /// been counted, the block is `Failed` and runs baseline only. A stale
    /// generation is a no-op, so an old unit's deopt cannot charge a newer
    /// install.
    pub(crate) fn note_recompile(&self, generation: Generation) -> OptState {
        match self.install.note_recompile(generation) {
            Phase::Failed => OptState::Failed,
            _ => OptState::Invalidated,
        }
    }

    /// Every bytecode pc where the next compile must not speculate.
    pub(crate) fn blocked_pcs(&self) -> Vec<u32> {
        self.exits
            .lock()
            .unwrap_or_else(|err| err.into_inner())
            .blocked_pcs()
    }

    /// Whether the next compile must not speculate at bytecode `pc`.
    pub(crate) fn speculation_blocked(&self, pc: u32) -> bool {
        self.exits
            .lock()
            .unwrap_or_else(|err| err.into_inner())
            .speculation_blocked(pc)
    }

    /// Whether the baseline code of this block is installed, as opposed to
    /// no code yet or marked never to compile.
    pub(crate) fn has_baseline_entry(&self) -> bool {
        matches!(
            self.baseline_entry.load(Ordering::Acquire),
            CodeState::Entry(_)
        )
    }

    pub fn code(&self) -> &[u8] {
        self.buffer.code()
    }

    /// Byte offset of `ip` from the entry, if it points into this code block.
    pub fn pc_of(&self, ip: *const u8) -> Option<usize> {
        if !self.buffer.contains(ip) {
            return None;
        }
        Some(ip as usize - self.buffer.entry() as usize)
    }

    /// Source location recorded for the instruction containing `pc`: an
    /// exact containment hit, never the left neighbor. `None` means no
    /// run covers `pc` (a gap, or a stripped/absent map).
    pub fn source_at_exact(&self, pc: usize) -> Option<SpanHit<'gc>> {
        lookup_srcmap(self.srcmap.get(), pc)
    }
}

/// Look up `pc` in a packed [`CodeBlock::srcmap`] value without a code
/// block (shared by [`CodeBlock::source_at_exact`] and the disassembler).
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

/// Pack deduplicated `spans` and `(start, len, flags, id)` `runs`
/// into the [`CodeBlock::srcmap`] shape. Span ids count from 1,
/// id 0 with [`SRC_FLAG_SYNTHETIC`] marks generated code that
/// carries no span.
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

/// Run flags in [`CodeBlock::srcmap`] rows (shared with the FASL wire
/// format and bytecode lowering).
/// Generated code with no span (span id 0): attributed to nothing,
/// never to a neighbor.
pub const SRC_FLAG_SYNTHETIC: u8 = 0x01;
/// Present but hidden from debugger stepping (reserved for P3b, never
/// set by lowering).
pub const SRC_FLAG_HIDDEN: u8 = 0x02;

/// An exact [`CodeBlock::source_at_exact`] hit: the recorded span (or
/// `#f` for synthetic runs) plus the run's flags.
pub struct SpanHit<'gc> {
    pub span: Value<'gc>,
    pub flags: u8,
}

/// The metadata field named `field` of `code_block`, when present.
pub(crate) fn procedure_field<'gc>(
    code_block: Gc<'gc, CodeBlock<'gc>>,
    field: &str,
) -> Option<Value<'gc>> {
    metadata_field(code_block.metadata.get(), field)
}

/// The field named `field` of a procedure's metadata. Entries that are not
/// pairs are skipped.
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

/// The debug information of a code block compiled with `-g`, from its `debug`
/// metadata: `#(level stop-points)`, see `(core compiler bytecode lower)`.
#[derive(Clone, Copy)]
pub(crate) struct DebugInfo<'gc> {
    pub level: i32,
    /// `#((pc . #(variables mask)) ...)` in increasing pc order. `variables` is
    /// `#(#(name register boxed?) ...)`. `mask` is the pool index of the live
    /// registers where a breakpoint may be set, else `#f`.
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

    /// Whether the code is compiled to be debugged: it keeps its frame and its
    /// variables, so no tier may reshape it.
    pub(crate) fn keeps_frames(code_block: Gc<'gc, CodeBlock<'gc>>) -> bool {
        Self::of(code_block).is_some_and(|info| info.level < 2)
    }

    /// The variables that can be read at the stop point `pc`, each
    /// `#(name register boxed?)`, or `None` when `pc` is not a stop point.
    pub(crate) fn variables_at(&self, pc: u32) -> Option<Gc<'gc, Vector<'gc>>> {
        self.stop_at(pc).map(|(variables, _)| variables)
    }

    /// The variables and the live mask of the stop point `pc`.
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

    /// The number of stop points.
    pub(crate) fn stop_count(&self) -> usize {
        self.stops.len()
    }

    /// The pc of the stop point `index`, its variables, and the pool index of
    /// its live mask when a breakpoint may be set there.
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

/// The procedure's name from its `name` metadata, when present.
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

/// `file:line:col` of a code block's own `source` metadata (the
/// procedure's span, as stored by `procedure_metadata`). `None` when absent
/// or malformed.
pub(crate) fn procedure_span<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<String> {
    span_short(procedure_field(code_block, "source")?)
}

/// The human-readable identity of a procedure for JIT logs and dump names:
/// `name at file:line:col` when both are known, whichever half exists
/// otherwise, and a fixed placeholder when neither does. Never a raw
/// address, because the address of a procedure changes between runs and says
/// nothing about which procedure it is.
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

/// `file:line:col` for a 9-vector span, or `None` when the value is not
/// one. Lines print as stored (1-based by the reader convention).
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

// SAFETY: `gc` for `CodeBlock` upholds all trait invariants
unsafe impl<'gc> ClassTagged for CodeBlock<'gc> {
    const CLASS_IDS: &'static [u32] = &[crate::heap::object::builtin_class_ids::CODE_BLOCK];

    const TYPE_NAME: &'static str = "code-block";
}

// SAFETY: `gc` for `CodeBlock` upholds all trait invariants
unsafe impl<'gc> Trace for CodeBlock<'gc> {
    // SAFETY: All GC-reachable fields are traced via `visitor`
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        visitor.trace(&mut self.metadata);
        visitor.trace(&mut self.buffer);
        visitor.trace(&mut self.srcmap);
        visitor.trace(&mut self.machine);
        visitor.trace(&mut self.optimized);
    }

    // SAFETY: Weak refs are processed through the given weak_processor
    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CodeArity(i32);

impl CodeArity {
    /// A multi-entry `case-lambda`. Its arities come from the clause table.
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
    /// Compiled bytecode.
    Bytecode,
    /// Native procedure or continuation, the code is a shared stub.
    NativeProc,
}

/// Tier 2 state of a code block, derived from [`InstallState`] for readers
/// that still match on a single discriminant.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub(crate) enum OptState {
    /// No Tier 2 compile has been requested, or the last one was released.
    None = 0,
    /// A Tier 2 compile is queued or running.
    Submitted = 1,
    /// Optimized code is published in the block's `entry`.
    Installed = 2,
    /// The optimized code was invalidated and waits for a recompile.
    Invalidated = 3,
    /// Tier 2 gave up on this block. It runs baseline code only.
    Failed = 4,
}
