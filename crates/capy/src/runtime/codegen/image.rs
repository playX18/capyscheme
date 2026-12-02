//! Loads a `Masm` image into executable memory: resolves externs, patches the reserved
//! `RpHeader`s, publishes symbols (GDB JIT interface, perf map) and registers
//! synthesized CIE/FDEs with the unwinder, one `CFA = sp + K` rule per region.

use std::io;

use mmtk::util::Address;
use onlineasm::Finished;
use onlineasm::Label;
use onlineasm::asmkit::{ExternalName, LoadedCode, Span};

use super::import::{ImportKey, ImportSlot, Resolve, RuntimeSym};
use super::masm::{
    CfiRecord, HeaderTarget, HeaderWords, Livemask, PendingHeader, SymbolKind, SymbolRecord,
    TOPLINK_TO_IMAGE_START,
};
use crate::runtime::code_memory::{CodeMemory, UnpublishedSpan, code_memory};
use crate::runtime::gdb_jit::{self, GdbJitRegistration, JitSymbol, LineRow, SourceLine};
use crate::utils::flags;

pub struct UnloadedImage {
    pub finished: Finished,
    pub symbols: Vec<SymbolRecord>,
    /// The sources of the code from each label on.
    pub lines: Vec<(Label, Option<SourceLine>)>,
    pub cfi: Vec<CfiRecord>,
    pub headers: Vec<PendingHeader>,
    /// Embedded live-mask blocks (data, not code): label and byte length.
    pub mask_blocks: Vec<(Label, usize)>,
    /// Import slots: what each 8-byte data island holds once linked.
    pub imports: Vec<(ImportKey, Label)>,
    pub tables: Vec<TablePatch>,
}

/// One write-once address table: 8-byte slots at `base`, filled after load
/// with the runtime address of each entry label.
pub struct TablePatch {
    pub base: Label,
    pub entries: Vec<Label>,
}

/// What a data word that holds an address refers to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DataTarget {
    Image(usize),
    Runtime(RuntimeSym),
}

/// An 8-byte data word at image offset `at` holding the address `target`
/// names, as loaded.
#[derive(Clone, Copy, Debug)]
pub(crate) struct DataReloc {
    pub(crate) at: usize,
    pub(crate) target: DataTarget,
}

pub struct LoadedSymbol {
    pub name: String,
    pub addr: usize,
    pub len: usize,
    pub kind: SymbolKind,
}

pub struct LoadedImage {
    pub(crate) loaded: LoadedCode,
    pub(crate) symbols: Vec<LoadedSymbol>,
    pub(crate) eh_frame: Option<EhFrame>,
    pub(crate) gdb: Option<GdbJitRegistration>,
    pub(crate) imports: Vec<ImportSlot>,
    pub(crate) data_relocs: Vec<DataReloc>,
}

/// `resolve` maps each declared extern to a Rust `extern "C"` function address.
pub fn load(
    image: UnloadedImage,
    resolve: impl Fn(&ExternalName) -> *const u8,
) -> io::Result<LoadedImage> {
    load_with(image, resolve, &|_| None)
}

/// [`load`], also filling import slots. An unresolved slot is an error, except the owner
/// word and constant slots, filled by the driver via [`LoadedImage::patch_word`].
pub fn load_with(
    image: UnloadedImage,
    resolve: impl Fn(&ExternalName) -> *const u8,
    imports: Resolve<'_>,
) -> io::Result<LoadedImage> {
    let memory = code_memory();
    let mut loaded = memory
        .with_allocator(|allocator| image.finished.load(allocator, &resolve))
        .map_err(|err| io::Error::other(format!("failed to load generated code: {err:?}")))?;
    let rx = loaded.rx() as usize;
    // From here on, an error drops `image`, which releases the span.
    let mut image_out = LoadedImage {
        loaded,
        symbols: Vec::new(),
        eh_frame: None,
        gdb: None,
        imports: Vec::new(),
        data_relocs: Vec::new(),
    };

    let mut symbols = Vec::with_capacity(image.symbols.len());
    for symbol in &image.symbols {
        let start = label_offset(&image.finished, symbol.start, &symbol.name)?;
        let end = label_offset(&image.finished, symbol.end, &symbol.name)?;
        if end < start {
            return Err(io::Error::other(format!(
                "symbol {} ends before it starts",
                symbol.name
            )));
        }
        symbols.push(LoadedSymbol {
            name: symbol.name.clone(),
            addr: rx + start as usize,
            len: (end - start) as usize,
            kind: symbol.kind,
        });
    }

    image_out.data_relocs = patch_headers(
        memory,
        &mut image_out.loaded,
        rx,
        &image.finished,
        &image.headers,
    )?;
    image_out.data_relocs.extend(patch_tables(
        memory,
        &mut image_out.loaded,
        rx,
        &image.finished,
        &image.tables,
    )?);

    image_out.imports = fill_imports(
        memory,
        &mut image_out.loaded,
        &image.finished,
        &image.imports,
        imports,
    )?;

    if flags::jit_gdb() && !symbols.is_empty() {
        let jit_symbols: Vec<JitSymbol> = symbols
            .iter()
            .map(|s| JitSymbol {
                name: &s.name,
                address: s.addr,
                size: s.len,
            })
            .collect();
        // Absolute addresses: the symfile is read from the file, not relocated.
        let eh_frame = EhFrame::for_symfile(rx, &image.finished, &image.cfi)?;
        let mut rows = Vec::with_capacity(image.lines.len());
        for (label, source) in image.lines {
            let offset = label_offset(&image.finished, label, "source line")?;
            rows.push(LineRow {
                address: rx + offset as usize,
                source,
            });
        }
        rows.sort_by_key(|row| row.address);
        let symfile = gdb_jit::build_symfile(
            rx,
            image.finished.data(),
            &jit_symbols,
            eh_frame.as_deref(),
            &rows,
        );
        image_out.gdb = GdbJitRegistration::register(symfile);
    }

    publish_perf_map(&symbols);

    image_out.eh_frame = EhFrame::register(rx, &image.finished, &image.cfi)?;
    image_out.symbols = symbols;
    Ok(image_out)
}

impl LoadedImage {
    pub(crate) fn data_relocs(&self) -> &[DataReloc] {
        &self.data_relocs
    }

    pub(crate) fn imports(&self) -> &[ImportSlot] {
        &self.imports
    }

    pub fn symbols(&self) -> &[LoadedSymbol] {
        &self.symbols
    }

    pub fn symbol_addr(&self, name: &str) -> Option<*const u8> {
        self.symbols
            .iter()
            .find(|s| s.name == name)
            .map(|s| s.addr as *const u8)
    }

    /// The symbol whose range contains `addr`, for mapping backtrace frames.
    pub fn symbol_for(&self, addr: usize) -> Option<&LoadedSymbol> {
        self.symbols
            .iter()
            .find(|s| addr >= s.addr && addr < s.addr + s.len)
    }

    pub fn base(&self) -> Address {
        Address::from_ptr(self.loaded.rx())
    }

    pub fn code_size(&self) -> usize {
        self.loaded.code_size()
    }

    pub fn span(&self) -> Span {
        *self.loaded.span()
    }

    pub fn patch(&mut self, offset: usize, bytes: &[u8]) -> io::Result<()> {
        // SAFETY: `load` has not published this image: no code block points at it yet.
        let span = unsafe { UnpublishedSpan::new(self.loaded.span_mut()) };
        code_memory().patch(span, offset, bytes)
    }

    pub fn patch_word(&mut self, offset: usize, value: u64) -> io::Result<()> {
        self.patch(offset, &value.to_ne_bytes())
    }

    pub(crate) fn patch_reloc(&mut self, at: usize, offset: usize) -> io::Result<()> {
        let value = (self.base() + offset).as_usize() as u64;
        self.data_relocs.push(DataReloc {
            at,
            target: DataTarget::Image(offset),
        });
        self.patch(at, &value.to_ne_bytes())
    }

    /// Patches unpublished code through a shared reference (the image is already in its heap
    /// owner). No thread may execute or concurrently patch the range.
    pub fn patch_unpublished(&self, offset: usize, bytes: &[u8]) -> io::Result<()> {
        let mut span = *self.loaded.span();
        // SAFETY: the caller guarantees no thread executes the range (see above).
        code_memory().patch(unsafe { UnpublishedSpan::new(&mut span) }, offset, bytes)
    }
}

/// Dropping on any path (link error, lost install race, finalized owner) frees the memory.
impl Drop for LoadedImage {
    fn drop(&mut self) {
        self.eh_frame.take();
        drop(self.gdb.take());
        let span = *self.loaded.span();
        if let Err(err) = code_memory().release_span(span) {
            super::jit::config::CODE_RELEASE_FAILURES
                .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            log::warn!(target: crate::heap::logging::JIT_LOG_TARGET, " {err}");
            debug_assert!(false, "code memory release failed: {err}");
        }
    }
}

fn label_offset(finished: &Finished, label: Label, what: &str) -> io::Result<u32> {
    finished
        .offset(label)
        .ok_or_else(|| io::Error::other(format!("label for {what} was never bound")))
}

fn patch_headers(
    memory: &CodeMemory,
    loaded: &mut LoadedCode,
    rx: usize,
    finished: &Finished,
    headers: &[PendingHeader],
) -> io::Result<Vec<DataReloc>> {
    let mut relocs = Vec::new();
    if headers.is_empty() {
        return Ok(relocs);
    }
    let mut blobs: Vec<(usize, Vec<u8>)> = Vec::with_capacity(headers.len());
    for header in headers {
        let at = label_offset(finished, header.header, "RpHeader")? as usize;
        let ra = label_offset(finished, header.ra, "RpHeader return")? as usize;
        let resolve_toplink = |toplink: usize| {
            if toplink == TOPLINK_TO_IMAGE_START {
                (ra - 16) as u64
            } else {
                toplink as u64
            }
        };
        let words: Vec<u64> = match &header.words {
            HeaderWords::Full {
                mv_return_address,
                livemask,
                toplink,
                frame_size,
            } => {
                let mv_return_address = match *mv_return_address {
                    HeaderTarget::Runtime(sym) => {
                        relocs.push(DataReloc {
                            at,
                            target: DataTarget::Runtime(sym),
                        });
                        sym.address() as usize
                    }
                    HeaderTarget::Label(label) => {
                        let off =
                            label_offset(finished, label, "RpHeader mv return address")? as usize;
                        relocs.push(DataReloc {
                            at,
                            target: DataTarget::Image(off),
                        });
                        rx + off
                    }
                };
                let livemask = match *livemask {
                    Livemask::Word(word) => word,
                    Livemask::Data(label) => {
                        let off =
                            label_offset(finished, label, "RpHeader livemask block")? as usize;
                        relocs.push(DataReloc {
                            at: at + 8,
                            target: DataTarget::Image(off),
                        });
                        rx + off
                    }
                };
                vec![
                    mv_return_address as u64,
                    livemask as u64,
                    resolve_toplink(*toplink),
                    *frame_size as u64,
                ]
            }
            HeaderWords::Compact(compact) => {
                vec![
                    resolve_toplink(compact.toplink),
                    compact.mask_size_mode as u64,
                ]
            }
        };
        if ra.wrapping_sub(at) != words.len() * 8 {
            return Err(io::Error::other(format!(
                "return-point header reservation is {} bytes, not {}",
                ra.wrapping_sub(at),
                words.len() * 8
            )));
        }
        blobs.push((
            at,
            words.iter().flat_map(|word| word.to_ne_bytes()).collect(),
        ));
    }
    let patches: Vec<(usize, &[u8])> = blobs.iter().map(|(at, blob)| (*at, &blob[..])).collect();
    // SAFETY: `loaded` is still being linked by its caller, nothing runs it yet.
    memory.patch_many(unsafe { UnpublishedSpan::new(loaded.span_mut()) }, &patches)?;
    Ok(relocs)
}

fn fill_imports(
    memory: &CodeMemory,
    loaded: &mut LoadedCode,
    finished: &Finished,
    imports: &[(ImportKey, Label)],
    resolve: Resolve<'_>,
) -> io::Result<Vec<ImportSlot>> {
    let mut slots = Vec::with_capacity(imports.len());
    let mut blobs: Vec<(usize, [u8; 8])> = Vec::new();
    for &(key, label) in imports {
        let at = label_offset(finished, label, "import slot")? as usize;
        slots.push(ImportSlot { key, at });
        let value = match key {
            ImportKey::Runtime(sym) => Some(sym.address()),
            key => resolve(&key),
        };
        match value {
            Some(value) => blobs.push((at, value.to_ne_bytes())),
            // Filled at install; any other unresolved key would run with its placeholder.
            None if matches!(key, ImportKey::Owner) => {}
            None => {
                return Err(io::Error::other(format!(
                    "the import {key:?} of the image was not resolved"
                )));
            }
        }
    }
    let patches: Vec<(usize, &[u8])> = blobs.iter().map(|(at, blob)| (*at, &blob[..])).collect();
    if !patches.is_empty() {
        // SAFETY: `loaded` is still being linked by its caller, nothing runs it yet.
        memory.patch_many(unsafe { UnpublishedSpan::new(loaded.span_mut()) }, &patches)?;
    }
    Ok(slots)
}

fn patch_tables(
    memory: &CodeMemory,
    loaded: &mut LoadedCode,
    rx: usize,
    finished: &Finished,
    tables: &[TablePatch],
) -> io::Result<Vec<DataReloc>> {
    let mut relocs = Vec::new();
    if tables.is_empty() {
        return Ok(relocs);
    }
    let mut blobs: Vec<(usize, Vec<u8>)> = Vec::with_capacity(tables.len());
    for table in tables {
        let at = label_offset(finished, table.base, "address table")? as usize;
        let mut blob = Vec::with_capacity(table.entries.len() * 8);
        for (index, entry) in table.entries.iter().enumerate() {
            let off = label_offset(finished, *entry, "address table entry")? as usize;
            relocs.push(DataReloc {
                at: at + index * 8,
                target: DataTarget::Image(off),
            });
            blob.extend_from_slice(&(rx + off).to_ne_bytes());
        }
        blobs.push((at, blob));
    }
    let patches: Vec<(usize, &[u8])> = blobs
        .iter()
        .map(|(at, blob)| (*at, blob.as_slice()))
        .collect();
    // SAFETY: `loaded` is still being linked by its caller, nothing runs it yet.
    memory.patch_many(unsafe { UnpublishedSpan::new(loaded.span_mut()) }, &patches)?;
    Ok(relocs)
}

pub(crate) fn publish_perf_map_range(name: &str, start: usize, end: usize) {
    if !flags::perf_map() || end <= start {
        return;
    }
    publish_perf_map(&[LoadedSymbol {
        name: name.to_owned(),
        addr: start,
        len: end - start,
        kind: SymbolKind::Function,
    }]);
}

fn publish_perf_map(symbols: &[LoadedSymbol]) {
    if !crate::utils::flags::perf_map() {
        return;
    }
    // perf reads `/tmp/perf-PID.map` on Linux. The path is fixed because `temp_dir()` is not
    // `/tmp` on macOS, where samplers are pointed at the file by hand.
    let path = std::path::PathBuf::from(format!("/tmp/perf-{}.map", std::process::id()));
    let mut file = match std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&path)
    {
        Ok(file) => file,
        Err(err) => {
            log::warn!(target: crate::heap::logging::JIT_LOG_TARGET, "CAPY_PERF_MAP: cannot open {}: {err}", path.display());
            return;
        }
    };
    use std::io::Write;
    for symbol in symbols {
        if writeln!(file, "{:x} {:x} {}", symbol.addr, symbol.len, symbol.name).is_err() {
            log::warn!(target: crate::heap::logging::JIT_LOG_TARGET, "CAPY_PERF_MAP: cannot write {}", path.display());
            return;
        }
    }
}

unsafe extern "C" {
    fn __register_frame(fde: *const u8);
    fn __deregister_frame(fde: *const u8);
}

/// Synthesized `.eh_frame`, alive while registered. macOS libunwind takes one FDE
/// pointer per call, Linux libgcc the `.eh_frame` start.
pub(crate) struct EhFrame {
    bytes: Box<[u8]>,
    fdes: Vec<*const u8>,
}

const DW_CFA_NOP: u8 = 0x00;
const DW_CFA_DEF_CFA: u8 = 0x0c;
const DW_CFA_OFFSET: u8 = 0x80;
/// macOS unwinding expects PC-relative FDE addresses; the symfile copy is always absolute.
const DW_EH_PE_ABSPTR: u8 = 0x00;
const DW_EH_PE_PCREL: u8 = 0x10;

#[cfg(target_arch = "x86_64")]
const CFA_REG: u64 = 7; // RSP
#[cfg(target_arch = "aarch64")]
const CFA_REG: u64 = 31; // SP
// x86-64 keeps the return address at `[CFA-8]`; AArch64 saves `lr` at `[CFA-16]`.
#[cfg(target_arch = "x86_64")]
const RA_REG: u64 = 16; // RIP
#[cfg(target_arch = "x86_64")]
const RA_FACTORED_OFFSET: u64 = 1;
#[cfg(target_arch = "aarch64")]
const RA_REG: u64 = 30; // X30 (LR)
#[cfg(target_arch = "aarch64")]
const RA_FACTORED_OFFSET: u64 = 2;

fn push_uleb(out: &mut Vec<u8>, mut value: u64) {
    loop {
        let chunk = (value & 0x7f) as u8;
        value >>= 7;
        if value == 0 {
            out.push(chunk);
            return;
        }
        out.push(chunk | 0x80);
    }
}

impl EhFrame {
    fn register(rx: usize, finished: &Finished, regions: &[CfiRecord]) -> io::Result<Option<Self>> {
        if regions.is_empty() {
            return Ok(None);
        }

        let mut offsets = Vec::with_capacity(regions.len());
        for region in regions {
            offsets.push((
                label_offset(finished, region.start, "CFI region")? as usize,
                label_offset(finished, region.end, "CFI region")? as usize,
                region.cfa_offset,
            ));
        }
        Self::register_offsets(rx, &offsets)
    }

    /// [`Self::register`] for regions already in image offsets, as a restored
    /// image keeps them.
    pub(crate) fn register_offsets(
        rx: usize,
        regions: &[(usize, usize, u32)],
    ) -> io::Result<Option<Self>> {
        if regions.is_empty() {
            return Ok(None);
        }

        let (bytes, _fde_offsets) =
            Self::build_offsets(rx, regions, cfg!(target_vendor = "apple"))?;
        // SAFETY: the pointers stay valid until `drop` deregisters them. Registration races
        // `_dl_fini` deregistration, so the JIT exit drain joins every worker before `exit()`.
        unsafe {
            #[cfg(target_vendor = "apple")]
            let fdes: Vec<*const u8> = {
                let base = bytes.as_ptr();
                let fdes: Vec<*const u8> = _fde_offsets.iter().map(|&off| base.add(off)).collect();
                for &fde in &fdes {
                    __register_frame(fde);
                }
                fdes
            };
            #[cfg(not(target_vendor = "apple"))]
            let fdes: Vec<*const u8> = {
                __register_frame(bytes.as_ptr());
                Vec::new()
            };
            Ok(Some(Self { bytes, fdes }))
        }
    }

    /// CIE/FDEs for the GDB JIT symfile, with absolute addresses since debuggers read them
    /// from the file. Without it lldb unwinds by frame pointer and shows the bail handler twice.
    fn for_symfile(
        rx: usize,
        finished: &Finished,
        regions: &[CfiRecord],
    ) -> io::Result<Option<Vec<u8>>> {
        if regions.is_empty() {
            return Ok(None);
        }
        let (bytes, _) = Self::build(rx, finished, regions, false)?;
        Ok(Some(bytes.into_vec()))
    }

    /// `pcrel` selects PC-relative FDE addresses (Apple registration). Returns the bytes and
    /// the FDE offsets.
    fn build(
        rx: usize,
        finished: &Finished,
        regions: &[CfiRecord],
        pcrel: bool,
    ) -> io::Result<(Box<[u8]>, Vec<usize>)> {
        let mut offsets = Vec::with_capacity(regions.len());
        for region in regions {
            let start = label_offset(finished, region.start, "CFI region")? as usize;
            let end = label_offset(finished, region.end, "CFI region")? as usize;
            offsets.push((start, end, region.cfa_offset));
        }
        Self::build_offsets(rx, &offsets, pcrel)
    }

    pub(crate) fn build_offsets(
        rx: usize,
        regions: &[(usize, usize, u32)],
        pcrel: bool,
    ) -> io::Result<(Box<[u8]>, Vec<usize>)> {
        let mut bytes = Vec::new();
        let mut fde_offsets = Vec::with_capacity(regions.len());

        // CIE with augmentation "zR" and no initial instructions, each FDE
        // sets its own CFA rule.
        let cie_at = bytes.len();
        bytes.extend_from_slice(&0u32.to_le_bytes()); // length, filled below
        bytes.extend_from_slice(&0u32.to_le_bytes()); // CIE id
        bytes.push(1); // version
        bytes.extend_from_slice(b"zR\0");
        push_uleb(&mut bytes, 1); // code alignment
        bytes.push(0x78); // data alignment: SLEB128(-8)
        bytes.push(RA_REG as u8);
        push_uleb(&mut bytes, 1); // augmentation data length
        bytes.push(if pcrel {
            DW_EH_PE_PCREL
        } else {
            DW_EH_PE_ABSPTR
        });
        while (bytes.len() - cie_at) % 4 != 0 {
            bytes.push(DW_CFA_NOP);
        }
        let cie_len = (bytes.len() - cie_at - 4) as u32;
        bytes[cie_at..cie_at + 4].copy_from_slice(&cie_len.to_le_bytes());

        // pc_begin targets, for the PC-relative fixup below.
        let mut pc_begins = Vec::with_capacity(regions.len());
        for &(start, end, cfa_offset) in regions {
            if end < start {
                return Err(io::Error::other("CFI region ends before it starts"));
            }
            pc_begins.push(rx + start);
            let fde_at = bytes.len();
            fde_offsets.push(fde_at);
            bytes.extend_from_slice(&0u32.to_le_bytes()); // length, filled below
            // CIE pointer: this field's address minus the CIE address.
            bytes.extend_from_slice(&((fde_at + 4 - cie_at) as u32).to_le_bytes());
            // In `.eh_frame` (unlike `.debug_frame`) pc_begin/pc_range precede augmentation.
            if pcrel {
                bytes.extend_from_slice(&0u64.to_le_bytes());
            } else {
                bytes.extend_from_slice(&((rx + start) as u64).to_le_bytes());
            }
            bytes.extend_from_slice(&((end - start) as u64).to_le_bytes());
            push_uleb(&mut bytes, 0); // FDE augmentation data length
            bytes.push(DW_CFA_DEF_CFA);
            push_uleb(&mut bytes, CFA_REG);
            push_uleb(&mut bytes, cfa_offset as u64);
            bytes.push(DW_CFA_OFFSET | RA_REG as u8);
            push_uleb(&mut bytes, RA_FACTORED_OFFSET);
            while (bytes.len() - fde_at) % 4 != 0 {
                bytes.push(DW_CFA_NOP);
            }
            let fde_len = (bytes.len() - fde_at - 4) as u32;
            bytes[fde_at..fde_at + 4].copy_from_slice(&fde_len.to_le_bytes());
        }
        bytes.extend_from_slice(&0u32.to_le_bytes()); // terminator

        let mut bytes = bytes.into_boxed_slice();
        // pc_begin sits 8 bytes into the FDE (length + CIE pointer).
        if pcrel {
            let base = bytes.as_ptr() as usize;
            for (i, &fde_at) in fde_offsets.iter().enumerate() {
                let field = fde_at + 8;
                let rel = (pc_begins[i] as i64).wrapping_sub((base + field) as i64);
                bytes[field..field + 8].copy_from_slice(&rel.to_le_bytes());
            }
        }
        Ok((bytes, fde_offsets))
    }
}

impl Drop for EhFrame {
    fn drop(&mut self) {
        // SAFETY: each pointer was registered and the bytes are still alive,
        // fields drop after this runs.
        unsafe {
            #[cfg(target_vendor = "apple")]
            for &fde in &self.fdes {
                __deregister_frame(fde);
            }
            #[cfg(not(target_vendor = "apple"))]
            __deregister_frame(self.bytes.as_ptr());
        }
    }
}
