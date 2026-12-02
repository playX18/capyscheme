//! GDB JIT interface support.
//!
//! GDB discovers JITed code by watching `__jit_debug_register_code` and reading
//! `__jit_debug_descriptor`. This module owns the process-global registration
//! list and entry lifetime, plus the in-memory ELF symfile builder used for
//! generated code with `object::write`, with DWARF line tables that map it to
//! Scheme sources. Registration is opt-in (`CAPY_JIT_GDB=1`). lldb reads these
//! files on macOS too, with `plugin.jit-loader.gdb.enable` on.

use std::{
    collections::HashMap,
    path::Path,
    ptr,
    sync::{LazyLock, Mutex},
};

use gimli::write::{
    Address, AttributeValue, DwarfUnit, EndianVec, FileId, LineProgram, LineString, Sections,
};

use crate::heap::Gc;
use crate::runtime::objectmodel::proc::{procedure_field, procedure_name};
use crate::runtime::objectmodel::{CodeBlock, Str, Value, Vector};

const JIT_NOACTION: u32 = 0;
const JIT_REGISTER_FN: u32 = 1;
const JIT_UNREGISTER_FN: u32 = 2;

#[repr(C)]
pub struct JitCodeEntry {
    next_entry: *mut JitCodeEntry,
    prev_entry: *mut JitCodeEntry,
    symfile_addr: *const u8,
    symfile_size: u64,
}

#[repr(C)]
pub struct JitDescriptor {
    version: u32,
    action_flag: u32,
    relevant_entry: *mut JitCodeEntry,
    first_entry: *mut JitCodeEntry,
}

#[unsafe(no_mangle)]
pub static mut __jit_debug_descriptor: JitDescriptor = JitDescriptor {
    version: 1,
    action_flag: JIT_NOACTION,
    relevant_entry: ptr::null_mut(),
    first_entry: ptr::null_mut(),
};

#[unsafe(no_mangle)]
#[inline(never)]
pub extern "C" fn __jit_debug_register_code() {
    std::hint::black_box(());
}

static JIT_LOCK: LazyLock<Mutex<()>> = LazyLock::new(|| Mutex::new(()));
static PERMANENT_REGISTRATIONS: LazyLock<Mutex<Vec<GdbJitRegistration>>> =
    LazyLock::new(|| Mutex::new(Vec::new()));

pub struct GdbJitRegistration {
    object: Box<[u8]>,
    entry: Box<JitCodeEntry>,
    registered: bool,
}

// The entry points at bytes owned by the same registration. Mutating the global
// descriptor is serialized by `JIT_LOCK`.
// SAFETY: `GdbJitRegistration` is `Send` because all mutable state is protected by synchronization or it owns no mutable shared state
unsafe impl Send for GdbJitRegistration {}

impl GdbJitRegistration {
    pub fn register(object: Vec<u8>) -> Option<Self> {
        if object.is_empty() {
            return None;
        }

        let object = object.into_boxed_slice();
        let mut entry = Box::new(JitCodeEntry {
            next_entry: ptr::null_mut(),
            prev_entry: ptr::null_mut(),
            symfile_addr: object.as_ptr(),
            symfile_size: object.len() as u64,
        });

        let _guard = JIT_LOCK.lock().expect("GDB JIT lock poisoned");
        // SAFETY: Invariants are upheld by the surrounding context
        unsafe {
            let descriptor = ptr::addr_of_mut!(__jit_debug_descriptor);
            let entry_ptr: *mut JitCodeEntry = &mut *entry;
            (*entry_ptr).next_entry = (*descriptor).first_entry;
            if !(*descriptor).first_entry.is_null() {
                (*(*descriptor).first_entry).prev_entry = entry_ptr;
            }
            (*descriptor).first_entry = entry_ptr;
            (*descriptor).relevant_entry = entry_ptr;
            (*descriptor).action_flag = JIT_REGISTER_FN;
            __jit_debug_register_code();
            (*descriptor).action_flag = JIT_NOACTION;
        }

        Some(Self {
            object,
            entry,
            registered: true,
        })
    }

    pub fn unregister(&mut self) {
        if !self.registered {
            return;
        }

        let _guard = JIT_LOCK.lock().expect("GDB JIT lock poisoned");
        // SAFETY: Invariants are upheld by the surrounding context
        unsafe {
            let descriptor = ptr::addr_of_mut!(__jit_debug_descriptor);
            let entry_ptr: *mut JitCodeEntry = &mut *self.entry;
            if !(*entry_ptr).prev_entry.is_null() {
                (*(*entry_ptr).prev_entry).next_entry = (*entry_ptr).next_entry;
            } else {
                (*descriptor).first_entry = (*entry_ptr).next_entry;
            }

            if !(*entry_ptr).next_entry.is_null() {
                (*(*entry_ptr).next_entry).prev_entry = (*entry_ptr).prev_entry;
            }

            (*descriptor).relevant_entry = entry_ptr;
            (*descriptor).action_flag = JIT_UNREGISTER_FN;
            __jit_debug_register_code();
            (*descriptor).action_flag = JIT_NOACTION;
            (*descriptor).relevant_entry = ptr::null_mut();
            (*entry_ptr).next_entry = ptr::null_mut();
            (*entry_ptr).prev_entry = ptr::null_mut();
        }
        self.registered = false;
    }

    pub fn object_len(&self) -> usize {
        self.object.len()
    }
}

impl Drop for GdbJitRegistration {
    fn drop(&mut self) {
        self.unregister();
    }
}

pub fn register_permanent_object(object: Vec<u8>) {
    if let Some(registration) = GdbJitRegistration::register(object) {
        PERMANENT_REGISTRATIONS
            .lock()
            .expect("GDB JIT registration list poisoned")
            .push(registration);
    }
}

/// Copies of every symfile currently linked in the descriptor, for tests. The
/// bytes are copied under the JIT lock: entries owned by other threads may be
/// unregistered and freed at any time.
#[cfg(test)]
pub fn symfiles_for_test() -> Vec<Vec<u8>> {
    let _guard = JIT_LOCK.lock().expect("GDB JIT lock poisoned");
    // SAFETY: Invariants are upheld by the surrounding context
    unsafe {
        let descriptor = ptr::addr_of!(__jit_debug_descriptor);
        let mut out = Vec::new();
        let mut entry = (*descriptor).first_entry;
        while !entry.is_null() {
            let bytes =
                std::slice::from_raw_parts((*entry).symfile_addr, (*entry).symfile_size as usize);
            out.push(bytes.to_vec());
            entry = (*entry).next_entry;
        }
        out
    }
}

/// One symbol in a [`build_symfile`] symfile: its name and absolute runtime
/// address range.
pub struct JitSymbol<'a> {
    pub name: &'a str,
    pub address: usize,
    pub size: usize,
}

/// A place in a source file. Lines and columns count from one.
pub struct SourceLine {
    pub file: String,
    pub line: u32,
    pub column: u32,
}

impl SourceLine {
    /// The source of the instruction at `pc` of `code_block`.
    pub fn of<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>, pc: usize) -> Option<Self> {
        Self::of_span(code_block.source_at_exact(pc)?.span)
    }

    /// Where `code_block`'s procedure is defined.
    pub fn definition<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<Self> {
        Self::of_span(procedure_field(code_block, "source")?)
    }

    fn of_span(span: Value<'_>) -> Option<Self> {
        let span = span.try_as::<Vector>()?;
        if span.len() < 3 {
            return None;
        }
        Some(Self {
            file: span[0].get().try_as::<Str>()?.to_string(),
            line: u32::try_from(span[1].get().int32()?).ok()?,
            column: u32::try_from(span[2].get().int32()?).ok()? + 1,
        })
    }
}

/// The name debuggers know the compiled code of `code_block` by.
pub fn symbol_name<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> String {
    match procedure_name(code_block) {
        Some(name) => format!("scm_{name}"),
        None => match SourceLine::definition(code_block) {
            Some(source) => format!("scm_lambda@{}_{}", source.file, source.line),
            None => String::from("scm_lambda"),
        },
    }
}

/// The machine code from `address` on comes from `source`, `None` for code no
/// source line stands for.
pub struct LineRow {
    pub address: usize,
    pub source: Option<SourceLine>,
}

/// The DWARF sections that name the functions of the code at `base` and map it
/// to sources. `rows` are in address order.
fn debug_sections(
    base: usize,
    code_len: usize,
    symbols: &[JitSymbol],
    rows: &[LineRow],
) -> gimli::write::Result<Sections<EndianVec<gimli::LittleEndian>>> {
    let encoding = gimli::Encoding {
        format: gimli::Format::Dwarf32,
        version: 4,
        address_size: 8,
    };
    // Relative source paths are relative to the directory the runtime is in.
    let directory = std::env::current_dir()
        .map(|dir| dir.to_string_lossy().into_owned())
        .unwrap_or_else(|_| String::from("."));
    let string = |text: &str| LineString::String(text.as_bytes().to_vec());
    let main_file = rows
        .iter()
        .find_map(|row| row.source.as_ref())
        .map_or("?", |source| source.file.as_str());

    let mut dwarf = DwarfUnit::new(encoding);
    let mut program = LineProgram::new(
        encoding,
        gimli::LineEncoding::default(),
        string(&directory),
        None,
        string(main_file),
        None,
    );
    let mut files: HashMap<&str, FileId> = HashMap::new();
    if let Some(first) = rows.first() {
        program.begin_sequence(Some(Address::Constant(first.address as u64)));
        let mut file_id = None;
        for (index, row) in rows.iter().enumerate() {
            // The last row of an address wins.
            if rows.get(index + 1).is_some_and(|next| next.address == row.address) {
                continue;
            }
            if let Some(source) = &row.source {
                file_id = Some(*files.entry(&source.file).or_insert_with(|| {
                    let path = Path::new(&source.file);
                    let name = path
                        .file_name()
                        .map_or(source.file.clone(), |name| name.to_string_lossy().into_owned());
                    let parent = path
                        .parent()
                        .map(|parent| parent.to_string_lossy().into_owned())
                        .filter(|parent| !parent.is_empty());
                    let directory = match parent {
                        Some(parent) => program.add_directory(string(&parent)),
                        None => program.default_directory(),
                    };
                    program.add_file(string(&name), directory, None)
                }));
            }
            let line = program.row();
            line.address_offset = (row.address - first.address) as u64;
            if let Some(file) = file_id {
                line.file = file;
            }
            line.line = row.source.as_ref().map_or(0, |source| source.line.into());
            line.column = row.source.as_ref().map_or(0, |source| source.column.into());
            program.generate_row();
        }
        program.end_sequence((base + code_len - first.address) as u64);
    }
    dwarf.unit.line_program = program;

    let name = AttributeValue::String(main_file.as_bytes().to_vec());
    let root = dwarf.unit.root();
    let entry = dwarf.unit.get_mut(root);
    entry.set(gimli::DW_AT_name, name);
    entry.set(
        gimli::DW_AT_comp_dir,
        AttributeValue::String(directory.into_bytes()),
    );
    // Debuggers evaluate expressions in a frame of this unit as C.
    entry.set(
        gimli::DW_AT_language,
        AttributeValue::Language(gimli::DW_LANG_C99),
    );
    entry.set(
        gimli::DW_AT_low_pc,
        AttributeValue::Address(Address::Constant(base as u64)),
    );
    entry.set(gimli::DW_AT_high_pc, AttributeValue::Udata(code_len as u64));
    if !rows.is_empty() {
        entry.set(gimli::DW_AT_stmt_list, AttributeValue::LineProgramRef);
    }
    for symbol in symbols {
        let id = dwarf.unit.add(root, gimli::DW_TAG_subprogram);
        let function = dwarf.unit.get_mut(id);
        function.set(
            gimli::DW_AT_name,
            AttributeValue::String(symbol.name.as_bytes().to_vec()),
        );
        function.set(
            gimli::DW_AT_low_pc,
            AttributeValue::Address(Address::Constant(symbol.address as u64)),
        );
        function.set(gimli::DW_AT_high_pc, AttributeValue::Udata(symbol.size as u64));
    }

    let mut sections = Sections::new(EndianVec::new(gimli::LittleEndian));
    dwarf.write(&mut sections)?;
    Ok(sections)
}

/// Builds an in-memory ELF symfile for generated code: one `.text` section
/// holding a copy of `code` plus one function symbol per entry in `symbols`,
/// and the debug sections for `rows`.
///
/// `base` is the address `code[0]` runs at. The file is `ET_EXEC` with
/// `.text` at its real load address and absolute `st_value`s, the way LLVM's
/// and JSC's JIT symfiles look. GDB reads either form, but lldb's JIT loader
/// only resolves addresses through sections: `SHN_ABS` symbols unwind fine
/// yet never get names.
pub fn build_symfile(
    base: usize,
    code: &[u8],
    symbols: &[JitSymbol],
    eh_frame: Option<&[u8]>,
    rows: &[LineRow],
) -> Vec<u8> {
    let arch = {
        #[cfg(target_arch = "x86_64")]
        {
            object::Architecture::X86_64
        }
        #[cfg(target_arch = "aarch64")]
        {
            object::Architecture::Aarch64
        }
    };
    let mut object =
        object::write::Object::new(object::BinaryFormat::Elf, arch, object::Endianness::Little);
    let text = object.add_section(Vec::new(), b".text".to_vec(), object::SectionKind::Text);
    object.section_mut(text).set_data(code, 16);
    if let Some(eh_frame) = eh_frame {
        // Unwind info for debuggers that read the symfile (lldb): a plain
        // unloaded section found by name, with absolute FDE addresses.
        let unwind = object.add_section(
            Vec::new(),
            b".eh_frame".to_vec(),
            object::SectionKind::Other,
        );
        object.section_mut(unwind).set_data(eh_frame, 8);
    }
    match debug_sections(base, code.len(), symbols, rows) {
        Ok(sections) => {
            let added: Result<(), std::convert::Infallible> = sections.for_each(|id, data| {
                if !data.slice().is_empty() {
                    let section = object.add_section(
                        Vec::new(),
                        id.name().as_bytes().to_vec(),
                        object::SectionKind::Debug,
                    );
                    object
                        .section_mut(section)
                        .set_data(data.slice().to_vec(), 1);
                }
                Ok(())
            });
            let Ok(()) = added;
        }
        Err(err) => log::warn!(
            target: crate::heap::logging::JIT_LOG_TARGET,
            "CAPY_JIT_GDB: cannot write debug information: {err}"
        ),
    }
    for symbol in symbols {
        object.add_symbol(object::write::Symbol {
            name: symbol.name.as_bytes().to_vec(),
            value: symbol.address as u64,
            size: symbol.size as u64,
            kind: object::SymbolKind::Text,
            scope: object::SymbolScope::Dynamic,
            weak: false,
            section: object::write::SymbolSection::Section(text),
            flags: object::SymbolFlags::None,
        });
    }
    let mut bytes = object
        .write()
        .expect("object writer failed on a plain symbol table");
    retarget_text(&mut bytes, base as u64);
    bytes
}

/// Patches the writer's relocatable output into a load-addressed `ET_EXEC`.
/// `object::write` always emits `ET_REL` with `sh_addr == 0` and no program
/// headers, lldb's `ObjectFileELF` takes section load addresses from
/// `sh_addr`, so the type and the address are all it needs.
fn retarget_text(bytes: &mut [u8], base: u64) {
    assert_eq!(&bytes[..4], &[0x7f, b'E', b'L', b'F']);
    assert_eq!(bytes[4], 2); // 64-bit
    assert_eq!(bytes[5], 1); // little-endian
    bytes[16..18].copy_from_slice(&object::elf::ET_EXEC.to_le_bytes());

    let u16le = |at: usize| u16::from_le_bytes([bytes[at], bytes[at + 1]]);
    let u64le = |at: usize| u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap());
    let shoff = u64le(0x28) as usize;
    let shentsize = u16le(0x3a) as usize;
    let shnum = u16le(0x3c) as usize;
    let shstrndx = u16le(0x3e) as usize;
    let str_off = u64le(shoff + shstrndx * shentsize + 24) as usize;
    for i in 1..shnum {
        let hdr = shoff + i * shentsize;
        let name = u32::from_le_bytes(bytes[hdr..hdr + 4].try_into().unwrap()) as usize;
        let mut end = str_off + name;
        while bytes[end] != 0 {
            end += 1;
        }
        if &bytes[str_off + name..end] == b".text" {
            bytes[hdr + 16..hdr + 24].copy_from_slice(&base.to_le_bytes());
            return;
        }
    }
    panic!("symfile lost its .text section");
}
