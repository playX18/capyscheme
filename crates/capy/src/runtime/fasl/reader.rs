use super::*;
use crate::bytecode::{def, verify};
use crate::heap::{Gc, Global, Trace, Visitor, mmtk::util::Address, sync::monitor::Monitor};
use crate::runtime::{
    MutationContext,
    objectmodel::*,
    record::{RTD_OPAQUE, RTD_SEALED, Rcd, Rtd},
    vm::syntax::Syntax,
};
use flate2::read::GzDecoder;
use sha2::{Digest, Sha256};
use std::{
    collections::HashMap,
    io::{self, BufReader, Cursor, Read},
};

/// Cap on up-front allocation driven by a length read from the input.
const PREALLOC: usize = 4096;

pub struct Reader<'gc, R: io::Read> {
    pub ctx: MutationContext<'gc>,
    pub reader: BufReader<R>,
    pub lites: Gc<'gc, HashTable<'gc>>,
    options: LoadOptions,
    roots: Global<crate::Rootable!(Roots<'_>)>,
    pub reference_map: HashMap<u32, Address>,
    /// Digest of everything read after the magic, checked against the trailer.
    hasher: Sha256,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LoadOptions {
    pub debug_entries: bool,
    /// Return a program image as a program datum (see [`super::program_datum`]) instead of
    /// building its code blocks. The code is not verified.
    pub program_datum: bool,
}

impl LoadOptions {
    pub const NORMAL: Self = Self {
        debug_entries: false,
        program_datum: false,
    };
    pub const DEBUG: Self = Self {
        debug_entries: true,
        program_datum: false,
    };
    pub const PROGRAM_DATUM: Self = Self {
        debug_entries: false,
        program_datum: true,
    };

    /// Options from the `fasl_debug` flag (`CAPY_FASL_DEBUG`).
    pub fn from_flags() -> Self {
        if crate::utils::flags::fasl_debug() {
            Self::DEBUG
        } else {
            Self::NORMAL
        }
    }
}

struct Roots<'gc> {
    values: Monitor<Vec<Value<'gc>>>,
    fill_code_blocks: Monitor<Vec<Value<'gc>>>,
}

// SAFETY: `trace` visits both value vectors, the only GC references in `Roots`.
unsafe impl<'gc> Trace for Roots<'gc> {
    unsafe fn trace(&mut self, visitor: &mut Visitor) {
        for value in self.values.get_mut().iter_mut() {
            visitor.trace(value);
        }
        for value in self.fill_code_blocks.get_mut().iter_mut() {
            visitor.trace(value);
        }
    }

    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}
}

// SAFETY: both fields are only reached through their `Monitor`.
unsafe impl Send for Roots<'_> {}
// SAFETY: as for `Send`.
unsafe impl Sync for Roots<'_> {}

/// A constant-pool entry as read, before code blocks exist to point at.
enum ReadConst<'gc> {
    Value(Value<'gc>),
    Code(u32),
    Cell(u32),
}

struct ReadCode<'gc> {
    code: Vec<u8>,
    pool: Vec<u32>,
    metadata_counts: [u32; def::NUM_METADATA_KINDS],
    constants: Vec<ReadConst<'gc>>,
    arity: i32,
    frame_size: u32,
    metadata: Value<'gc>,
    spans: Vec<Value<'gc>>,
    srcmap: Vec<(u32, u32, u8, u32)>,
}

pub(super) fn invalid(message: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message.into())
}

/// Returns the descriptor a nongenerative record type with this uid resolves to.
fn intern_nongenerative_rtd<'gc>(
    ctx: MutationContext<'gc>,
    rtd: Gc<'gc, Rtd<'gc>>,
) -> io::Result<Gc<'gc, Rtd<'gc>>> {
    let table = ctx
        .globals()
        .nongenerative_rtds
        .get()
        .downcast::<HashTable>();
    match table.get(ctx, rtd.uid) {
        Some(current) => {
            let current = current.downcast::<Rtd>();
            if current.nongenerative_compatible(
                rtd.parent(),
                rtd.fields,
                rtd.is_sealed(),
                rtd.is_opaque(),
            ) {
                Ok(current)
            } else {
                Err(invalid(
                    "FASL record type conflicts with the nongenerative type of the same uid",
                ))
            }
        }
        None => {
            table.put(ctx, rtd.uid, rtd);
            Ok(rtd)
        }
    }
}

impl<'gc, R: io::Read> Reader<'gc, R> {
    pub fn read8(&mut self) -> io::Result<u8> {
        let mut buf = [0; 1];
        self.reader.read_exact(&mut buf)?;
        self.hasher.update(buf);
        Ok(buf[0])
    }

    pub fn read32(&mut self) -> io::Result<u32> {
        let mut buf = [0; 4];
        self.reader.read_exact(&mut buf)?;
        self.hasher.update(buf);
        Ok(u32::from_le_bytes(buf))
    }

    /// Reads exactly `len` bytes. The buffer grows with the bytes that are
    /// really there, so a corrupt length cannot force a huge allocation.
    fn read_bytes(&mut self, len: usize) -> io::Result<Vec<u8>> {
        let mut buf = Vec::with_capacity(len.min(PREALLOC));
        (&mut self.reader).take(len as u64).read_to_end(&mut buf)?;
        if buf.len() != len {
            return Err(io::Error::new(
                io::ErrorKind::UnexpectedEof,
                "FASL length exceeds the remaining input",
            ));
        }
        self.hasher.update(&buf);
        Ok(buf)
    }

    pub fn read64(&mut self) -> io::Result<u64> {
        let mut buf = [0; 8];
        self.reader.read_exact(&mut buf)?;
        self.hasher.update(buf);
        Ok(u64::from_le_bytes(buf))
    }

    fn read_uleb128(&mut self) -> io::Result<u32> {
        let mut result = 0u32;
        for shift in [0, 7, 14, 21, 28] {
            let byte = self.read8()?;
            let payload = (byte & 0x7f) as u32;
            if shift == 28 {
                if payload > 0x0f || byte & 0x80 != 0 {
                    return Err(invalid("FASL uleb128 overflow"));
                }
                return Ok(result | (payload << 28));
            }
            result |= payload << shift;
            if byte & 0x80 == 0 {
                return Ok(result);
            }
        }
        unreachable!("FASL uleb128 always terminates by the fifth byte");
    }

    pub fn read_lites(&mut self) -> io::Result<()> {
        let count = self.read32()? as usize;

        for _ in 0..count {
            let id = self.read32()? as i32;
            let tag = self.read8()?;

            let key = match tag {
                FASL_TAG_SYMBOL => {
                    let len = self.read32()? as usize;
                    let buf = self.read_bytes(len)?;
                    let str = std::str::from_utf8(&buf).map_err(|_| {
                        io::Error::new(
                            io::ErrorKind::InvalidData,
                            format!("Invalid UTF-8 (symbol): {}", String::from_utf8_lossy(&buf)),
                        )
                    })?;

                    Value::new(Symbol::from_str(self.ctx, str))
                }
                FASL_TAG_UNINTERNED_SYMBOL => {
                    let len = self.read32()? as usize;
                    let buf = self.read_bytes(len)?;
                    let str = std::str::from_utf8(&buf).map_err(|_| {
                        io::Error::new(
                            io::ErrorKind::InvalidData,
                            format!(
                                "Invalid UTF-8 (uninterned symbol): {}",
                                String::from_utf8_lossy(&buf)
                            ),
                        )
                    })?;

                    Value::new(Symbol::from_str_uninterned(self.ctx, str, None))
                }
                FASL_TAG_STR => {
                    let len = self.read32()? as usize;
                    let buf = self.read_bytes(len)?;
                    let str = std::str::from_utf8(&buf).map_err(|_| {
                        io::Error::new(
                            io::ErrorKind::InvalidData,
                            format!("Invalid UTF-8 (string): {}", String::from_utf8_lossy(&buf)),
                        )
                    })?;
                    // Decoded constants are immutable (R6RS literals): fasl stores only
                    // compiler artifacts and encodes no mutability bit.
                    Value::new(Str::new(self.ctx, str, true))
                }
                _ => {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Invalid tag for lites",
                    ));
                }
            };

            self.lites.put(self.ctx, Value::new(id), key);
        }
        Ok(())
    }

    pub fn read_value(&mut self) -> io::Result<Value<'gc>> {
        let tag = self.read8()?;

        self.read_tagged_value(tag)
    }

    fn read_tagged_value(&mut self, tag: u8) -> io::Result<Value<'gc>> {
        match tag {
            _x @ FASL_TAG_FIXNUM => {
                let value = self.read32()? as i32;
                Ok(Value::new(value))
            }
            _x @ FASL_TAG_FLONUM => {
                let bits = self.read64()?;
                Ok(Value::new(f64::from_bits(bits)))
            }
            _x @ FASL_TAG_T => Ok(Value::new(true)),
            _x @ FASL_TAG_F => Ok(Value::new(false)),
            _x @ FASL_TAG_NIL => Ok(Value::null()),
            _x @ FASL_TAG_CHAR => {
                let value = self.read32()?;
                Ok(Value::new(char::from_u32(value).ok_or_else(|| {
                    io::Error::new(io::ErrorKind::InvalidData, "Invalid char value")
                })?))
            }
            _x @ FASL_TAG_IMMEDIATE => {
                let value = self.read64()?;
                Ok(Value::from_raw_i64(value as i64))
            }

            _x @ FASL_TAG_REF => {
                let ref_id = self.read32()?;
                if let Some(addr) = self.reference_map.get(&ref_id) {
                    Ok(Value::from_raw(addr.as_usize() as u64))
                } else {
                    Err(io::Error::new(
                        io::ErrorKind::InvalidData,
                        format!("Unknown reference ID: {ref_id}"),
                    ))
                }
            }

            _x @ FASL_TAG_REF_INIT => {
                let ref_id = self.read32()?;
                let value = self.read_value()?;
                self.reference_map
                    .insert(ref_id, value.as_cell_raw().to_address());
                Ok(value)
            }

            _x @ FASL_TAG_PLIST => {
                let count = self.read32()? as usize;
                let mut lst = Value::null();
                for _ in 0..count {
                    lst = Value::cons(self.ctx, self.read_value()?, lst);
                }

                Ok(lst)
            }

            _x @ FASL_TAG_DLIST => {
                let count = self.read32()? as usize;
                let mut lst = self.read_value()?;

                for _ in 0..count {
                    lst = Value::cons(self.ctx, self.read_value()?, lst);
                }

                Ok(lst)
            }

            _x @ FASL_TAG_VECTOR => {
                let count = self.read32()? as usize;
                let mut vec = Vec::with_capacity(count.min(PREALLOC));

                for _ in 0..count {
                    vec.push(self.read_value()?);
                }
                Ok(Value::new(Vector::from_slice(self.ctx, &vec)))
            }

            _x @ FASL_TAG_TUPLE => {
                let count = self.read32()? as usize;
                let mut vec = Vec::with_capacity(count.min(PREALLOC));

                for _ in 0..count {
                    vec.push(self.read_value()?);
                }
                Ok(Value::new(Tuple::from_slice(self.ctx, &vec)))
            }

            _x @ FASL_TAG_BVECTOR => {
                let count = self.read64()? as usize;
                let buf = self.read_bytes(count)?;
                Ok(Value::new(ByteVector::from_slice(self.ctx, &buf, true)))
            }

            _x @ FASL_TAG_BIGINT => {
                let negative = self.read8()? != 0;
                let count = self.read32()? as usize;
                let mut digits = Vec::with_capacity(count.min(PREALLOC));

                for _ in 0..count {
                    digits.push(self.read64()?);
                }
                Ok(Value::new(BigInt::new::<false>(
                    self.ctx, &digits, negative,
                )))
            }

            _x @ FASL_TAG_RATIONAL => {
                let numerator = self.read_value()?.number().ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Expected a number for numerator",
                    )
                })?;
                let denominator = self.read_value()?.number().ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Expected a number for denominator",
                    )
                })?;
                Ok(Value::new(Rational::new(self.ctx, numerator, denominator)))
            }

            _x @ FASL_TAG_COMPLEX => {
                let value = self.read_value()?;
                let real = value.number().ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::InvalidData,
                        format!("Expected a number for real part, got: {value}"),
                    )
                })?;
                let imag = self.read_value()?.number().ok_or_else(|| {
                    io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Expected a number for imaginary part",
                    )
                })?;

                Ok(Value::new(Complex::new(self.ctx, real, imag)))
            }

            _x @ FASL_TAG_LOOKUP => {
                let uid = self.read32()? as i32;

                if let Some(value) = self.lites.get(self.ctx, Value::new(uid)) {
                    Ok(value)
                } else {
                    Err(io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Unknown lookup ID",
                    ))
                }
            }

            _x @ FASL_TAG_SYNTAX => {
                let expr = self.read_value()?;
                let module = self.read_value()?;
                let source = self.read_value()?;
                let wrap = self.read_value()?;
                let properties = self.read_value()?;
                Ok(Value::new(Syntax::new(
                    self.ctx, expr, wrap, module, source, properties,
                )))
            }

            _x @ FASL_TAG_KEYWORD => {
                let sym_value = self.read_value()?;
                let sym = sym_value.try_as::<Symbol>().ok_or_else(|| {
                    io::Error::new(io::ErrorKind::InvalidData, "Expected a symbol for keyword")
                })?;
                let map = self.ctx.globals().keyword_map.get().downcast::<HashTable>();
                if let Some(kw) = map.get(self.ctx, sym_value) {
                    return Ok(kw);
                }

                let kw = crate::runtime::objectmodel::Keyword::from_symbol(self.ctx, sym);
                self.ctx
                    .globals()
                    .keyword_map
                    .get()
                    .downcast::<HashTable>()
                    .put(self.ctx, sym_value, kw);
                Ok(kw.into())
            }

            _x @ FASL_TAG_RTD => {
                let name = self.read_value()?;
                let uid = self.read_value()?;
                let flags = self.read8()? as u32;
                if flags & !(RTD_SEALED | RTD_OPAQUE) != 0 {
                    return Err(invalid("FASL record type has unknown flags"));
                }
                let own_field_count = self.read32()?;
                let fields = self.read_value()?;
                let parent_value = self.read_value()?;
                let parent =
                    if parent_value == Value::new(false) {
                        None
                    } else {
                        Some(parent_value.try_as::<Rtd>().ok_or_else(|| {
                            invalid("FASL record type parent is not a record type")
                        })?)
                    };
                let generative = uid == Value::new(false);
                if !generative && !uid.is::<Symbol>() {
                    return Err(invalid(
                        "FASL nongenerative record type uid is not a symbol",
                    ));
                }

                let rtd = Rtd::new(
                    self.ctx,
                    name,
                    parent,
                    uid,
                    flags & RTD_SEALED != 0,
                    flags & RTD_OPAQUE != 0,
                    fields,
                    own_field_count,
                );
                let rtd = if generative {
                    rtd
                } else {
                    intern_nongenerative_rtd(self.ctx, rtd)?
                };
                Ok(rtd.into())
            }

            _x @ FASL_TAG_RCD => {
                let rtd_value = self.read_value()?;
                let rtd = rtd_value.try_as::<Rtd>().ok_or_else(|| {
                    invalid("FASL record constructor descriptor has no record type")
                })?;
                let prcd = self.read_value()?;
                let protocol = self.read_value()?;
                Ok(Rcd::new(self.ctx, rtd, prcd, protocol).into())
            }

            _x @ FASL_TAG_PROGRAM => self.read_program(),

            _ => Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "Unsupported tag for FASL deserialization",
            )),
        }
    }

    fn read_program(&mut self) -> io::Result<Value<'gc>> {
        let hash = self.read64()?;
        if hash != def::format_hash() {
            return Err(invalid(
                "FASL bytecode was compiled for a different instruction set",
            ));
        }

        let count = self.read32()? as usize;
        let mut specs: Vec<ReadCode<'gc>> = Vec::with_capacity(count.min(PREALLOC));
        for _ in 0..count {
            let arity = self.read32()? as i32;
            let frame_size = self.read32()?;
            let metadata = self.read_value()?;
            let ncode = self.read32()? as usize;
            let mut code = Vec::with_capacity(ncode.min(PREALLOC));
            (&mut self.reader)
                .take(ncode as u64)
                .read_to_end(&mut code)?;
            if code.len() != ncode {
                return Err(io::Error::from(io::ErrorKind::UnexpectedEof));
            }
            let npool = self.read32()? as usize;
            let mut pool = Vec::with_capacity(npool.min(PREALLOC));
            for _ in 0..npool {
                pool.push(self.read32()?);
            }
            let nkinds = self.read32()? as usize;
            if nkinds != def::NUM_METADATA_KINDS {
                return Err(invalid("FASL metadata kind count mismatch"));
            }
            let mut metadata_counts = [0u32; def::NUM_METADATA_KINDS];
            for count in &mut metadata_counts {
                *count = self.read32()?;
            }
            let nconsts = self.read32()? as usize;
            let mut constants = Vec::with_capacity(nconsts.min(PREALLOC));
            for _ in 0..nconsts {
                constants.push(match self.read8()? {
                    0 => ReadConst::Value(self.read_value()?),
                    1 => ReadConst::Code(self.read32()?),
                    2 => ReadConst::Cell(self.read32()?),
                    _ => return Err(invalid("unknown FASL constant kind")),
                });
            }
            let nspans = self.read32()? as usize;
            let mut spans = Vec::with_capacity(nspans.min(PREALLOC));
            for _ in 0..nspans {
                spans.push(self.read_value()?);
            }
            let nruns = self.read32()? as usize;
            let mut srcmap = Vec::with_capacity(nruns.min(PREALLOC));
            let mut prev_start = 0u32;
            for _ in 0..nruns {
                let start = prev_start.wrapping_add(self.read_uleb128()?);
                let len = self.read_uleb128()?;
                let flags = self.read8()?;
                let span = self.read_uleb128()?;
                if span as usize > spans.len() {
                    return Err(invalid("FASL source span id out of range"));
                }
                srcmap.push((start, len, flags, span));
                prev_start = start;
            }
            specs.push(ReadCode {
                code,
                pool,
                metadata_counts,
                constants,
                arity,
                frame_size,
                metadata,
                spans,
                srcmap,
            });
        }
        let entry = self.read32()? as usize;
        if entry >= specs.len() {
            return Err(invalid("FASL entry code block index out of range"));
        }

        if self.options.program_datum {
            let owned: Vec<program_datum::OwnedCode<'gc>> = specs
                .into_iter()
                .map(|spec| program_datum::OwnedCode {
                    code: spec.code,
                    pool: spec.pool,
                    metadata_counts: spec.metadata_counts.to_vec(),
                    constants: spec
                        .constants
                        .into_iter()
                        .map(|constant| match constant {
                            ReadConst::Value(value) => ConstSpec::Value(value),
                            ReadConst::Code(index) => ConstSpec::Code(index),
                            ReadConst::Cell(id) => ConstSpec::Cell(id),
                        })
                        .collect(),
                    arity: spec.arity,
                    frame_size: spec.frame_size,
                    metadata: spec.metadata,
                    spans: spec.spans,
                    srcmap: spec
                        .srcmap
                        .into_iter()
                        .map(|(start, len, flags, span)| SrcRun {
                            start,
                            len,
                            flags,
                            span,
                        })
                        .collect(),
                })
                .collect();
            let program = program_datum::OwnedProgram {
                codes: owned,
                entry: entry as u32,
            };
            if program_datum::verify_enabled() {
                program_datum::verify_program(&program).map_err(invalid)?;
            }
            return program.with_spec(|spec| program_datum::program_to_datum(self.ctx, spec));
        }

        for spec in &specs {
            verify::verify(&verify::CodeShape {
                code: &spec.code,
                pool: &spec.pool,
                nconsts: spec.constants.len(),
                frame_size: spec.frame_size as usize,
                metadata_counts: &spec.metadata_counts,
            })
            .map_err(invalid)?;
            for constant in &spec.constants {
                if let ReadConst::Code(index) = constant
                    && *index as usize >= specs.len()
                {
                    return Err(invalid("FASL constant names a code block out of range"));
                }
            }
        }

        let ctx = self.ctx;
        let mut cells: HashMap<u32, Value<'gc>> = HashMap::new();
        let mut code_blocks: Vec<Gc<'gc, CodeBlock<'gc>>> = Vec::with_capacity(specs.len());
        for spec in &specs {
            let constants: Vec<Value<'gc>> = spec
                .constants
                .iter()
                .map(|constant| match constant {
                    ReadConst::Value(value) => *value,
                    // Patched below, once every code block exists.
                    ReadConst::Code(_) => Value::new(false),
                    ReadConst::Cell(id) => *cells.entry(*id).or_insert_with(|| {
                        crate::runtime::vm::thunks::make_variable(ctx, Value::new(false))
                    }),
                })
                .collect();
            let srcmap = if spec.srcmap.is_empty() {
                Value::new(false)
            } else {
                pack_srcmap(ctx, &spec.spans, &spec.srcmap)
            };
            code_blocks.push(CodeBlock::new_bytecode(
                ctx,
                CodeBlockInit {
                    code: &spec.code,
                    pool: &spec.pool,
                    metadata: def::MetadataLayout::new(&spec.metadata_counts),
                    constants: &constants,
                    arity: CodeArity::new(spec.arity),
                    frame_size: spec.frame_size,
                    info: spec.metadata,
                    srcmap,
                },
            ));
        }
        for (spec, code_block) in specs.iter().zip(code_blocks.iter()) {
            let mut patched = false;
            for (index, constant) in spec.constants.iter().enumerate() {
                if let ReadConst::Code(target) = constant {
                    // SAFETY: `index` is in range of the buffer built from this constant list.
                    unsafe {
                        code_block
                            .buffer
                            .constant_slot(index)
                            .write(code_blocks[*target as usize].into());
                    }
                    patched = true;
                }
            }
            if patched {
                let _ = Gc::write(ctx, code_block.buffer);
            }
        }
        Ok(Closure::new(ctx, code_blocks[entry], 0, false).into())
    }

    pub fn read_header(&mut self) -> io::Result<()> {
        let mut magic = [0u8; 8];
        self.reader.read_exact(&mut magic)?;
        if &magic != FASL_MAGIC {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "invalid FASL magic: expected {:?}, got {:?}",
                    std::str::from_utf8(FASL_MAGIC).unwrap_or("<binary>"),
                    std::str::from_utf8(&magic).unwrap_or("<binary>"),
                ),
            ));
        }

        Ok(())
    }

    /// Skips the directory section, if any, of the header after the compression byte.
    fn read_directory_section(&mut self) -> io::Result<Option<Vec<u8>>> {
        match self.read8()? {
            0 => Ok(None),
            FASL_TAG_DIRECTORY => {
                let len = self.read32()? as usize;
                let bytes = self.read_bytes(len)?;
                Ok(Some(bytes))
            }
            tag => Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!("unknown FASL header section {tag}"),
            )),
        }
    }

    pub fn read_directory(mut self) -> io::Result<Option<Value<'gc>>> {
        use std::io::BufRead;
        if self.reader.fill_buf()?.starts_with(b"#!") {
            self.reader.read_until(b'\n', &mut Vec::new())?;
        }
        self.read_header()?;
        self.read8()?;
        self.read8()?;
        let directory = self.read_directory_section()?;
        self.verify_rest()?;
        match directory {
            Some(bytes) => Reader::new(self.ctx, Cursor::new(bytes)).read().map(Some),
            None => Ok(None),
        }
    }

    /// Checks that the sections add up to the file size; the digest is left to [`Reader::read`].
    fn verify_rest(&mut self) -> io::Result<()> {
        fn word(reader: &mut impl Read) -> io::Result<u32> {
            let mut buf = [0u8; 4];
            reader.read_exact(&mut buf)?;
            Ok(u32::from_le_bytes(buf))
        }
        fn skip(reader: &mut impl Read, len: u64) -> io::Result<()> {
            if io::copy(&mut reader.take(len), &mut io::sink())? != len {
                return Err(invalid("FASL length exceeds the remaining input"));
            }
            Ok(())
        }
        let reader = &mut self.reader;
        for _ in 0..word(reader)? {
            word(reader)?;
            let mut tag = [0u8; 1];
            reader.read_exact(&mut tag)?;
            match tag[0] {
                FASL_TAG_SYMBOL | FASL_TAG_UNINTERNED_SYMBOL | FASL_TAG_STR => {
                    let len = word(reader)?;
                    skip(reader, len as u64)?;
                }
                _ => return Err(invalid("Invalid tag for lites")),
            }
        }
        word(reader)?;
        let stored_size = word(reader)?;
        skip(reader, stored_size as u64 + FASL_DIGEST_LEN as u64)?;
        let mut trailing = [0u8; 1];
        if reader.read(&mut trailing)? != 0 {
            return Err(invalid("FASL image has trailing bytes"));
        }
        Ok(())
    }

    pub fn read(mut self) -> io::Result<Value<'gc>> {
        self.read_header()?;
        let compression = self.read8()?;
        let _flags = self.read8()?;
        self.read_directory_section()?;
        self.read_lites()?;
        let payload = self.read_payload(compression)?;
        let mut stored_digest = [0u8; FASL_DIGEST_LEN];
        self.reader.read_exact(&mut stored_digest)?;
        if self.hasher.clone().finalize().as_slice() != stored_digest {
            return Err(invalid("FASL checksum mismatch: the image is corrupt"));
        }
        let mut trailing = [0u8; 1];
        if self.reader.read(&mut trailing)? != 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "FASL image has trailing bytes",
            ));
        }
        let value = self.read_payload_value(payload)?;
        self.keep_value(value);

        Ok(value)
    }

    pub fn new(ctx: MutationContext<'gc>, reader: R) -> Self {
        Self::new_with_options(ctx, reader, LoadOptions::NORMAL)
    }

    pub fn new_with_options(ctx: MutationContext<'gc>, reader: R, options: LoadOptions) -> Self {
        let lites = HashTable::new(ctx, HashTableType::Eq, 32, 0.75);
        let roots = Global::new(Roots {
            values: Monitor::new(vec![Value::from(lites)]),
            fill_code_blocks: Monitor::new(Vec::new()),
        });
        Self {
            ctx,
            reader: BufReader::new(reader),
            lites,
            options,
            roots,
            reference_map: HashMap::new(),
            hasher: Sha256::new(),
        }
    }

    fn keep_value(&self, value: Value<'gc>) {
        self.roots.fetch(self.ctx).values.lock().push(value);
    }

    fn read_payload(&mut self, compression: u8) -> io::Result<Vec<u8>> {
        let uncompressed_size = self.read32()? as usize;
        let stored_size = self.read32()? as usize;
        let stored = self.read_bytes(stored_size)?;
        let payload = match compression {
            FASL_COMPRESSION_NONE => stored,
            FASL_COMPRESSION_GZIP => {
                let decoder = GzDecoder::new(Cursor::new(stored));
                let mut payload = Vec::with_capacity(uncompressed_size.min(PREALLOC));
                decoder
                    .take(uncompressed_size as u64 + 1)
                    .read_to_end(&mut payload)?;
                payload
            }
            _ => {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidData,
                    format!("unknown FASL compression tag {compression}"),
                ));
            }
        };
        if payload.len() != uncompressed_size {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "FASL payload size mismatch",
            ));
        }
        Ok(payload)
    }

    fn read_payload_value(&self, payload: Vec<u8>) -> io::Result<Value<'gc>> {
        let mut reader = Reader::new_with_options(self.ctx, Cursor::new(payload), self.options);
        reader.lites = self.lites;

        reader.keep_value(Value::from(reader.lites));
        let value = reader.read_value()?;
        reader.keep_value(value);
        let cursor_position = reader.reader.get_ref().position();
        let buffered = reader.reader.buffer().len() as u64;
        let consumed = cursor_position.saturating_sub(buffered);
        if consumed != reader.reader.get_ref().get_ref().len() as u64 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "FASL payload has trailing bytes",
            ));
        }
        Ok(value)
    }
}

#[cfg(test)]
mod tests {
    use super::super::writer::Writer;
    use super::*;
    use crate::runtime::Scheme;

    fn image(ctx: MutationContext<'_>) -> Vec<u8> {
        let mut bytes = Vec::new();
        let datum = Value::cons(
            ctx,
            Value::new(1),
            Value::cons(ctx, Value::new(2), Value::null()),
        );
        Writer::new(ctx, &mut bytes).write(datum).unwrap();
        bytes
    }

    fn read(ctx: MutationContext<'_>, bytes: &[u8]) -> io::Result<()> {
        Reader::new(ctx, Cursor::new(bytes.to_vec()))
            .read()
            .map(|_| ())
    }

    #[test]
    fn round_trip_and_flipped_byte() {
        Scheme::new_uninit().enter(|ctx| {
            let bytes = image(ctx);
            read(ctx, &bytes).unwrap();
            // flip a byte of the payload (before the 32-byte digest)
            let mut bad = bytes.clone();
            let at = bad.len() - FASL_DIGEST_LEN - 2;
            bad[at] ^= 0x55;
            assert!(read(ctx, &bad).is_err());
            // flip a byte of the digest
            let mut bad = bytes;
            let last = bad.len() - 1;
            bad[last] ^= 1;
            assert!(read(ctx, &bad).is_err());
        });
    }

    #[test]
    fn truncated_input_is_an_error() {
        Scheme::new_uninit().enter(|ctx| {
            let bytes = image(ctx);
            for len in [0, 4, 8, 10, bytes.len() / 2, bytes.len() - 1] {
                assert!(read(ctx, &bytes[..len]).is_err(), "length {len}");
            }
        });
    }

    #[test]
    fn huge_length_does_not_allocate() {
        Scheme::new_uninit().enter(|ctx| {
            // magic, no compression, no flags, a directory claiming 4 GiB - 1 bytes
            let mut bytes = FASL_MAGIC.to_vec();
            bytes.extend_from_slice(&[0, 0, FASL_TAG_DIRECTORY]);
            bytes.extend_from_slice(&u32::MAX.to_le_bytes());
            bytes.extend_from_slice(&[1, 2, 3]);
            let err = read(ctx, &bytes).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::UnexpectedEof);
        });
    }
}
