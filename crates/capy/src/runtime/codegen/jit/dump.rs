//! Listings and dumps of compiled code: bytecode interleaved with native
//! disassembly. Data embedded in an image (see
//! [`DataRange`](super::registry::DataRange)) prints as words so it never decodes
//! as instructions.

use capstone::Capstone;
use std::fmt::Write;
use std::path::Path;

use capstone::arch::BuildsCapstone;

use super::registry::{CompiledSnapshot, snapshot_of};
use crate::bytecode::def::Instruction;
use crate::bytecode::disasm::disassemble_insn;
use crate::heap::Gc;
use crate::runtime::gdb_jit::{JitSymbol, build_symfile};
use crate::runtime::objectmodel::{CodeBlock, CodeBlockKind};
use crate::utils::flags;

/// The listing of `code_block`'s compiled code, preferring the installed optimized
/// unit, or `None` when it has none. Instructions carry `; LIR ...` comments when
/// compiled with `CAPY_OPT_ANNOTATE`.
pub fn listing_for<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) -> Option<String> {
    if code_block.kind != CodeBlockKind::Bytecode {
        return None;
    }
    let code = code_block.code();
    let snapshot = snapshot_of(code_block)?;
    Some(render(&snapshot, code, code_block.buffer.pool()))
}

/// The native instructions of `bytes` as if loaded at `address`, each as its address, length,
/// mnemonic and operands. Bytes capstone cannot decode end the list.
pub fn disassemble_bytes(bytes: &[u8], address: u64) -> Vec<(u64, usize, String, String)> {
    native_disassembler()
        .disasm_all(bytes, address)
        .map(|instructions| {
            instructions
                .iter()
                .map(|instruction| {
                    (
                        instruction.address(),
                        instruction.len(),
                        instruction.mnemonic().unwrap_or("?").to_string(),
                        instruction.op_str().unwrap_or("").to_string(),
                    )
                })
                .collect()
        })
        .unwrap_or_default()
}

/// Write `code_block`'s listing and ELF to `CAPY_JIT_DUMP_DIR`, if set.
/// Failures warn and leave compilation alone: dumps are debugging aids.
pub(crate) fn maybe_dump<'gc>(code_block: Gc<'gc, CodeBlock<'gc>>) {
    let Some(dir) = flags::jit_dump_dir() else {
        return;
    };
    if code_block.kind != CodeBlockKind::Bytecode {
        return;
    }
    let code = code_block.code();
    let Some(snapshot) = snapshot_of(code_block) else {
        return;
    };
    if let Err(err) = dump_to_dir(dir, &snapshot, code, code_block.buffer.pool()) {
        crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
        log::warn!(target: crate::heap::logging::DUMP_LOG_TARGET, "cannot write dump to {}: {err}", dir.display());
    }
}

/// Write the listing (`{stem}.txt`) and an objdump-able ELF
/// (`{stem}.elf`) for `snapshot` to `dir`, creating it.
pub(crate) fn dump_to_dir(
    dir: &Path,
    snapshot: &CompiledSnapshot,
    bytecode: &[u8],
    pool: &[u32],
) -> std::io::Result<()> {
    std::fs::create_dir_all(dir)?;
    let stem = format!(
        "jit-{:04}-{}",
        snapshot.id,
        crate::runtime::codegen::opt::file_safe(&snapshot.label)
    );
    std::fs::write(
        dir.join(format!("{stem}.txt")),
        render(snapshot, bytecode, pool),
    )?;
    let name = format!("jit:{}", snapshot.label.replace(char::is_whitespace, "_"));
    let entry = snapshot.code_start;
    let symbols = [JitSymbol {
        name: &name,
        address: snapshot.base.as_usize() + entry,
        size: snapshot.bytes.len() - entry,
    }];
    let elf = build_symfile(
        snapshot.base.as_usize(),
        &snapshot.bytes,
        &symbols,
        None,
        &[],
    );
    std::fs::write(dir.join(format!("{stem}.elf")), elf)?;

    crate::heap::logging::ensure_max_level(log::LevelFilter::Info);
    log::info!(
        target: crate::heap::logging::DUMP_LOG_TARGET,
        "#{} {}: dumped to {}/{stem}.{{elf,txt}}",
        snapshot.id,
        snapshot.label,
        dir.display()
    );

    Ok(())
}

fn render(snapshot: &CompiledSnapshot, bytecode: &[u8], pool: &[u32]) -> String {
    let mut out = String::new();
    let entry = snapshot.base.as_usize() + snapshot.code_start;
    // An optimized unit has no per-bytecode ranges: its blocks do not map
    // one-to-one to instructions, so its listing shows the whole body.
    let optimized = snapshot.ranges.is_empty();
    if optimized {
        let _ = writeln!(
            out,
            "jit #{} {}: optimizing code, {} machine bytes at {:#x} (entry {entry:#x})",
            snapshot.id,
            snapshot.label,
            snapshot.bytes.len(),
            snapshot.base.as_usize(),
        );
    } else {
        let instructions = if snapshot.ranges.len() == 1 {
            "instruction"
        } else {
            "instructions"
        };
        let _ = writeln!(
            out,
            "jit #{} {}: {} bytecode {instructions}, {} machine bytes at {:#x} (entry {entry:#x})",
            snapshot.id,
            snapshot.label,
            snapshot.ranges.len(),
            snapshot.bytes.len(),
            snapshot.base.as_usize(),
        );
    }
    // The chunk header: the owner slot's address.
    if let Some(word) = snapshot.bytes.get(0..8) {
        let slot = u64::from_le_bytes(word.try_into().expect("eight bytes"));
        let _ = writeln!(
            out,
            "header {:#x}: owner slot at {slot:#x}",
            snapshot.base.as_usize()
        );
    }
    let capstone = native_disassembler();
    if optimized {
        // Each return address names the source frames it returns into,
        // inlined ones included.
        let mut at = snapshot.code_start;
        for (offset, frames) in &snapshot.returns {
            let offset = *offset as usize;
            render_span(&mut out, &capstone, snapshot, at, offset);
            let _ = writeln!(out, "  ; return into {}", frames.join(" < "));
            at = offset;
        }
        render_span(&mut out, &capstone, snapshot, at, snapshot.code_end);
        return out;
    }
    for range in &snapshot.ranges {
        if let Some((ins, width, _)) = Instruction::decode_slice(bytecode, range.pc) {
            let _ = writeln!(out, "  {}", disassemble_insn(&ins, width, range.pc, pool));
        } else {
            let _ = writeln!(out, "  bc {}: <undecodable>", range.pc);
        }
        render_span(
            &mut out,
            &capstone,
            snapshot,
            range.offset,
            range.offset + range.len,
        );
    }
    if snapshot.slows_start < snapshot.code_end {
        let _ = writeln!(
            out,
            "  slows ({} bytes of deferred blocks and tables):",
            snapshot.code_end - snapshot.slows_start
        );
        render_span(
            &mut out,
            &capstone,
            snapshot,
            snapshot.slows_start,
            snapshot.code_end,
        );
    }
    out
}

/// Render the image bytes in `[start, end)`: embedded data as words,
/// the code between them disassembled. Bounds clamp to the image, so
/// every slice below is safe.
fn render_span(
    out: &mut String,
    capstone: &Capstone,
    snapshot: &CompiledSnapshot,
    start: usize,
    end: usize,
) {
    let end = end.min(snapshot.bytes.len());
    let start = start.min(end);
    let overlapping: Vec<(usize, usize)> = snapshot
        .data
        .iter()
        .map(|data| (data.offset.max(start), (data.offset + data.len).min(end)))
        .filter(|(from, to)| from < to)
        .collect();
    let mut at = start;
    for (from, to) in overlapping {
        let from = from.max(at);
        if to <= from {
            continue;
        }
        if from > at {
            render_code(out, capstone, snapshot, at, from);
        }
        render_words(out, snapshot, from, to);
        at = to;
    }
    if at < end {
        render_code(out, capstone, snapshot, at, end);
    }
}

/// Disassemble the code in `[start, end)`. Bytes capstone refuses, or
/// past where it stops, print as raw bytes, so the listing degrades
/// instead of failing.
fn render_code(
    out: &mut String,
    capstone: &Capstone,
    snapshot: &CompiledSnapshot,
    start: usize,
    end: usize,
) {
    let mut decoded = start;
    let mut comment = None;
    if let Ok(instructions) = capstone.disasm_all(
        &snapshot.bytes[start..end],
        (snapshot.base.as_usize() + start) as u64,
    ) {
        for instruction in instructions.iter() {
            let at = instruction.address() as usize - snapshot.base.as_usize();
            if at > decoded {
                render_bytes(out, snapshot, decoded, at);
            }
            decoded = decoded.max(at + instruction.len());
            let annotation = annotation_at(snapshot, at);
            if annotation != comment {
                if let Some(text) = annotation {
                    let _ = writeln!(out, "    ; {text}");
                }
                comment = annotation;
            }
            let _ = match instruction.op_str() {
                Some(ops) if !ops.is_empty() => writeln!(
                    out,
                    "    {:#x}: {} {}",
                    instruction.address(),
                    instruction.mnemonic().unwrap_or("?"),
                    ops
                ),
                _ => writeln!(
                    out,
                    "    {:#x}: {}",
                    instruction.address(),
                    instruction.mnemonic().unwrap_or("?")
                ),
            };
        }
    }
    if decoded < end {
        render_bytes(out, snapshot, decoded, end);
    }
}

/// Print `[start, end)` as eight-byte words, with a byte tail when the
/// length is not a multiple of eight.
fn render_words(out: &mut String, snapshot: &CompiledSnapshot, mut start: usize, end: usize) {
    while start + 8 <= end {
        let word = u64::from_le_bytes(snapshot.bytes[start..start + 8].try_into().expect("slice"));
        let _ = writeln!(
            out,
            "    {:#x}: .quad {word:#x}",
            snapshot.base.as_usize() + start
        );
        start += 8;
    }
    if start < end {
        render_bytes(out, snapshot, start, end);
    }
}

/// Print `[start, end)` as raw bytes, eight per line.
fn render_bytes(out: &mut String, snapshot: &CompiledSnapshot, start: usize, end: usize) {
    for (index, line) in snapshot.bytes[start..end].chunks(8).enumerate() {
        let bytes: Vec<String> = line.iter().map(|byte| format!("{byte:#04x}")).collect();
        let _ = writeln!(
            out,
            "    {:#x}: .byte {}",
            snapshot.base.as_usize() + start + index * 8,
            bytes.join(", ")
        );
    }
}

fn annotation_at(snapshot: &CompiledSnapshot, at: usize) -> Option<&str> {
    let end = snapshot
        .annotations
        .partition_point(|annotation| annotation.offset <= at);
    end.checked_sub(1)
        .map(|index| snapshot.annotations[index].text.as_str())
        .filter(|text| !text.is_empty())
}

fn native_disassembler() -> Capstone {
    #[cfg(target_arch = "x86_64")]
    let builder = Capstone::new()
        .x86()
        .mode(capstone::arch::x86::ArchMode::Mode64);
    #[cfg(target_arch = "aarch64")]
    let builder = Capstone::new()
        .arm64()
        .mode(capstone::arch::arm64::ArchMode::Arm);
    builder
        .build()
        .expect("capstone supports the host architecture")
}
