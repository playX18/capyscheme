//! What the JIT forgets when code is reloaded, so surviving code does not spend its
//! recompile budget and call sites on replaced code. A reload retires the replaced code
//! blocks ([`retire_code`]) and advances the [`epoch`]: a newer epoch gives a code block a
//! clean record, and an older unit is dropped at its first failed guard without counting it.

use std::sync::atomic::{AtomicU32, Ordering};

use crate::heap::Gc;
use crate::runtime::codegen::opt::build::profile::{CallShape, call_shape};
use crate::runtime::objectmodel::{Closure, CodeBlock, Value};

static EPOCH: AtomicU32 = AtomicU32::new(0);

pub(crate) fn epoch() -> u32 {
    EPOCH.load(Ordering::Acquire)
}

pub(crate) fn advance() {
    EPOCH.fetch_add(1, Ordering::AcqRel);
}

/// Retires the code of the closure `value`, replaced by `replacement`: its code block
/// and the ones that block creates closures over.
pub(crate) fn retire_code(value: Value<'_>, replacement: Value<'_>) {
    if !value.is::<Closure>() {
        return;
    }
    let block = Closure::code_block(Closure::from_value(value));
    if replacement.is::<Closure>()
        && Gc::ptr_eq(block, Closure::code_block(Closure::from_value(replacement)))
    {
        return;
    }
    retire_block(block);
}

fn retire_block(block: Gc<'_, CodeBlock<'_>>) {
    let mut pending = vec![block];
    while let Some(block) = pending.pop() {
        if block.is_native() || block.retire() {
            continue;
        }
        let buffer = block.buffer;
        for index in 0..buffer.nconsts as usize {
            let constant = buffer.constant(index);
            if constant.is::<CodeBlock>() {
                pending.push(constant.downcast::<CodeBlock>());
            }
        }
    }
}

/// How many call sites of the closure `value` have seen too many callees to
/// speculate on. Zero for anything else.
pub(crate) fn megamorphic_sites(value: Value<'_>) -> usize {
    if !value.is::<Closure>() {
        return 0;
    }
    let block = Closure::code_block(Closure::from_value(value));
    if block.is_native() {
        return 0;
    }
    let buffer = block.buffer;
    let mut pc = 0;
    let mut sites = 0;
    while pc < buffer.code().len() {
        if matches!(call_shape(&buffer, pc), Some(CallShape::Mega)) {
            sites += 1;
        }
        // SAFETY: `pc` starts an instruction: the walk advances by whole instructions.
        pc += unsafe { crate::bytecode::def::instruction_size(buffer.code().as_ptr().add(pc)) };
    }
    sites
}
