//! Returning glue for Tier 2 code.

use crate::bytecode::def::{OpGetSlotMetadata, OpPutSlotMetadata};
use crate::runtime::MutationContext;
use crate::runtime::interp::{runtime_procs, slow};
use crate::runtime::objectmodel::{Str, Value, Vector};
use crate::runtime::prims::calls::{self as prims, PrimError};
use crate::runtime::prims::def::Primitive;
use crate::runtime::vm::thunks::gc::yieldpoint_block;

/// A checked helper's result and status. Nonzero status means the instruction
/// must run in baseline.
#[repr(C)]
pub(crate) struct OptReturn {
    pub value: u64,
    pub status: u64,
}

impl OptReturn {
    const DEOPT: OptReturn = OptReturn {
        value: 0,
        status: 1,
    };

    fn ok(value: u64) -> OptReturn {
        OptReturn { value, status: 0 }
    }
}

/// The procedure registered at runtime-procedure index `id`.
/// # Safety
/// `th` is the current mutator's context, called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_runtime_proc(th: *const (), id: u64) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    OptReturn::ok(runtime_procs::get(ctx, id as u32).bits())
}

/// The case index of symbol `value` in the table, -1 for default; non-symbols deopt.
/// # Safety
/// `table` addresses an `OpSwitchSymbol` table in a live code buffer.
pub(crate) unsafe extern "C" fn capy_opt_switch_symbol(
    _th: *const (),
    value: u64,
    table: u64,
) -> OptReturn {
    // SAFETY: the builder passes the address of a table in the unit's code buffer.
    match unsafe { slow::switch_symbol_probe(Value::from_raw(value), table as *const u32) } {
        None => OptReturn::DEOPT,
        Some(None) => OptReturn::ok(Value::from_i32(-1).bits()),
        Some(Some(entry)) => OptReturn::ok(Value::from_i32(entry as i32).bits()),
    }
}

/// The `get_slot` cache hit path; a miss deopts.
/// # Safety
/// `meta` is the site's `OpGetSlotMetadata` in a live buffer.
pub(crate) unsafe extern "C" fn capy_opt_get_slot(
    _th: *const (),
    obj: u64,
    meta: u64,
) -> OptReturn {
    // SAFETY: `meta` is the site's metadata, which the builder names.
    let meta = unsafe { &*(meta as *const OpGetSlotMetadata) };
    match unsafe { slow::get_slot_fast(Value::from_raw(obj), meta) } {
        Some(value) => {
            meta.profile.observe(value);
            OptReturn::ok(value.bits())
        }
        None => OptReturn::DEOPT,
    }
}

/// The `put_slot` cache hit path; a miss deopts before any write.
/// # Safety
/// `th` is the mutator context; `meta` the site's `OpPutSlotMetadata`, live.
pub(crate) unsafe extern "C" fn capy_opt_put_slot(
    th: *const (),
    obj: u64,
    src: u64,
    meta: u64,
) -> OptReturn {
    // SAFETY: as in `capy_opt_get_slot`, with `th` the mutator context.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let meta = &*(meta as *const OpPutSlotMetadata);
        if slow::put_slot_fast(ctx, Value::from_raw(obj), Value::from_raw(src), meta) {
            OptReturn::ok(0)
        } else {
            OptReturn::DEOPT
        }
    }
}

/// Slot read via the descriptor's cache; an odd or changed epoch is a miss.
/// # Safety
/// `th` is the mutator context, `generic` a live descriptor, `obj` a value.
pub(crate) unsafe extern "C" fn capy_opt_generic_slot_get(
    th: *const (),
    generic: u64,
    obj: u64,
) -> OptReturn {
    // SAFETY: the builder names a descriptor in the unit's constant table.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let Some(generic) = crate::runtime::objectmodel::class::generic_descriptor_from_value(
            ctx,
            Value::from_raw(generic),
        ) else {
            return OptReturn::DEOPT;
        };
        let epoch = generic.epoch();
        if epoch & 1 != 0 {
            return OptReturn::DEOPT;
        }
        let result = crate::runtime::objectmodel::class::GenericDescriptor::slot_access_fast(
            ctx,
            generic,
            &[Value::from_raw(obj)],
        );
        if generic.epoch() != epoch {
            return OptReturn::DEOPT;
        }
        match result {
            Some(value) => OptReturn::ok(value.bits()),
            None => OptReturn::DEOPT,
        }
    }
}

/// The write counterpart of the generic slot read; returns the stored value.
/// # Safety
/// As in `capy_opt_generic_slot_get`, with `src` a Scheme value.
pub(crate) unsafe extern "C" fn capy_opt_generic_slot_put(
    th: *const (),
    generic: u64,
    obj: u64,
    src: u64,
) -> OptReturn {
    // SAFETY: as in `capy_opt_generic_slot_get`.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let Some(generic) = crate::runtime::objectmodel::class::generic_descriptor_from_value(
            ctx,
            Value::from_raw(generic),
        ) else {
            return OptReturn::DEOPT;
        };
        let epoch = generic.epoch();
        if epoch & 1 != 0 {
            return OptReturn::DEOPT;
        }
        let result = crate::runtime::objectmodel::class::GenericDescriptor::slot_access_fast(
            ctx,
            generic,
            &[Value::from_raw(obj), Value::from_raw(src)],
        );
        if generic.epoch() != epoch {
            return OptReturn::DEOPT;
        }
        match result {
            Some(value) => OptReturn::ok(value.bits()),
            None => OptReturn::DEOPT,
        }
    }
}

/// Cached `NO_NEXT` method body under the epoch seqlock; `argc` 1 ignores `arg1`.
/// # Safety
/// `generic` is a live descriptor, the arguments values, `argc` a raw integer.
pub(crate) unsafe extern "C" fn capy_opt_generic_method(
    th: *const (),
    generic: u64,
    arg0: u64,
    arg1: u64,
    argc: u64,
) -> OptReturn {
    // SAFETY: as in `capy_opt_generic_slot_get`.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let Some(generic) = crate::runtime::objectmodel::class::generic_descriptor_from_value(
            ctx,
            Value::from_raw(generic),
        ) else {
            return OptReturn::DEOPT;
        };
        let argc = argc as usize;
        if !(1..=2).contains(&argc) {
            return OptReturn::DEOPT;
        }
        let mut args = [Value::from_raw(arg0), Value::from_raw(arg1)];
        let epoch = generic.epoch();
        if epoch & 1 != 0 {
            return OptReturn::DEOPT;
        }
        let body = crate::runtime::objectmodel::class::GenericDescriptor::cached_method_body(
            generic,
            &args[..argc],
        );
        if generic.epoch() != epoch {
            return OptReturn::DEOPT;
        }
        match body {
            Some(body) => OptReturn::ok(body.bits()),
            None => OptReturn::DEOPT,
        }
    }
}

/// Runs a pending safepoint, whose handshakes may patch this stack for lazy deopt.
/// # Safety
/// Only from a Tier 2 yieldpoint with its frame parked; `owner` is the unit's.
pub(crate) unsafe extern "C" fn capy_opt_yield(th: *const (), owner: *const u8) {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    yieldpoint_block(ctx);
    // SAFETY: the poll parked a callee frame on its return address, whose
    // header gives the optimized frame below it.
    unsafe {
        let parked = ctx.tc().stack.fp.get();
        let ra = crate::runtime::interp::stack::return_address(parked);
        if let Some(size) = crate::runtime::interp::stack::caller_frame_size(parked, ra) {
            super::deopt::lazy::stress_tick(ctx, owner, parked.sub(size));
        }
    }
}

/// Copies the variadic extras into a vector before the entry glue writes the frame.
/// # Safety
/// `th` is the mutator context; `from` points at `count` Scheme values.
pub(crate) unsafe extern "C" fn capy_opt_collect_rest(
    th: *const (),
    from: u64,
    count: u64,
) -> OptReturn {
    if count == 0 {
        return OptReturn {
            value: Value::null().bits(),
            status: 0,
        };
    }
    // SAFETY: `th` is the mutator context the emitter passes.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let values = std::slice::from_raw_parts(from as *const Value<'_>, count as usize);
        let vector = Vector::from_slice(ctx, values);
        OptReturn {
            value: Value::from(vector).bits(),
            status: count,
        }
    }
}

/// Lists the callee frame's `count` values; nothing collects before the copy.
/// # Safety
/// `th` is the mutator context; `from` points at `count` Scheme values.
pub(crate) unsafe extern "C" fn capy_opt_values_rest(
    th: *const (),
    from: u64,
    count: u64,
) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes, and the
    // emitter passes the callee frame's value words.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let values = std::slice::from_raw_parts(from as *const Value<'_>, count as usize);
        let mut list = Value::null();
        for &value in values.iter().rev() {
            list = Value::cons(ctx, value, list);
        }
        OptReturn::ok(list.bits())
    }
}

/// Variadic primitive call; errors return as status and baseline raises them.
/// # Safety
/// `th` is the mutator context; `from` points at `count` Scheme values.
pub(crate) unsafe extern "C" fn capy_opt_prim_n(
    th: *const (),
    prim: u64,
    from: u64,
    count: u64,
) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let Some(&prim) = Primitive::ALL.get(prim as usize) else {
            return OptReturn::DEOPT;
        };
        let args = std::slice::from_raw_parts(from as *const Value<'_>, count as usize);
        match prims::call_prim(ctx, prim, args) {
            Ok(value) => OptReturn::ok(value.bits()),
            Err(PrimError { kind, irritant }) => {
                ctx.state().exit_value.set(irritant);
                OptReturn {
                    value: 0,
                    status: kind.status() as u64,
                }
            }
        }
    }
}

/// # Safety
/// `th` is the mutator context; `vector` is from `capy_opt_collect_rest` or the
/// empty-rest marker.
pub(crate) unsafe extern "C" fn capy_opt_rest_list(
    th: *const (),
    vector: u64,
    skip: u64,
) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    unsafe {
        let vector = Value::from_raw(vector);

        if vector.is_null() {
            return OptReturn::ok(Value::null().bits());
        }
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        if !vector.is::<Vector>() {
            return OptReturn::DEOPT;
        }
        let vector = vector.downcast::<Vector>();
        let elements = vector.as_slice();
        let from = (Value::from_raw(skip).as_int32().max(0) as usize).min(elements.len());

        if from == elements.len() {
            return OptReturn::ok(Value::null().bits());
        }
        let mut list = Value::null();
        for &element in elements[from..].iter().rev() {
            list = Value::cons(ctx, element, list);
        }
        OptReturn::ok(list.bits())
    }
}

/// Sets `var` and fires watchpoints; breaking the caller's own assumption deopts.
/// # Safety
/// `th` is the mutator context and `var` a variable.
pub(crate) unsafe extern "C" fn capy_opt_variable_set(
    th: *const (),
    var: u64,
    value: u64,
    owner: *const u8,
) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    unsafe {
        let ctx: MutationContext<'_> = MutationContext::from_ptr(th);
        let var = Value::from_raw(var).downcast::<crate::runtime::variable::Variable>();
        var.set(ctx, Value::from_raw(value));
        super::deopt::lazy::stress_tick(ctx, owner, ctx.tc().stack.fp.get());
        if super::deopt::lazy::assumption_broken(owner) {
            return OptReturn::DEOPT;
        }
    }
    OptReturn::ok(0)
}

/// The length of a proper list; `None` if improper or circular.
fn proper_length(list: Value<'_>) -> Option<usize> {
    use crate::heap::object::builtin_class_ids::PAIR;
    use crate::runtime::prims::calls::has_heap_class;
    const PLAIN_WALK: usize = 1 << 12;
    let mut cursor = list;
    let mut count = 0usize;
    while count < PLAIN_WALK {
        if cursor.is_null() {
            return Some(count);
        }
        if !has_heap_class(cursor, PAIR) {
            return None;
        }
        cursor = cursor.cdr();
        count += 1;
    }
    checked_length(list)
}

fn checked_length(list: Value<'_>) -> Option<usize> {
    let (mut slow, mut fast) = (list, list);
    let mut len = 0usize;
    loop {
        if fast.is_null() {
            return Some(len);
        }
        if !fast.is_pair() {
            return None;
        }
        fast = fast.cdr();
        len += 1;
        if fast.is_null() {
            return Some(len);
        }
        if !fast.is_pair() {
            return None;
        }
        fast = fast.cdr();
        len += 1;
        slow = slow.cdr();
        if fast == slow {
            return None;
        }
    }
}

/// `length` in one pass; improper or circular lists deopt.
/// # Safety
/// `th` is the mutator context, called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_length(_th: *const (), list: u64) -> OptReturn {
    match proper_length(Value::from_raw(list)) {
        Some(len) if len <= i32::MAX as usize => OptReturn::ok(Value::from_i32(len as i32).bits()),
        _ => OptReturn::DEOPT,
    }
}

/// # Safety
///
/// `th` is the current mutator's context, called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_reduce_rational128(
    th: *const (),
    num_lo: u64,
    num_hi: u64,
    den_lo: u64,
    den_hi: u64,
) -> OptReturn {
    use crate::runtime::objectmodel::{BigInt, IntoValue, Number};
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let numerator = join_i128(num_lo, num_hi);
    let denominator = join_i128(den_lo, den_hi);
    if denominator == 0 {
        return OptReturn::DEOPT;
    }
    let value = Number::reduce(
        ctx,
        Number::BigInt(BigInt::from_i128(ctx, numerator)),
        Number::BigInt(BigInt::from_i128(ctx, denominator)),
    )
    .into_value(ctx);
    OptReturn::ok(value.bits())
}

fn join_i128(lo: u64, hi: u64) -> i128 {
    (((hi as u128) << 64) | lo as u128) as i128
}

/// # Safety
///
/// `th` is the current mutator's context, called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_arith(
    th: *const (),
    kind: u64,
    lhs: u64,
    rhs: u64,
) -> OptReturn {
    use crate::runtime::objectmodel::{IntoValue, Number};
    use crate::runtime::vm::thunks::numbers;
    use std::cmp::Ordering::{Greater, Less};

    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let (x, y) = (Value::from_raw(lhs), Value::from_raw(rhs));
    let (Some(a), Some(b)) = (x.number(), y.number()) else {
        return OptReturn::DEOPT;
    };
    let order = || Number::compare(ctx, a, b);
    let value = match Value::from_raw(kind).as_int32() {
        0 => numbers::number_plus(ctx, x, y),
        1 => numbers::number_minus(ctx, x, y),
        2 => numbers::number_times(ctx, x, y),
        3 => Value::new(order() == Some(Less)),
        // `<=`/`>=` negate `>`/`<` as in `numbers::number_le`/`ge`, so non-NaN
        // unordered (complex) pairs are true; NaN is false, as in baseline.
        4 => Value::new(!(a.is_nan() || b.is_nan()) && order() != Some(Greater)),
        5 => Value::from(Number::equal(ctx, a, b)),
        6 => Value::new(order() == Some(Greater)),
        7 => Value::new(!(a.is_nan() || b.is_nan()) && order() != Some(Less)),
        8 => a.negate(ctx).into_value(ctx),
        _ => return OptReturn::DEOPT,
    };
    OptReturn::ok(value.bits())
}

/// # Safety
/// `th` is the mutator context the emitter passes.
pub(crate) unsafe extern "C" fn capy_opt_string_set(
    _th: *const (),
    s: u64,
    index: u64,
    ch: u64,
) -> OptReturn {
    let s = Value::from_raw(s);
    let Some(s) = s.try_as::<Str>() else {
        return OptReturn::DEOPT;
    };
    let index = (index as u32) as usize;
    if index >= s.len() || !s.is_mutable() {
        return OptReturn::DEOPT;
    }
    // A shared buffer must be detached first, which allocates.
    if !s.stringbuf.get().is_mutable() {
        return OptReturn::DEOPT;
    }
    let ch = Value::from_raw(ch);
    if !ch.is_char() {
        return OptReturn::DEOPT;
    }
    let c = ch.char();
    if let Some(chars) = s.chars_mut() {
        if c as u32 > 0xff {
            return OptReturn::DEOPT;
        }
        chars[index] = c as u8;
    } else if let Some(chars) = s.wide_chars_mut() {
        chars[index] = c;
    } else {
        return OptReturn::DEOPT;
    }
    OptReturn::ok(Value::undefined().bits())
}

/// The list-ref position `index` of `list`, if it is a pair.
fn nth_pair<'gc>(list: Value<'gc>, index: usize) -> Option<Value<'gc>> {
    let mut cursor = list;
    for _ in 0..index {
        if !cursor.is_pair() {
            return None;
        }
        cursor = cursor.cdr();
    }
    cursor.is_pair().then_some(cursor)
}

/// `list-ref`; a bad index or short list deopts.
/// # Safety
/// Called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_list_ref(
    _th: *const (),
    list: u64,
    index: u64,
) -> OptReturn {
    let index = Value::from_raw(index);
    let Some(i) = index.int32().filter(|&i| i >= 0) else {
        return OptReturn::DEOPT;
    };
    match nth_pair(Value::from_raw(list), i as usize) {
        Some(pair) => OptReturn::ok(pair.car().bits()),
        None => OptReturn::DEOPT,
    }
}

/// `list-head`; the length check precedes allocation, so a deopt leaves nothing.
/// # Safety
/// `th` is the mutator context; allocates without collecting.
pub(crate) unsafe extern "C" fn capy_opt_list_head(th: *const (), list: u64, n: u64) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let list = Value::from_raw(list);
    let Some(n) = Value::from_raw(n).int32().filter(|&n| n >= 0) else {
        return OptReturn::DEOPT;
    };
    if n == 0 {
        return OptReturn::ok(Value::null().bits());
    }
    let mut cursor = list;
    for _ in 0..n {
        if !cursor.is_pair() {
            return OptReturn::DEOPT;
        }
        cursor = cursor.cdr();
    }
    let head = Value::cons(ctx, list.car(), Value::null());
    let mut tail = head;
    let mut cursor = list.cdr();
    for _ in 1..n {
        let cell = Value::cons(ctx, cursor.car(), Value::null());
        tail.set_cdr(ctx, cell);
        tail = cell;
        cursor = cursor.cdr();
    }
    OptReturn::ok(head.bits())
}

/// `string=?`; non-strings deopt.
/// # Safety
/// Called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_string_eq(_th: *const (), a: u64, b: u64) -> OptReturn {
    let (Some(a), Some(b)) = (
        Value::from_raw(a).try_as::<Str>(),
        Value::from_raw(b).try_as::<Str>(),
    ) else {
        return OptReturn::DEOPT;
    };
    let equal = match (a.chars(), b.chars()) {
        (Some(x), Some(y)) => x == y,
        _ => match (a.wide_chars(), b.wide_chars()) {
            (Some(x), Some(y)) => x == y,
            _ => *a == *b,
        },
    };
    OptReturn::ok(Value::new(equal).bits())
}

/// `(string-append a b)` for two strings.
/// # Safety
/// `th` is the mutator context; allocates without collecting.
pub(crate) unsafe extern "C" fn capy_opt_string_append(th: *const (), a: u64, b: u64) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let (Some(a), Some(b)) = (
        Value::from_raw(a).try_as::<Str>(),
        Value::from_raw(b).try_as::<Str>(),
    ) else {
        return OptReturn::DEOPT;
    };
    OptReturn::ok(Value::from(Str::concat2(ctx, a, b)).bits())
}

/// `substring`; a bad operand or range deopts.
/// # Safety
/// `th` is the mutator context; allocates without collecting.
pub(crate) unsafe extern "C" fn capy_opt_substring(
    th: *const (),
    s: u64,
    start: u64,
    end: u64,
) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let Some(s) = Value::from_raw(s).try_as::<Str>() else {
        return OptReturn::DEOPT;
    };
    let Some(start) = Value::from_raw(start).int32().filter(|&i| i >= 0) else {
        return OptReturn::DEOPT;
    };
    let Some(end) = Value::from_raw(end).int32().filter(|&i| i >= 0) else {
        return OptReturn::DEOPT;
    };
    let end = end as usize;
    let start = start as usize;
    if start > end || end > s.len() {
        return OptReturn::DEOPT;
    }
    OptReturn::ok(Value::from(Str::substring(s, ctx, start, end)).bits())
}

/// `list->vector`; improper lists deopt.
/// # Safety
/// `th` is the mutator context; allocates without collecting.
pub(crate) unsafe extern "C" fn capy_opt_list_to_vector(th: *const (), list: u64) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let list = Value::from_raw(list);
    let Some(len) = proper_length(list) else {
        return OptReturn::DEOPT;
    };
    let vector = Vector::new::<false>(ctx, len, Value::null());
    let mut cursor = list;
    for index in 0..len {
        crate::heap::Gc::write(ctx, vector)[index]
            .unlock()
            .set(cursor.car());
        cursor = cursor.cdr();
    }
    OptReturn::ok(Value::from(vector).bits())
}

/// # Safety
/// `th` is the mutator context; allocates without collecting.
pub(crate) unsafe extern "C" fn capy_opt_vector_to_list(th: *const (), vec: u64) -> OptReturn {
    // SAFETY: `th` is the mutator context the emitter passes.
    let ctx: MutationContext<'_> = unsafe { MutationContext::from_ptr(th) };
    let Some(vec) = Value::from_raw(vec).try_as::<Vector>() else {
        return OptReturn::DEOPT;
    };
    let mut list = Value::null();
    for i in (0..vec.len()).rev() {
        list = Value::cons(ctx, vec[i].get(), list);
    }
    OptReturn::ok(list.bits())
}

/// # Safety
/// Called from Tier 2 code.
pub(crate) unsafe extern "C" fn capy_opt_char_whitespace(_th: *const (), ch: u64) -> OptReturn {
    let ch = Value::from_raw(ch);
    if !ch.is_char() {
        return OptReturn::DEOPT;
    }
    OptReturn::ok(Value::new(ch.char().is_whitespace()).bits())
}
