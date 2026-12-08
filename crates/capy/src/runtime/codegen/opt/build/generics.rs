//! Generic-call devirtualization.

use cranelift_entity::EntityList;

use crate::heap::Gc;
use crate::heap::object::{ClassId, builtin_class_ids};
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::GenericDep;
use crate::runtime::codegen::opt::ir::func::Value as IrValue;
use crate::runtime::codegen::opt::ir::func::ValueDef;
use crate::runtime::codegen::opt::ir::func::{ClassDep, ClassDepKind};
use crate::runtime::codegen::opt::ir::inst::{
    BitOp, Cmp, Constant, Helper, MemoryRegion, Op, ReturnValues, Terminator,
};
use crate::runtime::codegen::opt::ir::types::{ClassRef, CodeRef, Type};
use crate::runtime::hooks::Hook;
use crate::runtime::objectmodel::class::generic::{MethodRole, method_layout, next_method_layout};
use crate::runtime::objectmodel::class::{
    ClassCategory, ClassDescriptor, GenericDescriptor, MethodDescriptor, NextMethodDescriptor,
    OP_REF, OP_SET, SLOT_PROTOCOL_GENERICS, SlotDefinitionDescriptor, class_table,
    generic_descriptor_from_value, ic,
};
use crate::runtime::objectmodel::proc::Closure;
use crate::runtime::objectmodel::{CodeBlock, CodeBlockKind, Symbol, Value as SchemeValue};

use crate::utils::flags;

use super::profile::{self, CallShape};

use super::{Builder, Flow};

/// Maximum number of method-cache shapes lowered without a helper.
const MAX_CLASS_TESTS: usize = 4;
/// Maximum number of method-cache shapes lowered as a class-test chain.
const MAX_CHAIN_TESTS: usize = 8;

/// Whether Tier 2 can guard a cache entry's class: unspecialized (0), fixnum, or a heap class.
fn guardable_class(class: u32) -> bool {
    class == 0
        || class == builtin_class_ids::FIXNUM
        || !(builtin_class_ids::BOOL..=builtin_class_ids::FLONUM).contains(&class)
}
const MAX_SLOT_TESTS: usize = 8;

/// One inlined slot reader: class, class id, layout stamp/len, slot index.
type SlotArm<'gc> = (Gc<'gc, ClassDescriptor<'gc>>, u32, u32, u32, u32);

fn metadata_symbol<'gc>(meta: SchemeValue<'gc>, key: &str) -> Option<SchemeValue<'gc>> {
    let mut entry = meta;
    // Metadata alists are short; the bound only guards against a cycle.
    for _ in 0..64 {
        if !entry.is_pair() {
            return None;
        }
        let pair = entry.car();
        if pair.is_pair() {
            let name = pair.car();
            if name.is::<Symbol>() && name.downcast::<Symbol>().as_str().as_ref() == key {
                return Some(pair.cdr());
            }
        }
        entry = entry.cdr();
    }
    None
}

fn generic_of_block<'gc>(
    block: Gc<'gc, CodeBlock<'gc>>,
) -> Option<Gc<'gc, GenericDescriptor<'gc>>> {
    let meta = block.metadata.get();
    let value = metadata_symbol(meta, "generic")?;
    value
        .is::<GenericDescriptor>()
        .then(|| value.downcast::<GenericDescriptor>())
}

/// The call site of a generic being lowered: where its method bodies inline.
#[derive(Clone, Copy)]
pub(super) struct GenericSite {
    pub pc: usize,
    pub next: usize,
    pub callee_reg: u32,
    pub hits: u32,
    /// The site wants the extra values as a list.
    pub rest_list: bool,
}

impl<'s, 'gc> Builder<'s, 'gc> {
    fn generic_callee(
        &self,
        callee: IrValue,
        pc: usize,
    ) -> Option<(Gc<'gc, CodeBlock<'gc>>, Gc<'gc, GenericDescriptor<'gc>>)> {
        if let Some(closure) = self.constant_closure(callee) {
            let block = Closure::code_block(closure.downcast::<Closure>());
            if let Some(generic) = generic_of_block(block) {
                return Some((block, generic));
            }
        }
        if let Some(CallShape::Mono(Some(target))) = profile::call_shape(self.buffer, pc) {
            let block = target.callee;
            if let Some(generic) = generic_of_block(block) {
                return Some((block, generic));
            }
        }
        None
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn try_generic_call(
        &mut self,
        pc: usize,
        next: usize,
        callee_reg: u32,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        if !flags::opt_generics() {
            return Ok(None);
        }
        // A site that deopted past its budget stays generic.
        if (self.blocked)(pc) {
            return Ok(None);
        }
        let hits = match profile::call_shape(self.buffer, pc) {
            Some(CallShape::Mono(Some(target))) => target.hits,
            Some(CallShape::Poly(targets)) => targets
                .iter()
                .fold(0u32, |sum, target| sum.saturating_add(target.hits)),
            _ => 0,
        };
        self.generic_site = Some(GenericSite {
            pc,
            next,
            callee_reg,
            hits,
            rest_list: matches!(
                site,
                super::ResultSite::Taken {
                    wants_list: true,
                    ..
                }
            ),
        });
        let callee = self.reg(callee_reg)?;
        if let Some((block, listed)) = self.next_method_native(callee, pc) {
            return self.next_method_call(
                pc, next, callee, block, listed, first_arg, argc, values, site,
            );
        }
        if !(1..=2).contains(&argc) {
            return Ok(None);
        }
        let Some((block, generic)) = self.generic_callee(callee, pc) else {
            return Ok(None);
        };
        // Multi-value call nodes carry their values in the callee frame.
        let taking = !matches!(
            values,
            ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error
        );
        if generic.has_slot_cache() {
            return self.slot_call(
                pc, next, callee, block, generic, first_arg, argc, values, site,
            );
        }
        if !taking
            && let Some(flow) = self.fold_constant_call(
                pc, next, callee, block, generic, first_arg, argc, values, site,
            )?
        {
            return Ok(Some(flow));
        }
        // Only simple generics have method caches.
        if !generic.flags().simple() {
            return self.combined_call(
                pc, next, callee, block, generic, first_arg, argc, values, site,
            );
        }
        if let Some(flow) = self.sole_method_call(
            pc, next, callee, block, generic, first_arg, argc, values, site,
        )? {
            return Ok(Some(flow));
        }
        // A setter's value is rarely a heap object, so its calls fill no method cache: take
        // the class from the only method. The setter returns the value, not the protocol
        // method's result, hence only ignoring sites.
        let epoch = generic.epoch();
        if argc == 2
            && matches!(values, ReturnValues::Ignore)
            && epoch & 1 == 0
            && let &[method] = generic.methods().as_slice()
            && method.flags().slot_writer()
            && let Some(&class_id) = method.specializers().first()
            && let Some(flow) = self.protocol_accessor_call(
                pc, next, callee, block, generic, first_arg, epoch, class_id, method, OP_SET,
                values, site,
            )?
        {
            return Ok(Some(flow));
        }
        let argc_usize = argc as usize;
        let method_entries = generic.method_cache_entries(argc_usize);
        let Some((epoch, entries)) = method_entries.filter(|(_, entries)| !entries.is_empty())
        else {
            if let Some((epoch, cursors)) = generic.cursor_entries(argc_usize)
                && !cursors.is_empty()
            {
                return self.cursor_call(
                    pc, next, callee, block, generic, first_arg, argc, epoch, cursors, values, site,
                );
            }
            self.note_cold_generic(generic);
            return Ok(None);
        };
        if !entries
            .iter()
            .all(|&(c0, c1, _)| guardable_class(c0) && guardable_class(c1))
        {
            return Ok(None);
        }
        if argc == 1
            && let &[(class_id, _, body)] = entries.as_slice()
            && let Some(class_id) = ClassId::new(class_id)
            && let Some(method) =
                generic.methods().iter().copied().find(|method| {
                    method.body().bits() == body.bits() && method.flags().slot_reader()
                })
            && let Some(flow) = self.protocol_accessor_call(
                pc, next, callee, block, generic, first_arg, epoch, class_id, method, OP_REF,
                values, site,
            )?
        {
            return Ok(Some(flow));
        }
        // Chains serve only sites that take one value.
        let rest_list = matches!(
            site,
            super::ResultSite::Taken {
                wants_list: true,
                ..
            }
        );
        let chain_takes =
            !rest_list && matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1));
        let (entries, subtree) =
            self.subclass_extension(generic, argc, entries, taking, chain_takes);
        let shapes = entries.len();
        let helper = shapes > MAX_CHAIN_TESTS || (shapes >= 2 && taking && !chain_takes);
        if helper && !subtree.is_empty() {
            return Ok(None);
        }
        if !helper && !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        for &(member, stamp) in &subtree {
            if !self.depend_on_subtree(member, stamp) {
                return Ok(None);
            }
            self.depend_on_class(member);
        }

        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;

        if !helper && shapes > 1 {
            let chain: Vec<_> = entries
                .iter()
                .map(|&(class0, class1, body)| (class0, class1, body, None))
                .collect();
            let parts = {
                let frame = self.site_call_frame(site, next)?;
                self.poly_call(callee, &args, argc, &chain, values, frame)?
            };
            self.finish_parts(site, next, &parts)?;
            return Ok(Some(Flow::Next));
        }
        let result = if helper {
            // The helper resolves the body.
            let generic_value = self.value_const(generic.into());
            let argc_raw = self.bits(argc as u64);
            let arg1 = *args.get(1).unwrap_or(&args[0]);
            let body = self.value_op(
                Op::CallHelper(Helper::GenericMethod.helper_ref()),
                &[generic_value, args[0], arg1, argc_raw],
                Type::Closure(None),
                Some(frame),
            );
            let frame = self.site_call_frame(site, next)?;
            self.call_body(body, None, &args, argc, values, frame)?
        } else if shapes == 1 {
            let (class0, class1, body) = entries[0];
            let checked0 = self.check_entry_class(args[0], class0, frame);
            let mut checked = vec![checked0];
            if argc_usize == 2 {
                checked.push(self.check_entry_class(args[1], class1, frame));
            }
            let body_block = closure_block(body);
            let body = self.value_const(body);
            let frame = self.site_call_frame(site, next)?;
            self.call_body(body, body_block, &checked, argc, values, frame)?
        } else {
            unreachable!("a single shape is the arm above")
        };
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    pub(super) fn constant_value(&self, value: IrValue) -> Option<SchemeValue<'gc>> {
        let ValueDef::Inst(inst) = self.func.value_def(self.resolved(value)) else {
            return None;
        };
        match self.func.insts[inst].op {
            Op::Const(Constant::Bits(bits)) => Some(SchemeValue::from_raw(bits)),
            Op::Const(Constant::Table(slot)) => {
                self.func.heap_constants.get(slot as usize - 1).copied()
            }
            Op::Const(Constant::Pool { code, index }) if code == super::root() => {
                Some(self.buffer.constant(index as usize))
            }
            _ => None,
        }
    }

    /// A generic whose only method (primary, no `next-method`, all `<top>`) applies to
    /// every argument: call the body directly, depending on the generic's epoch, which
    /// changes with its method set.
    #[allow(clippy::too_many_arguments)]
    fn sole_method_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let flags = generic.flags();
        if flags.custom_dfun() || flags.has_eql() {
            return Ok(None);
        }
        let epoch = generic.epoch();
        if epoch & 1 != 0 {
            return Ok(None);
        }
        let methods = generic.methods();
        let [method] = methods.as_slice() else {
            return Ok(None);
        };
        let method = *method;
        let top = ClassId::new(builtin_class_ids::TOP);
        let method_flags = method.flags();
        if method.role() != MethodRole::Primary
            || !method_flags.no_next()
            || method_flags.slot_reader()
            || method_flags.slot_writer()
            || method_flags.boot_slot_protocol()
            || method.required_arg_count() != argc as usize
            || method.specializers().iter().any(|&s| Some(s) != top)
            || (0..argc as usize).any(|position| method.eql_at(position).is_some())
        {
            return Ok(None);
        }
        let Some(body_block) = closure_block(method.body()) else {
            return Ok(None);
        };
        // The epoch is read before the method list. A method added since
        // makes the install fail.
        if generic.epoch() != epoch || !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;
        let body = self.value_const(method.body());
        let frame = self.site_call_frame(site, next)?;
        let result = self.call_body(body, Some(body_block), &args, argc, values, frame)?;
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    #[allow(clippy::too_many_arguments)]
    fn fold_constant_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        // A custom dfun handles the call.
        if generic.flags().custom_dfun() {
            return Ok(None);
        }
        let args = self.regs(first_arg..first_arg + argc)?;
        let constants: Option<Vec<SchemeValue<'gc>>> =
            args.iter().map(|&arg| self.constant_value(arg)).collect();
        let Some(constants) = constants else {
            return Ok(None);
        };
        let epoch = generic.epoch();
        if epoch & 1 != 0 {
            return Ok(None);
        }
        let Ok(methods) =
            GenericDescriptor::applicable_methods_at(self.ctx, generic, &constants, epoch)
        else {
            return Ok(None);
        };
        if methods.len() != 1 {
            return Ok(None);
        }
        let Some(&method) = methods.iter().next() else {
            return Ok(None);
        };
        let flags = method.flags();
        if method.role() != MethodRole::Primary
            || !flags.no_next()
            || flags.slot_reader()
            || flags.slot_writer()
            || flags.boot_slot_protocol()
        {
            return Ok(None);
        }
        let Some(body_block) = closure_block(method.body()) else {
            return Ok(None);
        };
        if !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let body = self.value_const(method.body());
        let frame = self.site_call_frame(site, next)?;
        let result = self.call_body(body, Some(body_block), &args, argc, values, frame)?;
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    #[allow(clippy::too_many_arguments)]
    fn combined_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let flags = generic.flags();
        // Eql/resolved-key generics are not class-keyed.
        if flags.has_eql() || flags.resolved_keys() {
            return Ok(None);
        }
        let argc_usize = argc as usize;
        let (epoch, key_len, class_ids, emf) = match profile::generic_emf_at(self.buffer, pc) {
            Some(cached)
                if cached.generic.as_ptr() == generic.as_ptr()
                    && cached.epoch == generic.epoch()
                    && cached.epoch & 1 == 0
                    && cached.key_len as usize <= argc_usize
                    && cached.min_argc as usize <= argc_usize
                    && cached.emf.is_some() =>
            {
                let emf = cached.emf.expect("checked above");
                (
                    cached.epoch,
                    cached.key_len as usize,
                    cached.class_ids,
                    SchemeValue::from(emf),
                )
            }
            Some(_) => return Ok(None),
            None => {
                let Some((epoch, key_len, class_ids, emf)) = generic.sole_emf(argc_usize) else {
                    return Ok(None);
                };
                (epoch, key_len, class_ids, emf)
            }
        };
        if matches!(
            site,
            super::ResultSite::Taken {
                wants_list: false,
                ..
            }
        ) && matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1))
            && let Some(flow) = self.combined_inline(
                pc, next, callee, block, generic, first_arg, argc, epoch, key_len, class_ids, site,
                values,
            )?
        {
            return Ok(Some(flow));
        }
        if !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;
        let mut checked = Vec::with_capacity(argc_usize);
        for (index, arg) in args.iter().enumerate() {
            if index < key_len {
                checked.push(self.check_class(
                    *arg,
                    ClassRef::from_class_id(class_ids[index]),
                    frame,
                ));
            } else {
                checked.push(*arg);
            }
        }
        let body_block = closure_block(emf);
        let body = self.value_const(emf);
        let frame = self.site_call_frame(site, next)?;
        let result = self.call_body(body, body_block, &checked, argc, values, frame)?;
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    #[allow(clippy::too_many_arguments)]
    fn combined_inline(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        epoch: u32,
        key_len: usize,
        class_ids: [u32; 2],
        site: super::ResultSite,
        values: ReturnValues,
    ) -> Result<Option<Flow>, String> {
        if generic.flags().custom_dfun() || !generic.combination().is_standard() {
            return Ok(None);
        }
        if key_len != generic.dispatch_width_value() as usize {
            return Ok(None);
        }
        let mut ids = Vec::with_capacity(key_len);
        for &id in &class_ids[..key_len] {
            let Some(id) = ClassId::new(id) else {
                return Ok(None);
            };
            ids.push(id);
        }
        // Pad the key to the full argument count with the top class.
        let Some(&first_id) = ids.first() else {
            return Ok(None);
        };
        while ids.len() < argc as usize {
            ids.push(first_id);
        }
        let Some(methods) = generic.applicable_for_class_ids(self.ctx, &ids, false) else {
            return Ok(None);
        };
        if methods.len() > 4 {
            return Ok(None);
        }
        let mut befores = Vec::new();
        let mut afters = Vec::new();
        let mut primary = None;
        for method in methods.iter() {
            let mflags = method.flags();
            if mflags.slot_reader()
                || mflags.slot_writer()
                || mflags.boot_slot_protocol()
                || closure_block(method.body()).is_none()
            {
                return Ok(None);
            }
            match method.role() {
                MethodRole::Before => befores.push(method.body()),
                MethodRole::After => afters.push(method.body()),
                MethodRole::Primary => {
                    if primary.is_some() || !mflags.no_next() {
                        return Ok(None);
                    }
                    primary = Some(method.body());
                }
                _ => return Ok(None),
            }
        }
        let Some(primary) = primary else {
            return Ok(None);
        };
        // Afters run least specific first.
        afters.reverse();
        let Some(spread) = self.ctx.try_hook(Hook::ValuesSpread) else {
            return Ok(None);
        };
        if !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;
        let mut checked = Vec::with_capacity(argc as usize);
        for (index, arg) in args.iter().enumerate() {
            if index < key_len {
                checked.push(self.check_class(
                    *arg,
                    ClassRef::from_class_id(class_ids[index]),
                    frame,
                ));
            } else {
                checked.push(*arg);
            }
        }

        // The befores, primary and afters are not the site's result and baseline cannot
        // resume after them, so their frames are the return point's without returned
        // values, and the check after dispatch stays.
        let inner = self.frame(next, next)?;
        for body in befores {
            let body_block = closure_block(body);
            let body_value = self.value_const(body);
            self.call_body(
                body_value,
                body_block,
                &checked,
                argc,
                ReturnValues::Ignore,
                inner,
            )?;
        }

        let primary_block = closure_block(primary);
        let primary_value = self.value_const(primary);
        let result = self.call_body(
            primary_value,
            primary_block,
            &checked,
            argc,
            ReturnValues::TakeRest(0),
            inner,
        )?;
        let count = self.value_op(Op::ReturnedCount(0), &[result], Type::Int32, None);
        let addr = self.value_op(Op::ReturnedAddr(0), &[result], Type::Int64, None);
        let first = self.value_op(Op::ReturnedValue(0), &[result], Type::Any, None);
        let one = self.value_op(Op::Const(Constant::Int32(1)), &[], Type::Int32, None);
        let is_one = self.value_op(Op::CmpI32(Cmp::Eq), &[count, one], Type::Bool, None);
        let kept = self.func.new_block();
        let one_block = self.func.new_block();
        let many_block = self.func.new_block();
        let kept_value = self.func.append_param(kept, Type::Any);
        let kept_count = self.func.append_param(kept, Type::Int32);
        self.branch_to(is_one, one_block, many_block);
        self.cur = one_block;
        let edge = self.func.edge(kept, &[first, count]);
        self.terminate(Terminator::Jump(edge));
        self.cur = many_block;
        let list_frame = self.frame(next, next)?;
        let list = self.value_op(
            Op::CallHelper(Helper::ValuesRest.helper_ref()),
            &[addr, count],
            Type::Any,
            Some(list_frame),
        );
        let edge = self.func.edge(kept, &[list, count]);
        self.terminate(Terminator::Jump(edge));
        self.cur = kept;

        for body in afters {
            let body_block = closure_block(body);
            let body_value = self.value_const(body);
            self.call_body(
                body_value,
                body_block,
                &checked,
                argc,
                ReturnValues::Ignore,
                inner,
            )?;
        }

        let one_after = self.value_op(Op::Const(Constant::Int32(1)), &[], Type::Int32, None);
        let ok = self.value_op(
            Op::CmpI32(Cmp::Eq),
            &[kept_count, one_after],
            Type::Bool,
            None,
        );
        let deliver = self.func.new_block();
        let respread = self.func.new_block();
        let done = self.func.new_block();
        let done_value = self.func.append_param(done, Type::Any);
        let done_extra = self.func.append_param(done, Type::Int32);
        self.branch_to(ok, deliver, respread);
        self.cur = deliver;
        let zero = self.value_op(Op::Const(Constant::Int32(0)), &[], Type::Int32, None);
        let edge = self.func.edge(done, &[kept_value, zero]);
        self.terminate(Terminator::Jump(edge));
        self.cur = respread;
        let spread_frame = self.site_call_frame(site, next)?;
        let spread_value = self.value_const(spread);
        let spread_call = self.value_op(
            Op::CallGeneric(values),
            &[spread_value, kept_value],
            Type::Any,
            Some(spread_frame),
        );
        let parts = self.call_parts(spread_call, values)?;
        let spread_extra = match parts.get(1) {
            Some(&extra) => extra,
            None => self.value_op(Op::Const(Constant::Int32(0)), &[], Type::Int32, None),
        };
        let edge = self.func.edge(done, &[parts[0], spread_extra]);
        self.terminate(Terminator::Jump(edge));
        self.cur = done;
        self.finish_taken_value(site, next, done_value, Some(done_extra))?;
        Ok(Some(Flow::Next))
    }

    #[allow(clippy::too_many_arguments)]
    fn cursor_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        epoch: u32,
        entries: Vec<(u32, u32, SchemeValue<'gc>, SchemeValue<'gc>)>,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let shapes = entries.len();
        let taking = !matches!(
            values,
            ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error
        );
        let rest_list = matches!(
            site,
            super::ResultSite::Taken {
                wants_list: true,
                ..
            }
        );
        let chain_takes =
            !rest_list && matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1));
        if shapes > MAX_CHAIN_TESTS || (shapes >= 2 && taking && !chain_takes) {
            return Ok(None);
        }
        if !entries
            .iter()
            .all(|&(c0, c1, ..)| guardable_class(c0) && guardable_class(c1))
        {
            return Ok(None);
        }
        if !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;
        if shapes > 1 {
            let chain: Vec<_> = entries
                .iter()
                .map(|&(class0, class1, body, lead)| (class0, class1, body, Some(lead)))
                .collect();
            let parts = {
                let frame = self.site_call_frame(site, next)?;
                self.poly_call(callee, &args, argc, &chain, values, frame)?
            };
            self.finish_parts(site, next, &parts)?;
            return Ok(Some(Flow::Next));
        }
        let argc_usize = argc as usize;
        let (class0, class1, body, lead) = entries[0];
        let checked0 = self.check_entry_class(args[0], class0, frame);
        let mut checked = vec![checked0];
        if argc_usize == 2 {
            checked.push(self.check_entry_class(args[1], class1, frame));
        }
        let body_block = closure_block(body);
        let body = self.value_const(body);
        let result = {
            let frame = self.site_call_frame(site, next)?;
            self.call_body_led(body, body_block, &checked, argc, values, frame, Some(lead))?
        };
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    /// The next-method native called at `callee`, and whether its last argument is a list.
    fn next_method_native(
        &self,
        callee: IrValue,
        pc: usize,
    ) -> Option<(Gc<'gc, CodeBlock<'gc>>, bool)> {
        let block = if let Some(closure) = self.constant_closure(callee) {
            Closure::code_block(closure.downcast::<Closure>())
        } else if let Some(CallShape::Mono(Some(target))) = profile::call_shape(self.buffer, pc) {
            target.callee
        } else {
            return None;
        };
        if !block.is_native() {
            return None;
        }
        match crate::runtime::objectmodel::proc::procedure_name(block)?.as_str() {
            "next-method-invoke-with" => Some((block, false)),
            "next-method-invoke-apply" => Some((block, true)),
            _ => None,
        }
    }

    /// Enters the following method; its body and flags are reread, as redefinition changes them.
    #[allow(clippy::too_many_arguments)]
    fn next_method_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        listed: bool,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        const WORD: usize = 8;
        const {
            assert!(next_method_layout::NEXT.is_multiple_of(WORD));
            assert!(next_method_layout::FOLLOWING.is_multiple_of(WORD));
            assert!(method_layout::BODY.is_multiple_of(WORD));
            assert!(method_layout::FLAGS.is_multiple_of(WORD));
        }
        let taking = !matches!(
            values,
            ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error
        );
        let rest_list = matches!(
            site,
            super::ResultSite::Taken {
                wants_list: true,
                ..
            }
        );
        let chain_takes =
            !rest_list && matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1));
        if argc == 0 || (taking && !chain_takes) {
            return Ok(None);
        }
        if let Some(value) = self.stock_slot_value(pc, callee, block, listed, first_arg, argc)? {
            self.finish_taken_value(site, next, value, None)?;
            return Ok(Some(Flow::Next));
        }
        if let Some(flow) = self.fold_next_method(
            pc, next, callee, block, listed, first_arg, argc, values, site,
        )? {
            return Ok(Some(flow));
        }
        if listed {
            return Ok(None);
        }
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let args = self.regs(first_arg..first_arg + argc)?;
        let call_frame = self.site_call_frame(site, next)?;

        let join = self.func.new_block();
        let mut params = vec![self.func.append_param(join, Type::Any)];
        if matches!(values, ReturnValues::TakeRest(1)) {
            params.push(self.func.append_param(join, Type::Int32));
        }
        let slow = self.func.new_block();
        let has_following = self.func.new_block();
        let has_flags = self.func.new_block();
        let cursor_lead = self.func.new_block();
        let enter = self.func.new_block();
        let lead = self.func.append_param(enter, Type::Any);
        let call = self.func.new_block();

        let load = |this: &mut Self, obj: IrValue, offset: usize, ty: Type| {
            this.value_op(
                Op::Load {
                    field: (offset / WORD) as u32,
                    region: MemoryRegion::Heap,
                },
                &[obj],
                ty,
                None,
            )
        };
        let is_next = self.value_op(
            Op::TestClass(ClassRef::from_class_id(builtin_class_ids::NEXT_METHOD)),
            &[args[0]],
            Type::Bool,
            None,
        );
        self.branch_to(is_next, has_following, slow);

        self.cur = has_following;
        let following = load(self, args[0], next_method_layout::FOLLOWING, Type::Any);
        let empty = self.bits(SchemeValue::empty().bits());
        let last = self.value_op(Op::EqBits, &[following, empty], Type::Bool, None);
        self.branch_to(last, slow, has_flags);

        self.cur = has_flags;
        let flags = load(self, following, method_layout::FLAGS, Type::Int64);
        let zero = self.value_op(Op::Const(Constant::Int64(0)), &[], Type::Int64, None);
        let mut flag_set = |this: &mut Self, bit: i64| {
            let bit = this.value_op(Op::Const(Constant::Int64(bit)), &[], Type::Int64, None);
            let masked = this.value_op(Op::BitI64(BitOp::And), &[flags, bit], Type::Int64, None);
            this.value_op(Op::CmpI64(Cmp::Ne), &[masked, zero], Type::Bool, None)
        };
        let no_next = flag_set(self, method_layout::NO_NEXT);
        let cursor = flag_set(self, method_layout::NEXT_CURSOR);
        let no_lead = self.func.new_block();
        let check_cursor = self.func.new_block();
        self.branch_to(no_next, no_lead, check_cursor);

        self.cur = no_lead;
        let false_value = self.bits(SchemeValue::VALUE_FALSE as u64);
        self.jump_with(enter, &[false_value]);

        self.cur = check_cursor;
        self.branch_to(cursor, cursor_lead, slow);

        self.cur = cursor_lead;
        let memo = load(self, args[0], next_method_layout::NEXT, Type::Any);
        let unset = self.value_op(Op::EqBits, &[memo, empty], Type::Bool, None);
        let memoized = self.func.new_block();
        self.branch_to(unset, slow, memoized);
        self.cur = memoized;
        self.jump_with(enter, &[memo]);

        self.cur = enter;
        let body = load(self, following, method_layout::BODY, Type::Any);
        let is_closure = self.value_op(Op::TestClass(ClassRef::CLOSURE), &[body], Type::Bool, None);
        self.branch_to(is_closure, call, slow);

        self.cur = call;
        let mut operands = vec![body, lead];
        operands.extend_from_slice(&args[1..]);
        let result = self.value_op(
            Op::CallGeneric(values),
            &operands,
            Type::Any,
            Some(call_frame),
        );
        let parts = self.call_parts(result, values)?;
        self.jump_with(join, &parts);

        self.cur = slow;
        let mut operands = vec![callee];
        operands.extend_from_slice(&args);
        let result = self.value_op(
            Op::CallGeneric(values),
            &operands,
            Type::Any,
            Some(call_frame),
        );
        let parts = self.call_parts(result, values)?;
        self.jump_with(join, &parts);

        self.cur = join;
        self.finish_parts(site, next, &params)?;
        Ok(Some(Flow::Next))
    }

    /// A tail hop of an inlined or root body: the stock slot method's value, returned.
    pub(super) fn stock_slot_tail(
        &mut self,
        pc: usize,
        argc: u32,
    ) -> Result<Option<IrValue>, String> {
        if !flags::opt_generics() || (self.blocked)(pc) {
            return Ok(None);
        }
        let callee = self.reg(1)?;
        let Some((block, listed)) = self.next_method_native(callee, pc) else {
            return Ok(None);
        };
        self.stock_slot_value(pc, callee, block, listed, 2, argc)
    }

    /// A hop from a custom slot protocol method to the stock one: the slot accessed in place.
    fn stock_slot_value(
        &mut self,
        pc: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        listed: bool,
        first_arg: u32,
        argc: u32,
    ) -> Result<Option<IrValue>, String> {
        let args = self.regs(first_arg..first_arg + argc)?;
        let Some((cursor, dep)) = self.known_cursor(args[0]) else {
            return Ok(None);
        };
        let Some(following) = cursor.methods().get(cursor.index() + 1).copied() else {
            return Ok(None);
        };
        if !following.flags().boot_slot_protocol() {
            return Ok(None);
        }
        let Some(op) = [OP_REF, OP_SET].into_iter().find(|&op| {
            self.ctx
                .try_hook(SLOT_PROTOCOL_GENERICS[op].0)
                .and_then(|hook| generic_descriptor_from_value(self.ctx, hook))
                .is_some_and(|generic| Gc::ptr_eq(generic, cursor.generic()))
        }) else {
            return Ok(None);
        };
        let (fixed, list) = if listed {
            let (list, fixed) = args[1..].split_last().ok_or("a listed hop has no list")?;
            (fixed, Some(*list))
        } else {
            (&args[1..], None)
        };
        let needed = SLOT_PROTOCOL_GENERICS[op].1;
        if fixed.len() < needed
            || (op == OP_SET && fixed.len() != needed)
            || list.is_some_and(|list| op == OP_SET || !self.is_proper_list(list))
        {
            return Ok(None);
        }
        let Some(class_value) = self.constant_value(fixed[0]) else {
            return Ok(None);
        };
        let Some(slot_value) = self.constant_value(fixed[2]) else {
            return Ok(None);
        };
        if !class_value.is::<ClassDescriptor>() {
            return Ok(None);
        }
        let class = class_value.downcast::<ClassDescriptor>();
        if class.category() != ClassCategory::Scheme
            || class_table(self.ctx)
                .lookup(class.id())
                .map(SchemeValue::from)
                != Some(class_value)
            || self.instance_class(fixed[1]) != Some(class.id().bits())
        {
            return Ok(None);
        }
        let name = if let Some(definition) = slot_value.try_as::<SlotDefinitionDescriptor>() {
            let Some(name) = definition.symbol().try_as::<Symbol>() else {
                return Ok(None);
            };
            if ClassDescriptor::slot_definition_for(self.ctx, class, name).map(SchemeValue::bits)
                != Some(slot_value.bits())
            {
                return Ok(None);
            }
            name
        } else if let Some(name) = slot_value.try_as::<Symbol>() {
            name
        } else {
            return Ok(None);
        };
        let Some(index) = ic::plain_slot_index(class, class.slot_count(), name, op == OP_SET)
        else {
            return Ok(None);
        };
        if !self.depend_on_generic(cursor.generic(), dep.epoch) {
            return Ok(None);
        }

        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let result = if op == OP_REF {
            self.instance_slot_value(class, index as u32, fixed[1], frame)?
        } else {
            let storage = self.instance_storage(class, fixed[1], frame)?;
            self.write_barrier(storage, fixed[3]);
            self.effect_op(
                Op::Store {
                    field: 1 + index as u32,
                    region: MemoryRegion::Heap,
                },
                &[storage, fixed[3]],
                None,
            );
            self.bits(SchemeValue::new(false).bits())
        };
        Ok(Some(result))
    }

    pub(super) fn instance_class(&self, value: IrValue) -> Option<u32> {
        if let Type::Heap(class) = self.func.value_type(value) {
            return Some(class.class_id());
        }
        self.known_classes
            .iter()
            .find_map(|&(known, class)| (known == value).then_some(class))
    }

    /// Whether `list` is known to be a proper list: a rest list, or pairs ending in `()`.
    fn is_proper_list(&self, list: IrValue) -> bool {
        let mut current = list;
        loop {
            let ValueDef::Inst(inst) = self.func.value_def(current) else {
                return false;
            };
            match self.func.insts[inst].op {
                Op::Const(Constant::Bits(bits)) => return bits == SchemeValue::VALUE_NULL as u64,
                Op::CallHelper(helper) => return helper == Helper::RestList.helper_ref(),
                Op::AllocPair => current = self.func.args(inst)[1],
                _ => return false,
            }
        }
    }

    /// The cursor `value` is a constant of, with the dependency that keeps its chain current.
    pub(super) fn known_cursor(
        &self,
        value: IrValue,
    ) -> Option<(Gc<'gc, NextMethodDescriptor<'gc>>, GenericDep<'gc>)> {
        let cursor = self
            .constant_value(value)?
            .try_as::<NextMethodDescriptor>()
            .filter(|cursor| cursor.is_cursor())?;
        let generic: SchemeValue = cursor.generic().into();
        let dep = *self
            .func
            .generic_deps
            .iter()
            .find(|dep| dep.generic.bits() == generic.bits())?;
        (cursor.generic().epoch() == dep.epoch).then_some((cursor, dep))
    }

    /// The elements of a list built in this function from pairs and `()`.
    fn static_list(&self, list: IrValue) -> Option<Vec<IrValue>> {
        let mut items = Vec::new();
        let mut current = list;
        loop {
            let ValueDef::Inst(inst) = self.func.value_def(self.resolved(current)) else {
                return None;
            };
            match self.func.insts[inst].op {
                Op::Const(Constant::Bits(bits)) if bits == SchemeValue::VALUE_NULL as u64 => {
                    return Some(items);
                }
                Op::AllocPair => {
                    let parts = self.func.args(inst);
                    items.push(parts[0]);
                    current = parts[1];
                }
                _ => return None,
            }
        }
    }

    /// The arguments of a hop after its cursor; a `listed` hop's last one must be a static list.
    fn hop_arguments(&self, mut args: Vec<IrValue>, listed: bool) -> Option<Vec<IrValue>> {
        if listed {
            let list = args.pop().filter(|_| !args.is_empty())?;
            args.extend(self.static_list(list)?);
        }
        Some(args)
    }

    /// The method after a constant cursor, with its body's code and lead.
    fn following_method(
        &mut self,
        cursor_arg: IrValue,
    ) -> Option<(
        Gc<'gc, MethodDescriptor<'gc>>,
        Gc<'gc, CodeBlock<'gc>>,
        SchemeValue<'gc>,
    )> {
        let (cursor, dep) = self.known_cursor(cursor_arg)?;
        let method = cursor.methods().get(cursor.index() + 1).copied()?;
        let body_block = closure_block(method.body())?;
        let lead = NextMethodDescriptor::next_lead(self.ctx, cursor)?;
        self.depend_on_generic(cursor.generic(), dep.epoch)
            .then_some((method, body_block, lead))
    }

    /// A hop on a constant cursor: a direct call of the following method's body.
    #[allow(clippy::too_many_arguments)]
    fn fold_next_method(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        listed: bool,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let Some(args) = self.hop_arguments(self.regs(first_arg..first_arg + argc)?, listed) else {
            return Ok(None);
        };
        let Some((method, body_block, lead)) = self.following_method(args[0]) else {
            return Ok(None);
        };
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let body = self.value_const(method.body());
        let call_frame = self.site_call_frame(site, next)?;
        let result = self.call_body_led(
            body,
            Some(body_block),
            &args[1..],
            args.len() as u32 - 1,
            values,
            call_frame,
            Some(lead),
        )?;
        let parts = self.call_parts(result, values)?;
        self.finish_parts(site, next, &parts)?;
        Ok(Some(Flow::Next))
    }

    /// A tail hop on a constant cursor: a tail call of the following method's body.
    pub(super) fn fold_next_method_tail(&mut self, pc: usize, argc: u32) -> Result<bool, String> {
        if !flags::opt_generics() || (self.blocked)(pc) {
            return Ok(false);
        }
        let callee = self.reg(1)?;
        let Some((block, listed)) = self.next_method_native(callee, pc) else {
            return Ok(false);
        };
        let Some(args) = self.hop_arguments(self.regs(2..2 + argc)?, listed) else {
            return Ok(false);
        };
        let Some((method, body_block, lead)) = self.following_method(args[0]) else {
            return Ok(false);
        };
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let body = self.value_const(method.body());
        let lead = self.value_const(lead);
        let mut operands = vec![lead];
        operands.extend_from_slice(&args[1..]);
        let argc = args.len() as u32;
        if self.inline.depth > 0 && super::direct_arity_matches(&body_block, argc) {
            self.generic_site = Some(GenericSite {
                pc,
                next: pc,
                callee_reg: 1,
                hits: super::inline::FULL_HIT_CREDIT,
                rest_list: false,
            });
            self.inline_body = Some((method.body(), operands.clone()));
            let inlined = self.try_inline(
                pc,
                pc,
                1,
                0,
                argc,
                (ReturnValues::Ignore, frame),
                false,
                true,
            );
            self.inline_body = None;
            self.generic_site = None;
            if let Some(result) = inlined? {
                self.terminate(Terminator::Return(result[0]));
                return Ok(true);
            }
        }
        let args = EntityList::from_slice(&operands, &mut self.func.pool);
        self.terminate(Terminator::TailCall {
            callee: body,
            args,
            frame,
            check: None,
        });
        Ok(true)
    }

    fn note_cold_generic(&mut self, generic: Gc<'gc, GenericDescriptor<'gc>>) {
        let flags = generic.flags();
        if flags.simple() && !flags.has_eql() && !flags.resolved_keys() {
            self.func.generic_cold = true;
        }
    }

    fn depend_on_generic(&mut self, generic: Gc<'gc, GenericDescriptor<'gc>>, epoch: u32) -> bool {
        let value: SchemeValue<'gc> = generic.into();
        if let Some(dep) = self
            .func
            .generic_deps
            .iter()
            .find(|dep| dep.generic.bits() == value.bits())
        {
            return dep.epoch == epoch;
        }
        self.func.generic_deps.push(GenericDep {
            generic: value,
            epoch,
        });
        true
    }

    /// An accessor of a class with a custom slot protocol: call the protocol method, which
    /// the inliner can then see, instead of the accessor's `slot-ref` or `slot-set!`.
    #[allow(clippy::too_many_arguments)]
    fn protocol_accessor_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        epoch: u32,
        class_id: ClassId,
        method: Gc<'gc, MethodDescriptor<'gc>>,
        op: usize,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let Some(name) = method.slot_name().try_as::<Symbol>() else {
            return Ok(None);
        };
        let Some(class) = class_table(self.ctx).lookup(class_id) else {
            return Ok(None);
        };
        // Read before the target, so a later change fails the install.
        let generation = class.protocol_generation();
        if class.category() != ClassCategory::Scheme || ic::protocol_is_plain(self.ctx, class, op) {
            return Ok(None);
        }
        let wp = class.slot_protocol_wp();
        let Some(target) = class
            .protocol_target_memo(op)
            .filter(|target| Gc::ptr_eq(target.wp, wp) && target.body.is::<Closure>())
        else {
            return Ok(None);
        };
        let Some(definition) = ClassDescriptor::slot_definition_for(self.ctx, class, name) else {
            return Ok(None);
        };
        if !self.depend_on_generic(generic, epoch) {
            return Ok(None);
        }
        // The target's hops fold through its cursor, so its generic is watched too.
        if let Some(cursor) = target.lead.try_as::<NextMethodDescriptor>() {
            let chain = cursor.generic();
            let chain_epoch = chain.epoch();
            if chain_epoch & 1 == 0 {
                self.depend_on_generic(chain, chain_epoch);
            }
        }
        self.func.class_deps.push(ClassDep {
            class: class.into(),
            id: class_id.bits(),
            stamp: generation,
            kind: ClassDepKind::Target,
        });
        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let obj = self.reg(first_arg)?;
        let Some(obj) = self.check_current_instance(obj, class, frame) else {
            return Err("a slot protocol class has too many slots".into());
        };
        let mut args = vec![
            self.value_const(class.into()),
            obj,
            self.value_const(definition),
        ];
        if op == OP_SET {
            args.push(self.reg(first_arg + 1)?);
        }
        let target_block = closure_block(target.body);
        let target_body = self.value_const(target.body);
        let frame = self.site_call_frame(site, next)?;
        let result = self.call_body_led(
            target_body,
            target_block,
            &args,
            args.len() as u32,
            values,
            frame,
            Some(target.lead),
        )?;
        self.finish_result(site, next, result)?;
        Ok(Some(Flow::Next))
    }

    /// The `slot-ref` in a custom-protocol `get_slot` stub, sent to the protocol method.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn protocol_slot_call(
        &mut self,
        pc: usize,
        next: usize,
        callee_reg: u32,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        if !flags::opt_generics() || argc != 2 || (self.blocked)(pc) {
            return Ok(None);
        }
        let Some(start) = self
            .live
            .block_at(pc)
            .map(|block| self.live.blocks()[block].start)
        else {
            return Ok(None);
        };
        let Some(&(_, class_id)) = self.protocol_stubs.iter().find(|(stub, _)| *stub == start)
        else {
            return Ok(None);
        };
        let args = self.regs(first_arg..first_arg + 2)?;
        let Some(name) = self
            .constant_value(args[1])
            .and_then(|name| name.try_as::<Symbol>())
        else {
            return Ok(None);
        };
        let Some(class) = ClassId::new(class_id).and_then(|id| class_table(self.ctx).lookup(id))
        else {
            return Ok(None);
        };
        // Read before the target, so a later change fails the install.
        let generation = class.protocol_generation();
        if class.category() != ClassCategory::Scheme
            || ic::protocol_is_plain(self.ctx, class, OP_REF)
        {
            return Ok(None);
        }
        let wp = class.slot_protocol_wp();
        let Some(target) = class
            .protocol_target_memo(OP_REF)
            .filter(|target| Gc::ptr_eq(target.wp, wp) && target.body.is::<Closure>())
        else {
            return Ok(None);
        };
        let Some(definition) = ClassDescriptor::slot_definition_for(self.ctx, class, name) else {
            return Ok(None);
        };
        if let Some(cursor) = target.lead.try_as::<NextMethodDescriptor>() {
            let chain = cursor.generic();
            let chain_epoch = chain.epoch();
            if chain_epoch & 1 == 0 {
                self.depend_on_generic(chain, chain_epoch);
            }
        }
        self.func.class_deps.push(ClassDep {
            class: class.into(),
            id: class_id,
            stamp: generation,
            kind: ClassDepKind::Target,
        });
        let frame = self.frame(pc, pc)?;
        let Some(obj) = self.check_current_instance(args[0], class, frame) else {
            return Err("a slot protocol class has too many slots".into());
        };
        let call_args = [
            self.value_const(class.into()),
            obj,
            self.value_const(definition),
        ];
        let target_block = closure_block(target.body);
        let target_body = self.value_const(target.body);
        self.generic_site = Some(GenericSite {
            pc,
            next,
            callee_reg,
            hits: super::inline::FULL_HIT_CREDIT,
            rest_list: false,
        });
        let call_frame = self.site_call_frame(site, next)?;
        let result = self.call_body_led(
            target_body,
            target_block,
            &call_args,
            3,
            values,
            call_frame,
            Some(target.lead),
        );
        self.generic_site = None;
        self.finish_result(site, next, result?)?;
        Ok(Some(Flow::Next))
    }

    fn call_body(
        &mut self,
        body: IrValue,
        block: Option<Gc<'gc, CodeBlock<'gc>>>,
        args: &[IrValue],
        argc: u32,
        values: ReturnValues,
        frame: FrameState,
    ) -> Result<IrValue, String> {
        self.call_body_led(body, block, args, argc, values, frame, None)
    }

    #[allow(clippy::too_many_arguments)]
    fn call_body_led(
        &mut self,
        body: IrValue,
        block: Option<Gc<'gc, CodeBlock<'gc>>>,
        args: &[IrValue],
        argc: u32,
        values: ReturnValues,
        frame: FrameState,
        lead: Option<SchemeValue<'gc>>,
    ) -> Result<IrValue, String> {
        let next_arg = match lead {
            Some(lead) => self.value_const(lead),
            None => self.bits(SchemeValue::VALUE_FALSE as u64),
        };
        let mut operands = vec![body, next_arg];
        operands.extend_from_slice(args);
        let known = block.filter(|block| {
            block.kind == CodeBlockKind::Bytecode && super::direct_arity_matches(block, argc + 1)
        });
        let taking = matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1));
        if known.is_some()
            && let Some(site) = self.generic_site
            && (taking && !site.rest_list
                || matches!(
                    values,
                    ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error
                ))
            && let Some(closure) = self.constant_closure(body)
        {
            self.inline_body = Some((closure, operands[1..].to_vec()));
            let inlined = self.try_inline(
                site.pc,
                site.next,
                site.callee_reg,
                0,
                argc + 1,
                (values, frame),
                false,
                false,
            );
            self.inline_body = None;
            if let Some(result) = inlined? {
                let first = result[0];
                if taking {
                    self.inlined_parts = result;
                }
                return Ok(first);
            }
        }
        let op = match known {
            Some(block) => Op::CallKnown(self.code_ref_value(SchemeValue::from(block)), values),
            None => Op::CallGeneric(values),
        };
        Ok(self.value_op(op, &operands, Type::Any, Some(frame)))
    }

    /// Guard `value` as an entry's class; class 0 marks an unspecialized position.
    fn check_entry_class(&mut self, value: IrValue, class: u32, frame: FrameState) -> IrValue {
        match class {
            0 => value,
            builtin_class_ids::FIXNUM => {
                self.value_op(Op::CheckInt32, &[value], Type::Int32, Some(frame));
                value
            }
            _ => self.check_class(value, ClassRef::from_class_id(class), frame),
        }
    }

    fn test_entry_class(&mut self, value: IrValue, class: u32) -> IrValue {
        let op = match class {
            builtin_class_ids::FIXNUM => Op::TestInt32,
            _ => Op::TestClass(ClassRef::from_class_id(class)),
        };
        self.value_op(op, &[value], Type::Bool, None)
    }

    fn poly_call(
        &mut self,
        callee: IrValue,
        args: &[IrValue],
        argc: u32,
        entries: &[(u32, u32, SchemeValue<'gc>, Option<SchemeValue<'gc>>)],
        values: ReturnValues,
        frame: FrameState,
    ) -> Result<Vec<IrValue>, String> {
        let join = self.func.new_block();
        let mut params = vec![self.func.append_param(join, Type::Any)];
        if matches!(values, ReturnValues::TakeRest(1)) {
            params.push(self.func.append_param(join, Type::Int32));
        }
        let mut test = self.cur;
        let site_hits = self.generic_site.map(|site| site.hits);
        if let Some(site) = self.generic_site.as_mut() {
            site.hits /= entries.len().max(1) as u32;
        }
        for &(class0, class1, body, lead) in entries {
            let body_block = self.func.new_block();
            let miss = self.func.new_block();
            self.cur = test;
            let ok0 = self.test_entry_class(args[0], class0);
            if argc == 2 && class1 != 0 {
                let second = self.func.new_block();
                self.branch_to(ok0, second, miss);
                self.cur = second;
                let ok1 = self.test_entry_class(args[1], class1);
                self.branch_to(ok1, body_block, miss);
            } else {
                self.branch_to(ok0, body_block, miss);
            }
            self.cur = body_block;
            let block = closure_block(body);
            let body_value = self.value_const(body);
            let result = self.call_body_led(body_value, block, args, argc, values, frame, lead)?;
            let parts = self.call_parts(result, values)?;
            let edge = self.func.edge(join, &parts);
            self.terminate(Terminator::Jump(edge));
            test = miss;
        }
        if let Some(site) = self.generic_site.as_mut() {
            site.hits = site_hits.unwrap_or(0);
        }
        self.cur = test;
        let mut operands = vec![callee];
        operands.extend_from_slice(args);
        let result = self.value_op(Op::CallGeneric(values), &operands, Type::Any, Some(frame));
        let parts = self.call_parts(result, values)?;
        let edge = self.func.edge(join, &parts);
        self.terminate(Terminator::Jump(edge));
        self.cur = join;
        Ok(params)
    }

    fn call_parts(&mut self, call: IrValue, values: ReturnValues) -> Result<Vec<IrValue>, String> {
        if self.inlined_parts.first() == Some(&call) {
            let mut parts = std::mem::take(&mut self.inlined_parts);
            parts.truncate(if values == ReturnValues::Take(1) {
                1
            } else {
                2
            });
            return Ok(parts);
        }
        match values {
            ReturnValues::Take(1) => Ok(vec![self.value_op(
                Op::ReturnedValue(0),
                &[call],
                Type::Any,
                None,
            )]),
            ReturnValues::TakeRest(1) => {
                let value = self.value_op(Op::ReturnedValue(0), &[call], Type::Any, None);
                let extra = self.value_op(Op::ReturnedCount(1), &[call], Type::Int32, None);
                Ok(vec![value, extra])
            }
            ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error => Ok(vec![call]),
            _ => Err("a chain of generic arms takes one value".to_string()),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn slot_call(
        &mut self,
        pc: usize,
        next: usize,
        callee: IrValue,
        block: Gc<'gc, CodeBlock<'gc>>,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        first_arg: u32,
        argc: u32,
        values: ReturnValues,
        site: super::ResultSite,
    ) -> Result<Option<Flow>, String> {
        let flags = generic.flags();
        if flags.custom_dfun() || flags.resolved_keys() || flags.has_eql() {
            return Ok(None);
        }
        // Slot reads return one value.
        let taking = !matches!(
            values,
            ReturnValues::Forward | ReturnValues::Ignore | ReturnValues::Error
        );
        if taking && !matches!(values, ReturnValues::Take(1) | ReturnValues::TakeRest(1)) {
            return Ok(None);
        }
        if let super::ResultSite::Taken {
            wants_list: true, ..
        } = site
        {
            return Ok(None);
        }

        let mut arms = Vec::new();
        {
            let epoch = generic.epoch();
            if epoch & 1 != 0 {
                return Ok(None);
            }
            let Some(accessors) = generic.slot_access_entries(epoch, argc == 2) else {
                return Ok(None);
            };
            if accessors.len() <= MAX_SLOT_TESTS {
                for (class_id, stamp, index) in accessors {
                    let Some(id) = crate::heap::object::ClassId::new(class_id) else {
                        return Ok(None);
                    };
                    let Some(class) = class_table(self.ctx).lookup(id) else {
                        return Ok(None);
                    };
                    let slot_count = class.slot_count();
                    if class.category() != ClassCategory::Scheme
                        || class.layout_stamp() != stamp
                        || index as usize >= slot_count
                    {
                        return Ok(None);
                    }
                    let Ok(len) = u32::try_from(slot_count) else {
                        return Ok(None);
                    };
                    arms.push((class, class_id, stamp, len, index));
                }
                if !arms.is_empty() && !self.depend_on_generic(generic, epoch) {
                    return Ok(None);
                }
            }
        }

        let frame = self.frame(pc, pc)?;
        let code: CodeRef = self.code_ref_value(SchemeValue::from(block));
        self.value_op(
            Op::CheckCode(code),
            &[callee],
            Type::Closure(Some(code)),
            Some(frame),
        );
        let generic_value = self.value_const(generic.into());
        let args = self.regs(first_arg..first_arg + argc)?;
        for &(class, ..) in &arms {
            self.depend_on_class(class);
        }

        let helper = |this: &mut Self, args: &[IrValue]| {
            if argc == 1 {
                this.value_op(
                    Op::CallHelper(Helper::GenericSlotGet.helper_ref()),
                    &[generic_value, args[0]],
                    Type::Any,
                    Some(frame),
                )
            } else {
                this.value_op(
                    Op::CallHelper(Helper::GenericSlotPut.helper_ref()),
                    &[generic_value, args[0], args[1]],
                    Type::Any,
                    Some(frame),
                )
            }
        };
        let result = if arms.is_empty() {
            helper(self, &args[..])
        } else {
            self.slot_access_chain(&args, &arms, |this| helper(this, &args[..]))
        };
        self.finish_taken_value(site, next, result, None)?;
        Ok(Some(Flow::Next))
    }

    pub(super) fn depend_on_class(&mut self, class: Gc<'gc, ClassDescriptor<'gc>>) {
        let value = SchemeValue::from(class);
        if self
            .func
            .class_deps
            .iter()
            .any(|dep| dep.class == value && dep.kind == ClassDepKind::Layout)
        {
            return;
        }
        self.func.class_deps.push(ClassDep {
            class: value,
            id: class.id().bits(),
            stamp: class.layout_stamp(),
            kind: ClassDepKind::Layout,
        });
    }

    fn depend_on_subtree(&mut self, class: Gc<'gc, ClassDescriptor<'gc>>, stamp: u32) -> bool {
        let value = SchemeValue::from(class);
        if let Some(dep) = self
            .func
            .class_deps
            .iter()
            .find(|dep| dep.kind == ClassDepKind::Subtree && dep.class == value)
        {
            return dep.stamp == stamp;
        }
        self.func.class_deps.push(ClassDep {
            class: value,
            id: class.id().bits(),
            stamp,
            kind: ClassDepKind::Subtree,
        });
        true
    }

    fn subtree_members(
        &self,
        root: Gc<'gc, ClassDescriptor<'gc>>,
    ) -> Option<Vec<(Gc<'gc, ClassDescriptor<'gc>>, u32)>> {
        let table = class_table(self.ctx);
        let mut members: Vec<(Gc<'gc, ClassDescriptor<'gc>>, u32)> = Vec::new();
        let mut pending = vec![root];
        while let Some(class) = pending.pop() {
            if members.iter().any(|(known, _)| known.id() == class.id()) {
                continue;
            }
            if members.len() >= MAX_CHAIN_TESTS {
                return None;
            }
            let stamp = class.subclass_stamp();
            members.push((class, stamp));
            for weak in class.direct_subclasses().iter() {
                let Some(sub) = weak.upgrade(self.ctx) else {
                    continue;
                };
                let current = table.lookup(sub.id())?;
                if current.as_ptr() != sub.as_ptr() {
                    return None;
                }
                pending.push(current);
            }
        }
        Some(members)
    }

    fn subclass_arms(
        &self,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        entries: &[(u32, u32, SchemeValue<'gc>)],
    ) -> Option<(
        Vec<(u32, u32, SchemeValue<'gc>)>,
        Vec<(Gc<'gc, ClassDescriptor<'gc>>, u32)>,
    )> {
        let flags = generic.flags();
        if flags.has_eql() || flags.resolved_keys() || flags.custom_dfun() || !flags.simple() {
            return None;
        }
        let methods = generic.methods();
        if methods.iter().any(|method| method.specializers().len() > 1) {
            return None;
        }
        let top = ClassId::new(builtin_class_ids::TOP)?;
        let mut specialized: Vec<ClassId> = methods
            .iter()
            .map(|method| method.specializers().first().copied().unwrap_or(top))
            .collect();
        specialized.push(top);
        let signature = |class: Gc<'gc, ClassDescriptor<'gc>>| -> Vec<ClassId> {
            class
                .cpl()
                .iter()
                .copied()
                .filter(|id| specialized.contains(id))
                .collect()
        };
        let table = class_table(self.ctx);
        let mut extended = entries.to_vec();
        let mut dependencies = Vec::new();
        for &(class0, class1, body) in entries {
            if class1 != 0 {
                continue;
            }
            let Some(root) = ClassId::new(class0).and_then(|id| table.lookup(id)) else {
                continue;
            };
            if root.flags().no_subclasses() {
                continue;
            }
            let Some(members) = self.subtree_members(root) else {
                continue;
            };
            if members.len() < 2 {
                continue;
            }
            let root_signature = signature(root);
            if members
                .iter()
                .any(|(member, _)| signature(*member) != root_signature)
            {
                continue;
            }
            let body_bits = body.bits();
            let mut additions = Vec::new();
            for (member, _) in members.iter().skip(1) {
                let id = member.id().bits();
                match extended.iter().find(|entry| entry.0 == id && entry.1 == 0) {
                    Some(entry) if entry.2.bits() != body_bits => return None,
                    Some(_) => {}
                    None => additions.push((id, 0, body)),
                }
            }
            extended.extend(additions);
            dependencies.extend(members);
        }
        (extended.len() > entries.len()).then_some((extended, dependencies))
    }

    fn subclass_extension(
        &self,
        generic: Gc<'gc, GenericDescriptor<'gc>>,
        argc: u32,
        entries: Vec<(u32, u32, SchemeValue<'gc>)>,
        taking: bool,
        chain_takes: bool,
    ) -> (
        Vec<(u32, u32, SchemeValue<'gc>)>,
        Vec<(Gc<'gc, ClassDescriptor<'gc>>, u32)>,
    ) {
        if argc != 1 {
            return (entries, Vec::new());
        }
        match self.subclass_arms(generic, &entries) {
            Some((extended, dependencies))
                if extended.len() <= MAX_CHAIN_TESTS
                    && !(extended.len() >= 2 && taking && !chain_takes) =>
            {
                (extended, dependencies)
            }
            _ => (entries, Vec::new()),
        }
    }

    /// The arms of a slot accessor call: a reader of `args[0]`, or a writer storing `args[1]`.
    fn slot_access_chain(
        &mut self,
        args: &[IrValue],
        arms: &[SlotArm<'gc>],
        fallback: impl FnOnce(&mut Self) -> IrValue,
    ) -> IrValue {
        let obj = args[0];
        let join = self.func.new_block();
        let joined = self.func.append_param(join, Type::Any);
        let mut test = self.cur;
        for &(_, class_id, stamp, len, index) in arms {
            let class_ok = self.func.new_block();
            let miss = self.func.new_block();
            self.cur = test;
            let is_class = self.value_op(
                Op::TestClass(ClassRef::from_class_id(class_id)),
                &[obj],
                Type::Bool,
                None,
            );
            self.branch_to(is_class, class_ok, miss);

            self.cur = class_ok;
            let storage = self.value_op(
                Op::Load {
                    field: 1,
                    region: MemoryRegion::Heap,
                },
                &[obj],
                Type::Any,
                None,
            );
            let word = self.value_op(
                Op::Load {
                    field: 0,
                    region: MemoryRegion::Heap,
                },
                &[storage],
                Type::Int64,
                None,
            );
            let layout = ((u64::from(len)) << 32) | u64::from(stamp);
            let expected = self.value_op(
                Op::Const(Constant::Int64(layout as i64)),
                &[],
                Type::Int64,
                None,
            );
            let same_layout = self.value_op(Op::EqBits, &[word, expected], Type::Bool, None);
            let read = self.func.new_block();
            self.branch_to(same_layout, read, miss);

            self.cur = read;
            if let &[_, value] = args {
                self.write_barrier(storage, value);
                self.effect_op(
                    Op::Store {
                        field: 1 + index,
                        region: MemoryRegion::Heap,
                    },
                    &[storage, value],
                    None,
                );
                let edge = self.func.edge(join, &[value]);
                self.terminate(Terminator::Jump(edge));
                test = miss;
                continue;
            }
            let slot = self.value_op(
                Op::Load {
                    field: 1 + index,
                    region: MemoryRegion::Heap,
                },
                &[storage],
                Type::Any,
                None,
            );
            let empty = self.bits(SchemeValue::empty().bits());
            let unbound = self.value_op(Op::EqBits, &[slot, empty], Type::Bool, None);
            let found = self.func.new_block();
            self.branch_to(unbound, miss, found);

            self.cur = found;
            let edge = self.func.edge(join, &[slot]);
            self.terminate(Terminator::Jump(edge));
            test = miss;
        }
        self.cur = test;
        let result = fallback(self);
        let edge = self.func.edge(join, &[result]);
        self.terminate(Terminator::Jump(edge));
        self.cur = join;
        joined
    }

    fn finish_parts(
        &mut self,
        site: super::ResultSite,
        next: usize,
        parts: &[IrValue],
    ) -> Result<(), String> {
        self.finish_taken_value(site, next, parts[0], parts.get(1).copied())
    }

    pub(super) fn finish_taken_value(
        &mut self,
        site: super::ResultSite,
        next: usize,
        value: IrValue,
        extra: Option<IrValue>,
    ) -> Result<(), String> {
        let super::ResultSite::Taken {
            first_value,
            mv_pc,
            base,
            values,
            wants_list,
        } = site
        else {
            return self.finish_result(site, next, value);
        };
        let (count, rest) = match values {
            ReturnValues::Take(count) => (count, false),
            ReturnValues::TakeRest(count) => (count, true),
            _ => return Err("a taken value has no value count".to_string()),
        };
        if count != 1 || wants_list {
            return Err("a taken value is one value without a list".to_string());
        }
        self.set_taken(first_value, value)?;
        if rest {
            let extra = match extra {
                Some(extra) => extra,
                None => self.value_op(Op::Const(Constant::Int32(0)), &[], Type::Int32, None),
            };
            self.mv_rest = Some((extra, None));
        }
        self.pending_return = Some(next);
        self.pending_mv = Some(super::PendingMv {
            mv_pc,
            base,
            result: value,
            continues: true,
        });
        self.mv_taken = Some((mv_pc, count));
        Ok(())
    }
}

fn closure_block<'gc>(value: SchemeValue<'gc>) -> Option<Gc<'gc, CodeBlock<'gc>>> {
    value
        .is::<Closure>()
        .then(|| Closure::code_block(value.downcast::<Closure>()))
}
