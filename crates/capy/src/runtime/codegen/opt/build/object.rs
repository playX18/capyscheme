//! Instance slots (`get_slot`/`put_slot`) in the builder.

use crate::bytecode::def::{OpGetSlot, OpGetSlotMetadata, OpPutSlot, OpPutSlotMetadata};
use crate::heap::Gc;
use crate::heap::object::ClassId;
use crate::runtime::codegen::opt::ir::frame_state::FrameState;
use crate::runtime::codegen::opt::ir::func::{ClassDep, ClassDepKind, Value as IrValue};
use crate::runtime::codegen::opt::ir::inst::{Constant, MemoryRegion, Op, Terminator};
use crate::runtime::codegen::opt::ir::types::{ClassRef, Type};
use crate::runtime::interp::profile::{SLOT_KIND_ACCESS, SLOT_KIND_PROTOCOL, SlotSite};
use crate::runtime::objectmodel::Value as SchemeValue;
use crate::runtime::objectmodel::class::{
    ClassCategory, ClassDescriptor, OP_REF, OP_SET, class_table, ic,
};

use super::{Builder, Flow};

/// The layout an inline entry describes, fixed into the code.
#[derive(Clone, Copy)]
struct BakedSlot {
    class_id: u32,
    /// `(slot count << 32) | layout stamp`: the first word of the storage of
    /// an instance with this layout.
    layout: u64,
    index: u32,
}

/// Whether a site speculates on its inline entry: filled, one class only. A
/// polymorphic site keeps the helper, which searches the extra entries.
fn warm(cache: &SlotSite) -> bool {
    cache
        .mono()
        .is_some_and(|entry| entry.kind == SLOT_KIND_ACCESS)
        && cache.poly().is_none()
}

impl<'s, 'gc> Builder<'s, 'gc> {
    /// Deopts unless `obj` is a migrated instance of the current `class`.
    pub(super) fn check_current_instance(
        &mut self,
        obj: IrValue,
        class: Gc<'gc, ClassDescriptor<'gc>>,
        frame: FrameState,
    ) -> Option<IrValue> {
        let len = u32::try_from(class.slot_count()).ok()?;
        let baked = BakedSlot {
            class_id: class.id().bits(),
            layout: (u64::from(len) << 32) | u64::from(class.layout_stamp()),
            index: 0,
        };
        let checked = self.check_class(obj, ClassRef::from_class_id(baked.class_id), frame);
        self.baked_storage(checked, baked, frame);
        Some(checked)
    }

    /// The storage of `obj`, which must be a current instance of `class`.
    pub(super) fn instance_storage(
        &mut self,
        class: Gc<'gc, ClassDescriptor<'gc>>,
        obj: IrValue,
        frame: FrameState,
    ) -> Result<IrValue, String> {
        let obj = self
            .check_current_instance(obj, class, frame)
            .ok_or("a slot protocol class has too many slots")?;
        self.depend_on_class(class);
        Ok(self.value_op(
            Op::Load {
                field: 1,
                region: MemoryRegion::Heap,
            },
            &[obj],
            Type::Any,
            None,
        ))
    }

    /// Slot `index` of `obj`, a current instance of `class`. An unbound slot deopts.
    pub(super) fn instance_slot_value(
        &mut self,
        class: Gc<'gc, ClassDescriptor<'gc>>,
        index: u32,
        obj: IrValue,
        frame: FrameState,
    ) -> Result<IrValue, String> {
        let storage = self.instance_storage(class, obj, frame)?;
        let value = self.value_op(
            Op::Load {
                field: 1 + index,
                region: MemoryRegion::Heap,
            },
            &[storage],
            Type::Any,
            None,
        );
        let empty = self.bits(SchemeValue::empty().bits());
        let unbound = self.value_op(Op::EqBits, &[value, empty], Type::Bool, None);
        let (cont, fail) = (self.func.new_block(), self.func.new_block());
        self.branch_to(unbound, fail, cont);
        self.cur = fail;
        self.terminate(Terminator::Deopt {
            frame,
            unreached: false,
        });
        self.cur = cont;
        Ok(value)
    }

    /// A warm site's inline entry as constants, with dependencies on the class
    /// descriptor and its stock slot protocol, so code checks only class and layout
    /// word (plain IR for GVN/LICM). `None` if the entry no longer matches.
    fn baked_slot(&mut self, cache: &SlotSite, op: usize) -> Option<BakedSlot> {
        let entry = cache.mono()?;
        let class = class_table(self.ctx).lookup(ClassId::new(entry.class_id)?)?;
        let slots = class.slot_count();
        if class.category() != ClassCategory::Scheme
            || class.layout_stamp() != entry.stamp
            || entry.index as usize >= slots
            || !ic::protocol_is_plain(self.ctx, class, op)
        {
            return None;
        }
        let len = u32::try_from(slots).ok()?;
        let value = SchemeValue::from(class);
        for kind in [ClassDepKind::Layout, ClassDepKind::Protocol(op)] {
            if !self
                .func
                .class_deps
                .iter()
                .any(|dep| dep.class == value && dep.kind == kind)
            {
                self.func.class_deps.push(ClassDep {
                    class: value,
                    id: entry.class_id,
                    stamp: entry.stamp,
                    kind,
                });
            }
        }
        Some(BakedSlot {
            class_id: entry.class_id,
            layout: (u64::from(len) << 32) | u64::from(entry.stamp),
            index: entry.index,
        })
    }

    /// The storage of `obj`, deopting unless class and storage layout match. An
    /// obsolete instance of a redefined class keeps its class id and old storage,
    /// so the layout check is needed.
    fn baked_storage(&mut self, obj: IrValue, baked: BakedSlot, frame: FrameState) -> IrValue {
        let obj = self.check_class(obj, ClassRef::from_class_id(baked.class_id), frame);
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
        let expected = self.value_op(
            Op::Const(Constant::Int64(baked.layout as i64)),
            &[],
            Type::Int64,
            None,
        );
        let same = self.value_op(Op::EqBits, &[word, expected], Type::Bool, None);
        self.guard_true(same, frame);
        storage
    }

    pub(super) fn get_slot_warm(&self, op: &OpGetSlot) -> bool {
        // SAFETY: the metadata area holds this opcode's entries
        unsafe {
            let meta: *const OpGetSlotMetadata =
                OpGetSlot::metadata_ptr(self.buffer.metadata(), op.metadata_id);
            warm(&(*meta).cache)
        }
    }

    /// The class a `get_slot` site saw enter a custom slot protocol, if only that.
    pub(super) fn get_slot_protocol_class(&self, op: &OpGetSlot) -> Option<u32> {
        // SAFETY: as in `get_slot_warm`.
        let cache = unsafe {
            let meta: *const OpGetSlotMetadata =
                OpGetSlot::metadata_ptr(self.buffer.metadata(), op.metadata_id);
            &(*meta).cache
        };
        let entry = cache
            .mono()
            .filter(|entry| entry.kind == SLOT_KIND_PROTOCOL)?;
        cache.poly().is_none().then_some(entry.index)
    }

    pub(super) fn put_slot_warm(&self, op: &OpPutSlot) -> bool {
        // SAFETY: as in `get_slot_warm`.
        unsafe {
            let meta: *const OpPutSlotMetadata =
                OpPutSlot::metadata_ptr(self.buffer.metadata(), op.metadata_id);
            warm(&(*meta).cache)
        }
    }

    pub(super) fn lower_get_slot(&mut self, pc: usize, op: &OpGetSlot) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let obj = self.reg(op.obj.0)?;
        // SAFETY: as in `get_slot_warm`. The address is in the non-moving buffer.
        let meta = unsafe { OpGetSlot::metadata_ptr(self.buffer.metadata(), op.metadata_id) };
        // SAFETY: as above.
        if let Some(baked) = self.baked_slot(unsafe { &(*meta).cache }, OP_REF) {
            let storage = self.baked_storage(obj, baked, frame);
            let value = self.value_op(
                Op::Load {
                    field: 1 + baked.index,
                    region: MemoryRegion::Heap,
                },
                &[storage],
                Type::Any,
                None,
            );
            // An unbound slot runs `slot-unbound` in baseline.
            let empty = self.bits(SchemeValue::empty().bits());
            let unbound = self.value_op(Op::EqBits, &[value, empty], Type::Bool, None);
            let (cont, fail) = (self.func.new_block(), self.func.new_block());
            self.branch_to(unbound, fail, cont);
            self.cur = fail;
            self.terminate(Terminator::Deopt {
                frame,
                unreached: false,
            });
            self.cur = cont;
            self.set(op.dst.0, value)?;
            return Ok(Flow::Next);
        }
        let meta = meta as u64;
        let value = self.value_op(Op::SlotGet { meta }, &[obj], Type::Any, Some(frame));
        self.set(op.dst.0, value)?;
        Ok(Flow::Next)
    }

    /// A site whose class has a custom protocol takes its slow path, sent to the protocol method.
    pub(super) fn lower_get_slot_protocol(
        &mut self,
        pc: usize,
        op: &OpGetSlot,
    ) -> Result<Flow, String> {
        let class = self
            .get_slot_protocol_class(op)
            .ok_or("the site has no protocol class")?;
        let stub = pc
            .checked_add_signed(op.slow as isize)
            .ok_or("a slow path before the code")?;
        self.protocol_stubs.push((stub, class));
        let edge = self.edge_to(stub)?;
        self.terminate(Terminator::Jump(edge));
        Ok(Flow::Terminated)
    }

    pub(super) fn lower_put_slot(&mut self, pc: usize, op: &OpPutSlot) -> Result<Flow, String> {
        let frame = self.frame(pc, pc)?;
        let obj = self.reg(op.obj.0)?;
        let src = self.reg(op.src.0)?;
        // SAFETY: as in `lower_get_slot`.
        let meta = unsafe { OpPutSlot::metadata_ptr(self.buffer.metadata(), op.metadata_id) };
        // SAFETY: as above.
        if let Some(baked) = self.baked_slot(unsafe { &(*meta).cache }, OP_SET) {
            let storage = self.baked_storage(obj, baked, frame);
            self.write_barrier(storage, src);
            self.effect_op(
                Op::Store {
                    field: 1 + baked.index,
                    region: MemoryRegion::Heap,
                },
                &[storage, src],
                None,
            );
            return Ok(Flow::Next);
        }
        let meta = meta as u64;
        self.effect_op(Op::SlotPut { meta }, &[obj, src], Some(frame));
        Ok(Flow::Next)
    }
}
