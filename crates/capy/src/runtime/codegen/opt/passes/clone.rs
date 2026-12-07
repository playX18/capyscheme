//! Copying terminators and frame states into a cloned region.

use crate::runtime::codegen::opt::HashMap;

use cranelift_entity::EntityList;

use crate::runtime::codegen::opt::ir::frame_state::{FrameState, FrameStateData, VirtualObject};
use crate::runtime::codegen::opt::ir::func::{Block, Func, Value};
use crate::runtime::codegen::opt::ir::inst::{Edge, Terminator};

/// Clones frame states through a value map, sharing one clone per original, so
/// one cloner serves one map.
#[derive(Default)]
pub(super) struct FrameCloner {
    memo: HashMap<FrameState, FrameState>,
}

impl FrameCloner {
    pub(super) fn clone_frame(
        &mut self,
        func: &mut Func,
        value: &impl Fn(Value) -> Value,
        frame: FrameState,
    ) -> FrameState {
        if let Some(&cloned) = self.memo.get(&frame) {
            return cloned;
        }
        let data = func.frames[frame].clone();
        let closure = value(data.closure);
        let registers: Vec<(u32, Value)> = data
            .registers
            .iter()
            .map(|&(reg, old)| (reg, value(old)))
            .collect();
        let virtuals = data
            .virtuals
            .iter()
            .map(|object| VirtualObject {
                alias: value(object.alias),
                kind: object.kind,
                fields: object.fields.iter().map(|&f| value(f)).collect(),
            })
            .collect();
        let parent = data
            .parent
            .map(|parent| self.clone_frame(func, value, parent));
        let cloned = func.push_frame(FrameStateData {
            stores: Vec::new(),
            code: data.code,
            pc: data.pc,
            closure,
            registers,
            parent,
            call_base: data.call_base,
            returned: data.returned,
            rest: data.rest,
            inline_site: data.inline_site,
            virtuals,
        });
        self.memo.insert(frame, cloned);
        cloned
    }

    /// Rewrites a copied terminator: values through `value`, edge targets
    /// through `target`, and its frame state to a clone.
    pub(super) fn remap_term(
        &mut self,
        func: &mut Func,
        term: &mut Terminator,
        value: &impl Fn(Value) -> Value,
        target: &impl Fn(Block) -> Block,
    ) {
        let edge = |func: &mut Func, edge: &mut Edge| {
            let args: Vec<Value> = func.edge_args(edge).iter().map(|&v| value(v)).collect();
            *edge = func.edge(target(edge.block), &args);
        };
        match term {
            Terminator::Jump(e) => edge(func, e),
            Terminator::Branch {
                cond,
                then,
                otherwise,
            } => {
                *cond = value(*cond);
                edge(func, then);
                edge(func, otherwise);
            }
            Terminator::Switch {
                value: scrutinee,
                cases,
                default,
                ..
            } => {
                *scrutinee = value(*scrutinee);
                for (_, e) in cases.iter_mut() {
                    edge(func, e);
                }
                edge(func, default);
            }
            Terminator::Return(result) => *result = value(*result),
            Terminator::ReturnMany { values, .. } => {
                for result in values.iter_mut() {
                    *result = value(*result);
                }
            }
            Terminator::TailCall {
                callee,
                args,
                frame,
                ..
            } => {
                *callee = value(*callee);
                let mapped: Vec<Value> = args
                    .as_slice(&func.pool)
                    .iter()
                    .map(|&v| value(v))
                    .collect();
                *args = EntityList::from_slice(&mapped, &mut func.pool);
                *frame = self.clone_frame(func, value, *frame);
            }
            Terminator::Deopt { frame, .. } => *frame = self.clone_frame(func, value, *frame),
            Terminator::Unreachable => {}
        }
    }
}
