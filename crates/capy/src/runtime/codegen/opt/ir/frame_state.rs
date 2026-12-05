//! Frame states: the bytecode frames a deopt or a call rebuilds.

use cranelift_entity::entity_impl;

use super::func::{Func, Value};
use super::inst::RematKind;
use super::types::CodeRef;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FrameState(u32);
entity_impl!(FrameState, "frame");

/// A bytecode frame at a deopt point or call site. An inlined frame's `parent`
/// is its caller's frame at the call site; the outermost frame has none.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FrameStateData {
    pub code: CodeRef,
    pub pc: u32,
    pub closure: Value,
    /// Live bytecode registers and the values that hold them, in register
    /// order. Dead registers are left out.
    pub registers: Vec<(u32, Value)>,
    pub parent: Option<FrameState>,
    /// For a frame with a `parent`: the base register of the call in the
    /// parent's frame, so this frame starts at the parent's `fp + 8 * base`.
    pub call_base: Option<u32>,
    /// Set when the frame resumes at a multiple-value return point (a
    /// `return_point_values*` entry): the rebuilt frame resumes there with
    /// the callee's frame pushed again.
    pub returned: Option<ReturnedValues>,
    /// The rest layout of the frame's variadic procedure, which names the
    /// pseudo registers in `registers`: they rebuild the rest area.
    pub rest: Option<super::func::RestInfo>,
    /// For a frame of an inlined body: the call site in its caller.
    pub inline_site: Option<CallSite>,
    /// Objects escape analysis removed, with their field values at this point,
    /// rebuilt on deopt. A chain's innermost state lists every object it names.
    pub virtuals: Vec<VirtualObject>,
    /// Stores `passes::sink` moved past this point, in program order. A deopt
    /// makes them before it rebuilds the frames. Only a chain's innermost state
    /// has them.
    pub stores: Vec<PendingStore>,
}

/// Word `word` of `obj` holds `value` here, though the optimized code has not
/// written it yet. `value` is tagged.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct PendingStore {
    pub obj: Value,
    pub word: u32,
    pub value: Value,
}

/// F1: a named alias is in the chain's `virtuals` or defined by a dominating
/// instruction (only [`Op::Remat`](super::inst::Op::Remat) may lack a value). F2: `fields` are the
/// contents here. F3: one object has one alias, keeping `eq?`. F4: `fields` are uses.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct VirtualObject {
    pub alias: Value,
    pub kind: RematKind,
    /// `kind.field_count()` values: the fields in the order `RematKind`
    /// documents. A field may itself be the alias of another entry.
    pub fields: Vec<Value>,
}

impl FrameStateData {
    /// Applies `f` to every value the state reads: closure, registers, and
    /// the aliases and fields of its virtual objects.
    pub fn map_values(&mut self, mut f: impl FnMut(Value) -> Value) {
        self.closure = f(self.closure);
        for (_, value) in self.registers.iter_mut() {
            *value = f(*value);
        }
        for object in self.virtuals.iter_mut() {
            object.alias = f(object.alias);
            for field in object.fields.iter_mut() {
                *field = f(*field);
            }
        }
        for store in self.stores.iter_mut() {
            store.obj = f(store.obj);
            store.value = f(store.value);
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CallSite {
    /// The bytecode pc of the call instruction in the caller's frame.
    pub call_pc: u32,
    /// The caller's code block, as a [`CodeRef`] in the function that owns
    /// the frame.
    pub caller: CodeRef,
}

/// How a deopt into a multiple-value entry hands over the callee's values.
/// Baseline pops the callee frame, checks the count in `AC`, reads `r[base + 2..]`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ReturnedValues {
    /// The callee frame's base register in the caller's frame.
    pub base: u32,
    /// The pc of the call's return point (`return-point` or `return-point-forward`):
    /// the rebuilt callee frame returns there, and stack walks decode it.
    pub point: u32,
    /// The value count: `Some` if known at build time (named by the frame's
    /// registers), `None` if it is in `AC` and the values sit in the callee frame.
    pub count: Option<u32>,
}

impl Func<'_> {
    /// Every value `frame` and its parents read, innermost first: the placed values
    /// and the virtual objects' fields. An alias is listed only if named.
    pub fn frame_values(&self, frame: FrameState) -> Vec<Value> {
        let mut values = self.frame_placed_values(frame);
        let mut cur = Some(frame);
        while let Some(fs) = cur {
            let data = &self.frames[fs];
            for object in &data.virtuals {
                values.extend(object.fields.iter().copied());
            }
            cur = data.parent;
        }
        values
    }

    /// The values written into the rebuilt frames, innermost first, closure before
    /// registers, then each pending store's object and value. This is the order
    /// of `deopt_dests`.
    pub fn frame_placed_values(&self, frame: FrameState) -> Vec<Value> {
        let mut values = Vec::new();
        let mut cur = Some(frame);
        while let Some(fs) = cur {
            let data = &self.frames[fs];
            values.push(data.closure);
            values.extend(data.registers.iter().map(|&(_, v)| v));
            cur = data.parent;
        }
        for store in &self.frames[frame].stores {
            values.extend([store.obj, store.value]);
        }
        values
    }

    pub fn virtual_of(&self, frame: FrameState, alias: Value) -> Option<&VirtualObject> {
        let mut cur = Some(frame);
        while let Some(fs) = cur {
            let data = &self.frames[fs];
            if let Some(object) = data.virtuals.iter().find(|o| o.alias == alias) {
                return Some(object);
            }
            cur = data.parent;
        }
        None
    }
}
