use super::combination::MethodCombination;
use super::descriptor::ClassDescriptor;
use super::flags::ClassCategory;
use super::generic::{GenericDescriptor, MethodDescriptor, NextMethodDescriptor};
use super::hooks::PrimitiveLayoutHooks;
use super::slot::{SlotAccessorDefinition, SlotDefinitionDescriptor};
use super::specializer::EqlSpecializer;
use crate::heap::object::{AllocationHooksOf, ClassId, builtin_class_ids};

pub const CLASS_TABLE_PAGE_BITS: u32 = 8;
pub const CLASS_TABLE_PAGE_SIZE: usize = 1 << CLASS_TABLE_PAGE_BITS;
pub const CLASS_TABLE_SLOT_MASK: u32 = (CLASS_TABLE_PAGE_SIZE as u32) - 1;

#[derive(Clone, Copy)]
pub struct BuiltinClassSpec {
    id: ClassId,
    name: &'static str,
    category: ClassCategory,
}

impl BuiltinClassSpec {
    pub fn id(self) -> ClassId {
        self.id
    }

    pub fn name(self) -> &'static str {
        self.name
    }

    pub fn category(self) -> ClassCategory {
        self.category
    }

    pub(crate) fn descriptor<'gc>(
        self,
        ctx: crate::runtime::MutationContext<'gc>,
    ) -> ClassDescriptor<'gc> {
        let (direct_supers, direct_supers_len) = builtin_direct_supers(self.id);
        let (cpl, cpl_len) = builtin_cpl(self.id);
        ClassDescriptor::with_primitive_layout_hooks(
            ctx,
            self.id,
            self.name,
            self.category,
            builtin_primitive_layout_hooks(self.id),
            &direct_supers[..direct_supers_len],
            &cpl[..cpl_len],
        )
    }
}

pub fn builtin_class_specs() -> &'static [BuiltinClassSpec] {
    BUILTIN_CLASS_SPECS
}

pub(crate) const fn builtin_id(raw: u32) -> ClassId {
    match ClassId::new(raw) {
        Some(id) => id,
        None => panic!("invalid built-in class id"),
    }
}

/// Raw id of the direct superclass of a builtin class, or `NO_SUPER` for `<top>`.
const NO_SUPER: u32 = 0;

/// Single direct superclass of each builtin class. Classes not listed here
/// derive from `<object>`. Const so the CPL capacity can be checked at compile
/// time.
const fn builtin_direct_super_raw(id: u32) -> u32 {
    use builtin_class_ids as ids;
    match id {
        ids::TOP => NO_SUPER,
        ids::BOTTOM => ids::TOP,
        ids::OBJECT => ids::TOP,
        ids::TYPE => ids::OBJECT,
        ids::CLASS => ids::SPECIALIZER,
        ids::NUMBER => ids::OBJECT,
        ids::FIXNUM | ids::FLONUM | ids::BIGINT | ids::RATIONAL | ids::COMPLEX => ids::NUMBER,
        ids::METAOBJECT => ids::OBJECT,
        ids::SPECIALIZER => ids::METAOBJECT,
        ids::EQL_SPECIALIZER => ids::SPECIALIZER,
        ids::FUNCALLABLE_CLASS => ids::CLASS,
        ids::METHOD_COMBINATION | ids::FORWARD_REFERENCED_CLASS => ids::METAOBJECT,
        ids::GENERIC | ids::METHOD | ids::SLOT_DEFINITION => ids::METAOBJECT,
        ids::READER_METHOD | ids::WRITER_METHOD => ids::METHOD,
        ids::DIRECT_SLOT_DEFINITION | ids::EFFECTIVE_SLOT_DEFINITION => ids::SLOT_DEFINITION,
        _ => ids::OBJECT,
    }
}

/// Number of entries in the class precedence list of a builtin class with raw
/// id `raw`, including the class itself.
const fn builtin_cpl_len(mut raw: u32) -> usize {
    let mut len = 0;
    while raw != NO_SUPER {
        len += 1;
        raw = builtin_direct_super_raw(raw);
    }
    len
}

/// Capacity of the fixed-size CPL array returned by [`builtin_cpl`].
const BUILTIN_CPL_CAPACITY: usize = 8;

// The deepest builtin chain (e.g. `<standard-effective-slot-definition>` ->
// `<slot-definition>` -> `<metaobject>` -> `<object>` -> `<top>`) must fit.
const _: () = {
    let mut index = 0;
    while index < BUILTIN_CLASS_SPECS.len() {
        assert!(builtin_cpl_len(BUILTIN_CLASS_SPECS[index].id.bits()) <= BUILTIN_CPL_CAPACITY);
        index += 1;
    }
};

fn builtin_direct_supers(id: ClassId) -> ([ClassId; 1], usize) {
    let raw_super = builtin_direct_super_raw(id.bits());
    if raw_super == NO_SUPER {
        return ([id; 1], 0);
    }
    ([builtin_id(raw_super); 1], 1)
}

fn builtin_cpl(id: ClassId) -> ([ClassId; BUILTIN_CPL_CAPACITY], usize) {
    let mut cpl = [id; BUILTIN_CPL_CAPACITY];
    let mut cpl_len = 0;
    let mut next = Some(id);
    while let Some(class_id) = next {
        cpl[cpl_len] = class_id;
        cpl_len += 1;
        let (direct_supers, direct_supers_len) = builtin_direct_supers(class_id);
        next = if direct_supers_len == 0 {
            None
        } else {
            Some(direct_supers[0])
        }
    }
    (cpl, cpl_len)
}

pub fn builtin_primitive_layout_hooks(id: ClassId) -> Option<PrimitiveLayoutHooks> {
    if let Some(hooks) = EXTERNAL_LAYOUT_HOOKS
        .get()
        .and_then(|table| table.get(id.bits() as usize).copied().flatten())
    {
        return Some(hooks);
    }
    let hooks = match id.bits() {
        builtin_class_ids::PAIR => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Pair<'static>>::HOOKS
        }
        builtin_class_ids::CLOSURE => crate::runtime::objectmodel::CLOSURE_HOOKS,
        builtin_class_ids::ENV_RECORD => crate::runtime::objectmodel::ENV_RECORD_HOOKS,
        builtin_class_ids::VECTOR => crate::runtime::objectmodel::Vector::<'static>::HOOKS,
        builtin_class_ids::TUPLE => crate::runtime::objectmodel::Tuple::<'static>::HOOKS,
        builtin_class_ids::BIGINT => crate::runtime::objectmodel::BigInt::<'static>::HOOKS,
        builtin_class_ids::RATIONAL => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Rational<'static>>::HOOKS
        }
        builtin_class_ids::COMPLEX => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Complex<'static>>::HOOKS
        }
        builtin_class_ids::SYMBOL => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Symbol<'static>>::HOOKS
        }
        builtin_class_ids::KEYWORD => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Keyword<'static>>::HOOKS
        }
        builtin_class_ids::STRING => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Str<'static>>::HOOKS
        }
        builtin_class_ids::STRINGBUF_WIDE | builtin_class_ids::STRINGBUF_NARROW => {
            crate::runtime::objectmodel::string::Stringbuf::HOOKS
        }
        builtin_class_ids::MUTABLE_BYTEVECTOR | builtin_class_ids::IMMUTABLE_BYTEVECTOR => {
            crate::runtime::objectmodel::ByteVector::HOOKS
        }
        builtin_class_ids::MAPPED_BYTEVECTOR => {
            crate::runtime::objectmodel::ByteVector::MAPPING_HOOKS
        }
        builtin_class_ids::HASHTABLE | builtin_class_ids::IMMUTABLE_HASHTABLE => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::HashTable<'static>>::HOOKS
        }
        builtin_class_ids::WEAK_SET => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::WeakSet<'static>>::HOOKS
        }
        builtin_class_ids::WEAK_TABLE => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::WeakTable<'static>>::HOOKS
        }
        builtin_class_ids::WEAK_MAPPING => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::WeakMapping<'static>>::HOOKS
        }
        builtin_class_ids::EPHEMERON => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Ephemeron<'static>>::HOOKS
        }
        builtin_class_ids::BOX => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::Boxed<'static>>::HOOKS
        }
        builtin_class_ids::NATIVE_PROCEDURE | builtin_class_ids::NATIVE_CONTINUATION => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::NativeProc>::HOOKS
        }
        builtin_class_ids::CODE_BLOCK => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::CodeBlock<'static>>::HOOKS
        }
        builtin_class_ids::CODE_BUFFER => crate::runtime::objectmodel::CodeBuffer::<'static>::HOOKS,
        builtin_class_ids::CODE_IMAGE => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::CodeImage<'static>>::HOOKS
        }
        builtin_class_ids::SOCKET => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::port::Socket>::HOOKS
        }
        // The funcallable and forward-reference metaclasses are class objects
        // too: their headers name them, so the collector needs the class hooks.
        builtin_class_ids::CLASS
        | builtin_class_ids::FUNCALLABLE_CLASS
        | builtin_class_ids::FORWARD_REFERENCED_CLASS => {
            AllocationHooksOf::<'static, ClassDescriptor<'static>>::HOOKS
        }
        builtin_class_ids::GENERIC => {
            AllocationHooksOf::<'static, GenericDescriptor<'static>>::HOOKS
        }
        builtin_class_ids::METHOD => AllocationHooksOf::<'static, MethodDescriptor<'static>>::HOOKS,
        builtin_class_ids::NEXT_METHOD => {
            AllocationHooksOf::<'static, NextMethodDescriptor<'static>>::HOOKS
        }
        builtin_class_ids::EQL_SPECIALIZER => {
            AllocationHooksOf::<'static, EqlSpecializer<'static>>::HOOKS
        }
        builtin_class_ids::METHOD_COMBINATION => {
            AllocationHooksOf::<'static, MethodCombination<'static>>::HOOKS
        }

        builtin_class_ids::SLOT_DEFINITION
        | builtin_class_ids::DIRECT_SLOT_DEFINITION
        | builtin_class_ids::EFFECTIVE_SLOT_DEFINITION => {
            AllocationHooksOf::<'static, SlotDefinitionDescriptor<'static>>::HOOKS
        }
        builtin_class_ids::SLOT_ACCESSOR => {
            AllocationHooksOf::<'static, SlotAccessorDefinition<'static>>::HOOKS
        }
        builtin_class_ids::PERSISTENT_MAP => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::PersistentMap<'static>>::HOOKS
        }
        builtin_class_ids::PERSISTENT_SET => {
            AllocationHooksOf::<'static, crate::runtime::objectmodel::PersistentSet<'static>>::HOOKS
        }
        builtin_class_ids::HAMT_NODE => crate::runtime::objectmodel::hamt::HamtNode::HOOKS,
        _ => return None,
    };
    Some(PrimitiveLayoutHooks::from_allocation_hooks(hooks))
}

/// Builtin classes whose heap-object types live outside the object model
/// register their layout hooks here at startup. Kept as data so this module
/// does not depend on the engines or the primitives.
///
/// Indexed by raw class id, because the collector looks hooks up several times
/// for every object it visits.
static EXTERNAL_LAYOUT_HOOKS: std::sync::OnceLock<Vec<Option<PrimitiveLayoutHooks>>> =
    std::sync::OnceLock::new();

/// Install the layout hooks of every builtin class defined outside the object
/// model. Called once from [`crate::runtime::registry`] before the class table
/// is built; later lookups are lock-free.
pub fn set_layout_hooks(hooks: Vec<(ClassId, PrimitiveLayoutHooks)>) {
    let len = hooks.iter().map(|(id, _)| id.bits() as usize + 1).max();
    let mut table = vec![None; len.unwrap_or(0)];
    for (id, hooks) in hooks {
        // The first registration of an id wins.
        table[id.bits() as usize].get_or_insert(hooks);
    }
    let _ = EXTERNAL_LAYOUT_HOOKS.set(table);
}

macro_rules! builtin_specs {
    ($($name:literal => $id:expr, $category:ident;)*) => {
        const BUILTIN_CLASS_SPECS: &[BuiltinClassSpec] = &[
            $(
                BuiltinClassSpec {
                    id: builtin_id($id),
                    name: $name,
                    category: ClassCategory::$category,
                },
            )*
        ];
    };
}

builtin_specs! {
    "pair" => builtin_class_ids::PAIR, Builtin;
    "variable" => builtin_class_ids::VARIABLE, Builtin;
    "closure" => builtin_class_ids::CLOSURE, Builtin;
    "env-record" => builtin_class_ids::ENV_RECORD, Builtin;
    "vector" => builtin_class_ids::VECTOR, Builtin;
    "tuple" => builtin_class_ids::TUPLE, Builtin;
    "top" => builtin_class_ids::TOP, Abstract;
    "bottom" => builtin_class_ids::BOTTOM, Abstract;
    "type" => builtin_class_ids::TYPE, Abstract;
    "class" => builtin_class_ids::CLASS, Builtin;
    "object" => builtin_class_ids::OBJECT, Abstract;
    "bool" => builtin_class_ids::BOOL, Immediate;
    "char" => builtin_class_ids::CHAR, Immediate;
    "null" => builtin_class_ids::NULL, Immediate;
    "eof" => builtin_class_ids::EOF, Immediate;
    "void" => builtin_class_ids::VOID, Immediate;
    "unspecified" => builtin_class_ids::UNSPECIFIED, Immediate;
    "undefined" => builtin_class_ids::UNDEFINED, Immediate;
    "fixnum" => builtin_class_ids::FIXNUM, Immediate;
    "flonum" => builtin_class_ids::FLONUM, Immediate;
    "bigint" => builtin_class_ids::BIGINT, Builtin;
    "rational" => builtin_class_ids::RATIONAL, Builtin;
    "complex" => builtin_class_ids::COMPLEX, Builtin;
    "number" => builtin_class_ids::NUMBER, Abstract;
    "symbol" => builtin_class_ids::SYMBOL, Builtin;
    "keyword" => builtin_class_ids::KEYWORD, Builtin;
    "string" => builtin_class_ids::STRING, Builtin;
    "stringbuf-wide" => builtin_class_ids::STRINGBUF_WIDE, Builtin;
    "stringbuf-narrow" => builtin_class_ids::STRINGBUF_NARROW, Builtin;
    "bytevector" => builtin_class_ids::MUTABLE_BYTEVECTOR, Builtin;
    "immutable-bytevector" => builtin_class_ids::IMMUTABLE_BYTEVECTOR, Builtin;
    "mapped-bytevector" => builtin_class_ids::MAPPED_BYTEVECTOR, Builtin;
    "hash-table" => builtin_class_ids::HASHTABLE, Builtin;
    "immutable-hash-table" => builtin_class_ids::IMMUTABLE_HASHTABLE, Builtin;
    "weak-set" => builtin_class_ids::WEAK_SET, Builtin;
    "weak-table" => builtin_class_ids::WEAK_TABLE, Builtin;
    "weak-mapping" => builtin_class_ids::WEAK_MAPPING, Builtin;
    "ephemeron" => builtin_class_ids::EPHEMERON, Builtin;
    "box" => builtin_class_ids::BOX, Builtin;
    "fluid" => builtin_class_ids::FLUID, Builtin;
    "dynamic-state" => builtin_class_ids::DYNAMIC_STATE, Builtin;
    "native-procedure" => builtin_class_ids::NATIVE_PROCEDURE, Builtin;
    "native-continuation" => builtin_class_ids::NATIVE_CONTINUATION, Builtin;
    "code-block" => builtin_class_ids::CODE_BLOCK, Builtin;
    "code-buffer" => builtin_class_ids::CODE_BUFFER, Builtin;
    "code-image" => builtin_class_ids::CODE_IMAGE, Builtin;
    "linklet" => builtin_class_ids::LINKLET, Builtin;
    "linklet-directory" => builtin_class_ids::LINKLET_DIRECTORY, Builtin;
    "instance" => builtin_class_ids::INSTANCE, Builtin;
    "library-registry" => builtin_class_ids::REGISTRY, Builtin;
    "record-type-descriptor" => builtin_class_ids::RTD, Builtin;
    "record-constructor-descriptor" => builtin_class_ids::RCD, Builtin;
    "environment" => builtin_class_ids::ENVIRONMENT, Abstract;
    "syntax" => builtin_class_ids::SYNTAX, Builtin;
    "syntax-transformer" => builtin_class_ids::SYNTAX_TRANSFORMER, Builtin;
    "port" => builtin_class_ids::PORT, Abstract;
    "socket" => builtin_class_ids::SOCKET, Builtin;
    "poller" => builtin_class_ids::POLLER, Builtin;
    "ffi-pointer" => builtin_class_ids::POINTER, Builtin;
    "cif" => builtin_class_ids::CIF, Builtin;
    "thread" => builtin_class_ids::THREAD, Builtin;
    "mutex" => builtin_class_ids::MUTEX, Builtin;
    "condition" => builtin_class_ids::CONDITION, Builtin;
    "annotation" => builtin_class_ids::ANNOTATION, Builtin;
    "continuation-marks" => builtin_class_ids::CONTINUATION_MARKS, Builtin;
    "continuation" => builtin_class_ids::CONTINUATION, Builtin;
    "metaobject" => builtin_class_ids::METAOBJECT, Abstract;
    "specializer" => builtin_class_ids::SPECIALIZER, Abstract;
    "eql-specializer" => builtin_class_ids::EQL_SPECIALIZER, Builtin;
    "method-combination" => builtin_class_ids::METHOD_COMBINATION, Builtin;
    "funcallable-standard-object" => builtin_class_ids::FUNCALLABLE_OBJECT, Abstract;
    "funcallable-standard-class" => builtin_class_ids::FUNCALLABLE_CLASS, Builtin;
    "standard-reader-method" => builtin_class_ids::READER_METHOD, Builtin;
    "standard-writer-method" => builtin_class_ids::WRITER_METHOD, Builtin;
    "standard-direct-slot-definition" => builtin_class_ids::DIRECT_SLOT_DEFINITION, Builtin;
    "standard-effective-slot-definition" => builtin_class_ids::EFFECTIVE_SLOT_DEFINITION, Builtin;
    "forward-referenced-class" => builtin_class_ids::FORWARD_REFERENCED_CLASS, Builtin;
    "generic" => builtin_class_ids::GENERIC, Builtin;
    "method" => builtin_class_ids::METHOD, Builtin;
    "next-method" => builtin_class_ids::NEXT_METHOD, Builtin;
    "slot-definition" => builtin_class_ids::SLOT_DEFINITION, Builtin;
    "slot-accessor" => builtin_class_ids::SLOT_ACCESSOR, Builtin;
    "persistent-map" => builtin_class_ids::PERSISTENT_MAP, Builtin;
    "persistent-set" => builtin_class_ids::PERSISTENT_SET, Builtin;
    "hamt-node" => builtin_class_ids::HAMT_NODE, Builtin;
}
