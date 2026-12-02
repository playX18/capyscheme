//! Callable values: native procedures, closures and code blocks.

use crate::runtime::objectmodel::class::builtin::{builtin_header_word, builtin_id};
use std::{collections::HashMap, ops::Index, sync::LazyLock};

use crate::heap::object::{
    AllocationHooks, builtin_class_ids, class_header_word,
    class_header_word_with_private_variant_flag,
};
use crate::runtime::MutationContext;
use crate::{
    IndexWrite, WeakProcessor,
    heap::{Global, cell::Lock, collection::Visitor, sync::monitor::Monitor},
};

use super::*;

mod closure;
mod code;
mod native;
mod registry;

pub use closure::*;
pub use code::*;
pub use native::*;
pub use registry::*;
