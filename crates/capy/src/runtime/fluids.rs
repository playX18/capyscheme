use crate::heap::{
    Gc, Trace,
    barrier::{IndexWrite, Unlock},
    cell::Lock,
    object::builtin_class_ids,
};
use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use crate::runtime::{
    MutationContext,
    objectmodel::{ClassTagged, HashTable, Value, WeakTable},
};
use std::{cell::Cell, hash::Hash, ops::Index};

#[derive(Clone, Copy, Trace)]
#[collect(no_drop)]
pub struct CacheEntry<'gc> {
    pub key: Value<'gc>,
    pub value: Value<'gc>,
    access_time: u32,
}

impl<'gc> CacheEntry<'gc> {
    pub const fn empty() -> Self {
        Self {
            key: Value::empty(),
            value: Value::empty(),
            access_time: 0,
        }
    }
}

const CACHE_SIZE: usize = 16;
const CACHE_MASK: usize = CACHE_SIZE - 1;

#[derive(Trace)]
#[collect(no_drop)]
pub struct Cache<'gc> {
    entries: [Lock<CacheEntry<'gc>>; CACHE_SIZE],
    clock: Cell<u32>,
}

impl<'gc> Cache<'gc> {
    pub fn new(mc: MutationContext<'gc>) -> Gc<'gc, Self> {
        mc.allocate(Self {
            entries: [const { Lock::new(CacheEntry::empty()) }; CACHE_SIZE],
            clock: Cell::new(1),
        })
    }

    fn hash_key(&self, key: Value<'gc>) -> usize {
        let mut hash = simplehash::Fnv1aHasher64::new();

        key.hash(&mut hash);
        (hash.finish_raw() as usize) & CACHE_MASK
    }

    fn next_time(&self) -> u32 {
        let time = self.clock.get();
        self.clock.set(time.wrapping_add(1));
        time
    }

    pub fn get(
        self: Gc<'gc, Self>,
        mc: MutationContext<'gc>,
        key: Value<'gc>,
    ) -> Option<Value<'gc>> {
        let slot = self.hash_key(key);

        for i in 0..CACHE_SIZE {
            let index = (slot + i) & CACHE_MASK;
            let entry = self.entries[index].get();

            if entry.key == key {
                Gc::write(mc, self)[index].unlock().set(CacheEntry {
                    access_time: self.next_time(),
                    ..entry
                });
                return Some(entry.value);
            }

            if entry.key.raw_i64() == Value::VALUE_EMPTY {
                break;
            }
        }

        None
    }

    pub fn update(
        self: Gc<'gc, Self>,
        mc: MutationContext<'gc>,
        key: Value<'gc>,
        value: Value<'gc>,
    ) -> bool {
        let slot = self.hash_key(key);
        let access_time = self.next_time();

        for i in 0..CACHE_SIZE {
            let index = (slot + i) & CACHE_MASK;
            let entry = self.entries[index].get();

            if entry.key == key {
                Gc::write(mc, self)[index].unlock().set(CacheEntry {
                    key,
                    value,
                    access_time,
                });
                return true;
            }
        }

        false
    }

    pub fn insert(
        self: Gc<'gc, Self>,
        mc: MutationContext<'gc>,
        key: Value<'gc>,
        value: Value<'gc>,
    ) -> Option<(Value<'gc>, Value<'gc>)> {
        let slot = self.hash_key(key);
        let access_time = self.next_time();

        for i in 0..CACHE_SIZE {
            let index = (slot + i) & CACHE_MASK;
            let entry = self.entries[index].get();

            if entry.key == key {
                Gc::write(mc, self)[index].unlock().set(CacheEntry {
                    key,
                    value,
                    access_time,
                });
                return None;
            }

            if entry.key.raw_i64() == Value::VALUE_EMPTY {
                Gc::write(mc, self)[index].unlock().set(CacheEntry {
                    key,
                    value,
                    access_time,
                });
                return None;
            }
        }

        let mut lru_index = slot;
        let mut lru_time = self.entries[slot].get().access_time;

        for i in 1..CACHE_SIZE {
            let index = (slot + i) & CACHE_MASK;
            let entry_time = self.entries[index].get().access_time;
            if entry_time < lru_time {
                lru_time = entry_time;
                lru_index = index;
            }
        }
        let (evicted_key, evicted_value) = {
            let entry = self.entries[lru_index].get();
            (entry.key, entry.value)
        };

        Gc::write(mc, self)[lru_index].unlock().set(CacheEntry {
            key,
            value,
            access_time,
        });

        Some((evicted_key, evicted_value))
    }

    pub fn remove(
        self: Gc<'gc, Self>,
        mc: MutationContext<'gc>,
        key: Value<'gc>,
    ) -> Option<Value<'gc>> {
        let slot = self.hash_key(key);

        for i in 0..CACHE_SIZE {
            let index = (slot + i) & CACHE_MASK;
            let entry = self.entries[index].get();

            if entry.key == key {
                let old_value = entry.value;
                Gc::write(mc, self)[index].unlock().set(CacheEntry::empty());
                return Some(old_value);
            }

            if entry.key.is_empty() {
                break;
            }
        }

        None
    }

    pub fn clear(self: Gc<'gc, Self>, mc: MutationContext<'gc>) {
        for i in 0..CACHE_SIZE {
            Gc::write(mc, self)[i].unlock().set(CacheEntry::empty());
        }
        self.clock.set(1);
    }

    pub fn contains_key(self: Gc<'gc, Self>, mc: MutationContext<'gc>, key: Value<'gc>) -> bool {
        self.get(mc, key).is_some()
    }

    pub fn len(self: Gc<'gc, Self>) -> usize {
        self.entries
            .iter()
            .filter(|entry| !entry.get().key.is_empty())
            .count()
    }

    pub fn is_empty(self: Gc<'gc, Self>) -> bool {
        self.len() == 0
    }
}

impl<'gc> Index<usize> for Cache<'gc> {
    type Output = Lock<CacheEntry<'gc>>;

    fn index(&self, index: usize) -> &Self::Output {
        &self.entries[index % CACHE_SIZE]
    }
}

unsafe impl<'gc> IndexWrite<usize> for Cache<'gc> {}

#[derive(Trace)]
#[repr(C)]
pub struct DynamicStateObject<'gc> {
    pub(crate) saved: Value<'gc>,
}

fn dynamic_state_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::DYNAMIC_STATE)
}

unsafe impl<'gc> ClassTagged for DynamicStateObject<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::DYNAMIC_STATE];
    const TYPE_NAME: &'static str = "dynamic-state";
}

#[derive(Trace)]
#[collect(no_drop)]
pub struct DynamicState<'gc> {
    thread_local_values: Gc<'gc, HashTable<'gc>>,
    values: Lock<Gc<'gc, WeakTable<'gc>>>,
    cache: Gc<'gc, Cache<'gc>>,
    has_aliased_values: Cell<bool>,
}

impl<'gc> DynamicState<'gc> {
    pub fn new(mc: MutationContext<'gc>) -> Self {
        Self {
            thread_local_values: HashTable::new(mc, super::objectmodel::HashTableType::Eq, 8, 0.75),
            values: Lock::new(WeakTable::new(mc, 9, 0.75)),
            cache: Cache::new(mc),
            has_aliased_values: Cell::new(false),
        }
    }

    /// Whether a finishing thread can hand this state to the next one: only the thread-local
    /// table is private, and [`restore`](Self::restore) replaces everything else.
    pub(crate) fn is_reusable(&self) -> bool {
        self.thread_local_values.is_empty()
    }

    /// A second handle on the same tables, for the worker's pool.
    /// # Safety
    /// Drop the original unused, and the copy before the next collection (pooled: not roots).
    pub(crate) unsafe fn duplicate(&self) -> Self {
        Self {
            thread_local_values: self.thread_local_values,
            values: Lock::new(self.values.get()),
            cache: self.cache,
            has_aliased_values: Cell::new(self.has_aliased_values.get()),
        }
    }

    pub fn save(&self, ctx: MutationContext<'gc>) -> Value<'gc> {
        let mut saved = Value::from(self.values.get());

        for slot in 0..CACHE_SIZE {
            let CacheEntry { key, value, .. } = self.cache[slot].get();

            if key.is_empty() {
                continue;
            }

            let fluid = key.downcast::<Fluid>();

            if fluid.is_thread_local() {
                self.thread_local_values.put(ctx, key, value);
            } else if self.values.get().get(ctx, key) != Some(value) {
                if self.has_aliased_values.get() {
                    saved = Value::acons(ctx, key, value, saved);
                } else {
                    self.values.get().put(ctx, key, value);
                }
            }
        }

        self.has_aliased_values.set(true);

        saved
    }

    pub fn restore(&self, ctx: MutationContext<'gc>, mut saved: Value<'gc>) {
        for slot in 0..CACHE_SIZE {
            Gc::write(ctx, self.cache)[slot]
                .unlock()
                .set(CacheEntry::empty());
        }

        // Lookups stop at the first empty slot, so entries go back through `insert`; at most
        // CACHE_SIZE were saved, so none is evicted.
        while saved.is_pair() {
            self.cache.insert(ctx, saved.caar(), saved.cdar());
            saved = saved.cdr();
        }

        // SAFETY: No concurrent access to this `Lock` cell exists at this point
        unsafe { self.values.unlock_unchecked().set(saved.downcast()) };
        self.has_aliased_values.set(false);
    }
}

#[derive(Trace)]
#[collect(no_drop)]
#[repr(C)]
pub struct Fluid<'gc> {
    pub(crate) value: Value<'gc>,
    thread_local: bool,
}

fn fluid_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::FLUID)
}

impl<'gc> Fluid<'gc> {
    pub fn new(mc: MutationContext<'gc>, default_value: Value<'gc>) -> Gc<'gc, Self> {
        mc.allocate_with(
            Self {
                value: default_value,
                thread_local: false,
            },
            fluid_header_word(),
        )
    }

    pub fn new_thread_local(mc: MutationContext<'gc>, default_value: Value<'gc>) -> Gc<'gc, Self> {
        mc.allocate_with(
            Self {
                value: default_value,
                thread_local: true,
            },
            fluid_header_word(),
        )
    }

    pub fn get(self: Gc<'gc, Self>, ctx: MutationContext<'gc>) -> Value<'gc> {
        let dynamic_state = &ctx.state().dynamic_state;

        let entry = dynamic_state.cache.get(ctx, Value::from(self));

        if let Some(entry) = entry {
            return entry;
        }

        let val = if self.is_thread_local() {
            dynamic_state
                .thread_local_values
                .get(ctx, Value::from(self))
                .unwrap_or(self.value)
        } else {
            dynamic_state
                .values
                .get()
                .get(ctx, Value::from(self))
                .unwrap_or(self.value)
        };

        self.set(ctx, val);

        val
    }

    pub fn set(self: Gc<'gc, Self>, ctx: MutationContext<'gc>, value: Value<'gc>) {
        let dynamic_state = &ctx.state().dynamic_state;

        if dynamic_state.cache.update(ctx, Value::from(self), value) {
            return;
        }

        if let Some((fluid, value)) = dynamic_state.cache.insert(ctx, Value::from(self), value) {
            if fluid.downcast::<Fluid>().is_thread_local() {
                dynamic_state.thread_local_values.put(ctx, fluid, value);
                return;
            }
            if dynamic_state.has_aliased_values.get() {
                if dynamic_state.values.get().get(ctx, fluid) == Some(value) {
                    return;
                }

                // SAFETY: No concurrent access to this `Lock` cell exists at this point
                unsafe {
                    dynamic_state
                        .values
                        .unlock_unchecked()
                        .set(copy_value_table(ctx, dynamic_state.values.get()));
                }
                dynamic_state.has_aliased_values.set(true);
            }
            dynamic_state.values.get().put(ctx, fluid, value);
        }
    }

    pub fn default_value(&self) -> Value<'gc> {
        self.value
    }

    pub fn is_thread_local(&self) -> bool {
        self.thread_local
    }
}

unsafe impl<'gc> ClassTagged for Fluid<'gc> {
    const CLASS_IDS: &'static [u32] = &[builtin_class_ids::FLUID];
    const TYPE_NAME: &'static str = "fluid";
}

fn copy_value_table<'gc>(
    ctx: MutationContext<'gc>,
    tab: Gc<'gc, WeakTable<'gc>>,
) -> Gc<'gc, WeakTable<'gc>> {
    let ret = WeakTable::new(ctx, 9, 0.75);

    tab.fold(
        ctx,
        move |key, value, _| {
            ret.put(ctx, key, value);
            Value::void()
        },
        Value::void(),
    );
    ret
}

pub type FluidRef<'gc> = Gc<'gc, Fluid<'gc>>;

#[macro_export]
macro_rules! fluid {
    ($(#[$outer:meta])* $v: vis $name: ident = $default_value: expr; $($rest:tt)*) => {
        paste::paste! {
            $(#[$outer])*
            #[unsafe(export_name = concat!("CAPY_", stringify!($name)))]
            $v static [<$name: upper>]: ::std::sync::OnceLock<
                $crate::heap::global::Global<$crate::Rootable!($crate::runtime::fluids::FluidRef<'_>)>> = ::std::sync::OnceLock::new();

            $(#[$outer])*
            #[unsafe(export_name = concat!("capy_", stringify!($name)))]
            $v extern "C" fn [<$name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>) -> $crate::runtime::fluids::FluidRef<'gc> {
                *[<$name: upper>]
                    .get_or_init(|| {
                        $crate::heap::global::Global::new($crate::runtime::fluids::Fluid::new(ctx, $default_value))
                    }).fetch(ctx)
            }

            #[allow(dead_code)]
            #[unsafe(export_name = concat!("capy_get_", stringify!($name)))]
            $v extern "C" fn [<get_ $name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>) -> $crate::runtime::objectmodel::Value<'gc> {
                [<$name: snake>](ctx).get(ctx)
            }
            #[allow(dead_code)]
            #[unsafe(export_name = concat!("capy_set_", stringify!($name)))]
            $v extern "C" fn [<set_ $name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>, value: $crate::runtime::objectmodel::Value<'gc>) -> $crate::runtime::objectmodel::Value<'gc> {
                let old = [<get_ $name: snake>](ctx);
                [<$name: snake>](ctx).set(ctx, value);
                old
            }

        }

        fluid! { $($rest)* }
    };

    ($v: vis thread_local $name: ident = $default_value: expr; $($rest:tt)*) => {
        paste::paste! {
            #[unsafe(export_name = concat!("CAPY_TLS_", stringify!($name)))]
            $v static [<$name: upper>]: ::std::sync::OnceLock<
                $crate::heap::global::Global<$crate::heap::Rootable!($crate::runtime::fluids::FluidRef<'_>)>> = ::std::sync::OnceLock::new();

            #[unsafe(export_name = concat!("capy_tls_", stringify!($name)))]
            $v fn [<$name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>) -> $crate::runtime::fluids::FluidRef<'gc> {
                *[<$name: upper>]
                    .get_or_init(|| {
                        $crate::heap::global::Global::new($crate::runtime::fluids::Fluid::new_thread_local(ctx, $default_value))
                    }).fetch(ctx)
            }

            #[unsafe(export_name = concat!("capy_get_tls_", stringify!($name)))]
            $v fn [<get_ $name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>) -> $crate::runtime::objectmodel::Value<'gc> {
                [<$name: snake>](ctx).get(ctx)
            }

            #[unsafe(export_name = concat!("capy_set_tls_", stringify!($name)))]
            $v fn [<set_ $name: snake>]<'gc>(ctx: $crate::runtime::MutationContext<'gc>, value: $crate::runtime::objectmodel::Value<'gc>) {
                [<$name: snake>](ctx).set(ctx, value);
            }
        }

        fluid! { $($rest)* }
    };

    () => {}
}

use crate::prelude::*;

#[scheme(path=capy)]
pub mod fluid_ops {

    #[scheme(name = "make-fluid")]
    pub fn make_fluid(default_value: Option<Value<'gc>>) -> Value<'gc> {
        let default_value = default_value.unwrap_or(Value::new(false));

        let fluid = Fluid::new(ctx, default_value);

        fluid.into()
    }

    #[scheme(name = "make-thread-local-fluid")]
    pub fn make_thread_local_fluid(default_value: Option<Value<'gc>>) -> Value<'gc> {
        let default_value = default_value.unwrap_or(Value::new(false));

        let fluid = Fluid::new_thread_local(ctx, default_value);

        fluid.into()
    }

    #[scheme(name = "fluid?")]
    pub fn is_fluid(obj: Value<'gc>) -> Value<'gc> {
        Value::new(obj.is::<Fluid>())
    }

    #[scheme(name = "fluid-thread-local?")]
    pub fn is_fluid_thread_local(fluid: FluidRef<'gc>) -> Value<'gc> {
        Value::new(fluid.is_thread_local())
    }

    #[scheme(name = "fluid-ref")]
    pub fn fluid_ref(fluid: FluidRef<'gc>) -> Value<'gc> {
        fluid.get(ctx)
    }

    #[scheme(name = "fluid-set!")]
    pub fn fluid_set(fluid: FluidRef<'gc>, value: Value<'gc>) -> Value<'gc> {
        let old_value = fluid.get(ctx);
        fluid.set(ctx, value);
        old_value
    }

    #[scheme(name = "current-dynamic-state")]
    pub fn current_dynamic_state() -> Value<'gc> {
        let dynamic_state = ctx.state().dynamic_state.save(ctx);

        Value::from(ctx.allocate_with(
            DynamicStateObject {
                saved: dynamic_state,
            },
            dynamic_state_header_word(),
        ))
    }

    #[scheme(name = "dynamic-state?")]
    pub fn is_dynamic_state(obj: Value<'gc>) -> Value<'gc> {
        Value::new(obj.is::<DynamicStateObject>())
    }

    #[scheme(name = "set-current-dynamic-state!")]
    pub fn set_current_dynamic_state(state_obj: Gc<'gc, DynamicStateObject<'gc>>) -> Value<'gc> {
        let prev = ctx.state().dynamic_state.save(ctx);
        let prev = Value::from(ctx.allocate_with(
            DynamicStateObject { saved: prev },
            dynamic_state_header_word(),
        ));
        ctx.state().dynamic_state.restore(ctx, state_obj.saved);
        prev
    }
}

pub(crate) fn init_fluids<'gc>(ctx: MutationContext<'gc>) {
    fluid_ops::register(ctx);
}
