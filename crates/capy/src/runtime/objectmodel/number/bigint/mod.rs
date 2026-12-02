//! Arbitrary-precision integer representation and formatting.

use crate::heap::Space;
use crate::runtime::objectmodel::class::builtin::builtin_header_word;
use std::{
    borrow::Cow,
    fmt,
    hash::Hash,
    marker::PhantomData,
    mem::{align_of, size_of},
    ops::{Deref, DerefMut, Index, IndexMut, Range, RangeFrom, RangeTo},
    sync::OnceLock,
};

#[cfg(feature = "bootstrap")]
use num_bigint::{BigInt as NumBigInt, Sign as NumSign};

use crate::heap::{
    Gc, Trace,
    collection::Visitor,
    global::Global,
    mmtk::util::conversions::raw_align_up,
    object::{AllocationHooks, GcObject, builtin_class_ids},
};
use rand::Rng;

use crate::runtime::MutationContext;

use crate::runtime::objectmodel::ClassTagged;

pub const DIGIT_BIT: usize = 64;
pub const DIGIT_MASK: u64 = u64::MAX;
pub const DIGIT_BIT_SHIFT_COUNT: u32 = 6;

const BASE: WideDigit = Digit::MAX as WideDigit + 1;

pub type WideDigit = u128;
pub type Digit = u64;

extern "C" fn compute_bigint_size(object: GcObject) -> usize {
    let bigint = unsafe { object.to_address().as_ref::<BigInt<'static>>() };
    let raw = bigint.num_words() * size_of::<Digit>() + size_of::<BigInt>();
    raw_align_up(raw, align_of::<BigInt>())
}

extern "C" fn trace_bigint(_object: GcObject, _visitor: &mut Visitor<'_>) {}

extern "C" fn process_weak_bigint(
    _object: GcObject,
    _weak_processor: &mut crate::heap::WeakProcessor,
) {
}
pub type SignedDigit = i64;
pub type SignedWideDigit = i128;

mod arith;
mod convert;
mod format;

pub use format::{Base, NumberToStringOptions};
type RootedBigInt = crate::Rootable!(Gc<'_, BigInt<'_>>);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ParseBigIntError;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub enum Sign {
    Negative,
    Zero,
    Positive,
}

impl Sign {
    pub fn flip(&self) -> Sign {
        match self {
            Sign::Negative => Sign::Positive,
            Sign::Zero => Sign::Zero,
            Sign::Positive => Sign::Negative,
        }
    }
    pub fn is_zero(&self) -> bool {
        matches!(self, Sign::Zero)
    }

    pub fn is_positive(&self) -> bool {
        matches!(self, Sign::Positive)
    }

    pub fn is_negative(&self) -> bool {
        matches!(self, Sign::Negative)
    }
}
#[repr(C, align(8))]
pub struct BigInt<'gc> {
    count: u32,
    negative: bool,
    pad: [u8; 3],
    words: [Digit; 0],
    _phantom: PhantomData<&'gc ()>,
}

impl<'gc> BigInt<'gc> {
    /// `words` are little-endian.
    /// # Panics
    /// Panics if `num_words` exceeds `u32::MAX`.
    pub fn new<const NORMALIZE: bool>(
        mc: MutationContext<'gc>,
        mut words: &[Digit],
        negative: bool,
    ) -> Gc<'gc, Self> {
        if NORMALIZE {
            while words.len() > 1 && words[words.len() - 1] == 0 {
                words = &words[..words.len() - 1];
            }
        }

        unsafe {
            let layout = std::alloc::Layout::from_size_align_unchecked(
                std::mem::size_of::<Self>() + std::mem::size_of_val(words),
                std::mem::align_of::<Self>(),
            );

            let bigint = mc.allocate_layout::<Self>(layout, bigint_header_word(), Space::Default);

            bigint.as_mut_ptr().write(BigInt {
                count: words.len() as u32,
                negative,
                pad: [0; 3],
                words: [],
                _phantom: PhantomData,
            });

            let bigint_data_ptr = (*bigint.as_mut_ptr()).words.as_mut_ptr();
            bigint_data_ptr.copy_from_nonoverlapping(words.as_ptr(), words.len());

            bigint.assume_init()
        }
    }

    pub fn negative(&self) -> bool {
        self.negative
    }

    #[inline]
    pub fn zeroed<F, E>(
        mc: MutationContext<'gc>,
        mut count: usize,
        negative: bool,
        fill: F,
    ) -> Result<Gc<'gc, Self>, E>
    where
        F: FnOnce(&mut Self) -> Result<(), E>,
    {
        unsafe {
            let layout = std::alloc::Layout::from_size_align_unchecked(
                std::mem::size_of::<Self>() + count * std::mem::size_of::<Digit>(),
                std::mem::align_of::<Self>(),
            );

            let bigint = mc.allocate_layout::<Self>(layout, bigint_header_word(), Space::Default);

            bigint.as_mut_ptr().write(BigInt {
                count: count as u32,
                negative,
                pad: [0; 3],
                words: [],
                _phantom: PhantomData,
            });

            let bigint_data_ptr = (*bigint.as_mut_ptr()).words.as_mut_ptr();
            bigint_data_ptr.write_bytes(0, count);

            fill(&mut *bigint.as_mut_ptr())?;
            // Drop high zero limbs; checking `count > 1` first avoids underflow.
            while count > 1 && bigint_data_ptr.add(count - 1).read() == 0 {
                count -= 1;
            }
            (*bigint.as_mut_ptr()).count = count as u32;

            Ok(bigint.assume_init())
        }
    }

    pub fn num_words(&self) -> usize {
        self.count()
    }

    pub fn words_slice(&self) -> &[Digit] {
        unsafe { std::slice::from_raw_parts(self.words.as_ptr(), self.num_words()) }
    }

    pub fn words_slice_mut(&mut self) -> &mut [Digit] {
        unsafe { std::slice::from_raw_parts_mut(self.words.as_mut_ptr(), self.num_words()) }
    }

    pub fn count(&self) -> usize {
        self.count as usize
    }

    pub fn flip2sc(&mut self) {
        let count = self.count();

        let mut acc: WideDigit = 1;

        for i in 0..count {
            acc = (!self[i] as WideDigit).wrapping_add(acc);
            self[i] = acc as Digit;
            acc >>= DIGIT_BIT;
        }
    }

    pub fn dup(&self, ctx: MutationContext<'gc>, negative: bool) -> Gc<'gc, Self> {
        Self::new::<false>(ctx, self, negative)
    }

    #[cfg(feature = "bootstrap")]
    pub fn to_num_bigint(&self) -> NumBigInt {
        if self.is_zero() {
            return NumBigInt::from(0);
        }

        let sign = if self.is_negative() {
            NumSign::Minus
        } else {
            NumSign::Plus
        };

        let mut bytes = Vec::new();
        for &word in self.words_slice().iter().rev() {
            bytes.extend_from_slice(&word.to_be_bytes());
        }
        // `from_bytes_be` wants the most significant byte first; words are little-endian.

        // Strip leading zero bytes.
        let first_non_zero = bytes.iter().position(|&b| b != 0).unwrap_or(bytes.len());
        NumBigInt::from_bytes_be(sign, &bytes[first_non_zero..])
    }
    #[cfg(feature = "bootstrap")]
    pub fn from_num_bigint(ctx: MutationContext<'gc>, num_bigint: &NumBigInt) -> Gc<'gc, Self> {
        if *num_bigint == NumBigInt::from(0) {
            return Self::zero(ctx);
        }

        let (sign, bytes) = num_bigint.to_bytes_be();
        let negative = matches!(sign, NumSign::Minus);

        let mut words = Vec::new();
        let chunk_size = std::mem::size_of::<Digit>();

        for chunk in bytes.rchunks(chunk_size) {
            let mut temp_chunk = [0u8; 8];

            let offset = chunk_size - chunk.len();
            temp_chunk[offset..].copy_from_slice(chunk);

            let mut current_word_val = 0u64;
            for &byte in temp_chunk.iter() {
                current_word_val = (current_word_val << 8) | (byte as u64);
            }
            words.push(current_word_val);
        }

        Self::new::<true>(ctx, &words, negative)
    }

    pub const HOOKS: AllocationHooks = AllocationHooks {
        type_name: "BigInt",
        instance_size: 0,
        alignment: align_of::<usize>(),
        compute_alignment: None,
        compute_size: Some(compute_bigint_size),
        trace: trace_bigint,
        weak_proc: process_weak_bigint,
    };
}

fn bigint_header_word() -> u64 {
    builtin_header_word(builtin_class_ids::BIGINT)
}

unsafe impl<'gc> Trace for BigInt<'gc> {
    unsafe fn trace(&mut self, _visitor: &mut Visitor<'_>) {}
    unsafe fn process_weak_refs(&mut self, _weak_processor: &mut crate::heap::WeakProcessor) {}
}

unsafe impl<'gc> ClassTagged for BigInt<'gc> {
    const CLASS_IDS: &'static [u32] = &[crate::heap::object::builtin_class_ids::BIGINT];
    const TYPE_NAME: &'static str = "bigint";
}

impl<'gc> Index<usize> for BigInt<'gc> {
    type Output = Digit;

    fn index(&self, index: usize) -> &Self::Output {
        debug_assert!(index < self.count());
        unsafe { &*(self.words.as_ptr().add(index) as *const Digit) }
    }
}

impl<'gc> IndexMut<usize> for BigInt<'gc> {
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        debug_assert!(index < self.count());
        unsafe { &mut *(self.words.as_mut_ptr().add(index) as *mut Digit) }
    }
}

impl<'gc> Index<Range<usize>> for BigInt<'gc> {
    type Output = [Digit];

    fn index(&self, range: Range<usize>) -> &Self::Output {
        assert!(range.start < self.count());
        assert!(range.end <= self.count());
        unsafe { std::slice::from_raw_parts(self.words.as_ptr().add(range.start), range.len()) }
    }
}

impl<'gc> Index<RangeTo<usize>> for BigInt<'gc> {
    type Output = [Digit];

    fn index(&self, range: RangeTo<usize>) -> &Self::Output {
        assert!(range.end <= self.count());
        unsafe { std::slice::from_raw_parts(self.words.as_ptr(), range.end) }
    }
}

impl<'gc> IndexMut<RangeTo<usize>> for BigInt<'gc> {
    fn index_mut(&mut self, range: RangeTo<usize>) -> &mut Self::Output {
        assert!(range.end <= self.count());
        unsafe { std::slice::from_raw_parts_mut(self.words.as_mut_ptr(), range.end) }
    }
}

impl<'gc> Index<RangeFrom<usize>> for BigInt<'gc> {
    type Output = [Digit];

    fn index(&self, range: RangeFrom<usize>) -> &Self::Output {
        assert!(range.start <= self.count());
        unsafe {
            std::slice::from_raw_parts(
                self.words.as_ptr().add(range.start),
                self.count() - range.start,
            )
        }
    }
}

impl<'gc> IndexMut<RangeFrom<usize>> for BigInt<'gc> {
    fn index_mut(&mut self, range: RangeFrom<usize>) -> &mut Self::Output {
        assert!(range.start <= self.count());
        unsafe {
            std::slice::from_raw_parts_mut(
                self.words.as_mut_ptr().add(range.start),
                self.count() - range.start,
            )
        }
    }
}

impl<'gc> IndexMut<Range<usize>> for BigInt<'gc> {
    fn index_mut(&mut self, range: Range<usize>) -> &mut Self::Output {
        assert!(range.start < self.count());
        assert!(range.end <= self.count());
        unsafe {
            std::slice::from_raw_parts_mut(self.words.as_mut_ptr().add(range.start), range.len())
        }
    }
}

impl<'gc> Deref for BigInt<'gc> {
    type Target = [Digit];

    fn deref(&self) -> &Self::Target {
        unsafe { std::slice::from_raw_parts(self.words.as_ptr(), self.count()) }
    }
}

impl<'gc> DerefMut for BigInt<'gc> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { std::slice::from_raw_parts_mut(self.words.as_mut_ptr(), self.count()) }
    }
}

const fn loword(x: WideDigit) -> Digit {
    (x & DIGIT_MASK as WideDigit) as Digit
}

const fn hiword(x: WideDigit) -> Digit {
    (x >> DIGIT_BIT) as Digit
}
const fn joinwords(loword: Digit, hiword: Digit) -> WideDigit {
    ((hiword as WideDigit) << DIGIT_BIT) | (loword as WideDigit)
}
