//! Executable memory for generated code, over onlineasm's asmkit allocator.

use std::sync::atomic::AtomicU32;
use std::sync::atomic::Ordering::Release;
use std::{io, sync::LazyLock};

use parking_lot::Mutex;

use onlineasm::asmkit::{JitAllocator, JitAllocatorOptions, Span};

/// The runtime's executable memory: one allocator behind a lock held only per allocator
/// call, so images may release spans from `Drop`. `JitAllocator` handles the MAP_JIT
/// write toggle and icache flush.
pub struct CodeMemory {
    allocator: Mutex<Box<JitAllocator>>,
}

// SAFETY: the allocator is only reached through the mutex. The raw pointers
// inside `Span`s identify executable mappings, which stay valid when the
// handle moves between threads.
unsafe impl Send for CodeMemory {}
unsafe impl Sync for CodeMemory {}

/// A span nothing executes yet, the only kind [`CodeMemory::patch`] and
/// [`CodeMemory::patch_many`] accept: rewriting running code would tear instructions.
pub struct UnpublishedSpan<'a>(&'a mut Span);

impl<'a> UnpublishedSpan<'a> {
    /// Claims `span` as unpublished for `'a`.
    /// # Safety
    /// No thread executes or can reach (installed or linked) any byte before the borrow ends.
    pub unsafe fn new(span: &'a mut Span) -> Self {
        Self(span)
    }
}

static CODE_MEMORY: LazyLock<CodeMemory> = LazyLock::new(CodeMemory::new);

pub fn code_memory() -> &'static CodeMemory {
    &CODE_MEMORY
}

impl CodeMemory {
    pub fn new() -> Self {
        Self {
            allocator: Mutex::new(JitAllocator::new(JitAllocatorOptions {
                use_dual_mapping: false,
                ..Default::default()
            })),
        }
    }

    /// Run `f` on the underlying allocator, for loading finalized images
    /// with `onlineasm::Finished::load`.
    pub fn with_allocator<R>(&self, f: impl FnOnce(&mut JitAllocator) -> R) -> R {
        f(&mut self.allocator.lock())
    }

    pub fn allocate_copy(&self, bytes: &[u8]) -> io::Result<Span> {
        if bytes.is_empty() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "cannot allocate empty code",
            ));
        }
        let mut allocator = self.allocator.lock();
        let mut span = allocator
            .alloc(bytes.len())
            .map_err(|err| io::Error::other(format!("failed to allocate JIT memory: {err:?}")))?;
        // SAFETY: `span` is a live allocation of this allocator, `bytes` fits
        // (it sized the allocation), and nothing executes it yet.
        unsafe {
            allocator
                .write(&mut span, |span| {
                    span.rw()
                        .copy_from_nonoverlapping(bytes.as_ptr(), bytes.len());
                })
                .map_err(|err| io::Error::other(format!("failed to copy JIT memory: {err:?}")))?;
        }
        Ok(span)
    }

    /// Rewrite `bytes` at `offset` of a span no thread executes yet. Code that may be running
    /// goes through [`CodeMemory::patch_live_u32`].
    pub fn patch(&self, span: UnpublishedSpan<'_>, offset: usize, bytes: &[u8]) -> io::Result<()> {
        let span = span.0;
        validate_patch_bounds(span, offset, bytes)?;
        // SAFETY: `span` is a live allocation of this allocator, the range was
        // bounds-checked, and the caller guarantees no thread executes the
        // patched range while it is rewritten.
        unsafe {
            self.allocator
                .lock()
                .copy_from_slice(span, offset, bytes)
                .map_err(|err| io::Error::other(format!("failed to patch JIT memory: {err:?}")))?;
        }
        Ok(())
    }

    pub fn patch_many(
        &self,
        span: UnpublishedSpan<'_>,
        patches: &[(usize, &[u8])],
    ) -> io::Result<()> {
        let span = span.0;
        for (offset, bytes) in patches {
            validate_patch_bounds(span, *offset, bytes)?;
        }

        // SAFETY: as in `patch`, for every range.
        unsafe {
            self.allocator
                .lock()
                .write(span, |span| {
                    for (offset, bytes) in patches {
                        if bytes.is_empty() {
                            continue;
                        }
                        span.rw()
                            .add(*offset)
                            .copy_from_nonoverlapping(bytes.as_ptr(), bytes.len());
                    }
                })
                .map_err(|err| io::Error::other(format!("failed to patch JIT memory: {err:?}")))?;
        }
        Ok(())
    }

    /// Atomically stores a 32-bit `word` at `offset` (4-byte aligned, in the span) while
    /// threads may execute it, to retarget a patch-aligned direct jump: old and new words
    /// are both valid, so a racing thread sees one or the other.
    pub fn patch_live_u32(&self, span: &mut Span, offset: usize, word: u32) -> io::Result<()> {
        if offset % 4 != 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "live code patch is not 4-byte aligned",
            ));
        }
        validate_patch_bounds(span, offset, &[0; 4])?;
        // SAFETY: live span, aligned in-bounds word (RW and RX aliases share offsets), and an
        // atomic store, so executors read a whole word.
        unsafe {
            self.allocator
                .lock()
                .write(span, |span| {
                    AtomicU32::from_ptr(span.rw().add(offset).cast::<u32>()).store(word, Release);
                })
                .map_err(|err| io::Error::other(format!("failed to patch JIT memory: {err:?}")))?;
        }
        Ok(())
    }

    pub fn release_span(&self, span: Span) -> io::Result<()> {
        // SAFETY: the caller hands over a live span of this allocator and never uses it again.
        unsafe {
            self.allocator.lock().release(span.rx()).map_err(|err| {
                io::Error::other(format!("failed to release JIT memory: {err:?}"))
            })?;
        }
        Ok(())
    }
}

fn validate_patch_bounds(span: &Span, offset: usize, bytes: &[u8]) -> io::Result<()> {
    if offset
        .checked_add(bytes.len())
        .is_none_or(|end| end > span.size())
    {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "code patch is out of bounds",
        ));
    }
    Ok(())
}

impl Default for CodeMemory {
    fn default() -> Self {
        Self::new()
    }
}
