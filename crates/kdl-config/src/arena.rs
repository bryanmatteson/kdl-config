//! Zero-overhead bump arena (`KdlArena`) and arena-backed borrowed KDL types
//! (`ArenaValue`, `ArenaIdent`, `ArenaLenientIdent`, `ArenaNode`) enabling
//! single-digit total allocations for parsing, IR construction, and round-trip updates.

use std::alloc::{Layout, alloc, dealloc, handle_alloc_error};
use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::fmt;
use std::mem::MaybeUninit;
use std::ptr::NonNull;

use crate::newtypes::{IdentifierError, is_valid_bare_identifier};
use crate::render::{
    bare_identifiers_enabled, is_valid_identifier, write_escaped_string, write_float, write_indent,
};
use crate::types::{FieldOrder, Modifier};

const MIN_CHUNK_ALIGN: usize = 16;
const DEFAULT_FIRST_CHUNK: usize = 8 * 1024;

#[derive(Clone, Copy)]
struct Chunk {
    ptr: NonNull<u8>,
    layout: Layout,
}

type DropEntry = (*mut u8, usize, unsafe fn(*mut u8, usize));

/// Fast, chunked bump allocator for arena-backed KDL decoding and IR rendering.
///
/// Typical usage with [`KdlArena::for_source`] or [`KdlArena::with_capacity`] performs
/// **1 single heap allocation** for an entire document and frees everything in one shot
/// when the arena is dropped (or reuses the slab with **0 allocations** via [`Self::reset`]).
pub struct KdlArena {
    cur: Cell<*mut u8>,
    end: Cell<*mut u8>,
    first_chunk: Cell<Option<Chunk>>,
    extra_chunks: RefCell<Vec<Chunk>>,
    drops: RefCell<Vec<DropEntry>>,
}

impl Default for KdlArena {
    #[inline]
    fn default() -> Self {
        Self::new()
    }
}

impl KdlArena {
    /// Create an empty arena (0 heap allocations until first allocation).
    #[inline]
    pub fn new() -> Self {
        Self {
            cur: Cell::new(std::ptr::null_mut()),
            end: Cell::new(std::ptr::null_mut()),
            first_chunk: Cell::new(None),
            extra_chunks: RefCell::new(Vec::new()),
            drops: RefCell::new(Vec::new()),
        }
    }

    /// Create an arena with a single pre-allocated slab of at least `capacity` bytes.
    #[inline]
    pub fn with_capacity(capacity: usize) -> Self {
        let arena = Self::new();
        if capacity > 0 {
            arena.alloc_chunk(capacity.max(64), MIN_CHUNK_ALIGN);
        }
        arena
    }

    /// Create an arena sized to hold a decoded tree or IR for `source` in a single slab.
    #[inline]
    pub fn for_source(source: &str) -> Self {
        let bytes = source.len().saturating_mul(2).saturating_add(4096);
        Self::with_capacity(bytes.min(64 * 1024 * 1024))
    }

    /// Return the total slab capacity (in bytes) currently held by this arena.
    #[inline]
    pub fn bytes_allocated(&self) -> usize {
        let first = self.first_chunk.get().map_or(0, |c| c.layout.size());
        let extras: usize = self
            .extra_chunks
            .borrow()
            .iter()
            .map(|c| c.layout.size())
            .sum();
        first + extras
    }

    /// Reset the arena for reuse, running any registered destructors and keeping the
    /// largest slab allocated so subsequent parses perform **0 heap allocations**.
    pub fn reset(&mut self) {
        self.run_drops();
        let mut extras = self.extra_chunks.borrow_mut();
        let mut best = self.first_chunk.take();
        for chunk in extras.drain(..) {
            match best {
                Some(prev) if chunk.layout.size() > prev.layout.size() => {
                    unsafe { dealloc(prev.ptr.as_ptr(), prev.layout) };
                    best = Some(chunk);
                }
                Some(_) => {
                    unsafe { dealloc(chunk.ptr.as_ptr(), chunk.layout) };
                }
                None => best = Some(chunk),
            }
        }
        if let Some(chunk) = best {
            let start = chunk.ptr.as_ptr();
            // SAFETY: `start` is valid for `chunk.layout.size()` bytes.
            let end = unsafe { start.add(chunk.layout.size()) };
            self.first_chunk.set(Some(chunk));
            self.cur.set(start);
            self.end.set(end);
        } else {
            self.cur.set(std::ptr::null_mut());
            self.end.set(std::ptr::null_mut());
        }
    }

    fn run_drops(&self) {
        let mut drops = self.drops.borrow_mut();
        while let Some((ptr, len, drop_fn)) = drops.pop() {
            // SAFETY: registered by `register_drop`/`register_slice_drop` for initialized value(s).
            unsafe { drop_fn(ptr, len) };
        }
    }

    #[cold]
    fn alloc_chunk(&self, min_size: usize, min_align: usize) {
        let align = min_align.max(MIN_CHUNK_ALIGN);
        let prev_size = self
            .first_chunk
            .get()
            .map_or(0, |c| c.layout.size())
            .max(
                self.extra_chunks
                    .borrow()
                    .last()
                    .map_or(0, |c| c.layout.size()),
            );
        let next_size = if prev_size == 0 {
            min_size.max(DEFAULT_FIRST_CHUNK)
        } else {
            (prev_size.saturating_mul(4)).max(min_size)
        };
        let rounded = next_size
            .checked_add(align - 1)
            .map_or(next_size, |v| v & !(align - 1));
        let layout = Layout::from_size_align(rounded.max(align), align)
            .expect("arena chunk layout overflow");
        // SAFETY: `layout.size() > 0`.
        let raw = unsafe { alloc(layout) };
        let Some(ptr) = NonNull::new(raw) else {
            handle_alloc_error(layout);
        };
        let chunk = Chunk { ptr, layout };
        if self.first_chunk.get().is_none() {
            self.first_chunk.set(Some(chunk));
        } else {
            self.extra_chunks.borrow_mut().push(chunk);
        }
        self.cur.set(raw);
        // SAFETY: `raw` is valid for `layout.size()` bytes.
        self.end.set(unsafe { raw.add(layout.size()) });
    }

    #[inline]
    fn alloc_layout(&self, layout: Layout) -> NonNull<u8> {
        let size = layout.size();
        let align = layout.align();
        if size == 0 {
            // SAFETY: `align` is a non-zero power of two.
            return unsafe { NonNull::new_unchecked(align as *mut u8) };
        }
        let cur = self.cur.get() as usize;
        let end = self.end.get() as usize;
        let aligned = (cur.wrapping_add(align - 1)) & !(align - 1);
        if aligned >= cur
            && let Some(next) = aligned.checked_add(size)
            && next <= end
        {
            self.cur.set(next as *mut u8);
            // SAFETY: `aligned` is within the live chunk and non-null.
            return unsafe { NonNull::new_unchecked(aligned as *mut u8) };
        }
        self.alloc_layout_slow(layout)
    }

    #[cold]
    fn alloc_layout_slow(&self, layout: Layout) -> NonNull<u8> {
        self.alloc_chunk(layout.size(), layout.align());
        let cur = self.cur.get() as usize;
        let align = layout.align();
        let aligned = (cur + align - 1) & !(align - 1);
        let next = aligned + layout.size();
        debug_assert!(next <= self.end.get() as usize);
        self.cur.set(next as *mut u8);
        // SAFETY: `aligned` is within the newly allocated chunk.
        unsafe { NonNull::new_unchecked(aligned as *mut u8) }
    }

    #[inline]
    fn register_drop<T>(&self, ptr: *mut T) {
        if std::mem::needs_drop::<T>() {
            unsafe fn drop_one<T>(p: *mut u8, _len: usize) {
                unsafe { std::ptr::drop_in_place(p.cast::<T>()) };
            }
            self.drops
                .borrow_mut()
                .push((ptr.cast::<u8>(), 1, drop_one::<T>));
        }
    }

    #[inline]
    fn register_slice_drop<T>(&self, ptr: *mut T, len: usize) {
        if std::mem::needs_drop::<T>() && len > 0 {
            unsafe fn drop_slice<T>(p: *mut u8, len: usize) {
                let slice_ptr = std::ptr::slice_from_raw_parts_mut(p.cast::<T>(), len);
                unsafe { std::ptr::drop_in_place(slice_ptr) };
            }
            self.drops
                .borrow_mut()
                .push((ptr.cast::<u8>(), len, drop_slice::<T>));
        }
    }

    /// Allocate and initialize a single `T` in the arena.
    #[inline]
    #[allow(clippy::mut_from_ref)]
    pub fn alloc<T>(&self, value: T) -> &mut T {
        let ptr = self.alloc_layout(Layout::new::<T>()).as_ptr().cast::<T>();
        // SAFETY: `ptr` is uniquely allocated and properly aligned for `T`.
        unsafe {
            ptr.write(value);
            self.register_drop(ptr);
            &mut *ptr
        }
    }

    /// Copy `s` into the arena and return a borrowed `&str` tied to the arena's lifetime.
    #[inline]
    pub fn alloc_str(&self, s: &str) -> &str {
        if s.is_empty() {
            return "";
        }
        let layout = Layout::from_size_align(s.len(), 1).expect("str layout");
        let ptr = self.alloc_layout(layout).as_ptr();
        // SAFETY: `ptr` is valid for `s.len()` bytes and non-overlapping with `s`.
        unsafe {
            std::ptr::copy_nonoverlapping(s.as_ptr(), ptr, s.len());
            let bytes = std::slice::from_raw_parts(ptr, s.len());
            std::str::from_utf8_unchecked(bytes)
        }
    }

    /// Borrow `Cow::Borrowed` directly (0 bytes bumped) or copy `Cow::Owned` into the arena.
    #[inline]
    pub fn alloc_cow<'a>(&'a self, s: Cow<'a, str>) -> &'a str {
        match s {
            Cow::Borrowed(b) => b,
            Cow::Owned(o) => self.alloc_str(&o),
        }
    }

    /// Allocate an uninitialized slice of `len` elements in the arena.
    #[inline]
    #[allow(clippy::mut_from_ref)]
    pub fn alloc_slice_uninit<T>(&self, len: usize) -> &mut [MaybeUninit<T>] {
        if len == 0 {
            return &mut [];
        }
        let layout = Layout::array::<MaybeUninit<T>>(len).expect("slice layout overflow");
        let ptr = self
            .alloc_layout(layout)
            .as_ptr()
            .cast::<MaybeUninit<T>>();
        // SAFETY: `ptr` is uniquely allocated and aligned for `len` `MaybeUninit<T>`s.
        unsafe { std::slice::from_raw_parts_mut(ptr, len) }
    }

    /// Copy a `Copy` slice into the arena.
    #[inline]
    #[allow(clippy::mut_from_ref)]
    pub fn alloc_slice_copy<T: Copy>(&self, src: &[T]) -> &mut [T] {
        if src.is_empty() {
            return &mut [];
        }
        let layout = Layout::array::<T>(src.len()).expect("slice layout overflow");
        let ptr = self.alloc_layout(layout).as_ptr().cast::<T>();
        // SAFETY: `ptr` is uniquely allocated and properly aligned for `src.len()` `T`s.
        unsafe {
            std::ptr::copy_nonoverlapping(src.as_ptr(), ptr, src.len());
            std::slice::from_raw_parts_mut(ptr, src.len())
        }
    }

    /// Register a slice for drop if `T` needs drop, then return it as initialized `&mut [T]`.
    #[inline]
    #[allow(clippy::mut_from_ref)]
    unsafe fn finalize_slice<T>(&self, ptr: *mut T, len: usize) -> &mut [T] {
        self.register_slice_drop(ptr, len);
        // SAFETY: caller guarantees `ptr..ptr+len` are uniquely owned and initialized.
        unsafe { std::slice::from_raw_parts_mut(ptr, len) }
    }
}

impl Drop for KdlArena {
    fn drop(&mut self) {
        self.run_drops();
        if let Some(chunk) = self.first_chunk.take() {
            // SAFETY: allocated by `alloc_chunk` with `chunk.layout`.
            unsafe { dealloc(chunk.ptr.as_ptr(), chunk.layout) };
        }
        for chunk in self.extra_chunks.borrow_mut().drain(..) {
            // SAFETY: allocated by `alloc_chunk` with `chunk.layout`.
            unsafe { dealloc(chunk.ptr.as_ptr(), chunk.layout) };
        }
    }
}

const COLLECTOR_INLINE_CAP: usize = 8;
const COLLECTOR_SPILL_SLOTS: usize = 14;

/// Streaming zero-heap-allocation collector building a contiguous `&'a mut [T]` inside [`KdlArena`].
///
/// Up to 8 elements stay on the stack; larger collections spill into arena-backed chunks
/// (or a single pre-sized arena slice via [`Self::reserve_in`], avoiding any final copy).
pub struct ArenaCollector<'a, T> {
    inline: [MaybeUninit<T>; COLLECTOR_INLINE_CAP],
    inline_len: usize,
    spills: [(*mut MaybeUninit<T>, usize, usize); COLLECTOR_SPILL_SLOTS],
    spill_count: usize,
    extra: Vec<T>,
    total_len: usize,
    _marker: std::marker::PhantomData<&'a KdlArena>,
}

impl<'a, T> Default for ArenaCollector<'a, T> {
    #[inline]
    fn default() -> Self {
        Self::new()
    }
}

impl<'a, T> ArenaCollector<'a, T> {
    #[inline]
    pub fn new() -> Self {
        Self {
            inline: [const { MaybeUninit::uninit() }; COLLECTOR_INLINE_CAP],
            inline_len: 0,
            spills: [(std::ptr::null_mut(), 0, 0); COLLECTOR_SPILL_SLOTS],
            spill_count: 0,
            extra: Vec::new(),
            total_len: 0,
            _marker: std::marker::PhantomData,
        }
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.total_len
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.total_len == 0
    }

    #[inline]
    pub fn get_mut(&mut self, mut index: usize) -> Option<&mut T> {
        if index < self.inline_len {
            // SAFETY: `inline[index]` is initialized.
            return Some(unsafe { self.inline[index].assume_init_mut() });
        }
        index -= self.inline_len;
        for s in 0..self.spill_count {
            let (ptr, len, _) = self.spills[s];
            if index < len {
                // SAFETY: `ptr.add(index)` is initialized.
                return Some(unsafe { (*ptr.add(index)).assume_init_mut() });
            }
            index -= len;
        }
        self.extra.get_mut(index)
    }

    /// Pre-allocate a single arena slice of `cap` elements and move any inline elements into it.
    /// When the final length fits in `cap`, [`Self::finish`] returns the slice with zero copies.
    #[inline]
    pub fn reserve_in(&mut self, arena: &'a KdlArena, cap: usize) {
        if self.spill_count != 0 || cap <= COLLECTOR_INLINE_CAP {
            return;
        }
        let target = cap.max(self.inline_len + 1);
        let slice = arena.alloc_slice_uninit::<T>(target);
        let ptr = slice.as_mut_ptr();
        for i in 0..self.inline_len {
            // SAFETY: `inline[i]` is initialized and moved once into `ptr[i]`.
            unsafe {
                ptr.add(i).write(MaybeUninit::new(self.inline[i].assume_init_read()));
            }
        }
        self.spills[0] = (ptr, self.inline_len, target);
        self.spill_count = 1;
        self.inline_len = 0;
    }

    #[inline]
    pub fn push(&mut self, arena: &'a KdlArena, value: T) {
        self.total_len += 1;
        if self.spill_count == 0 {
            if self.inline_len < COLLECTOR_INLINE_CAP {
                self.inline[self.inline_len].write(value);
                self.inline_len += 1;
                return;
            }
            self.push_spill(arena, value);
            return;
        }
        let last = self.spill_count - 1;
        let (ptr, len, cap) = self.spills[last];
        if len < cap {
            // SAFETY: `len < cap` in the arena-allocated chunk.
            unsafe { ptr.add(len).write(MaybeUninit::new(value)) };
            self.spills[last].1 = len + 1;
            return;
        }
        self.push_spill(arena, value);
    }

    #[cold]
    fn push_spill(&mut self, arena: &'a KdlArena, value: T) {
        if self.spill_count < COLLECTOR_SPILL_SLOTS {
            let next_cap = if self.spill_count == 0 {
                16
            } else {
                (self.spills[self.spill_count - 1].2).saturating_mul(2)
            };
            let slice = arena.alloc_slice_uninit::<T>(next_cap);
            let ptr = slice.as_mut_ptr();
            // SAFETY: `next_cap >= 16`, slot 0 is in bounds.
            unsafe { ptr.write(MaybeUninit::new(value)) };
            self.spills[self.spill_count] = (ptr, 1, next_cap);
            self.spill_count += 1;
        } else {
            self.extra.push(value);
        }
    }

    /// Finalize into a contiguous arena-allocated `&'a mut [T]`.
    #[inline]
    #[allow(clippy::mut_from_ref)]
    pub fn finish(mut self, arena: &'a KdlArena) -> &'a mut [T] {
        if self.total_len == 0 {
            return &mut [];
        }
        // Zero-copy fast path when `reserve_in` sized a single spill buffer that held everything.
        if self.inline_len == 0 && self.spill_count == 1 && self.extra.is_empty() {
            let (ptr, len, _) = self.spills[0];
            self.spill_count = 0;
            self.total_len = 0;
            // SAFETY: `ptr..ptr+len` are initialized and uniquely owned by `arena`.
            return unsafe { arena.finalize_slice(ptr.cast::<T>(), len) };
        }

        let total = self.total_len;
        let out = arena.alloc_slice_uninit::<T>(total);
        let out_ptr = out.as_mut_ptr();
        let mut written = 0usize;

        let inline_len = self.inline_len;
        self.inline_len = 0;
        for i in 0..inline_len {
            // SAFETY: `inline[i]` is initialized and moved once; `inline_len` is 0 so Drop skips it.
            unsafe {
                out_ptr
                    .add(written)
                    .write(MaybeUninit::new(self.inline[i].assume_init_read()));
            }
            written += 1;
        }

        let spill_count = self.spill_count;
        self.spill_count = 0;
        for s in 0..spill_count {
            let (ptr, len, _) = self.spills[s];
            for i in 0..len {
                // SAFETY: `ptr[i]` is initialized and moved once; `spill_count` is 0 so Drop skips it.
                unsafe {
                    out_ptr
                        .add(written)
                        .write(MaybeUninit::new((*ptr.add(i)).assume_init_read()));
                }
                written += 1;
            }
        }

        for item in self.extra.drain(..) {
            // SAFETY: `written < total`.
            unsafe { out_ptr.add(written).write(MaybeUninit::new(item)) };
            written += 1;
        }

        debug_assert_eq!(written, total);
        self.total_len = 0;
        // SAFETY: all `total` elements in `out_ptr` are initialized.
        unsafe { arena.finalize_slice(out_ptr.cast::<T>(), total) }
    }
}

impl<'a, T> Drop for ArenaCollector<'a, T> {
    fn drop(&mut self) {
        if std::mem::needs_drop::<T>() {
            for i in 0..self.inline_len {
                // SAFETY: `inline[i]` is initialized.
                unsafe { self.inline[i].assume_init_drop() };
            }
            for s in 0..self.spill_count {
                let (ptr, len, _) = self.spills[s];
                for i in 0..len {
                    // SAFETY: `ptr[i]` is initialized.
                    unsafe { (*ptr.add(i)).assume_init_drop() };
                }
            }
        }
    }
}

/// A validated bare KDL identifier borrowing `&'a str` (16 bytes, `Copy`, zero allocations).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ArenaIdent<'a>(&'a str);

impl<'a> ArenaIdent<'a> {
    /// Validate and construct a borrowed bare KDL identifier without allocating.
    #[inline]
    pub fn new(value: &'a str) -> Result<Self, IdentifierError> {
        if is_valid_bare_identifier(value) {
            Ok(Self(value))
        } else {
            Err(IdentifierError::from_rejected(value.to_owned()))
        }
    }

    #[inline]
    pub(crate) fn from_valid_str(value: &'a str) -> Option<Self> {
        if is_valid_bare_identifier(value) {
            Some(Self(value))
        } else {
            None
        }
    }

    #[inline]
    pub fn as_str(&self) -> &'a str {
        self.0
    }
}

impl fmt::Display for ArenaIdent<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}

impl std::ops::Deref for ArenaIdent<'_> {
    type Target = str;

    #[inline]
    fn deref(&self) -> &Self::Target {
        self.0
    }
}

impl AsRef<str> for ArenaIdent<'_> {
    #[inline]
    fn as_ref(&self) -> &str {
        self.0
    }
}

impl PartialEq<str> for ArenaIdent<'_> {
    #[inline]
    fn eq(&self, other: &str) -> bool {
        self.0 == other
    }
}

impl PartialEq<&str> for ArenaIdent<'_> {
    #[inline]
    fn eq(&self, other: &&str) -> bool {
        self.0 == *other
    }
}

impl PartialEq<String> for ArenaIdent<'_> {
    #[inline]
    fn eq(&self, other: &String) -> bool {
        self.0 == other.as_str()
    }
}

impl std::borrow::Borrow<str> for ArenaIdent<'_> {
    #[inline]
    fn borrow(&self) -> &str {
        self.0
    }
}

impl<'a> From<ArenaIdent<'a>> for &'a str {
    #[inline]
    fn from(id: ArenaIdent<'a>) -> Self {
        id.0
    }
}

impl<'a> TryFrom<&'a str> for ArenaIdent<'a> {
    type Error = IdentifierError;

    #[inline]
    fn try_from(value: &'a str) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for ArenaIdent<'_> {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.0)
    }
}

/// A lenient KDL identifier borrowing `&'a str` (16 bytes, `Copy`, zero allocations).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ArenaLenientIdent<'a>(&'a str);

impl<'a> ArenaLenientIdent<'a> {
    #[inline]
    pub const fn new(value: &'a str) -> Self {
        Self(value)
    }

    #[inline]
    pub const fn as_str(&self) -> &'a str {
        self.0
    }

    #[inline]
    pub fn is_bare(&self) -> bool {
        is_valid_bare_identifier(self.0)
    }
}

impl fmt::Display for ArenaLenientIdent<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}

impl std::ops::Deref for ArenaLenientIdent<'_> {
    type Target = str;

    #[inline]
    fn deref(&self) -> &Self::Target {
        self.0
    }
}

impl AsRef<str> for ArenaLenientIdent<'_> {
    #[inline]
    fn as_ref(&self) -> &str {
        self.0
    }
}

impl<'a> From<&'a str> for ArenaLenientIdent<'a> {
    #[inline]
    fn from(s: &'a str) -> Self {
        Self(s)
    }
}

impl<'a> From<ArenaLenientIdent<'a>> for &'a str {
    #[inline]
    fn from(id: ArenaLenientIdent<'a>) -> Self {
        id.0
    }
}

impl std::borrow::Borrow<str> for ArenaLenientIdent<'_> {
    #[inline]
    fn borrow(&self) -> &str {
        self.0
    }
}

impl PartialEq<str> for ArenaLenientIdent<'_> {
    #[inline]
    fn eq(&self, other: &str) -> bool {
        self.0 == other
    }
}

impl PartialEq<&str> for ArenaLenientIdent<'_> {
    #[inline]
    fn eq(&self, other: &&str) -> bool {
        self.0 == *other
    }
}

impl PartialEq<String> for ArenaLenientIdent<'_> {
    #[inline]
    fn eq(&self, other: &String) -> bool {
        self.0 == other.as_str()
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for ArenaLenientIdent<'_> {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.0)
    }
}

/// Zero-allocation, `Copy` arena-backed KDL value.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ArenaValue<'a> {
    Null,
    Bool(bool),
    Int(i128),
    Float(f64),
    String(&'a str),
    Identifier(ArenaIdent<'a>),
    LenientIdentifier(ArenaLenientIdent<'a>),
    Array(&'a [ArenaValue<'a>]),
}

impl<'a> ArenaValue<'a> {
    #[inline]
    pub fn as_str(&self) -> Option<&'a str> {
        match self {
            Self::String(s) => Some(s),
            Self::Identifier(s) => Some(s.as_str()),
            Self::LenientIdentifier(s) => Some(s.as_str()),
            _ => None,
        }
    }

    #[inline]
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Self::Bool(b) => Some(*b),
            _ => None,
        }
    }

    #[inline]
    pub fn as_i64(&self) -> Option<i64> {
        match self {
            Self::Int(n) if *n >= i64::MIN as i128 && *n <= i64::MAX as i128 => Some(*n as i64),
            _ => None,
        }
    }

    #[inline]
    pub fn as_f64(&self) -> Option<f64> {
        match self {
            Self::Float(f) => Some(*f),
            Self::Int(n) => Some(*n as f64),
            _ => None,
        }
    }

    #[inline]
    pub fn from_fast_in(val: &crate::fast_dom::FastValue<'a>, arena: &'a KdlArena) -> Self {
        match val {
            crate::fast_dom::FastValue::Null => Self::Null,
            crate::fast_dom::FastValue::Bool(b) => Self::Bool(*b),
            crate::fast_dom::FastValue::Int(n) => Self::Int(*n),
            crate::fast_dom::FastValue::Float(f) => Self::Float(*f),
            crate::fast_dom::FastValue::String(s) => match s {
                Cow::Borrowed(b) => Self::String(b),
                Cow::Owned(o) => Self::String(arena.alloc_str(o)),
            },
        }
    }

    #[inline]
    pub fn from_owned_in(val: &crate::Value, arena: &'a KdlArena) -> Self {
        match val {
            crate::Value::Null => Self::Null,
            crate::Value::Bool(b) => Self::Bool(*b),
            crate::Value::Int(n) => Self::Int(*n),
            crate::Value::Float(f) => Self::Float(*f),
            crate::Value::String(s) => Self::String(arena.alloc_str(s.as_str())),
            crate::Value::Identifier(id) => Self::Identifier(ArenaIdent(arena.alloc_str(id.as_str()))),
            crate::Value::LenientIdentifier(id) => {
                Self::LenientIdentifier(ArenaLenientIdent(arena.alloc_str(id.as_str())))
            }
            crate::Value::Path(p) => Self::String(arena.alloc_str(&p.to_string_lossy())),
            crate::Value::Array(items) => {
                let mut col = ArenaCollector::new();
                for item in items {
                    col.push(arena, Self::from_owned_in(item, arena));
                }
                Self::Array(col.finish(arena))
            }
        }
    }

    #[inline]
    pub fn to_owned_value(&self) -> crate::Value {
        match self {
            Self::Null => crate::Value::Null,
            Self::Bool(b) => crate::Value::Bool(*b),
            Self::Int(n) => crate::Value::Int(*n),
            Self::Float(f) => crate::Value::Float(*f),
            Self::String(s) => crate::Value::String(crate::KdlStr::from_str_slice(s)),
            Self::Identifier(id) => {
                crate::Value::Identifier(crate::Identifier::new(id.as_str()).expect("valid ident"))
            }
            Self::LenientIdentifier(id) => {
                crate::Value::LenientIdentifier(crate::LenientIdentifier::new(id.as_str()))
            }
            Self::Array(items) => {
                crate::Value::Array(items.iter().map(Self::to_owned_value).collect())
            }
        }
    }

    #[inline]
    pub fn write_atom<W: fmt::Write>(&self, w: &mut W) -> fmt::Result {
        match self {
            Self::Null => w.write_str("#null"),
            Self::Bool(true) => w.write_str("#true"),
            Self::Bool(false) => w.write_str("#false"),
            Self::Int(n) => write!(w, "{n}"),
            Self::Float(f) => {
                if f.is_nan() {
                    w.write_str("#nan")
                } else if *f == f64::INFINITY {
                    w.write_str("#inf")
                } else if *f == f64::NEG_INFINITY {
                    w.write_str("#-inf")
                } else {
                    write_float(w, *f)
                }
            }
            Self::String(s) => {
                if bare_identifiers_enabled() && is_valid_identifier(s) {
                    w.write_str(s)
                } else {
                    write_escaped_string(w, s)
                }
            }
            Self::Identifier(id) => w.write_str(id.as_str()),
            Self::LenientIdentifier(id) => {
                if id.is_bare() {
                    w.write_str(id.as_str())
                } else {
                    write_escaped_string(w, id.as_str())
                }
            }
            Self::Array(items) => {
                for (i, item) in items.iter().enumerate() {
                    if i > 0 {
                        w.write_str(" ")?;
                    }
                    item.write_atom(w)?;
                }
                Ok(())
            }
        }
    }
}

impl From<ArenaIdent<'_>> for crate::Value {
    #[inline]
    fn from(id: ArenaIdent<'_>) -> Self {
        crate::Value::Identifier(crate::Identifier::new(id.as_str()).expect("valid ident"))
    }
}

impl From<&ArenaIdent<'_>> for crate::Value {
    #[inline]
    fn from(id: &ArenaIdent<'_>) -> Self {
        (*id).into()
    }
}

impl From<ArenaLenientIdent<'_>> for crate::Value {
    #[inline]
    fn from(id: ArenaLenientIdent<'_>) -> Self {
        crate::Value::LenientIdentifier(crate::LenientIdentifier::new(id.as_str()))
    }
}

impl From<&ArenaLenientIdent<'_>> for crate::Value {
    #[inline]
    fn from(id: &ArenaLenientIdent<'_>) -> Self {
        (*id).into()
    }
}

impl From<ArenaValue<'_>> for crate::Value {
    #[inline]
    fn from(v: ArenaValue<'_>) -> Self {
        v.to_owned_value()
    }
}

impl From<&ArenaValue<'_>> for crate::Value {
    #[inline]
    fn from(v: &ArenaValue<'_>) -> Self {
        v.to_owned_value()
    }
}

/// Convert a scalar reference into an [`ArenaValue`] allocated inside `arena` without heap
/// allocations.
pub trait ToArenaValue {
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a>;
}

impl<T: ToArenaValue + ?Sized> ToArenaValue for &T {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        (*self).to_arena_value(arena)
    }
}

impl ToArenaValue for str {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::String(arena.alloc_str(self))
    }
}

impl ToArenaValue for String {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::String(arena.alloc_str(self.as_str()))
    }
}

impl ToArenaValue for Cow<'_, str> {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::String(arena.alloc_str(self.as_ref()))
    }
}

impl ToArenaValue for crate::KdlStr {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::String(arena.alloc_str(self.as_str()))
    }
}

impl ToArenaValue for crate::Identifier {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Identifier(ArenaIdent(arena.alloc_str(self.as_str())))
    }
}

impl ToArenaValue for crate::LenientIdentifier {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::LenientIdentifier(ArenaLenientIdent(arena.alloc_str(self.as_str())))
    }
}

impl ToArenaValue for ArenaIdent<'_> {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Identifier(ArenaIdent(arena.alloc_str(self.as_str())))
    }
}

impl ToArenaValue for ArenaLenientIdent<'_> {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::LenientIdentifier(ArenaLenientIdent(arena.alloc_str(self.as_str())))
    }
}

impl ToArenaValue for bool {
    #[inline]
    fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Bool(*self)
    }
}

macro_rules! impl_to_arena_int {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl ToArenaValue for $ty {
                #[inline]
                fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
                    ArenaValue::Int(*self as i128)
                }
            }
        )+
    };
}

impl_to_arena_int!(i8, i16, i32, i64, i128, isize, u8, u16, u32, u64, usize);

impl ToArenaValue for f32 {
    #[inline]
    fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Float(*self as f64)
    }
}

impl ToArenaValue for f64 {
    #[inline]
    fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Float(*self)
    }
}

impl ToArenaValue for std::path::Path {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::String(arena.alloc_str(&self.to_string_lossy()))
    }
}

impl ToArenaValue for std::path::PathBuf {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        self.as_path().to_arena_value(arena)
    }
}

impl ToArenaValue for crate::Value {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::from_owned_in(self, arena)
    }
}

impl ToArenaValue for ArenaValue<'_> {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        match self {
            ArenaValue::Null => ArenaValue::Null,
            ArenaValue::Bool(b) => ArenaValue::Bool(*b),
            ArenaValue::Int(n) => ArenaValue::Int(*n),
            ArenaValue::Float(f) => ArenaValue::Float(*f),
            ArenaValue::String(s) => ArenaValue::String(arena.alloc_str(s)),
            ArenaValue::Identifier(id) => ArenaValue::Identifier(ArenaIdent(arena.alloc_str(id.as_str()))),
            ArenaValue::LenientIdentifier(id) => {
                ArenaValue::LenientIdentifier(ArenaLenientIdent(arena.alloc_str(id.as_str())))
            }
            ArenaValue::Array(items) => {
                let mut col = ArenaCollector::new();
                for item in *items {
                    col.push(arena, item.to_arena_value(arena));
                }
                ArenaValue::Array(col.finish(arena))
            }
        }
    }
}

impl ToArenaValue for crate::Duration {
    #[inline]
    fn to_arena_value<'a>(&self, arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::from_owned_in(&crate::Value::from(*self), arena)
    }
}

impl ToArenaValue for crate::PositiveCount {
    #[inline]
    fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Int(self.get() as i128)
    }
}

impl ToArenaValue for crate::Weight {
    #[inline]
    fn to_arena_value<'a>(&self, _arena: &'a KdlArena) -> ArenaValue<'a> {
        ArenaValue::Float(self.get())
    }
}

/// Compact, `Copy` arena-backed KDL IR node (all child/attr/arg/flag slices live in [`KdlArena`]).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ArenaNode<'a> {
    pub name: &'a str,
    pub modifier: Modifier,
    pub args: &'a [ArenaValue<'a>],
    pub attrs: &'a [(&'a str, ArenaValue<'a>)],
    pub extra_attrs: &'a [(&'a str, ArenaValue<'a>)],
    pub flags: &'a [&'a str],
    pub children: &'a [ArenaNode<'a>],
    pub field_order: FieldOrder,
    pub bare_identifiers: bool,
}

impl<'a> ArenaNode<'a> {
    #[inline]
    pub const fn named(name: &'a str) -> Self {
        Self {
            name,
            modifier: Modifier::Inherit,
            args: &[],
            attrs: &[],
            extra_attrs: &[],
            flags: &[],
            children: &[],
            field_order: FieldOrder::Canonical,
            bare_identifiers: false,
        }
    }

    #[inline]
    pub fn arg(&self, index: usize) -> Option<&ArenaValue<'a>> {
        self.args.get(index)
    }

    #[inline]
    pub fn attr(&self, key: &str) -> Option<&ArenaValue<'a>> {
        self.attrs
            .iter()
            .find_map(|(k, v)| (*k == key).then_some(v))
    }

    #[inline]
    pub fn child(&self, name: &str) -> Option<&ArenaNode<'a>> {
        self.children.iter().find(|c| c.name == name)
    }

    /// Convert this arena-backed node tree into an owned [`crate::Node`].
    pub fn to_owned_node(&self) -> crate::Node {
        let mut node = crate::Node::with_capacities(
            self.name,
            self.modifier,
            self.field_order,
            self.args.len(),
            self.attrs.len(),
            self.flags.len(),
            self.children.len(),
        );
        node.set_bare_identifiers(self.bare_identifiers);
        for arg in self.args {
            node.add_arg(arg.to_owned_value());
        }
        for (k, v) in self.attrs {
            node.set_attr(*k, v.to_owned_value());
        }
        for (k, v) in self.extra_attrs {
            node.add_extra_attr(*k, v.to_owned_value());
        }
        for flag in self.flags {
            node.add_flag(*flag);
        }
        for child in self.children {
            node.add_child(child.to_owned_node());
        }
        node
    }

    /// Convert an owned [`crate::Node`] IR tree into an [`ArenaNode`] inside `arena`.
    pub fn from_owned_in(node: &crate::Node, arena: &'a KdlArena) -> Self {
        let name = arena.alloc_str(&node.name);
        let args = if node.args().is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, node.args().len());
            for a in node.args() {
                col.push(arena, ArenaValue::from_owned_in(a, arena));
            }
            col.finish(arena)
        };
        let attrs = if node.attrs().is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, node.attrs().len());
            for (k, v) in node.attrs() {
                col.push(arena, (arena.alloc_str(k.as_str()), ArenaValue::from_owned_in(v, arena)));
            }
            col.finish(arena)
        };
        let extra_attrs = if node.extra_attrs().is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, node.extra_attrs().len());
            for (k, v) in node.extra_attrs() {
                col.push(arena, (arena.alloc_str(k.as_str()), ArenaValue::from_owned_in(v, arena)));
            }
            col.finish(arena)
        };
        let flags = if node.flags().is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, node.flags().len());
            for f in node.flags() {
                col.push(arena, arena.alloc_str(f.as_str()));
            }
            col.finish(arena)
        };
        let children = if node.children().is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, node.children().len());
            for c in node.children() {
                col.push(arena, Self::from_owned_in(c, arena));
            }
            col.finish(arena)
        };
        Self {
            name,
            modifier: node.modifier,
            args,
            attrs,
            extra_attrs,
            flags,
            children,
            field_order: node.field_order(),
            bare_identifiers: node.bare_identifiers(),
        }
    }
}

impl crate::KdlRender for ArenaNode<'_> {
    fn render_node_in<'a>(&self, arena: &'a KdlArena, name: &'a str) -> ArenaNode<'a> {
        let args = if self.args.is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, self.args.len());
            for a in self.args {
                col.push(arena, a.to_arena_value(arena));
            }
            col.finish(arena)
        };
        let attrs = if self.attrs.is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, self.attrs.len());
            for (k, v) in self.attrs {
                col.push(arena, (arena.alloc_str(k), v.to_arena_value(arena)));
            }
            col.finish(arena)
        };
        let extra_attrs = if self.extra_attrs.is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, self.extra_attrs.len());
            for (k, v) in self.extra_attrs {
                col.push(arena, (arena.alloc_str(k), v.to_arena_value(arena)));
            }
            col.finish(arena)
        };
        let flags = if self.flags.is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, self.flags.len());
            for f in self.flags {
                col.push(arena, arena.alloc_str(f));
            }
            col.finish(arena)
        };
        let children = if self.children.is_empty() {
            &[][..]
        } else {
            let mut col = ArenaCollector::new();
            col.reserve_in(arena, self.children.len());
            for c in self.children {
                col.push(arena, c.render_node_in(arena, arena.alloc_str(c.name)));
            }
            col.finish(arena)
        };
        ArenaNode {
            name,
            modifier: self.modifier,
            args,
            attrs,
            extra_attrs,
            flags,
            children,
            field_order: self.field_order,
            bare_identifiers: self.bare_identifiers,
        }
    }

    fn render<W: fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> fmt::Result {
        let render_body = |w: &mut W| -> fmt::Result {
            write_indent(w, indent)?;
            let mod_prefix = match self.modifier {
                Modifier::Inherit => "",
                Modifier::Replace => "!",
                Modifier::Append => "+",
                Modifier::Remove => "-",
                Modifier::Flatten => "~",
            };
            if is_valid_identifier(name) {
                w.write_str(mod_prefix)?;
                w.write_str(name)?;
            } else {
                write_escaped_string(w, name)?;
            }
            for arg in self.args {
                w.write_str(" ")?;
                arg.write_atom(w)?;
            }
            for (k, v) in self.attrs {
                w.write_str(" ")?;
                if is_valid_identifier(k) {
                    w.write_str(k)?;
                } else {
                    write_escaped_string(w, k)?;
                }
                w.write_str("=")?;
                v.write_atom(w)?;
            }
            for (k, v) in self.extra_attrs {
                w.write_str(" ")?;
                if is_valid_identifier(k) {
                    w.write_str(k)?;
                } else {
                    write_escaped_string(w, k)?;
                }
                w.write_str("=")?;
                v.write_atom(w)?;
            }
            for flag in self.flags {
                w.write_str(" ")?;
                if is_valid_identifier(flag) {
                    w.write_str(flag)?;
                } else {
                    write_escaped_string(w, flag)?;
                }
            }
            if !self.children.is_empty() {
                w.write_str(" {\n")?;
                for child in self.children {
                    child.render(w, child.name, indent + 1)?;
                    w.write_str("\n")?;
                }
                write_indent(w, indent)?;
                w.write_str("}")?;
            }
            Ok(())
        };
        if self.bare_identifiers {
            crate::with_bare_identifiers(|| render_body(w))
        } else {
            render_body(w)
        }
    }
}
