#![cfg_attr(not(test), no_std)]

use core::iter::FusedIterator;
use core::ops::{Deref, DerefMut, Range, RangeBounds};
use core::ptr::{self, NonNull};
use core::{fmt, slice};
use core::{mem, ops};

extern crate alloc;
use alloc::alloc::{alloc as allocate, dealloc, handle_alloc_error, realloc, Layout};

use crate::drain::Drain;

mod drain;

// The jit addresses these fields by offset, see "Layout" on `Vec`. The
// pointer has to come first so `Vec::buf_offset` is also the data pointer's
// offset.
#[repr(C)]
struct RawVec<T> {
    ptr: NonNull<T>,
    cap: usize,
}

const _: () = {
    assert!(mem::offset_of!(RawVec<u8>, ptr) == 0);
    assert!(mem::offset_of!(RawVec<u8>, cap) == mem::size_of::<usize>());
    assert!(mem::offset_of!(Vec<u8>, buf) == 0);
    assert!(mem::offset_of!(Vec<u8>, len) == 2 * mem::size_of::<usize>());
    assert!(mem::size_of::<Vec<u8>>() == 3 * mem::size_of::<usize>());
};

unsafe impl<T: Send> Send for RawVec<T> {}
unsafe impl<T: Sync> Sync for RawVec<T> {}

impl<T> RawVec<T> {
    const fn new() -> Self {
        // !0 is usize::MAX. This branch should be stripped at compile time.
        let cap = if mem::size_of::<T>() == 0 { !0 } else { 0 };

        // `NonNull::dangling()` doubles as "unallocated" and "zero-sized allocation"
        RawVec {
            ptr: NonNull::dangling(),
            cap,
        }
    }

    fn with_capacity(capacity: usize) -> Self {
        // alloc::alloc needs a non zero sized layout, and Drop skips cap == 0 so
        // the block would never be freed either. Zero sized types don't allocate
        // at all, new gives them usize::MAX capacity which the rest of RawVec
        // relies on.
        if capacity == 0 || mem::size_of::<T>() == 0 {
            return Self::new();
        }

        let new_layout = Layout::array::<T>(capacity).expect("Allocation too large");

        let new_ptr = unsafe { allocate(new_layout) };

        // If allocation fails, `new_ptr` will be null, in which case we abort.
        let ptr = match NonNull::new(new_ptr as *mut T) {
            Some(p) => p,
            None => handle_alloc_error(new_layout),
        };

        Self { ptr, cap: capacity }
    }

    // Room for `len + additional` elements, and no more. Only reads `len`, so
    // it's fine for `len` to already be past the capacity (the jit bumps the
    // stack's length before asking for room, see "Layout" on `Vec`).
    fn reserve_exact(&mut self, len: usize, additional: usize) {
        let required = len.checked_add(additional).expect("capacity overflow");

        // A zero sized type already has usize::MAX capacity, so required can't
        // exceed it and there's nothing to allocate
        if mem::size_of::<T>() == 0 || required <= self.cap {
            return;
        }

        self.grow_to(required);
    }

    // Like reserve_exact, but at least doubles, so repeated calls are amortized
    fn reserve(&mut self, len: usize, additional: usize) {
        let required = len.checked_add(additional).expect("capacity overflow");

        if mem::size_of::<T>() == 0 || required <= self.cap {
            return;
        }

        // This can't overflow since self.cap <= isize::MAX for a sized T
        self.grow_to(required.max(2 * self.cap));
    }

    // Reallocate to exactly `new_cap` elements, which is more than `self.cap`
    fn grow_to(&mut self, new_cap: usize) {
        debug_assert!(mem::size_of::<T>() != 0 && new_cap > self.cap);

        // `Layout::array` checks that the number of bytes allocated is in
        // 1..=isize::MAX and will error otherwise
        let new_layout = Layout::array::<T>(new_cap).expect("Allocation too large");

        let new_ptr = if self.cap == 0 {
            unsafe { allocate(new_layout) }
        } else {
            let old_layout = Layout::array::<T>(self.cap).unwrap();
            let old_ptr = self.ptr.as_ptr() as *mut u8;
            unsafe { realloc(old_ptr, old_layout, new_layout.size()) }
        };

        self.ptr = match NonNull::new(new_ptr as *mut T) {
            Some(p) => p,
            None => handle_alloc_error(new_layout),
        };
        self.cap = new_cap;
    }

    fn shrink_to_fit(&mut self, len: usize) {
        // A zero sized type has no allocation to hand back
        if mem::size_of::<T>() == 0 || self.cap == 0 || len == self.cap {
            return;
        }

        let old_layout = Layout::array::<T>(self.cap).unwrap();

        // Drop skips cap == 0, so release the block instead of realloc to zero
        if len == 0 {
            unsafe { dealloc(self.ptr.as_ptr() as *mut u8, old_layout) };
            self.ptr = NonNull::dangling();
            self.cap = 0;
            return;
        }

        let new_layout = Layout::array::<T>(len).expect("Allocation too large");
        let new_ptr =
            unsafe { realloc(self.ptr.as_ptr() as *mut u8, old_layout, new_layout.size()) };

        self.ptr = match NonNull::new(new_ptr as *mut T) {
            Some(p) => p,
            None => handle_alloc_error(new_layout),
        };
        self.cap = len;
    }

    fn grow(&mut self) {
        // since we set the capacity to usize::MAX when T has size 0,
        // getting to here necessarily means the Vec is overfull.
        assert!(mem::size_of::<T>() != 0, "capacity overflow");

        // This can't overflow since self.cap <= isize::MAX.
        self.grow_to(if self.cap == 0 { 1 } else { 2 * self.cap });
    }
}

impl<T> Drop for RawVec<T> {
    fn drop(&mut self) {
        let elem_size = mem::size_of::<T>();

        if self.cap != 0 && elem_size != 0 {
            unsafe {
                dealloc(
                    self.ptr.as_ptr() as *mut u8,
                    Layout::array::<T>(self.cap).unwrap(),
                );
            }
        }
    }
}

/// A growable array whose layout the steel jit reads and writes directly.
///
/// # Layout
///
/// Jitted code addresses a `Vec` by field offset, so these are part of the
/// API, checked at compile time and by `tests/layout.rs`:
///
/// - the data pointer is at [`Vec::buf_offset`] (0), the capacity at
///   [`Vec::capacity_offset`] (8) and the length at [`Vec::len_offset`] (16),
///   all `usize` sized, 24 bytes in total on 64 bit targets.
/// - the pointer is never null. It's dangling while nothing is allocated, and
///   always for a zero sized `T`, whose capacity is `usize::MAX`.
/// - `len <= capacity`, except that the jit may bump `len` past the capacity
///   and then call [`Vec::reserve`] or [`Vec::reserve_exact`], which only read
///   the length. In that window only `len`, `capacity` and those two may be
///   called: anything that makes a slice (indexing, iterating, `Deref`) is UB.
/// - the capacity only changes through `push`, `insert`, `extend`, `append`,
///   `reserve`, `reserve_exact`, `grow_capacity` and `shrink_to_fit`. Removing
///   elements (`pop`, `truncate`, `clear`, `drain`, `remove`, `split_off`)
///   never shrinks it, so a pointer loaded before those stays valid.
#[repr(C)]
pub struct Vec<T> {
    buf: RawVec<T>,
    len: usize,
}

impl<T: Clone> Clone for Vec<T> {
    fn clone(&self) -> Self {
        // Only allocate for the elements, not the source's spare capacity, so
        // cloning an empty vector doesn't allocate
        let mut new_vec = Vec::<T>::with_capacity(self.len());

        for x in self.iter() {
            unsafe {
                // x.clone() runs before the write, so if it unwinds len hasn't
                // moved. Bumping len after each write means a panic part way
                // through still drops what was already cloned
                ptr::write(new_vec.ptr().add(new_vec.len), x.clone());
                new_vec.len += 1;
            }
        }

        new_vec
    }
}

impl<T> Vec<T> {
    fn ptr(&self) -> *mut T {
        self.buf.ptr.as_ptr()
    }

    // These shadow the [T] methods reached through Deref. The slice ones only
    // carry provenance over the initialized 0..len range, so anything that
    // shrinks len and then reaches past it (drain, split_off, Drain::drop) would
    // end up outside the pointer's range. Going through RawVec keeps provenance
    // over the whole allocation, like std does.
    pub fn as_ptr(&self) -> *const T {
        self.buf.ptr.as_ptr()
    }

    pub fn as_mut_ptr(&mut self) -> *mut T {
        self.buf.ptr.as_ptr()
    }

    /// Offset of the data pointer (a `*mut T`) in a `Vec`. See "Layout".
    pub const fn buf_offset() -> usize {
        core::mem::offset_of!(Vec<T>, buf) + core::mem::offset_of!(RawVec<T>, ptr)
    }

    /// Offset of the length (a `usize`) in a `Vec`. See "Layout".
    pub const fn len_offset() -> usize {
        core::mem::offset_of!(Vec<T>, len)
    }

    /// Offset of the capacity (a `usize`) in a `Vec`. See "Layout".
    pub const fn capacity_offset() -> usize {
        core::mem::offset_of!(RawVec<T>, cap) + core::mem::offset_of!(Vec<T>, buf)
    }

    // These two shadow the slice methods so reading the length doesn't build a
    // slice, which would be UB while the jit has it past the capacity
    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub fn cap(&self) -> usize {
        self.buf.cap
    }

    pub fn capacity(&self) -> usize {
        self.buf.cap
    }

    pub fn shrink_to_fit(&mut self) {
        self.buf.shrink_to_fit(self.len);
    }

    pub const fn new() -> Self {
        Vec {
            buf: RawVec::new(),
            len: 0,
        }
    }

    /// Doubles the capacity (or makes it 1 when nothing is allocated).
    ///
    /// # Panics
    ///
    /// For a zero sized `T`, whose capacity is already `usize::MAX`, and if
    /// the new size overflows `isize::MAX` bytes.
    pub fn grow_capacity(&mut self) {
        self.buf.grow();
    }

    /// Makes room for at least `additional` more elements, growing to the
    /// larger of what's needed and double the current capacity, so repeated
    /// calls are amortized like `std::vec::Vec::reserve`.
    ///
    /// Only reads the length, see "Layout".
    ///
    /// # Panics
    ///
    /// If the new capacity overflows `usize` or `isize::MAX` bytes.
    pub fn reserve(&mut self, additional: usize) {
        self.buf.reserve(self.len, additional);
    }

    /// Makes room for exactly `additional` more elements if there isn't room
    /// already. Prefer [`Vec::reserve`] when called repeatedly.
    ///
    /// Only reads the length, see "Layout".
    ///
    /// # Panics
    ///
    /// If the new capacity overflows `usize` or `isize::MAX` bytes.
    pub fn reserve_exact(&mut self, additional: usize) {
        self.buf.reserve_exact(self.len, additional);
    }

    pub fn with_capacity(cap: usize) -> Self {
        Self {
            buf: RawVec::with_capacity(cap),
            len: 0,
        }
    }

    /// Builds a vector of `n` bitwise duplicates of `elem`.
    ///
    /// `Clone` on a large enum is a jump table, so cloning per slot keeps a
    /// branch in the fill loop and stops it being vectorized. When a clone would
    /// only copy the bits, this copies them directly and the compiler can turn
    /// it into wide stores.
    ///
    /// # Safety
    ///
    /// Duplicating `elem`'s representation `n` times must be sound. The value
    /// must own no resource, so that neither `Clone` nor `Drop` has any work to
    /// do for it. `elem` is forgotten instead of dropped.
    pub unsafe fn from_elem_bitwise(elem: T, n: usize) -> Self {
        let mut vec = Self::with_capacity(n);

        if n > 0 {
            let ptr = vec.ptr();

            // Safety: with_capacity reserved n slots, and the caller promises a
            // bitwise duplicate of elem is a valid, unowned T.
            unsafe {
                for i in 0..n {
                    ptr::copy_nonoverlapping(&elem as *const T, ptr.add(i), 1);
                }
            }

            vec.len = n;
        }

        core::mem::forget(elem);

        vec
    }

    /// Builds a vector of `n` copies of `elem`.
    ///
    /// Reserves once and fills in place, avoiding the per element capacity
    /// check of `iter::repeat(x).take(n).collect()`.
    pub fn from_elem(elem: T, n: usize) -> Self
    where
        T: Clone,
    {
        let mut vec = Self::with_capacity(n);

        if n > 0 {
            let ptr = vec.ptr();

            // Safety: with_capacity reserved room for n elements. len is bumped
            // after each write, so a panic in T::clone drops the clones written
            // so far (and elem itself) and never uninitialized memory.
            unsafe {
                for i in 0..n - 1 {
                    ptr::write(ptr.add(i), elem.clone());
                    vec.len = i + 1;
                }
                ptr::write(ptr.add(n - 1), elem);
            }

            vec.len = n;
        }

        vec
    }

    pub fn split_off(&mut self, at: usize) -> Self {
        #[cold]
        #[track_caller]
        fn assert_failed(at: usize, len: usize) -> ! {
            panic!("`at` split index (is {at}) should be <= len (is {len})");
        }

        if at > self.len() {
            assert_failed(at, self.len());
        }

        let other_len = self.len - at;
        let mut other = Vec::with_capacity(other_len);

        // Unsafely `set_len` and copy items to `other`.
        unsafe {
            self.set_len(at);
            other.set_len(other_len);

            ptr::copy_nonoverlapping(self.as_ptr().add(at), other.as_mut_ptr(), other.len());
        }
        other
    }

    /// Sets the length without dropping or initializing anything.
    ///
    /// # Safety
    ///
    /// The elements at `old_len..new_len` must be initialized, and the ones at
    /// `new_len..old_len` are forgotten (moved out or leaked) by the caller.
    /// `new_len` must be at most the capacity, unless it's immediately followed
    /// by `reserve`/`reserve_exact` before anything else touches the vector, as
    /// the jit does (see "Layout").
    pub unsafe fn set_len(&mut self, new_len: usize) {
        self.len = new_len;
    }

    pub fn push(&mut self, elem: T) {
        if self.len == self.cap() {
            self.buf.grow();
        }

        unsafe {
            ptr::write(self.ptr().add(self.len), elem);
        }

        // Can't overflow, we'll OOM first.
        self.len += 1;
    }

    pub fn pop(&mut self) -> Option<T> {
        if self.len == 0 {
            None
        } else {
            self.len -= 1;
            unsafe { Some(ptr::read(self.ptr().add(self.len))) }
        }
    }

    pub fn insert(&mut self, index: usize, elem: T) {
        assert!(index <= self.len, "index out of bounds");
        if self.len == self.cap() {
            self.buf.grow();
        }

        unsafe {
            ptr::copy(
                self.ptr().add(index),
                self.ptr().add(index + 1),
                self.len - index,
            );
            ptr::write(self.ptr().add(index), elem);
        }

        self.len += 1;
    }

    pub fn remove(&mut self, index: usize) -> T {
        assert!(index < self.len, "index out of bounds");

        self.len -= 1;

        unsafe {
            let result = ptr::read(self.ptr().add(index));
            ptr::copy(
                self.ptr().add(index + 1),
                self.ptr().add(index),
                self.len - index,
            );
            result
        }
    }

    pub fn drain<R>(&mut self, range: R) -> Drain<'_, T>
    where
        R: RangeBounds<usize>,
    {
        // Memory safety
        //
        // When the Drain is first created, it shortens the length of
        // the source vector to make sure no uninitialized or moved-from elements
        // are accessible at all if the Drain's destructor never gets to run.
        //
        // Drain will ptr::read out the values to remove.
        // When finished, remaining tail of the vec is copied back to cover
        // the hole, and the vector length is restored to the new length.
        //
        let len = self.len();

        fn slice_index_fail(start: usize, end: usize, len: usize) -> ! {
            if start > len {
                panic!(
                    "slice start index is out of range for slice: range start index {start} out of range for slice of length {len}"
                )
            }

            if end > len {
                panic!(
                    "slice end index is out of range for slice: range end index {end} out of range for slice of length {len}",
                )
            }

            if start > end {
                panic!(
                    "slice index start is larger than end: slice index starts at {start} but ends at {end}",
                )
            }

            // Only reachable if the range was a `RangeInclusive` or a
            // `RangeToInclusive`, with `end == len`.
            panic!(
                "slice end index is out of range for slice:  range end index {end} out of range for slice of length {len}",
            )
        }

        pub fn slice_range<R>(range: R, bounds: ops::RangeTo<usize>) -> ops::Range<usize>
        where
            R: ops::RangeBounds<usize>,
        {
            let len = bounds.end;

            let end = match range.end_bound() {
                ops::Bound::Included(&end) if end >= len => slice_index_fail(0, end, len),
                // Cannot overflow because `end < len` implies `end < usize::MAX`.
                ops::Bound::Included(&end) => end + 1,

                ops::Bound::Excluded(&end) if end > len => slice_index_fail(0, end, len),
                ops::Bound::Excluded(&end) => end,
                ops::Bound::Unbounded => len,
            };

            let start = match range.start_bound() {
                ops::Bound::Excluded(&start) if start >= end => slice_index_fail(start, end, len),
                // Cannot overflow because `start < end` implies `start < usize::MAX`.
                ops::Bound::Excluded(&start) => start + 1,

                ops::Bound::Included(&start) if start > end => slice_index_fail(start, end, len),
                ops::Bound::Included(&start) => start,

                ops::Bound::Unbounded => 0,
            };

            ops::Range { start, end }
        }

        let Range { start, end } = slice_range(range, ..len);

        unsafe {
            // set self.vec length's to start, to be safe in case Drain is leaked
            self.set_len(start);
            let range_slice = slice::from_raw_parts(self.as_ptr().add(start), end - start);
            Drain {
                tail_start: end,
                tail_len: len - end,
                iter: range_slice.iter(),
                vec: NonNull::from(self),
            }
        }
    }

    pub fn truncate(&mut self, len: usize) {
        // This is safe because:
        //
        // * the slice passed to `drop_in_place` is valid; the `len > self.len`
        //   case avoids creating an invalid slice, and
        // * the `len` of the vector is shrunk before calling `drop_in_place`,
        //   such that no value will be dropped twice in case `drop_in_place`
        //   were to panic once (if it panics twice, the program aborts).
        unsafe {
            // Note: It's intentional that this is `>` and not `>=`.
            //       Changing it to `>=` has negative performance
            //       implications in some cases. See #78884 for more.
            if len > self.len {
                return;
            }
            let remaining_len = self.len - len;
            let s = ptr::slice_from_raw_parts_mut(self.as_mut_ptr().add(len), remaining_len);
            self.len = len;
            ptr::drop_in_place(s);
        }
    }

    /// Grows to `len` elements, the new ones copies of `value`, or
    /// truncates to `len`. Growth is amortized as in [`Vec::reserve`].
    pub fn resize(&mut self, len: usize, value: T)
    where
        T: Clone,
    {
        if len <= self.len {
            self.truncate(len);
            return;
        }
        self.reserve(len - self.len);
        unsafe {
            let base = self.as_mut_ptr();
            for i in self.len..len {
                base.add(i).write(value.clone());
                // Kept up to date, so a panicking clone leaks nothing
                self.len = i + 1;
            }
        }
    }

    pub fn clear(&mut self) {
        let elems: *mut [T] = &mut self[..];

        // SAFETY:
        // - `elems` comes directly from `as_mut_slice` and is therefore valid.
        // - Setting `self.len` before calling `drop_in_place` means that,
        //   if an element's `Drop` impl panics, the vector's `Drop` impl will
        //   do nothing (leaking the rest of the elements) instead of dropping
        //   some twice.
        unsafe {
            self.len = 0;
            ptr::drop_in_place(elems);
        }
    }

    pub fn append(&mut self, other: &mut Vec<T>) {
        self.extend(other.drain(..))
    }
}

impl<T: fmt::Debug> fmt::Debug for Vec<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&**self, f)
    }
}

impl<A, B> PartialEq<Vec<B>> for Vec<A>
where
    A: PartialEq<B>,
{
    #[inline]
    fn eq(&self, other: &Vec<B>) -> bool {
        self[..] == other[..]
    }
}

impl<T> Eq for Vec<T> where T: Eq {}

impl<T> Drop for Vec<T> {
    fn drop(&mut self) {
        // If an element's Drop panics, keep dropping the rest while unwinding
        // instead of leaking them (a second panic aborts, as in std)
        struct DropRest<'a, T>(&'a mut Vec<T>);

        impl<T> Drop for DropRest<'_, T> {
            fn drop(&mut self) {
                while self.0.pop().is_some() {}
            }
        }

        // Back to front, unlike std. Dropping the slice front to back measured
        // 4-12% more cycles on several interpreter benchmarks (peval, destruc,
        // conform) for the same instructions.
        let rest = DropRest(self);
        while rest.0.pop().is_some() {}
        mem::forget(rest);
        // deallocation is handled by RawVec
    }
}

impl<T> Deref for Vec<T> {
    type Target = [T];
    fn deref(&self) -> &[T] {
        unsafe { core::slice::from_raw_parts(self.ptr(), self.len) }
    }
}

impl<T> DerefMut for Vec<T> {
    fn deref_mut(&mut self) -> &mut [T] {
        unsafe { core::slice::from_raw_parts_mut(self.ptr(), self.len) }
    }
}

impl<T> IntoIterator for Vec<T> {
    type Item = T;
    type IntoIter = IntoIter<T>;
    fn into_iter(self) -> IntoIter<T> {
        let (iter, buf) = unsafe { (RawValIter::new(self.ptr(), self.len), ptr::read(&self.buf)) };

        mem::forget(self);

        IntoIter { iter, _buf: buf }
    }
}

impl<'a, T> IntoIterator for &'a Vec<T> {
    type Item = &'a T;
    type IntoIter = core::slice::Iter<'a, T>;
    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

struct RawValIter<T> {
    start: *const T,
    end: *const T,
    // Remaining elements when T is zero sized. They all live at the same dangling
    // address, so start and end can't track them and the count is kept here.
    zst_remaining: usize,
}

impl<T> RawValIter<T> {
    // `start` is the allocation's own pointer rather than one from a slice, so
    // it keeps the write provenance Drop needs to drop what's left in place
    unsafe fn new(start: *const T, len: usize) -> Self {
        let (end, zst_remaining) = if mem::size_of::<T>() == 0 {
            (start, len)
        } else {
            // add(0) on the dangling pointer of an empty vector is fine
            (unsafe { start.add(len) }, 0)
        };

        RawValIter {
            start,
            end,
            zst_remaining,
        }
    }

    // The elements not yet handed out. Has to be the same allocation's pointer,
    // with mutable provenance, for drop_in_place.
    fn remaining(&self) -> *mut [T] {
        let len = self.size_hint().0;
        let start = if mem::size_of::<T>() == 0 {
            NonNull::<T>::dangling().as_ptr()
        } else {
            self.start as *mut T
        };
        ptr::slice_from_raw_parts_mut(start, len)
    }

    // Hand back one zero sized element, if any are left
    fn next_zst(&mut self) -> Option<T> {
        if self.zst_remaining == 0 {
            return None;
        }

        self.zst_remaining -= 1;
        Some(unsafe { ptr::read(NonNull::<T>::dangling().as_ptr()) })
    }
}

impl<T> Iterator for RawValIter<T> {
    type Item = T;
    fn next(&mut self) -> Option<T> {
        if mem::size_of::<T>() == 0 {
            return self.next_zst();
        }

        if self.start == self.end {
            None
        } else {
            unsafe {
                let old_ptr = self.start;
                self.start = self.start.offset(1);
                Some(ptr::read(old_ptr))
            }
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let elem_size = mem::size_of::<T>();

        let len = if elem_size == 0 {
            self.zst_remaining
        } else {
            (self.end as usize - self.start as usize) / elem_size
        };

        (len, Some(len))
    }
}

impl<T> DoubleEndedIterator for RawValIter<T> {
    fn next_back(&mut self) -> Option<T> {
        if mem::size_of::<T>() == 0 {
            return self.next_zst();
        }

        if self.start == self.end {
            None
        } else {
            unsafe {
                self.end = self.end.offset(-1);
                Some(ptr::read(self.end))
            }
        }
    }
}

pub struct IntoIter<T> {
    _buf: RawVec<T>, // we don't actually care about this. Just need it to live.
    iter: RawValIter<T>,
}

// The raw pointers make these opt-outs by default. It owns its Ts, like std's.
unsafe impl<T: Send> Send for IntoIter<T> {}
unsafe impl<T: Sync> Sync for IntoIter<T> {}

impl<T> IntoIter<T> {
    /// Returns the remaining items of this iterator as a slice.
    pub fn as_slice(&self) -> &[T] {
        unsafe { &*self.iter.remaining() }
    }
}

impl<T> Iterator for IntoIter<T> {
    type Item = T;
    fn next(&mut self) -> Option<T> {
        self.iter.next()
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        self.iter.size_hint()
    }
}

impl<T> DoubleEndedIterator for IntoIter<T> {
    fn next_back(&mut self) -> Option<T> {
        self.iter.next_back()
    }
}

impl<T> ExactSizeIterator for IntoIter<T> {}
impl<T> FusedIterator for IntoIter<T> {}

impl<T: fmt::Debug> fmt::Debug for IntoIter<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("IntoIter").field(&self.as_slice()).finish()
    }
}

impl<T> Drop for IntoIter<T> {
    fn drop(&mut self) {
        // As one slice, so a panicking Drop doesn't leak the rest
        unsafe { ptr::drop_in_place(self.iter.remaining()) }
    }
}

impl<T> Extend<T> for Vec<T> {
    #[inline]
    fn extend<I>(&mut self, iter: I)
    where
        I: IntoIterator<Item = T>,
    {
        let iter = iter.into_iter();
        let hint = iter.size_hint().0;
        if hint > 0 {
            self.reserve(hint);
        }
        for x in iter {
            self.push(x);
        }
    }
}

impl<T> FromIterator<T> for Vec<T> {
    #[inline]
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Vec<T> {
        let mut vec = Vec::new();
        vec.extend(iter);
        vec
    }
}

impl<T> Default for Vec<T> {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shrink_to_fit_releases_spare_capacity() {
        let mut v = Vec::<u64>::with_capacity(64);
        for i in 0..8 {
            v.push(i);
        }
        assert_eq!(v.capacity(), 64);

        v.shrink_to_fit();

        assert_eq!(v.capacity(), 8);
        assert_eq!(v.len(), 8);
        assert_eq!(
            v.iter().copied().collect::<std::vec::Vec<_>>(),
            (0..8).collect::<std::vec::Vec<_>>()
        );
    }

    #[test]
    fn shrink_to_fit_empty_deallocates() {
        let mut v = Vec::<u64>::with_capacity(32);
        v.push(1);
        v.pop();

        v.shrink_to_fit();

        assert_eq!(v.capacity(), 0);
        assert_eq!(v.len(), 0);

        v.push(7);
        assert_eq!(v.pop(), Some(7));
    }

    #[test]
    fn shrink_to_fit_is_a_noop_when_already_exact() {
        let mut v = Vec::<u64>::new();
        v.push(1);
        let cap = v.capacity();
        v.shrink_to_fit();
        assert_eq!(v.capacity(), cap.min(1).max(v.len()));
        assert_eq!(v.len(), 1);
    }

    #[test]
    fn shrink_to_fit_then_grow_keeps_contents() {
        let mut v = Vec::<std::string::String>::with_capacity(16);
        v.push("a".into());
        v.push("b".into());
        v.shrink_to_fit();
        assert_eq!(v.capacity(), 2);

        for i in 0..10 {
            v.push(std::format!("{i}"));
        }

        assert_eq!(v.len(), 12);
        assert_eq!(v[0], "a");
        assert_eq!(v[1], "b");
        assert_eq!(v[11], "9");
    }
}
