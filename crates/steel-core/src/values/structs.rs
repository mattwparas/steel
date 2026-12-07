#![allow(unused)]
#![allow(clippy::type_complexity)]

use crate::steel_vm::primitives::{steel_unbox_mutable, unbox_mutable};
use crate::values::HashMap;
use once_cell::sync::Lazy;
use parking_lot::{Mutex, RwLock};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use smallvec::SmallVec;

use crate::compiler::map::SymbolMap;
use crate::parser::interner::InternedString;
use crate::rerrs::ErrorKind;
use crate::rvals::{
    from_serializable_value, into_serializable_value, Custom, HeapSerializer, SerializableSteelVal,
    SerializationContext, SteelHashMap,
};
use crate::rvals::{FromSteelVal, IntoSteelVal};
use crate::steel_vm::register_fn::RegisterFn;
use crate::throw;
use crate::{
    gc::Gc,
    rvals::{AsRefSteelVal, SRef, SteelString},
};
use crate::{
    rvals::{Result, SteelVal},
    SteelErr,
};
use crate::{steel_vm::builtin::BuiltInModule, stop};
use alloc::sync::Arc;
use core::hash::Hash;
use core::ops::Deref;
use core::sync::atomic::Ordering;
use rustc_hash::FxHashSet;
use std::collections::VecDeque;
use std::{
    cell::{Ref, RefCell},
    rc::Rc,
};

use super::closed::Heap;
use super::functions::BoxedDynFunction;
use super::lists::List;
use super::recycler::Recycle;

enum StringOrMagicNumber {
    String(Rc<String>),
    Magic(usize),
}

// #[derive(Debug)]
pub struct VTableEntry {
    // Get the originating module?
    pub(crate) module: Option<SteelString>,
    pub(crate) name: InternedString,
    pub(crate) properties: Gc<HashMap<SteelVal, SteelVal>>,
    pub(crate) proc: Option<usize>,
    pub(crate) transparent: bool,
    pub(crate) mutable: bool,
    // The fields `equal?` and hashing leave out, from `#:equality-skip`, by
    // index
    pub(crate) equality_skip: Option<Arc<[usize]>>,
}

#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct SendableVTableEntry {
    pub(crate) desc: StructTypeDescriptor,
    pub(crate) module: Option<String>,
    pub(crate) name: InternedString,
    pub(crate) properties: Vec<(crate::rvals::SerializedId, crate::rvals::SerializedId)>,
    pub(crate) proc: Option<usize>,
    pub(crate) transparent: bool,
    pub(crate) mutable: bool,
    // How many fields it has and what they are called, where known. Whoever
    // reads this checks them against the struct type it has by this name.
    pub(crate) field_count: Option<usize>,
    pub(crate) fields: Option<Vec<String>>,
}

/// How the instances of a struct type are laid out.
pub(crate) struct StructShape {
    pub(crate) mutable: bool,
    pub(crate) field_count: Option<usize>,
    pub(crate) fields: Option<Vec<String>>,
}

impl StructShape {
    fn new(entry: &VTableEntry, fields: Option<&SteelVal>, field_count: Option<usize>) -> Self {
        let fields = match fields {
            Some(SteelVal::ListV(names)) => names
                .iter()
                .map(|name| match name {
                    SteelVal::SymbolV(name) | SteelVal::StringV(name) => Some(name.to_string()),
                    _ => None,
                })
                .collect(),
            _ => None,
        };
        StructShape {
            mutable: entry.mutable,
            field_count,
            fields,
        }
    }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub enum StructFunctionType {
    Constructor,
    Predicate,
    GetterProto,
    GetterProtoVec(usize),
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct StructConstructorRefSpec {
    // This isn't any use if we don't have the original context, since
    // we have to map this back to something from the original description
    // of the struct.
    pub descriptor: StructTypeDescriptor,
    pub typ: StructFunctionType,
}

impl VTableEntry {
    pub fn new(name: InternedString, proc: Option<usize>, module: Option<SteelString>) -> Self {
        Self {
            module,
            name,
            proc,
            properties: DEFAULT_PROPERTIES.with(|x| x.clone()),
            transparent: false,
            mutable: false,
            equality_skip: None,
        }
    }
}

/// How `equal?` and hashing treat the instances of a struct type. An opaque
/// struct is only equal to itself. A transparent one is equal to another of
/// the same type whose fields are equal, except the ones in `skip`.
pub(crate) struct StructEquality {
    pub(crate) transparent: bool,
    pub(crate) skip: Option<Arc<[usize]>>,
}

impl StructEquality {
    #[inline]
    pub(crate) fn compares(&self, index: usize) -> bool {
        self.skip.as_ref().is_none_or(|skip| !skip.contains(&index))
    }
}

/// The field indices in a struct's `#:equality-skip` option.
fn equality_skip_of(
    properties: &HashMap<SteelVal, SteelVal>,
    key: &SteelVal,
) -> Option<Arc<[usize]>> {
    match properties.get(key) {
        Some(SteelVal::ListV(indices)) if !indices.is_empty() => Some(
            indices
                .iter()
                .filter_map(|index| match index {
                    SteelVal::IntV(i) if *i >= 0 => Some(*i as usize),
                    _ => None,
                })
                .collect(),
        ),
        _ => None,
    }
}

// If they're built in, we want to package the values alongside the
#[derive(Debug, Clone)]
pub enum Properties {
    BuiltIn,
    Local(Gc<HashMap<SteelVal, SteelVal>>),
}

impl Properties {
    pub fn ptr_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Local(l), Self::Local(r)) => Gc::ptr_eq(l, r),
            (Self::BuiltIn, Self::BuiltIn) => true,
            _ => false,
        }
    }
}

#[derive(Copy, Clone, Debug, Hash, PartialEq, Eq, Serialize, Deserialize, PartialOrd, Ord)]
#[repr(transparent)]
// Wrap the usize, store this and this only. We use this as an index into the VTable.
pub struct StructTypeDescriptor(usize);

#[cfg(test)]
impl StructTypeDescriptor {
    /// A descriptor that names no struct type, for a test that only needs
    /// something to tell two apart by.
    pub(crate) fn for_test(index: usize) -> Self {
        StructTypeDescriptor(index)
    }
}

impl Custom for StructTypeDescriptor {
    fn into_serializable_steelval(&mut self) -> Option<SerializableSteelVal> {
        // Some(SerializableSteelVal::Custom(Box::new(*self)))
        None
    }
}

// How many struct types there are, which is one past the largest key.
steel_parser::process_state! {
    #[state(Remade)]
    static STRUCT_TYPE_COUNT: core::sync::atomic::AtomicUsize = core::sync::atomic::AtomicUsize::new(0);
}

impl StructTypeDescriptor {
    /// The descriptor a `#%struct-type-key` result stands for.
    #[inline]
    pub(crate) fn from_key_value(key: &SteelVal) -> Result<Self> {
        match key {
            SteelVal::IntV(key)
                if *key >= 0 && (*key as usize) < STRUCT_TYPE_COUNT.load(Ordering::Acquire) =>
            {
                Ok(Self(*key as usize))
            }
            _ => stop!(TypeMismatch => "expected a struct type key, found: {}", key),
        }
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn name(&self) -> InternedString {
        VTABLE.with(|x| x.borrow().entries[self.0].name)
    }

    #[cfg(feature = "sync")]
    pub(crate) fn name(&self) -> InternedString {
        STATIC_VTABLE.read().entries[self.0].name
    }

    // TODO: Use inline reference to avoid reference count when getting the fields
    #[cfg(not(feature = "sync"))]
    fn fields(&self) -> SteelVal {
        FIELDS_KEY.with(|key| VTABLE.with(|x| x.borrow().entries[self.0].properties[&key].clone()))
    }

    #[cfg(feature = "sync")]
    fn fields(&self) -> SteelVal {
        STATIC_VTABLE.read().entries[self.0].properties[&STATIC_FIELDS_KEY].clone()
    }

    pub fn key(&self) -> usize {
        self.0
    }

    /// The names of its fields, in order, as the type was declared with
    /// them; empty for a type made without them
    pub(crate) fn field_names(&self) -> Vec<String> {
        // A type made without them (from Rust) has none
        #[cfg(feature = "sync")]
        let fields = STATIC_VTABLE.read().entries[self.0]
            .properties
            .get(&STATIC_FIELDS_KEY)
            .cloned();
        #[cfg(not(feature = "sync"))]
        let fields = FIELDS_KEY
            .with(|key| VTABLE.with(|x| x.borrow().entries[self.0].properties.get(key).cloned()));
        let Some(fields) = fields else {
            return Vec::new();
        };
        // Kept as the quoted list the declaration wrote, or the list itself
        let list = match fields.list() {
            Some(list)
                if list.len() == 2
                    && matches!(list.car(), Some(SteelVal::SymbolV(q)) if q.as_str() == "quote") =>
            {
                list.get(1).and_then(|inner| inner.list().cloned())
            }
            Some(list) => Some(list.clone()),
            None => None,
        };
        list.map(|list| {
            list.iter()
                .map(|field| match field {
                    SteelVal::SymbolV(name) => name.to_string(),
                    other => other.to_string(),
                })
                .collect()
        })
        .unwrap_or_default()
    }

    /// How `equal?` and hashing treat this type's instances. Copied out, so
    /// the table isn't locked while the fields are compared or hashed.
    #[cfg(feature = "sync")]
    pub(crate) fn equality(&self) -> StructEquality {
        let guard = STATIC_VTABLE.read();
        let entry = &guard.entries[self.0];
        StructEquality {
            transparent: entry.transparent,
            skip: entry.equality_skip.clone(),
        }
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn equality(&self) -> StructEquality {
        VTABLE.with(|x| {
            let guard = x.borrow();
            let entry = &guard.entries[self.0];
            StructEquality {
                transparent: entry.transparent,
                skip: entry.equality_skip.clone(),
            }
        })
    }

    /// The descriptor whose `key` this is.
    pub(crate) fn from_key(key: usize) -> Self {
        Self(key)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SerializableUserDefinedStruct {
    // Places in the serialized value's table.
    pub(crate) fields: Vec<crate::rvals::SerializedId>,

    pub(crate) type_descriptor: StructTypeDescriptor,
}

// TODO: Consider using a BiasedRc<FatPointer<[T]>> directly,
// with the type descriptor stored inside this, assuming
// we could store the value in there. Otherwise, this is fine.
//
// Either that, or a shared vector directly could work.
#[derive(Clone, Debug)]
#[repr(C)]
pub struct UserDefinedStruct {
    // Type Descriptor. Use this as an index into the VTable to find anything that we need.
    pub(crate) type_descriptor: StructTypeDescriptor,
    pub(crate) fields: steel_vec::Vec<SteelVal>,
}

/// Tears a struct's fields down without recursing.
///
/// A struct can hold arbitrarily deep values, so dropping the fields in place
/// would recurse as far as the data is deep. This moves them into the shared
/// work list instead.
pub struct StructDropHandler;

impl steel_rc::PackedDropHandler<SteelVal> for StructDropHandler {
    unsafe fn drop_elements(elements: *mut SteelVal, len: usize) {
        if len == 0 {
            return;
        }

        // A box handle's drop is a count decrement, and the last handle hands
        // the contents to the work list itself, so a struct of boxes and
        // immediates, which every mutable struct is, can skip the list.
        let flat = (0..len).all(|i| {
            matches!(
                unsafe { &*elements.add(i) },
                SteelVal::HeapAllocated(_)
                    | SteelVal::IntV(_)
                    | SteelVal::BoolV(_)
                    | SteelVal::CharV(_)
                    | SteelVal::NumV(_)
                    | SteelVal::Void
            )
        });
        if flat {
            for i in 0..len {
                unsafe { core::ptr::drop_in_place(elements.add(i)) };
            }
            return;
        }

        let taken = (0..len).map(|i| unsafe { core::ptr::read(elements.add(i)) });

        if crate::rvals::cycles::drop_fields_iteratively(taken).is_err() {
            // The work list was unavailable; fall back to dropping in place
            for i in 0..len {
                unsafe { core::ptr::drop_in_place(elements.add(i)) };
            }
        }
    }
}

pub type StructStorage = steel_rc::PackedRc<StructTypeDescriptor, SteelVal, StructDropHandler>;

/// The header of a mutable struct, after the count and the field count.
///
/// The descriptor comes first so it sits where an immutable struct keeps its
/// own, and code that addresses a struct directly, like the jit, finds it at
/// one offset for both.
#[repr(C)]
pub struct MutableStructHeader {
    pub(crate) descriptor: StructTypeDescriptor,
    // The heap list the cell belongs to.
    pub(crate) owner: u32,
    // Set by a mark that reached the struct, and on allocation.
    pub(crate) reachable: core::sync::atomic::AtomicBool,
    pub(crate) state: core::sync::atomic::AtomicU8,
}

// The heap can be dropped on one thread while the last handle to a cell is
// dropped on another, so who frees the cell is decided by one exchange of
// its state. The heap swaps in `ORPHAN` and frees the cell only if it was
// `DEAD`. A holder that finds it orphaned frees it.

/// Has handles, or is waiting on the collector to empty it.
pub(crate) const MUTABLE_STRUCT_LIVE: u8 = 0;
/// Emptied, with no handles, and kept by a thread to hand out again.
pub(crate) const MUTABLE_STRUCT_SPARE: u8 = 1;
/// Emptied, with no handles. The heap frees it.
pub(crate) const MUTABLE_STRUCT_DEAD: u8 = 2;
/// The heap that owned the cell is gone, so whoever has the cell frees it.
pub(crate) const MUTABLE_STRUCT_ORPHAN: u8 = 3;

pub struct MutableStructDrop;

impl steel_rc::PackedDropHandler<SteelVal> for MutableStructDrop {
    unsafe fn drop_elements(elements: *mut SteelVal, len: usize) {
        unsafe { StructDropHandler::drop_elements(elements, len) }
    }

    // The heap owns the memory, so the last handle going away empties the
    // struct and leaves the cell for the heap, or for the next allocation.
    unsafe fn keep_block(block: *mut u8) -> bool {
        let cell = MutableStructCell(unsafe {
            core::ptr::NonNull::new_unchecked(block as *mut MutableStructBlock)
        });

        if cell.state() == MUTABLE_STRUCT_ORPHAN {
            return false;
        }

        cell.release_fields();

        crate::values::closed::retire_mutable_struct(cell)
    }
}

pub type MutableStructStorage =
    steel_rc::PackedRc<MutableStructHeader, SteelVal, MutableStructDrop>;

pub(crate) type MutableStructBlock = steel_rc::PackedHeader<MutableStructHeader>;

const _: () = {
    assert!(MutableStructStorage::header_offset() == StructStorage::header_offset());
};

/// A mutable struct's allocation, as the heap sees it: without a count.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(transparent)]
pub(crate) struct MutableStructCell(pub(crate) core::ptr::NonNull<MutableStructBlock>);

unsafe impl Send for MutableStructCell {}
unsafe impl Sync for MutableStructCell {}

impl MutableStructCell {
    #[inline]
    pub(crate) fn header(&self) -> &MutableStructHeader {
        unsafe { &self.0.as_ref().header }
    }

    #[inline]
    pub(crate) fn len(&self) -> usize {
        unsafe { self.0.as_ref().len as usize }
    }

    #[inline]
    fn fields_ptr(&self) -> *mut SteelVal {
        unsafe {
            (self.0.as_ptr() as *mut u8).add(MutableStructStorage::data_offset()) as *mut SteelVal
        }
    }

    #[inline]
    pub(crate) fn state(&self) -> u8 {
        self.header().state.load(Ordering::Acquire)
    }

    #[inline]
    pub(crate) fn set_state(&self, state: u8) {
        self.header().state.store(state, Ordering::Release);
    }

    /// Moves the cell from `from` to `to` unless it has been orphaned. The
    /// cell must not be touched after a move to `DEAD`.
    #[inline]
    pub(crate) fn move_state(&self, from: u8, to: u8) -> bool {
        self.header()
            .state
            .compare_exchange(from, to, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
    }

    /// Marks the cell orphaned and returns the state it was in.
    #[inline]
    pub(crate) fn orphan(&self) -> u8 {
        self.header()
            .state
            .swap(MUTABLE_STRUCT_ORPHAN, Ordering::AcqRel)
    }

    #[inline]
    pub(crate) fn is_reachable(&self) -> bool {
        self.header().reachable.load(Ordering::Relaxed)
    }

    #[inline]
    pub(crate) fn set_reachable(&self, reachable: bool) {
        self.header().reachable.store(reachable, Ordering::Relaxed);
    }

    // Marks and reports whether it was already marked.
    #[inline]
    pub(crate) fn mark_reachable_was_set(&self) -> bool {
        self.header().reachable.swap(true, Ordering::Relaxed)
    }

    // The lock that guards the fields once there is more than one thread. It
    // is a sequence number like `SpinLock`'s: odd while held, and one more for
    // each acquire and release, so a reader can tell whether anything was
    // written while it read.
    #[inline]
    fn sequence(&self) -> &core::sync::atomic::AtomicU32 {
        unsafe { &self.0.as_ref().aux }
    }

    #[inline]
    fn lock(&self) {
        let sequence = self.sequence();
        loop {
            let current = sequence.load(Ordering::Relaxed);
            if current & 1 == 0
                && sequence
                    .compare_exchange_weak(
                        current,
                        current.wrapping_add(1),
                        Ordering::Acquire,
                        Ordering::Relaxed,
                    )
                    .is_ok()
            {
                // See `SpinGuard::new`.
                core::sync::atomic::fence(Ordering::Release);
                return;
            }
            core::hint::spin_loop();
        }
    }

    #[inline]
    fn unlock(&self) {
        // See `SpinGuard::drop`
        let sequence = self.sequence();
        let current = sequence.load(Ordering::Relaxed);
        sequence.store(current.wrapping_add(1), Ordering::Release);
    }

    /// Moves the fields out, leaving void behind. The values are returned so
    /// that nothing is dropped under the lock.
    pub(crate) fn take_fields(&self) -> SmallVec<[SteelVal; 4]> {
        let len = self.len();
        let fields = self.fields_ptr();
        let mut taken = SmallVec::with_capacity(len);

        self.lock();
        for i in 0..len {
            taken.push(unsafe { core::ptr::replace(fields.add(i), SteelVal::Void) });
        }
        self.unlock();

        taken
    }

    /// Empties a struct that has no handles left. A field that holds nothing
    /// is left as it is, since the next `fill` writes over it.
    fn release_fields(&self) {
        let len = self.len();
        let fields = self.fields_ptr();
        let mut taken: SmallVec<[SteelVal; 4]> = SmallVec::new();

        self.lock();
        for i in 0..len {
            let field = unsafe { &mut *fields.add(i) };
            if !matches!(
                field,
                SteelVal::Void
                    | SteelVal::IntV(_)
                    | SteelVal::BoolV(_)
                    | SteelVal::CharV(_)
                    | SteelVal::NumV(_)
            ) {
                taken.push(core::mem::replace(field, SteelVal::Void));
            }
        }
        self.unlock();

        for value in taken {
            crate::values::closed::HeapAble::release(value);
        }
    }

    /// The fields, for the marker. The mutators are stopped while it runs.
    #[inline]
    pub(crate) unsafe fn fields_unlocked<'a>(&self) -> &'a [SteelVal] {
        unsafe { core::slice::from_raw_parts(self.fields_ptr(), self.len()) }
    }

    /// A new cell holding `fields`, and the first handle to it.
    pub(crate) fn allocate(
        descriptor: StructTypeDescriptor,
        owner: u32,
        fields: impl ExactSizeIterator<Item = SteelVal>,
    ) -> (Self, MutableStructRef) {
        let handle = MutableStructRef(MutableStructStorage::new(
            MutableStructHeader {
                descriptor,
                owner,
                reachable: core::sync::atomic::AtomicBool::new(true),
                state: core::sync::atomic::AtomicU8::new(MUTABLE_STRUCT_LIVE),
            },
            fields,
        ));

        (handle.cell(), handle)
    }

    /// The first handle to a cell that has none, filled with `fields`.
    ///
    /// # Safety
    /// The cell has no handles and was emptied, and nothing else is using
    /// it.
    pub(crate) unsafe fn fill(
        &self,
        descriptor: StructTypeDescriptor,
        fields: impl Iterator<Item = SteelVal>,
    ) -> MutableStructRef {
        unsafe {
            core::ptr::addr_of_mut!((*self.0.as_ptr()).header.descriptor).write(descriptor);
        }
        let slots = self.fields_ptr();
        for (i, value) in fields.enumerate() {
            debug_assert!(i < self.len());
            unsafe { slots.add(i).write(value) };
        }
        self.set_reachable(true);
        self.set_state(MUTABLE_STRUCT_LIVE);

        MutableStructRef(unsafe { MutableStructStorage::revive(self.0.as_ptr()) })
    }

    /// # Safety
    /// The cell has no handles and nothing else points at it.
    pub(crate) unsafe fn free(self) {
        unsafe { MutableStructStorage::free_raw(self.0.as_ptr()) }
    }
}

/// A handle to a mutable struct.
///
/// Laid out like [`StructRef`], one allocation with the fields inline, but the
/// fields can be assigned, so a struct can end up in a cycle. The heap keeps a
/// list of every one and collects those that a mark doesn't reach. A handle
/// is counted like any other, and the last one going away empties the struct
/// on the spot.
#[derive(Clone)]
#[repr(transparent)]
pub struct MutableStructRef(MutableStructStorage);

impl MutableStructRef {
    #[inline]
    pub(crate) fn cell(&self) -> MutableStructCell {
        MutableStructCell(unsafe {
            core::ptr::NonNull::new_unchecked(self.0.as_raw() as *mut MutableStructBlock)
        })
    }

    #[inline]
    pub fn as_ptr(&self) -> *const u8 {
        self.0.as_raw() as *const u8
    }

    #[inline]
    pub fn ptr_eq(&self, other: &Self) -> bool {
        self.0.ptr_eq(&other.0)
    }

    #[inline]
    pub fn strong_count(&self) -> usize {
        self.0.meta().strong_count()
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.0.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    #[inline]
    pub fn descriptor(&self) -> StructTypeDescriptor {
        self.0.header().descriptor
    }

    #[inline]
    pub fn name(&self) -> InternedString {
        self.descriptor().name()
    }

    #[inline]
    pub fn is_transparent(&self) -> bool {
        self.get_property(&STATIC_TRANSPARENT_KEY)
            .and_then(|x| x.as_bool())
            .unwrap_or_default()
    }

    pub(crate) fn get_property(&self, val: &SteelVal) -> Option<SteelVal> {
        STATIC_VTABLE.read().entries[self.descriptor().0]
            .properties
            .get(val)
            .cloned()
    }

    // Runs `f` on the fields, under the struct's lock once there is more
    // than one thread. `f` must not drop a field, since a drop can run code
    // that comes back to the same struct.
    #[inline]
    fn with_fields<R>(&self, f: impl FnOnce(&mut [SteelVal]) -> R) -> R {
        crate::values::closed::leave_safepoint_for_cells();

        let cell = self.cell();
        let fields = unsafe { core::slice::from_raw_parts_mut(cell.fields_ptr(), cell.len()) };

        if !crate::values::closed::cells_shared() {
            return f(fields);
        }

        cell.lock();
        let result = f(fields);
        cell.unlock();
        result
    }

    /// The field at `index`, read under the lock when other threads are
    /// running. Primitives run at a safepoint, where `read_shared` is not
    /// safe.
    #[inline]
    pub fn get_index(&self, index: usize) -> Option<SteelVal> {
        let cell = self.cell();
        if index >= cell.len() {
            return None;
        }

        if !crate::values::closed::cells_shared() {
            return Some(unsafe { &*cell.fields_ptr().add(index) }.clone());
        }

        self.get_index_locked(index)
    }

    /// The field at `index`, which the struct must have, with a reference
    /// taken, while other threads may be writing the struct. The read is
    /// checked against the struct's sequence number and only takes the lock
    /// if a write got in the way. Must not be called from a primitive,
    /// which runs at a safepoint.
    #[inline(always)]
    pub(crate) unsafe fn read_shared(&self, index: usize) -> SteelVal {
        let cell = self.cell();
        let sequence = cell.sequence();

        let before = sequence.load(Ordering::Acquire);
        if before & 1 == 0 {
            let field =
                unsafe { crate::values::closed::read_unsteady(cell.fields_ptr().add(index)) };
            // See `SpinLock::sequence_after_read`.
            core::sync::atomic::fence(Ordering::Acquire);
            if sequence.load(Ordering::Relaxed) == before {
                return (*field).clone();
            }
        }

        self.get_index_locked(index).unwrap_or(SteelVal::Void)
    }

    #[inline(never)]
    fn get_index_locked(&self, index: usize) -> Option<SteelVal> {
        self.with_fields(|fields| fields.get(index).cloned())
    }

    /// Stores `value` and returns what the field held.
    #[inline]
    pub fn set_index(&self, index: usize, value: SteelVal) -> Option<SteelVal> {
        self.with_fields(|fields| {
            fields
                .get_mut(index)
                .map(|slot| core::mem::replace(slot, value))
        })
        .map(crate::values::closed::retire_swapped)
    }

    /// A copy of the fields as they are now.
    pub fn fields(&self) -> SmallVec<[SteelVal; 4]> {
        self.with_fields(|fields| fields.iter().cloned().collect())
    }

    /// The field that holds the procedure an applicable struct runs.
    pub(crate) fn maybe_proc(&self) -> Option<SteelVal> {
        let index = STATIC_VTABLE.read().entries[self.descriptor().0].proc?;
        self.get_index(index)
    }

    pub(crate) fn is_reachable(&self) -> bool {
        self.cell().is_reachable()
    }

    /// The fields, read back from the pointer `as_ptr` returns.
    ///
    /// # Safety
    /// `ptr` came from a live handle, and the mutators are stopped.
    #[inline]
    pub unsafe fn fields_from_ptr<'a>(ptr: *const u8) -> &'a [SteelVal] {
        unsafe { MutableStructStorage::slice_from_raw(ptr as *const MutableStructBlock) }
    }

    /// # Safety
    ///
    /// As for `steel_rc::PackedRc::fast_decrement_post_ref_count_dec`.
    #[inline]
    pub unsafe fn fast_decrement_post_ref_count_dec(&mut self) {
        unsafe { self.0.fast_decrement_post_ref_count_dec() }
    }

    #[inline]
    pub fn raw_slow_increment(&mut self) {
        self.0.raw_slow_increment()
    }

    /// # Safety
    ///
    /// As for `steel_rc::PackedRc::raw_slow_decrement`.
    #[inline]
    pub unsafe fn raw_slow_decrement(&mut self) {
        unsafe { self.0.raw_slow_decrement() }
    }
}

impl core::fmt::Debug for MutableStructRef {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "({}", self.name())?;
        for field in self.fields() {
            write!(f, " {:?}", field)?;
        }
        write!(f, ")")
    }
}

/// A handle to a struct value.
///
/// One allocation holding the type descriptor, the field count and the fields
/// inline, addressed by a thin pointer. It fits in a pointer sized `SteelVal`
/// payload, and reading a field is a single load with no separate buffer to
/// go through.
#[derive(Clone)]
#[repr(transparent)]
pub struct StructRef(StructStorage);

impl StructRef {
    #[inline]
    pub fn from_parts(
        descriptor: StructTypeDescriptor,
        fields: impl ExactSizeIterator<Item = SteelVal>,
    ) -> Self {
        Self(StructStorage::new(descriptor, fields))
    }

    #[inline]
    pub fn new(value: UserDefinedStruct) -> Self {
        let descriptor = value.descriptor();
        let fields: Vec<SteelVal> = value.fields().to_vec();

        Self::from_parts(descriptor, fields.into_iter())
    }

    /// A mutable view of the fields, when this is the only reference.
    #[inline]
    pub fn get_mut(&mut self) -> Option<&mut [SteelVal]> {
        self.0.get_mut()
    }

    /// Moves the fields out if nothing else holds this struct.
    #[inline]
    pub fn take_fields_if_unique(&mut self) -> Option<Vec<SteelVal>> {
        let fields = self.0.get_mut()?;

        Some(
            fields
                .iter_mut()
                .map(|slot| core::mem::replace(slot, SteelVal::Void))
                .collect(),
        )
    }

    /// A separate allocation with the same descriptor and fields.
    #[inline]
    pub fn deep_clone(&self) -> Self {
        Self(self.0.deep_clone())
    }

    #[inline]
    pub fn as_ptr(&self) -> *const u8 {
        self.0.as_raw() as *const u8
    }

    /// The fields behind a raw pointer previously taken from [`Self::as_ptr`].
    ///
    /// # Safety
    ///
    /// The struct must still be live.
    #[inline]
    pub unsafe fn fields_from_ptr<'a>(ptr: *const u8) -> &'a [SteelVal] {
        unsafe { StructStorage::slice_from_raw(ptr as *const _) }
    }

    #[inline]
    pub fn strong_count(&self) -> usize {
        self.0.meta().strong_count()
    }

    #[inline]
    pub fn ptr_eq(&self, other: &Self) -> bool {
        self.0.ptr_eq(&other.0)
    }

    /// # Safety
    ///
    /// As for `steel_rc::PackedRc::fast_decrement_post_ref_count_dec`.
    #[inline]
    pub unsafe fn fast_decrement_post_ref_count_dec(&mut self) {
        unsafe { self.0.fast_decrement_post_ref_count_dec() }
    }

    #[inline]
    pub fn raw_slow_increment(&mut self) {
        self.0.raw_slow_increment()
    }

    /// # Safety
    ///
    /// As for `steel_rc::PackedRc::raw_slow_decrement`.
    #[inline]
    pub unsafe fn raw_slow_decrement(&mut self) {
        unsafe { self.0.raw_slow_decrement() }
    }

    #[inline]
    pub fn fields(&self) -> &[SteelVal] {
        self.0.as_slice()
    }

    #[inline]
    pub fn descriptor(&self) -> StructTypeDescriptor {
        *self.0.header()
    }

    #[inline]
    pub fn name(&self) -> InternedString {
        self.descriptor().name()
    }

    #[inline]
    pub fn is_transparent(&self) -> bool {
        self.get(&TRANSPARENT_KEY.with(|x| x.clone()))
            .and_then(|x| x.as_bool())
            .unwrap_or_default()
    }

    #[inline]
    pub fn get_index(&self, index: usize) -> Option<&SteelVal> {
        self.fields().get(index)
    }

    #[inline]
    pub fn get_mut_index(&self, index: usize) -> Option<SteelVal> {
        self.fields()
            .get(index)
            .cloned()
            .map(|x| steel_unbox_mutable(&[x]).unwrap())
    }

    #[inline]
    pub fn set_index(&self, index: usize, value: SteelVal) {
        if let Some(SteelVal::HeapAllocated(s)) = self.fields().get(index) {
            s.set_and_return(value);
        }
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn get(&self, val: &SteelVal) -> Option<SteelVal> {
        VTABLE.with(|x| {
            x.borrow().entries[self.descriptor().0]
                .properties
                .get(val)
                .cloned()
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn get(&self, val: &SteelVal) -> Option<SteelVal> {
        STATIC_VTABLE.read().entries[self.descriptor().0]
            .properties
            .get(val)
            .cloned()
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn maybe_proc(&self) -> Option<&SteelVal> {
        VTABLE
            .with(|x| x.borrow().entries[self.descriptor().0].proc)
            .map(|s| &self.fields()[s])
    }

    #[cfg(feature = "sync")]
    pub(crate) fn maybe_proc(&self) -> Option<&SteelVal> {
        STATIC_VTABLE.read().entries[self.descriptor().0]
            .proc
            .map(|s| &self.fields()[s])
    }

    #[inline]
    pub(crate) fn is_ok(&self) -> bool {
        self.descriptor() == *STATIC_OK_DESCRIPTOR
    }

    #[inline]
    pub(crate) fn is_err(&self) -> bool {
        self.descriptor() == *STATIC_ERR_DESCRIPTOR
    }
}

impl core::fmt::Debug for StructRef {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "({}", self.name())?;
        for value in self.fields() {
            write!(f, " {:?}", value)?;
        }
        write!(f, ")")
    }
}

impl core::fmt::Display for StructRef {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "({}", self.name())?;
        for value in self.fields() {
            write!(f, " {}", value)?;
        }
        write!(f, ")")
    }
}

// Equal and hashed as `equal?` sees them. See `StructEquality`.
impl PartialEq for StructRef {
    fn eq(&self, other: &Self) -> bool {
        self.ptr_eq(other)
            || fields_equal(
                self.descriptor(),
                self.fields(),
                other.descriptor(),
                other.fields(),
            )
    }
}

/// Whether two structs are `equal?`, given their types and fields. Neither is
/// the other.
fn fields_equal(
    left: StructTypeDescriptor,
    left_fields: &[SteelVal],
    right: StructTypeDescriptor,
    right_fields: &[SteelVal],
) -> bool {
    if left != right || left_fields.len() != right_fields.len() {
        return false;
    }
    let equality = left.equality();
    equality.transparent
        && left_fields
            .iter()
            .zip(right_fields)
            .enumerate()
            .all(|(i, (l, r))| !equality.compares(i) || l == r)
}

/// Hashes a struct as `equal?` sees it, `identity` standing for the struct
/// itself.
fn hash_struct<H: std::hash::Hasher>(
    descriptor: StructTypeDescriptor,
    fields: &[SteelVal],
    identity: usize,
    state: &mut H,
) {
    let equality = descriptor.equality();
    if !equality.transparent {
        identity.hash(state);
        return;
    }
    descriptor.hash(state);
    for (i, field) in fields.iter().enumerate() {
        if equality.compares(i) {
            field.hash(state);
        }
    }
}

impl Eq for StructRef {}

impl Hash for StructRef {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        hash_struct(
            self.descriptor(),
            self.fields(),
            self.as_ptr() as usize,
            state,
        )
    }
}

impl core::fmt::Pointer for StructRef {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        core::fmt::Pointer::fmt(&self.as_ptr(), f)
    }
}

impl UserDefinedStruct {
    pub fn name(&self) -> InternedString {
        self.type_descriptor.name()
    }

    pub fn is_transparent(&self) -> bool {
        self.get(&TRANSPARENT_KEY.with(|x| x.clone()))
            .and_then(|x| x.as_bool())
            .unwrap_or_default()
    }

    /// The struct's fields.
    ///
    /// Everything outside this type goes through here instead of touching the
    /// storage, so the representation can change.
    #[inline]
    pub fn fields(&self) -> &[SteelVal] {
        &self.fields
    }

    /// The fields, mutably. Only valid where the caller holds the struct uniquely.
    #[inline]
    pub fn fields_mut(&mut self) -> &mut [SteelVal] {
        &mut self.fields
    }

    /// Takes the fields out, leaving the struct empty. Used by the iterative
    /// drop path, which moves them into a work list instead of dropping in place.
    #[inline]
    pub fn take_fields(&mut self) -> impl Iterator<Item = SteelVal> + '_ {
        self.fields.drain(..)
    }

    #[inline]
    pub fn descriptor(&self) -> StructTypeDescriptor {
        self.type_descriptor
    }

    pub fn get_index(&self, index: usize) -> Option<&SteelVal> {
        self.fields.get(index)
    }

    pub fn get_mut_index(&self, index: usize) -> Option<SteelVal> {
        self.fields
            .get(index)
            .cloned()
            .map(|x| steel_unbox_mutable(&[x]).unwrap())
    }

    // This only works if the underlying value is a box
    pub fn set_index(&self, index: usize, value: SteelVal) {
        let inner = self.fields.get(index);

        if let Some(SteelVal::HeapAllocated(s)) = inner {
            s.set_and_return(value);
        }
    }
}

// TODO: This could blow the stack for big trees...
impl PartialEq for UserDefinedStruct {
    fn eq(&self, other: &Self) -> bool {
        core::ptr::eq(self, other)
            || fields_equal(
                self.type_descriptor,
                &self.fields,
                other.type_descriptor,
                &other.fields,
            )
    }
}

impl Hash for UserDefinedStruct {
    fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
        hash_struct(
            self.type_descriptor,
            &self.fields,
            self as *const Self as usize,
            state,
        )
    }
}

impl core::fmt::Display for UserDefinedStruct {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        if self
            .get(&SteelVal::KeywordV(SteelString::from("transparent")))
            .is_some()
        {
            write!(f, "({}", self.type_descriptor.name())?;
            // for i in 0..self.len - 1 {
            //     write!(f, " {}", self.fields[i])?;
            // }

            for i in self.fields.iter() {
                write!(f, " {}", i)?;
            }

            write!(f, ")")
        } else {
            write!(f, "({})", self.name())
        }
    }
}

impl UserDefinedStruct {
    fn new(type_descriptor: StructTypeDescriptor, raw_fields: &[SteelVal]) -> Self {
        let fields = raw_fields.into_iter().cloned().collect();

        Self {
            fields,
            type_descriptor,
        }
    }

    pub fn new_iter(
        type_descriptor: StructTypeDescriptor,
        args: impl Iterator<Item = SteelVal>,
    ) -> Self {
        Self {
            fields: args.collect(),
            type_descriptor,
        }
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn get(&self, val: &SteelVal) -> Option<SteelVal> {
        VTABLE.with(|x| {
            x.borrow().entries[self.type_descriptor.0]
                .properties
                .get(val)
                .cloned()
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn get(&self, val: &SteelVal) -> Option<SteelVal> {
        STATIC_VTABLE.read().entries[self.type_descriptor.0]
            .properties
            .get(val)
            .cloned()
    }

    #[inline(always)]
    fn new_ok<T: IntoSteelVal>(value: T) -> Result<SteelVal> {
        if cfg!(feature = "sync") {
            UserDefinedStruct::constructor_thunk(1, *STATIC_OK_DESCRIPTOR)(
                &[value.into_steelval()?],
            )
        } else {
            OK_CONSTRUCTOR.with(|x| x(&[value.into_steelval()?]))
        }
    }

    #[inline(always)]
    fn new_err<T: IntoSteelVal>(value: T) -> Result<SteelVal> {
        if cfg!(feature = "sync") {
            UserDefinedStruct::constructor_thunk(1, *STATIC_ERR_DESCRIPTOR)(&[
                value.into_steelval()?
            ])
        } else {
            ERR_CONSTRUCTOR.with(|x| x(&[value.into_steelval()?]))
        }
    }

    // TODO: This doesn't particularly play nice with dynamic libraries. Should probably just assign some IDs
    // to these structs and use them that way
    #[inline(always)]
    fn is_ok(&self) -> bool {
        self.type_descriptor.name() == *OK_RESULT_LABEL
    }

    #[inline(always)]
    fn is_err(&self) -> bool {
        self.type_descriptor.name() == *ERR_RESULT_LABEL
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn maybe_proc(&self) -> Option<&SteelVal> {
        VTABLE.with(|x| {
            x.borrow().entries[self.type_descriptor.0]
                .proc
                .as_ref()
                .map(|s| &self.fields[*s])
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn maybe_proc(&self) -> Option<&SteelVal> {
        STATIC_VTABLE.read().entries[self.type_descriptor.0]
            .proc
            .as_ref()
            .map(|s| &self.fields[*s])
    }

    fn new_with_options(
        properties: Properties,
        type_descriptor: StructTypeDescriptor,
        rest: &[SteelVal],
    ) -> Self {
        // let mut fields: Recycle<Vec<_>> = Recycle::new_with_capacity(rest.len());
        // fields.extend_from_slice(rest);

        // let mut fields: Recycle<SmallVec<[_; 4]>> = Recycle::new_with_capacity(rest.len());
        // fields.extend(rest.iter().cloned());

        let fields = rest.into_iter().cloned().collect();

        Self {
            fields,
            type_descriptor,
        }
    }

    fn constructor_thunk(
        len: usize,
        descriptor: StructTypeDescriptor,
    ) -> impl Fn(&[SteelVal]) -> Result<SteelVal> {
        move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != len {
                let error_message = format!(
                    "{} expected {} arguments, found {}",
                    descriptor.name(),
                    len,
                    args.len(),
                );
                stop!(ArityMismatch => error_message);
            }

            Ok(SteelVal::CustomStruct(StructRef::from_parts(
                descriptor,
                args.iter().cloned(),
            )))
        }
    }

    fn constructor_with_options(len: usize, descriptor: StructTypeDescriptor) -> SteelVal {
        let f = move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != len {
                let error_message = format!(
                    "{} expected {} arguments, found {}",
                    descriptor.name().clone(),
                    len,
                    args.len(),
                );
                stop!(ArityMismatch => error_message);
            }

            Ok(SteelVal::CustomStruct(StructRef::from_parts(
                descriptor,
                args.iter().cloned(),
            )))
        };

        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
            Arc::new(f),
            Some(descriptor.name().resolve().to_string().into()),
            Some(len as _),
        )))
    }

    fn constructor(
        name: InternedString,
        len: usize,
        type_descriptor: StructTypeDescriptor,
    ) -> SteelVal {
        let f = move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != len {
                let error_message = format!(
                    "{} expected {} arguments, found {}",
                    name.clone(),
                    len,
                    args.len(),
                );
                stop!(ArityMismatch => error_message);
            }

            let new_struct = UserDefinedStruct::new(type_descriptor, args);

            Ok(SteelVal::CustomStruct(StructRef::new(new_struct)))
        };

        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
            Arc::new(f),
            Some(name.resolve().to_string().into()),
            Some(len as _),
        )))
    }

    fn predicate(descriptor: StructTypeDescriptor) -> SteelVal {
        let f = move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != 1 {
                let error_message = format!(
                    "{}? expected one argument, found {}",
                    descriptor.name(),
                    args.len()
                );
                stop!(ArityMismatch => error_message);
            }
            Ok(SteelVal::BoolV(match &args[0] {
                SteelVal::CustomStruct(my_struct) if my_struct.descriptor() == descriptor => true,
                SteelVal::MutableStruct(my_struct) if my_struct.descriptor() == descriptor => true,
                _ => false,
            }))
        };

        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
            Arc::new(f),
            Some(descriptor.name().resolve().to_string().into()),
            Some(1),
        )))
    }

    fn getter_prototype(descriptor: StructTypeDescriptor) -> SteelVal {
        let f = move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != 2 {
                stop!(ArityMismatch => format!("{} expected two arguments", descriptor.name()));
            }

            let steel_struct = &args[0];
            let idx = &args[1];

            match (steel_struct, idx) {
                (SteelVal::CustomStruct(s), SteelVal::IntV(idx)) => {
                    if s.descriptor() != descriptor {
                        stop!(TypeMismatch => format!("Struct getter expected {}, found {:?}, {:?}", descriptor.name(), &s, &steel_struct));
                    }

                    if *idx < 0 {
                        stop!(Generic => "struct-ref expected a non negative index");
                    }

                    s.fields().get(*idx as usize).cloned().ok_or_else(
                        throw!(Generic => "struct-ref: {} - index out of bounds: {}", s.name(), idx),
                    )
                }
                _ => {
                    let error_message = format!(
                        "{} accessor expected a struct and an int, found: {} and {}",
                        descriptor.name(),
                        steel_struct,
                        idx
                    );
                    stop!(TypeMismatch => error_message)
                }
            }
        };

        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
            Arc::new(f),
            Some(descriptor.name().resolve().to_string().into()),
            Some(2),
        )))
    }

    fn getter_prototype_index(descriptor: StructTypeDescriptor, index: usize) -> SteelVal {
        let f = move |args: &[SteelVal]| -> Result<SteelVal> {
            if args.len() != 1 {
                stop!(ArityMismatch => "struct-ref expected one argument");
            }

            let steel_struct = &args[0];

            match &steel_struct {
                SteelVal::CustomStruct(s) => {
                    if s.descriptor() != descriptor {
                        stop!(TypeMismatch => format!("Struct getter expected {}, found {:?}, {:?}", descriptor.name(), &s, &steel_struct));
                    }

                    s.fields()
                        .get(index)
                        .cloned()
                        .ok_or_else(throw!(Generic => "struct-ref: {} - index out of bounds: {}", s.name(), index))
                }
                _ => {
                    let error_message = format!(
                        "{} expected a struct and an int, found: {} and {}",
                        descriptor.name(),
                        steel_struct,
                        index
                    );
                    stop!(TypeMismatch => error_message)
                }
            }
        };

        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
            Arc::new(f),
            Some(descriptor.name().resolve().to_string().into()),
            Some(1),
        )))
    }
}

// Update the given struct in place, without having to allocate a new one
// This in practice should yield some nice performance
pub fn struct_update_primitive(args: &mut [SteelVal]) -> Result<SteelVal> {
    if let Some((SteelVal::CustomStruct(s), fields)) = args.split_first_mut() {
        let mut fields = fields.iter_mut();

        let struct_fields = s.descriptor().fields();

        let struct_fields_list = struct_fields
            .list()
            .ok_or_else(throw!(TypeMismatch => "struct fields are not a list!"))?;

        // Fast path, we have less than 5 pairs of keys to change. Past that
        // we'll have to use some heap allocations
        let mut fields_to_update = smallvec::SmallVec::<[(usize, &mut SteelVal); 5]>::new();

        match s.get_mut() {
            Some(s) => {
                populate_fields_offsets(fields, struct_fields_list, &mut fields_to_update)?;

                for (idx, value) in fields_to_update {
                    core::mem::swap(&mut s[idx], value);
                }

                Ok(core::mem::replace(&mut args[0], SteelVal::Void))
            }

            None => {
                let mut copy = s.deep_clone();
                populate_fields_offsets(fields, struct_fields_list, &mut fields_to_update)?;

                // Freshly allocated, so nothing else can be holding it
                if let Some(slots) = copy.get_mut() {
                    for (idx, value) in fields_to_update {
                        core::mem::swap(&mut slots[idx], value);
                    }
                }

                Ok(SteelVal::CustomStruct(copy))
            }
        }
    } else if let Some((SteelVal::MutableStruct(s), fields)) = args.split_first_mut() {
        let struct_fields = s.descriptor().fields();

        let struct_fields_list = struct_fields
            .list()
            .ok_or_else(throw!(TypeMismatch => "struct fields are not a list!"))?;

        let mut fields_to_update = smallvec::SmallVec::<[(usize, &mut SteelVal); 5]>::new();
        populate_fields_offsets(fields.iter_mut(), struct_fields_list, &mut fields_to_update)?;

        // The copy gets its own fields. Assigning one of them leaves the
        // original alone.
        let mut values = s.fields();
        for (idx, value) in fields_to_update {
            if let Some(slot) = values.get_mut(idx) {
                core::mem::swap(slot, value);
            }
        }

        Ok(SteelVal::MutableStruct(
            crate::values::closed::detached_mutable_struct(
                s.descriptor(),
                s.cell().header().owner,
                values.into_iter(),
            ),
        ))
    } else {
        stop!(TypeMismatch => "struct-copy expects a struct in the first position, found: {:?}", args);
    }
}

fn populate_fields_offsets<'a>(
    mut fields: core::slice::IterMut<'a, SteelVal>,
    struct_fields_list: &List<SteelVal>,
    fields_to_update: &mut smallvec::SmallVec<[(usize, &'a mut SteelVal); 5]>,
) -> Result<()> {
    loop {
        match (fields.next(), fields.next()) {
            (Some(key), Some(value)) => {
                // check all of the struct offsets first, otherwise roll back the applied changes to the struct?
                let struct_offset = struct_fields_list
                    .iter()
                    .enumerate()
                    .find(|(index, element)| *element == key)
                    .ok_or_else(throw!(Generic => "field not found on struct: {}", key))?;

                fields_to_update.push((struct_offset.0, value));
            }
            (None, None) => break,
            _ => {
                stop!(ArityMismatch => "struct-update must have a value for every key!");
            }
        }
    }

    Ok(())
}

pub fn make_struct_type(args: &[SteelVal]) -> Result<SteelVal> {
    if !(args.len() == 2 || args.len() == 3) {
        stop!(ArityMismatch => "make-struct-type expects 2 or 3 args, found: {}", args.len())
    }

    // Convert the string into an Arc'd string - this now makes the generated functions
    // thread safe.
    let SteelVal::SymbolV(name) = &args[0] else {
        stop!(TypeMismatch => format!("make-struct-type expected a symbol for the name, found: {}", &args[0]));
    };

    let SteelVal::IntV(field_count) = &args[1] else {
        stop!(TypeMismatch => format!("make-struct-type expected an integer for the field count, found: {}", &args[0]));
    };

    let relative_module = args.get(2).and_then(|x| x.as_string()).cloned();

    let (
        struct_type_descriptor,
        struct_constructor,
        struct_predicate,
        getter_prototype,
        getter_prototypes,
    ) = make_struct_type_inner(name.as_str(), *field_count as usize, relative_module);

    Ok(SteelVal::ListV(
        vec![
            // Convert this into a descriptor before we're done
            struct_type_descriptor.into_steelval().unwrap(),
            struct_constructor,
            struct_predicate,
            getter_prototype,
            getter_prototypes,
            // struct_type_descriptor,
        ]
        .into(),
    ))
}

pub fn make_struct_singleton(name: &str) -> (SteelVal, StructTypeDescriptor) {
    let (descriptor, _, _, _, _) = make_struct_type_inner(name, 0, None);

    let instance = UserDefinedStruct::new(descriptor, &[]);

    (SteelVal::CustomStruct(StructRef::new(instance)), descriptor)
}

// TODO: Insider this in the VTable entry so that
// it can be fetched for images later
struct SteelStructTypePayload {
    constructor: SteelVal,
    predicate: SteelVal,
    getter_prototype: SteelVal,
    getter_prototypes: Vec<SteelVal>,
}

steel_parser::process_state! {
    #[state(Remade)]
    #[cfg(feature = "sync")]
    static STRUCT_MAP: Lazy<Mutex<FxHashMap<StructTypeDescriptor, SteelStructTypePayload>>> =
        Lazy::new(|| Mutex::new(Default::default()));
}

#[cfg(feature = "sync")]
pub fn fetch_from_type_map(
    StructConstructorRefSpec { descriptor, typ }: StructConstructorRefSpec,
) -> Option<SteelVal> {
    let guard = STRUCT_MAP.lock();

    let payload = guard.get(&descriptor)?;

    match typ {
        StructFunctionType::Constructor => Some(payload.constructor.clone()),
        StructFunctionType::Predicate => Some(payload.predicate.clone()),
        StructFunctionType::GetterProto => Some(payload.getter_prototype.clone()),
        StructFunctionType::GetterProtoVec(index) => payload.getter_prototypes.get(index).cloned(),
    }
}

steel_parser::process_state! {
    #[state(Remade)]
    thread_local! {
        #[cfg(not(feature = "sync"))]
        static STRUCT_MAP: RefCell<FxHashMap<StructTypeDescriptor, SteelStructTypePayload>> =
            RefCell::new(Default::default());
    }
}

#[cfg(not(feature = "sync"))]
pub fn fetch_from_type_map(
    StructConstructorRefSpec { descriptor, typ }: StructConstructorRefSpec,
) -> Option<SteelVal> {
    STRUCT_MAP.with_borrow(|guard| {
        let payload = guard.get(&descriptor)?;
        match typ {
            StructFunctionType::Constructor => Some(payload.constructor.clone()),
            StructFunctionType::Predicate => Some(payload.predicate.clone()),
            StructFunctionType::GetterProto => Some(payload.getter_prototype.clone()),
            StructFunctionType::GetterProtoVec(index) => {
                payload.getter_prototypes.get(index).cloned()
            }
        }
    })
}

#[cfg(feature = "sync")]
pub(crate) fn create_struct_spec(func: SteelVal) -> Option<StructConstructorRefSpec> {
    let guard = STRUCT_MAP.lock();

    for (descriptor, value) in guard.iter() {
        let descriptor = *descriptor;
        if value.constructor == func {
            return Some(StructConstructorRefSpec {
                descriptor,
                typ: StructFunctionType::Constructor,
            });
        }

        if value.predicate == func {
            return Some(StructConstructorRefSpec {
                descriptor,
                typ: StructFunctionType::Predicate,
            });
        }

        if value.getter_prototype == func {
            return Some(StructConstructorRefSpec {
                descriptor,
                typ: StructFunctionType::GetterProto,
            });
        }

        for (i, g) in value.getter_prototypes.iter().enumerate() {
            if g == &func {
                return Some(StructConstructorRefSpec {
                    descriptor,
                    typ: StructFunctionType::GetterProtoVec(i),
                });
            }
        }
    }

    None
}

#[cfg(not(feature = "sync"))]
pub(crate) fn create_struct_spec(func: SteelVal) -> Option<StructConstructorRefSpec> {
    STRUCT_MAP.with_borrow(|guard| {
        for (descriptor, value) in guard.iter() {
            let descriptor = *descriptor;
            if value.constructor == func {
                return Some(StructConstructorRefSpec {
                    descriptor,
                    typ: StructFunctionType::Constructor,
                });
            }

            if value.predicate == func {
                return Some(StructConstructorRefSpec {
                    descriptor,
                    typ: StructFunctionType::Predicate,
                });
            }

            if value.getter_prototype == func {
                return Some(StructConstructorRefSpec {
                    descriptor,
                    typ: StructFunctionType::GetterProto,
                });
            }

            for (i, g) in value.getter_prototypes.iter().enumerate() {
                if g == &func {
                    return Some(StructConstructorRefSpec {
                        descriptor,
                        typ: StructFunctionType::GetterProtoVec(i),
                    });
                }
            }
        }

        None
    })
}

fn make_struct_type_inner(
    name: &str,
    field_count: usize,
    module: Option<SteelString>,
) -> (StructTypeDescriptor, SteelVal, SteelVal, SteelVal, SteelVal) {
    let name = InternedString::from(name);

    // Make a slot in the VTable for this struct
    let struct_type_descriptor = VTable::new_entry(name, None, module);

    // Build out the constructor and the predicate
    let struct_constructor =
        UserDefinedStruct::constructor(name, field_count, struct_type_descriptor);
    let struct_predicate = UserDefinedStruct::predicate(struct_type_descriptor);

    let getter_prototype = UserDefinedStruct::getter_prototype(struct_type_descriptor);

    let mut getter_prototypes = Vec::new();

    for i in 0..field_count {
        getter_prototypes.push(UserDefinedStruct::getter_prototype_index(
            struct_type_descriptor,
            i,
        ));
    }

    // Just find all the structs that we need?
    #[cfg(feature = "sync")]
    {
        STRUCT_MAP.lock().insert(
            struct_type_descriptor,
            SteelStructTypePayload {
                constructor: struct_constructor.clone(),
                predicate: struct_predicate.clone(),
                getter_prototype: getter_prototype.clone(),
                getter_prototypes: getter_prototypes.clone(),
            },
        );
    }

    #[cfg(not(feature = "sync"))]
    {
        STRUCT_MAP.with_borrow_mut(|x| {
            x.insert(
                struct_type_descriptor,
                SteelStructTypePayload {
                    constructor: struct_constructor.clone(),
                    predicate: struct_predicate.clone(),
                    getter_prototype: getter_prototype.clone(),
                    getter_prototypes: getter_prototypes.clone(),
                },
            );
        })
    }

    (
        struct_type_descriptor,
        struct_constructor,
        struct_predicate,
        getter_prototype,
        getter_prototypes.into_steelval().unwrap(),
    )
}

// Implement internal thing here?
struct SteelTrait {
    name: InternedString,
    method_names: Vec<InternedString>,
}

struct SteelTraitImplementation {}

// Thread local v-table reference.
// Rather than have structs hold their options directly, we will include a map which
// is just a weak reference to the original arc. Then, in order to access the vtable, we use the Arc'd
// name as a key, and use that to grab the properties. Under any circumstance that I am aware of,
// the entry in the vtable should be alive for as long as the struct is legally allowed to be accessed.
pub struct VTable {
    map: rustc_hash::FxHashMap<InternedString, Gc<HashMap<SteelVal, SteelVal>>>,

    traits:
        rustc_hash::FxHashMap<InternedString, rustc_hash::FxHashMap<InternedString, Vec<SteelVal>>>,

    entries: Vec<VTableEntry>,
}

impl VTable {
    fn insert(name: InternedString, options: Gc<HashMap<SteelVal, SteelVal>>) {
        VTABLE.with(|x| x.borrow_mut().map.insert(name, options));
    }

    fn get(name: &InternedString) -> Option<Gc<HashMap<SteelVal, SteelVal>>> {
        VTABLE.with(|x| x.borrow().map.get(name).cloned())
    }

    /// How instances of the struct type are laid out, if there is such a
    /// type.
    #[cfg(feature = "sync")]
    pub(crate) fn shape(descriptor: StructTypeDescriptor) -> Option<StructShape> {
        let field_count = STRUCT_MAP
            .lock()
            .get(&descriptor)
            .map(|payload| payload.getter_prototypes.len());
        let guard = STATIC_VTABLE.read();
        let entry = guard.entries.get(descriptor.0)?;
        Some(StructShape::new(
            entry,
            entry.properties.get(&STATIC_FIELDS_KEY),
            field_count,
        ))
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn shape(descriptor: StructTypeDescriptor) -> Option<StructShape> {
        let field_count =
            STRUCT_MAP.with_borrow(|map| map.get(&descriptor).map(|x| x.getter_prototypes.len()));
        VTABLE.with(|x| {
            let guard = x.borrow();
            let entry = guard.entries.get(descriptor.0)?;
            let fields = FIELDS_KEY.with(|key| entry.properties.get(key).cloned());
            Some(StructShape::new(entry, fields.as_ref(), field_count))
        })
    }

    /// Whether `descriptor` is a struct type with the name and module of
    /// `entry`.
    #[cfg(feature = "sync")]
    pub(crate) fn matches_sendable_entry(
        descriptor: StructTypeDescriptor,
        entry: &SendableVTableEntry,
    ) -> bool {
        STATIC_VTABLE
            .read()
            .entries
            .get(descriptor.0)
            .is_some_and(|existing| {
                existing.module.as_ref().map(|x| x.as_str())
                    == entry.module.as_ref().map(|x| x.as_str())
                    && existing.name == entry.name
            })
    }

    #[cfg(feature = "sync")]
    pub fn get_by_sendable_entry(entry: &SendableVTableEntry) -> Option<StructTypeDescriptor> {
        let guard = STATIC_VTABLE.read();

        for (idx, existing_entry) in guard.entries.iter().enumerate() {
            if existing_entry.module.as_ref().map(|x| x.as_str())
                == entry.module.as_ref().map(|x| x.as_str())
                && existing_entry.name == entry.name
            {
                return Some(StructTypeDescriptor(idx));
            }
        }

        None
    }

    #[cfg(not(feature = "sync"))]
    pub fn get_by_sendable_entry(entry: &SendableVTableEntry) -> Option<StructTypeDescriptor> {
        VTABLE.with(|x| {
            let guard = x.borrow();

            for (idx, existing_entry) in guard.entries.iter().enumerate() {
                if existing_entry.module.as_ref().map(|x| x.as_str())
                    == entry.module.as_ref().map(|x| x.as_str())
                    && existing_entry.name == entry.name
                {
                    return Some(StructTypeDescriptor(idx));
                }
            }

            None
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn sendable_entries_for(
        _ctx: &mut SerializationContext,
        reachable_structs: FxHashSet<StructTypeDescriptor>,
    ) -> Result<Vec<SendableVTableEntry>> {
        let mut reachable_structs: Vec<_> = reachable_structs.into_iter().collect();
        reachable_structs.sort();
        reachable_structs
            .into_iter()
            .map(|desc| {
                let Some(shape) = Self::shape(desc) else {
                    stop!(Generic => "a struct was found whose struct type is not known");
                };
                let guard = STATIC_VTABLE.read();
                let entry = &guard.entries[desc.0];
                Ok(SendableVTableEntry {
                    desc,
                    module: entry.module.as_ref().map(|x| x.as_str().to_owned()),
                    name: entry.name,
                    proc: entry.proc,
                    transparent: entry.transparent,
                    mutable: entry.mutable,
                    field_count: shape.field_count,
                    fields: shape.fields,
                    // Whoever reads this has to have the struct type
                    // already, and finds it by name. Its properties stay
                    // behind: a printer, say, is a function that would take
                    // every global it uses along with it.
                    properties: Vec::new(),
                })
            })
            .collect()
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn sendable_entries_for(
        ctx: &mut SerializationContext,
        reachable_structs: FxHashSet<StructTypeDescriptor>,
    ) -> Result<Vec<SendableVTableEntry>> {
        VTABLE.with(|x| {
            x.borrow()
                .entries
                .iter()
                .enumerate()
                .filter(|(idx, _)| reachable_structs.contains(&StructTypeDescriptor(*idx)))
                .map(|(idx, entry)| {
                    Ok(SendableVTableEntry {
                        desc: StructTypeDescriptor(idx),
                        module: entry.module.as_ref().map(|x| x.as_str().to_owned()),
                        name: entry.name,
                        proc: entry.proc,
                        transparent: entry.transparent,
                        mutable: entry.mutable,
                        field_count: Self::shape(StructTypeDescriptor(idx))
                            .and_then(|shape| shape.field_count),
                        fields: Self::shape(StructTypeDescriptor(idx))
                            .and_then(|shape| shape.fields),
                        properties: entry
                            .properties
                            .iter()
                            .map(|(key, value)| {
                                Ok((
                                    into_serializable_value(key.clone(), ctx)?,
                                    into_serializable_value(value.clone(), ctx)?,
                                ))
                            })
                            .collect::<Result<Vec<_>>>()?,
                    })
                })
                .collect()
        })
    }

    /*
    pub(crate) fn sendable_entries(
        ctx: &mut SerializationContext,
    ) -> Result<Vec<SendableVTableEntry>> {
        VTABLE.with(|x| {
            x.borrow()
                .entries
                .iter()
                .map(|entry| {
                    Ok(SendableVTableEntry {
                        name: entry.name,
                        proc: entry.proc,
                        transparent: entry.transparent,
                        mutable: entry.mutable,
                        properties: entry
                            .properties
                            .iter()
                            .map(|(key, value)| {
                                Ok((
                                    into_serializable_value(key.clone(), ctx)?,
                                    into_serializable_value(value.clone(), ctx)?,
                                ))
                            })
                            .collect::<Result<Vec<_>>>()?,
                    })
                })
                .collect()
        })
    }
    */

    pub(crate) fn initialize_new_thread(
        values: Vec<SendableVTableEntry>,
        heap: &mut HeapSerializer,
    ) -> Result<()> {
        for (index, entry) in values.into_iter().enumerate() {
            Self::new_entry(entry.name, entry.proc, None);

            let properties = Gc::new(
                entry
                    .properties
                    .into_iter()
                    .map(|(k, v)| {
                        Ok((
                            from_serializable_value(heap, k)?,
                            from_serializable_value(heap, v)?,
                        ))
                    })
                    .collect::<Result<_>>()?,
            );

            Self::set_entry(&StructTypeDescriptor(index), entry.proc, properties);
        }

        Ok(())
    }

    // Returns a type descriptor, in this case it is just a usize
    #[cfg(not(feature = "sync"))]
    pub fn new_entry(
        name: InternedString,
        proc: Option<usize>,
        module: Option<SteelString>,
    ) -> StructTypeDescriptor {
        VTABLE.with(|x| {
            let mut guard = x.borrow_mut();
            let length = guard.entries.len();

            guard.entries.push(VTableEntry::new(name, proc, module));

            StructTypeDescriptor(length)
        })
    }

    /// A new entry for a struct type defined in rust whose instances compare
    /// by their fields, as `Ok`, `Err`, `Some`, `None` and `TypeId` do.
    pub fn new_transparent_entry(name: InternedString) -> StructTypeDescriptor {
        let descriptor = Self::new_entry(name, None, None);
        #[cfg(feature = "sync")]
        {
            STATIC_VTABLE.write().entries[descriptor.0].transparent = true;
        }
        #[cfg(not(feature = "sync"))]
        {
            VTABLE.with(|x| x.borrow_mut().entries[descriptor.0].transparent = true);
        }
        descriptor
    }

    #[cfg(feature = "sync")]
    pub fn new_entry(
        name: InternedString,
        proc: Option<usize>,
        module: Option<SteelString>,
    ) -> StructTypeDescriptor {
        let mut guard = STATIC_VTABLE.write();
        let length = guard.entries.len();
        guard.entries.push(VTableEntry::new(name, proc, module));
        STRUCT_TYPE_COUNT.store(length + 1, Ordering::Release);
        StructTypeDescriptor(length)
    }

    // Updates the entry with the now available property information
    #[cfg(not(feature = "sync"))]
    pub fn set_entry(
        descriptor: &StructTypeDescriptor,
        proc: Option<usize>,
        properties: Gc<HashMap<SteelVal, SteelVal>>,
    ) {
        VTABLE.with(|x| {
            let mut guard = x.borrow_mut();

            let index = descriptor.0;

            let value = &mut guard.entries[index];

            value.proc = proc;

            // TODO: Lift these strings to the thread local
            value.transparent = properties
                .get(&TRANSPARENT_KEY.with(|x| x.clone()))
                .and_then(|x| x.as_bool())
                .unwrap_or_default();
            value.mutable = properties
                .get(&MUTABLE_KEY.with(|x| x.clone()))
                .and_then(|x| x.as_bool())
                .unwrap_or_default();
            value.equality_skip = EQUALITY_SKIP_KEY.with(|key| equality_skip_of(&properties, key));

            value.properties = properties;
        })
    }

    #[cfg(feature = "sync")]
    pub fn set_entry(
        descriptor: &StructTypeDescriptor,
        proc: Option<usize>,
        properties: Gc<HashMap<SteelVal, SteelVal>>,
    ) {
        let mut guard = STATIC_VTABLE.write();

        let index = descriptor.0;

        let value = &mut guard.entries[index];

        value.proc = proc;

        // TODO: Lift these strings to the thread local
        value.transparent = properties
            .get(&STATIC_TRANSPARENT_KEY)
            .and_then(|x| x.as_bool())
            .unwrap_or_default();
        value.mutable = properties
            .get(&STATIC_MUTABLE_KEY)
            .and_then(|x| x.as_bool())
            .unwrap_or_default();
        value.equality_skip = equality_skip_of(&properties, &STATIC_EQUALITY_SKIP_KEY);

        value.properties = properties;
    }

    // fn define_trait()
}

steel_parser::process_state! {
    #[state(Constant)]
    pub static OK_RESULT_LABEL: Lazy<InternedString> = Lazy::new(|| "Ok".into());
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static SOME_OPTION_LABEL: Lazy<InternedString> = Lazy::new(|| "Some".into());
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static ERR_RESULT_LABEL: Lazy<InternedString> = Lazy::new(|| "Err".into());
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static NONE_OPTION_LABEL: Lazy<InternedString> = Lazy::new(|| "None".into());
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static TYPE_ID: Lazy<InternedString> = Lazy::new(|| "TypeId".into());
}

steel_parser::process_state! {
    #[state(Remade)]
    pub static STRUCT_DEFINITIONS: Lazy<Arc<std::sync::RwLock<SymbolMap>>> =
        Lazy::new(|| Arc::new(std::sync::RwLock::new(SymbolMap::default())));
}

steel_parser::process_state! {
    #[state(Remade)]
    #[cfg(feature = "sync")]
    pub static STATIC_VTABLE: Lazy<RwLock<VTable>> = Lazy::new(|| {
        let mut map = rustc_hash::FxHashMap::default();

        let result_options = Gc::new(steel_imbl::generic_hashmap! {
            SteelVal::KeywordV("transparent".into()) => SteelVal::BoolV(true),
        });

        map.insert("Ok".into(), result_options.clone());
        map.insert("Err".into(), result_options.clone());
        map.insert("Some".into(), result_options.clone());
        map.insert("None".into(), result_options.clone());
        map.insert("TypeId".into(), result_options.clone());

        RwLock::new(VTable {
            map,
            traits: rustc_hash::FxHashMap::default(),
            entries: Vec::new(),
        })
    });
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static STATIC_TRANSPARENT_KEY: Lazy<SteelVal> =
        Lazy::new(|| SteelVal::KeywordV("transparent".into()));
}
steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static STATIC_MUTABLE_KEY: Lazy<SteelVal> = Lazy::new(|| SteelVal::KeywordV("mutable".into()));
}
steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static STATIC_FIELDS_KEY: Lazy<SteelVal> = Lazy::new(|| SteelVal::KeywordV("fields".into()));
}
steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static STATIC_EQUALITY_SKIP_KEY: Lazy<SteelVal> =
        Lazy::new(|| SteelVal::KeywordV("equality-skip".into()));
}

steel_parser::process_state! {
    #[state(Constant)]
    pub static STATIC_OK_DESCRIPTOR: Lazy<StructTypeDescriptor> =
        Lazy::new(|| VTable::new_transparent_entry(*OK_RESULT_LABEL));
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static STATIC_ERR_DESCRIPTOR: Lazy<StructTypeDescriptor> =
        Lazy::new(|| VTable::new_transparent_entry(*ERR_RESULT_LABEL));
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static STATIC_SOME_DESCRIPTOR: Lazy<StructTypeDescriptor> =
        Lazy::new(|| VTable::new_transparent_entry(*SOME_OPTION_LABEL));
}
steel_parser::process_state! {
    #[state(Constant)]
    pub static STATIC_NONE_DESCRIPTOR: Lazy<StructTypeDescriptor> =
        Lazy::new(|| VTable::new_transparent_entry(*NONE_OPTION_LABEL));
}

// TODO: Just make these Arc'd and lazy static instead of thread local.
steel_parser::process_state! {
    #[state(Constant)]
    thread_local! {
        pub static TRANSPARENT_KEY: SteelVal = SteelVal::KeywordV("transparent".into());
    }
    #[state(Constant)]
    thread_local! {
        pub static MUTABLE_KEY: SteelVal = SteelVal::KeywordV("mutable".into());
    }
    #[state(Constant)]
    thread_local! {
        pub static FIELDS_KEY: SteelVal = SteelVal::KeywordV("fields".into());
    }
    #[state(Constant)]
    thread_local! {
        pub static EQUALITY_SKIP_KEY: SteelVal = SteelVal::KeywordV("equality-skip".into());
    }
    #[state(Remade)]
    thread_local! {
        // Consult this to get values. It is possible, the vtable is _not_ populated for a given thread.
        // The only way that can happen is if a struct is constructed on another thread?
        // The value inside should explicitly be a thread safe value.
        pub static VTABLE: Rc<RefCell<VTable>> = {

            let mut map = rustc_hash::FxHashMap::default();

            let result_options = Gc::new(steel_imbl::generic_hashmap! {
                SteelVal::KeywordV("transparent".into()) => SteelVal::BoolV(true),
            });

            map.insert("Ok".into(), result_options.clone());
            map.insert("Err".into(), result_options.clone());
            map.insert("Some".into(), result_options.clone());
            map.insert("None".into(), result_options.clone());
            map.insert("TypeId".into(), result_options.clone());

            Rc::new(RefCell::new(VTable {
                map,
                traits: rustc_hash::FxHashMap::default(),
                entries: Vec::new(),
            }))
        };
    }
    #[state(Constant)]
    thread_local! {
        pub static DEFAULT_PROPERTIES: Gc<HashMap<SteelVal, SteelVal>> = Gc::new(HashMap::new());
    }
    #[state(Constant)]
    thread_local! {
        pub static STANDARD_OPTIONS: Gc<HashMap<SteelVal, SteelVal>> = Gc::new(steel_imbl::generic_hashmap! {
                SteelVal::KeywordV("transparent".into()) => SteelVal::BoolV(true),
        });
    }
    #[state(Remade)]
    thread_local! {
        pub static OK_DESCRIPTOR: StructTypeDescriptor = VTable::new_entry(*OK_RESULT_LABEL, None, None);
    }
    #[state(Remade)]
    thread_local! {
        pub static ERR_DESCRIPTOR: StructTypeDescriptor = VTable::new_entry(*ERR_RESULT_LABEL, None, None);
    }
    #[state(Remade)]
    thread_local! {
        pub static SOME_DESCRIPTOR: StructTypeDescriptor = VTable::new_entry(*SOME_OPTION_LABEL, None, None);
    }
    #[state(Remade)]
    thread_local! {
        pub static NONE_DESCRIPTOR: StructTypeDescriptor = VTable::new_entry(*NONE_OPTION_LABEL, None, None);
    }
    #[state(Remade)]
    thread_local! {
        pub static OK_CONSTRUCTOR: Rc<Box<dyn Fn(&[SteelVal]) -> Result<SteelVal>>> = {
                Rc::new(Box::new(UserDefinedStruct::constructor_thunk(
                1,
                OK_DESCRIPTOR.with(|x| *x),
            )))
        };
    }
    #[state(Remade)]
    thread_local! {
        pub static ERR_CONSTRUCTOR: Rc<Box<dyn Fn(&[SteelVal]) -> Result<SteelVal>>> = {
            Rc::new(Box::new(UserDefinedStruct::constructor_thunk(
                1,
                ERR_DESCRIPTOR.with(|x| *x),
            )))
        };
    }
    #[state(Constant)]
    thread_local! {
        pub static OPTION_OPTIONS: Gc<HashMap<SteelVal, SteelVal>> = Gc::new(steel_imbl::generic_hashmap! {
            SteelVal::KeywordV("transparent".into()) => SteelVal::BoolV(true),
        });
    }
    #[state(Remade)]
    thread_local! {
        pub static SOME_CONSTRUCTOR: Rc<Box<dyn Fn(&[SteelVal]) -> Result<SteelVal>>> = {
            Rc::new(Box::new(UserDefinedStruct::constructor_thunk(
                1,
                SOME_DESCRIPTOR.with(|x| *x),
            )))
        };
    }
    #[state(Remade)]
    thread_local! {
        pub static NONE_CONSTRUCTOR: Rc<Box<dyn Fn(&[SteelVal]) -> Result<SteelVal>>> = {
            Rc::new(Box::new(UserDefinedStruct::constructor_thunk(
                0,
                NONE_DESCRIPTOR.with(|x| *x),
            )))
        };
    }
}

pub(crate) fn build_type_id_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/core/types");

    let name = *TYPE_ID;

    let type_descriptor = VTable::new_transparent_entry(name);

    // Build the getter for the first index
    let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);
    let predicate = UserDefinedStruct::predicate(type_descriptor);

    let constructor = Arc::new(UserDefinedStruct::constructor_thunk(2, type_descriptor));

    module
        .register_fn("#%vtable-update-entry!", VTable::set_entry)
        .register_value("TypeId?", predicate);

    module
}

pub(crate) fn build_result_structs() -> BuiltInModule {
    // Build module
    let mut module = BuiltInModule::new("steel/core/result".to_string());

    #[cfg(not(feature = "sync"))]
    {
        let name = *OK_RESULT_LABEL;

        let type_descriptor = OK_DESCRIPTOR.with(|x| *x);

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        VTable::set_entry(
            &OK_DESCRIPTOR.with(|x| *x),
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        VTable::set_entry(
            &ERR_DESCRIPTOR.with(|x| *x),
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        module
            .register_value(
                "Ok",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        1,
                        OK_DESCRIPTOR.with(|x| *x),
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Ok?", predicate)
            .register_value("Ok->value", getter);
    }

    #[cfg(feature = "sync")]
    {
        let name = *OK_RESULT_LABEL;

        let type_descriptor = *STATIC_OK_DESCRIPTOR;

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        VTable::set_entry(
            &STATIC_OK_DESCRIPTOR,
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        VTable::set_entry(
            &STATIC_ERR_DESCRIPTOR,
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        module
            .register_value(
                "Ok",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        1,
                        *STATIC_OK_DESCRIPTOR,
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Ok?", predicate)
            .register_value("Ok->value", getter);
    }

    #[cfg(not(feature = "sync"))]
    {
        // let name = ERR_RESULT_LABEL.with(|x| Rc::clone(x));
        let name = *ERR_RESULT_LABEL;

        let type_descriptor = ERR_DESCRIPTOR.with(|x| *x);

        // let constructor = UserDefinedStruct::constructor(Rc::clone(&name), 1);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);

        module
            .register_value(
                "Err",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        1,
                        ERR_DESCRIPTOR.with(|x| *x),
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Err?", predicate)
            .register_value("Err->value", getter);
    }

    #[cfg(feature = "sync")]
    {
        // let name = ERR_RESULT_LABEL.with(|x| Rc::clone(x));
        let name = *ERR_RESULT_LABEL;

        let type_descriptor = *STATIC_ERR_DESCRIPTOR;

        // let constructor = UserDefinedStruct::constructor(Rc::clone(&name), 1);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);

        module
            .register_value(
                "Err",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        1,
                        *STATIC_ERR_DESCRIPTOR,
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Err?", predicate)
            .register_value("Err->value", getter);
    }

    module
}

pub(crate) fn build_option_structs() -> BuiltInModule {
    // Build module
    let mut module = BuiltInModule::new("steel/core/option".to_string());

    if cfg!(feature = "sync") {
        VTable::set_entry(
            &STATIC_SOME_DESCRIPTOR,
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        VTable::set_entry(
            &STATIC_NONE_DESCRIPTOR,
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );
    } else {
        VTable::set_entry(
            &SOME_DESCRIPTOR.with(|x| *x),
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );

        VTable::set_entry(
            &NONE_DESCRIPTOR.with(|x| *x),
            None,
            STANDARD_OPTIONS.with(|x| x.clone()),
        );
    }

    #[cfg(not(feature = "sync"))]
    {
        // let name = SOME_OPTION_LABEL.with(|x| Rc::clone(x));
        let name = *SOME_OPTION_LABEL;
        let type_descriptor = SOME_DESCRIPTOR.with(|x| *x);

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        module
            .register_value(
                "Some",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        // Rc::clone(&name),
                        1,
                        SOME_DESCRIPTOR.with(|x| *x),
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Some?", predicate)
            .register_value("Some->value", getter);
    }

    #[cfg(feature = "sync")]
    {
        // let name = SOME_OPTION_LABEL.with(|x| Rc::clone(x));
        let name = *SOME_OPTION_LABEL;
        let type_descriptor = *STATIC_SOME_DESCRIPTOR;

        // Build the getter for the first index
        let getter = UserDefinedStruct::getter_prototype_index(type_descriptor, 0);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        module
            .register_value(
                "Some",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        // Rc::clone(&name),
                        1,
                        *STATIC_SOME_DESCRIPTOR,
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(1),
                ))),
            )
            .register_value("Some?", predicate)
            .register_value("Some->value", getter);
    }

    #[cfg(not(feature = "sync"))]
    {
        // let name = NONE_LABEL.with(|x| Rc::clone(x));
        let name = *NONE_OPTION_LABEL;
        let type_descriptor = NONE_DESCRIPTOR.with(|x| *x);
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        module
            .register_value(
                "None",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        0,
                        NONE_DESCRIPTOR.with(|x| *x),
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(0),
                ))),
            )
            .register_value("None?", predicate);
    }

    #[cfg(feature = "sync")]
    {
        // let name = NONE_LABEL.with(|x| Rc::clone(x));
        let name = *NONE_OPTION_LABEL;
        let type_descriptor = *STATIC_NONE_DESCRIPTOR;
        let predicate = UserDefinedStruct::predicate(type_descriptor);

        module
            .register_value(
                "None",
                SteelVal::BoxedFunction(Gc::new(BoxedDynFunction::new_owned(
                    Arc::new(UserDefinedStruct::constructor_thunk(
                        0,
                        *STATIC_NONE_DESCRIPTOR,
                    )),
                    Some(name.resolve().to_string().into()),
                    Some(0),
                ))),
            )
            .register_value("None?", predicate);
    }

    module
}

pub struct RecoverableResult<T, E>(core::result::Result<T, E>);

impl<T: IntoSteelVal, E: IntoSteelVal> IntoSteelVal for RecoverableResult<T, E> {
    #[inline(always)]
    fn into_steelval(self) -> Result<SteelVal> {
        match self.0 {
            Ok(s) => s.into_steelval(),
            Err(e) => UserDefinedStruct::new_err(e.into_steelval()?),
        }
    }
}

impl<T: IntoSteelVal, E: IntoSteelVal> From<RecoverableResult<T, E>>
    for core::result::Result<T, E>
{
    fn from(value: RecoverableResult<T, E>) -> Self {
        value.0
    }
}

impl<T: IntoSteelVal, E: IntoSteelVal> From<core::result::Result<T, E>>
    for RecoverableResult<T, E>
{
    fn from(value: core::result::Result<T, E>) -> Self {
        RecoverableResult(value)
    }
}

/// Result type that automatically maps into the equivalent Result type within Steel.
/// For example, `Ok(10)` will map to `(Ok 10)`, and `Err(10)` will map to `(Err 10)`.
pub struct SteelResult<T, E>(core::result::Result<T, E>);
impl<T: IntoSteelVal, E: IntoSteelVal> IntoSteelVal for SteelResult<T, E> {
    #[inline(always)]
    fn into_steelval(self) -> Result<SteelVal> {
        match self.0 {
            Ok(s) => UserDefinedStruct::new_ok(s),
            Err(e) => UserDefinedStruct::new_err(e.into_steelval()?),
        }
    }
}

impl<T: IntoSteelVal, E: IntoSteelVal> From<SteelResult<T, E>> for core::result::Result<T, E> {
    fn from(value: SteelResult<T, E>) -> Self {
        value.0
    }
}

impl<T: IntoSteelVal, E: IntoSteelVal> From<core::result::Result<T, E>> for SteelResult<T, E> {
    fn from(value: core::result::Result<T, E>) -> Self {
        SteelResult(value)
    }
}

// By default, the standard result type will automatically unwrap ok values, and raise errors
// if they occur as genuine steel errors. If you'd like to catch these, you can set up an exception handler.
// The runtime cost for this is relatively low.
impl<T: IntoSteelVal, E: IntoSteelVal> IntoSteelVal for core::result::Result<T, E> {
    // An `Err` raises, so a value is always an `Ok`.
    const RETURN_TYPE: crate::value_type::ValueType = T::RETURN_TYPE;
    fn into_steelval(self) -> Result<SteelVal> {
        match self {
            Ok(s) => s.into_steelval(),
            Err(e) => match e.as_error() {
                Ok(e) => Err(e),
                Err(e) => Err(SteelErr::new(
                    ErrorKind::Generic,
                    e.into_steelval()?.to_string(),
                )),
            },
        }
    }
}

impl<T: FromSteelVal, E: FromSteelVal> FromSteelVal for core::result::Result<T, E> {
    fn from_steelval(val: &SteelVal) -> Result<Self> {
        if let SteelVal::CustomStruct(s) = val {
            if s.is_ok() {
                Ok(Ok(T::from_steelval(s.fields().first().unwrap())?))
            } else if s.is_err() {
                Ok(Err(E::from_steelval(s.fields().first().unwrap())?))
            } else {
                stop!(ConversionError => format!("Failed attempting to convert an instance of a steelval into a result type: {val:?}"))
            }
        } else {
            stop!(ConversionError => format!("Failed attempting to convert an instance of a steelval into a result type - value is not a struct: {val:?}"));
        }
    }
}

// Generated code reads a struct's memory directly: the type at one offset,
// the field count at another, each field at a third. It asks this module for
// the offsets, so the two can't disagree about a number, but it also takes
// for granted what is found there, and that a struct value's payload is the
// address of that memory. These read a struct the same way and compare what
// they find with what the struct says about itself.
#[cfg(test)]
mod layout_tests {
    use super::*;

    const VALUE: usize = core::mem::size_of::<SteelVal>();

    // The half of a value that isn't its tag, as generated code takes it.
    fn payload(value: &SteelVal) -> usize {
        let halves: &[usize; 2] = unsafe { &*(value as *const SteelVal as *const [usize; 2]) };
        halves[1]
    }

    unsafe fn read<T: Copy>(block: *const u8, offset: usize) -> T {
        unsafe { core::ptr::read_unaligned(block.add(offset) as *const T) }
    }

    fn ints(values: &[isize]) -> impl ExactSizeIterator<Item = SteelVal> {
        values
            .iter()
            .map(|n| SteelVal::IntV(*n))
            .collect::<Vec<_>>()
            .into_iter()
    }

    fn is_int(value: &SteelVal, n: isize) -> bool {
        matches!(value, SteelVal::IntV(found) if *found == n)
    }

    #[test]
    fn a_value_is_two_words() {
        assert_eq!(VALUE, 16);
        assert_eq!(core::mem::align_of::<SteelVal>(), 8);
    }

    #[test]
    fn both_kinds_keep_the_type_in_the_same_place() {
        assert_eq!(StructStorage::header_offset(), 16);
        assert_eq!(MutableStructStorage::header_offset(), 16);
        // The descriptor is the first thing in a mutable struct's header.
        assert_eq!(core::mem::offset_of!(MutableStructHeader, descriptor), 0);
        // And is one word, which is what the type check compares.
        assert_eq!(
            core::mem::size_of::<StructTypeDescriptor>(),
            core::mem::size_of::<usize>()
        );
    }

    #[test]
    fn the_field_count_is_in_the_same_place_whatever_the_header() {
        let len = core::mem::offset_of!(steel_rc::PackedHeader<()>, len);
        assert_eq!(len, 8);
        assert_eq!(
            core::mem::offset_of!(steel_rc::PackedHeader<StructTypeDescriptor>, len),
            len
        );
        assert_eq!(
            core::mem::offset_of!(steel_rc::PackedHeader<MutableStructHeader>, len),
            len
        );
    }

    #[test]
    fn the_fields_start_on_a_value_boundary() {
        assert_eq!(StructStorage::data_offset(), 24);
        assert_eq!(MutableStructStorage::data_offset(), 32);
        assert_eq!(StructStorage::data_offset() % 8, 0);
        assert_eq!(MutableStructStorage::data_offset() % 8, 0);
    }

    #[test]
    fn the_lock_word_is_between_the_field_count_and_the_type() {
        assert_eq!(MutableStructStorage::aux_offset(), 12);
        assert!(MutableStructStorage::aux_offset() + 4 <= MutableStructStorage::header_offset());
    }

    #[test]
    fn an_immutable_struct_reads_as_it_is_laid_out() {
        let descriptor = StructTypeDescriptor::for_test(41);
        let handle = StructRef::from_parts(descriptor, ints(&[10, 20, 30]));
        let value = SteelVal::CustomStruct(handle.clone());

        let block = payload(&value) as *const u8;
        assert_eq!(block, handle.as_ptr(), "the payload is the address");

        unsafe {
            let found: usize = read(block, StructStorage::header_offset());
            assert_eq!(found, descriptor.key());

            let len: u32 = read(
                block,
                core::mem::offset_of!(steel_rc::PackedHeader<()>, len),
            );
            assert_eq!(len, 3);

            for (index, expected) in [10, 20, 30].into_iter().enumerate() {
                let field =
                    &*(block.add(StructStorage::data_offset() + index * VALUE) as *const SteelVal);
                assert!(is_int(field, expected));
            }

            assert_eq!(StructRef::fields_from_ptr(block).len(), 3);
        }
    }

    #[test]
    fn a_mutable_struct_reads_as_it_is_laid_out() {
        let descriptor = StructTypeDescriptor::for_test(42);
        let (cell, handle) = MutableStructCell::allocate(descriptor, 7, ints(&[1, 2, 3, 4]));
        let value = SteelVal::MutableStruct(handle.clone());

        let block = payload(&value) as *const u8;
        assert_eq!(block, handle.as_ptr(), "the payload is the address");
        assert_eq!(block, cell.0.as_ptr() as *const u8);

        unsafe {
            let found: usize = read(block, MutableStructStorage::header_offset());
            assert_eq!(found, descriptor.key());

            let len: u32 = read(
                block,
                core::mem::offset_of!(steel_rc::PackedHeader<()>, len),
            );
            assert_eq!(len, 4);

            let lock: u32 = read(block, MutableStructStorage::aux_offset());
            assert_eq!(lock, 0, "not held, and never written");

            for (index, expected) in [1, 2, 3, 4].into_iter().enumerate() {
                let field = &*(block.add(MutableStructStorage::data_offset() + index * VALUE)
                    as *const SteelVal);
                assert!(is_int(field, expected));
            }

            assert_eq!(MutableStructRef::fields_from_ptr(block).len(), 4);
        }

        // A store shows through the same address, and leaves the lock word
        // even, which is what a reader that doesn't take the lock checks.
        handle.set_index(2, SteelVal::IntV(99));
        unsafe {
            let field =
                &*(block.add(MutableStructStorage::data_offset() + 2 * VALUE) as *const SteelVal);
            assert!(is_int(field, 99));
            let lock: u32 = read(block, MutableStructStorage::aux_offset());
            assert_eq!(lock % 2, 0);
        }
    }

    #[test]
    fn a_type_and_its_key_are_the_same_number_both_ways() {
        for n in [0, 1, 7, 4096] {
            let descriptor = StructTypeDescriptor::for_test(n);
            assert_eq!(StructTypeDescriptor::from_key(descriptor.key()), descriptor);
        }
    }

    #[test]
    fn the_two_kinds_of_struct_are_different_kinds_of_value() {
        let descriptor = StructTypeDescriptor::for_test(43);
        let immutable = SteelVal::CustomStruct(StructRef::from_parts(descriptor, ints(&[1])));
        let (_, handle) = MutableStructCell::allocate(descriptor, 7, ints(&[1]));
        let mutable = SteelVal::MutableStruct(handle);

        let tag = |value: &SteelVal| unsafe { *(value as *const SteelVal as *const u8) };
        assert_eq!(tag(&immutable), SteelVal::STRUCT_TAG as u8);
        assert_eq!(tag(&mutable), SteelVal::MUTABLE_STRUCT_TAG as u8);
        assert_ne!(tag(&immutable), tag(&mutable));
    }
}
