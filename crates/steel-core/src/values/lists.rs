use core::cell::Cell;

use im_lists::{
    handler::{DefaultDropHandler, DropHandler},
    shared::PointerFamily,
};

use crate::{
    gc::Gc,
    rvals::{FromSteelVal, IntoSteelVal},
    SteelVal,
};

#[derive(Clone, Hash)]
#[repr(C)]
pub struct Pair {
    pub(crate) car: SteelVal,
    pub(crate) cdr: SteelVal,
}

impl Pair {
    /// The two halves. A pair has a `Drop`, so they can't be moved out of
    /// it any other way.
    pub(crate) fn into_parts(mut self) -> (SteelVal, SteelVal) {
        (
            core::mem::replace(&mut self.car, SteelVal::Void),
            core::mem::replace(&mut self.cdr, SteelVal::Void),
        )
    }

    pub fn cons(car: SteelVal, cdr: SteelVal) -> Self {
        Pair { car, cdr }
    }

    pub fn car(&self) -> SteelVal {
        self.car.clone()
    }

    pub fn cdr(&self) -> SteelVal {
        self.cdr.clone()
    }

    pub fn car_ref(&self) -> &SteelVal {
        &self.car
    }

    pub fn cdr_ref(&self) -> &SteelVal {
        &self.cdr
    }
}

impl From<Pair> for SteelVal {
    fn from(pair: Pair) -> Self {
        SteelVal::Pair(Gc::new(pair))
    }
}

impl core::fmt::Debug for Pair {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "({} . {})", &self.car, &self.cdr)
    }
}

#[cfg(feature = "without-drop-protection")]
type DropHandlerChoice = im_lists::handler::DefaultDropHandler;
#[cfg(not(feature = "without-drop-protection"))]
type DropHandlerChoice = list_drop_handler::ListDropHandler;

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        pub static DEPTH: Cell<usize> = const { Cell::new(0) };
    }
}

pub struct GcPointerType;

impl PointerFamily for GcPointerType {
    type Pointer<T: 'static> = Gc<T>;

    fn new<T: 'static>(value: T) -> Self::Pointer<T> {
        Gc::new(value)
    }

    fn strong_count<T: 'static>(this: &Self::Pointer<T>) -> usize {
        Gc::strong_count(this)
    }

    fn try_unwrap<T: 'static>(this: Self::Pointer<T>) -> Option<T> {
        Gc::try_unwrap(this).ok()
    }

    fn get_mut<T: 'static>(this: &mut Self::Pointer<T>) -> Option<&mut T> {
        Gc::get_mut(this)
    }

    fn ptr_eq<T: 'static>(this: &Self::Pointer<T>, other: &Self::Pointer<T>) -> bool {
        Gc::ptr_eq(this, other)
    }

    fn make_mut<T: Clone + 'static>(ptr: &mut Self::Pointer<T>) -> &mut T {
        Gc::make_mut(ptr)
    }

    fn clone<T: 'static>(ptr: &Self::Pointer<T>) -> Self::Pointer<T> {
        Gc::clone(ptr)
    }

    fn as_ptr<T: 'static>(this: &Self::Pointer<T>) -> *const T {
        Gc::as_ptr(this)
    }

    fn into_raw<T: 'static>(this: Self::Pointer<T>) -> *const T {
        Gc::into_raw(this)
    }

    unsafe fn from_raw<T: 'static>(this: *const T) -> Self::Pointer<T> {
        Gc::from_raw(this)
    }

    // Steel's lists are the cell type asked for first, so their empty cell is
    // found without im-lists' lookup by type
    fn empty_cell<C: 'static>(make: fn() -> Gc<C>) -> Gc<C> {
        let first = EMPTY_CELL.try_with(|slot| {
            let slot = slot.get_or_init(|| EmptyCell::new(make()));
            (slot.ty == core::any::TypeId::of::<C>()).then(|| {
                let cell = core::mem::ManuallyDrop::new(unsafe { Gc::from_raw(slot.cell as *const C) });
                Gc::clone(&cell)
            })
        });
        match first {
            Ok(Some(cell)) => cell,
            _ => im_lists::shared::default_empty_cell::<Self, C>(make),
        }
    }
}

/// The empty cell of the first cell type a thread asks for, with one count held.
struct EmptyCell {
    ty: core::any::TypeId,
    cell: *const (),
    release: unsafe fn(*const ()),
}

impl EmptyCell {
    fn new<C: 'static>(cell: Gc<C>) -> Self {
        unsafe fn release<C: 'static>(cell: *const ()) {
            drop(unsafe { Gc::from_raw(cell as *const C) })
        }
        EmptyCell {
            ty: core::any::TypeId::of::<C>(),
            cell: Gc::into_raw(cell) as *const (),
            release: release::<C>,
        }
    }
}

impl Drop for EmptyCell {
    fn drop(&mut self) {
        unsafe { (self.release)(self.cell) }
    }
}

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        static EMPTY_CELL: std::cell::OnceCell<EmptyCell> = const { std::cell::OnceCell::new() };
    }
}

#[cfg(not(feature = "without-drop-protection"))]
mod list_drop_handler {

    use std::collections::VecDeque;

    use super::*;

    pub struct ListDropHandler;

    use crate::rvals::cycles::{drop_impls::DROP_BUFFER, IterativeDropHandler};

    type DroppedList =
        im_lists::list::GenericList<SteelVal, PointerType, LIST_SIZE, GROWTH_RATE, ListDropHandler>;

    // Empties a list nothing else holds. The values that may hold others in
    // turn go on `waiting` to be dropped from there, and the rest drop here.
    #[inline]
    fn drain_onto(list: DroppedList, waiting: &mut VecDeque<SteelVal>) {
        list.drain_each(|value| match &value {
            SteelVal::BoolV(_)
            | SteelVal::NumV(_)
            | SteelVal::IntV(_)
            | SteelVal::CharV(_)
            | SteelVal::Void
            | SteelVal::StringV(_)
            | SteelVal::FuncV(_)
            | SteelVal::SymbolV(_)
            | SteelVal::KeywordV(_)
            | SteelVal::FutureFunc(_)
            | SteelVal::FutureV(_)
            | SteelVal::BoxedFunction(_)
            | SteelVal::MutFunc(_)
            | SteelVal::BuiltIn(_)
            | SteelVal::BigNum(_)
            | SteelVal::MutableVector(_) => {}
            SteelVal::ListV(l) => {
                if l.strong_count() == 1 {
                    waiting.push_back(value);
                }
            }
            _ => waiting.push_back(value),
        });
    }

    impl DropHandler<DroppedList> for ListDropHandler {
        #[inline(always)]
        fn drop_handler(obj: &mut DroppedList) {
            if obj.is_empty() {
                return;
            }

            if obj.strong_count() == 1 {
                let shared_buffer = DROP_BUFFER.try_with(|drop_buffer| {
                    let Ok(mut drop_buffer) = drop_buffer.try_borrow_mut() else {
                        return false;
                    };
                    drain_onto(core::mem::take(obj), &mut drop_buffer);
                    IterativeDropHandler::bfs(&mut drop_buffer);
                    true
                });

                // The shared buffer is in use further up the stack, or the
                // thread is exiting and it is gone
                if shared_buffer != Ok(true) {
                    let mut drop_buffer = VecDeque::new();
                    drain_onto(core::mem::take(obj), &mut drop_buffer);
                    IterativeDropHandler::bfs(&mut drop_buffer);
                }
            }
        }
    }
}

type PointerType = GcPointerType;

const LIST_SIZE: u32 = 1;
const GROWTH_RATE: u32 = 2;

pub type SteelList<T> =
    im_lists::list::GenericList<T, PointerType, LIST_SIZE, GROWTH_RATE, DefaultDropHandler>;

pub type List<T> =
    im_lists::list::GenericList<T, PointerType, LIST_SIZE, GROWTH_RATE, DropHandlerChoice>;

pub(crate) type CellPointer<T> =
    im_lists::list::RawCell<T, PointerType, LIST_SIZE, GROWTH_RATE, DropHandlerChoice>;

pub type ConsumingIterator<T> =
    im_lists::list::ConsumingIter<T, PointerType, LIST_SIZE, GROWTH_RATE, DropHandlerChoice>;

impl<T: FromSteelVal + Clone, D: im_lists::handler::DropHandler<Self>> FromSteelVal
    for im_lists::list::GenericList<T, PointerType, LIST_SIZE, GROWTH_RATE, D>
{
    fn from_steelval(val: &SteelVal) -> crate::rvals::Result<Self> {
        if let SteelVal::ListV(l) = val {
            l.iter().map(T::from_steelval).collect()
        } else {
            stop!(TypeMismatch => "Unable to convert SteelVal to List, found: {}", val);
        }
    }
}

impl<T: IntoSteelVal + Clone, D: im_lists::handler::DropHandler<Self>> IntoSteelVal
    for im_lists::list::GenericList<T, PointerType, LIST_SIZE, GROWTH_RATE, D>
{
    fn into_steelval(self) -> crate::rvals::Result<SteelVal> {
        self.into_iter()
            .map(|x| x.into_steelval())
            .collect::<crate::rvals::Result<List<_>>>()
            .map(SteelVal::ListV)
    }
}
