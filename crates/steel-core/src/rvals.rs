pub mod cycles;
pub(crate) mod rebuild;

use crate::{
    compiler::{constants::ConstantMap, map::SymbolMap, modules::ModuleManager},
    gc::{
        shared::{
            MappedScopedReadContainer, MappedScopedWriteContainer, ScopedReadContainer,
            ScopedWriteContainer, ShareableMut, StandardShared,
        },
        unsafe_erased_pointers::{OpaqueReference, TemporaryMutableView, TemporaryReadonlyView},
        Gc, GcMut,
    },
    parser::{
        ast::{self, Atom, ExprKind},
        parser::SyntaxObject,
        span::Span,
        tokens::Datum,
    },
    primitives::numbers::realp,
    rerrs::{ErrorKind, SteelErr},
    steel_vm::{
        engine::ModuleContainer,
        vm::{
            threads::closure_into_serializable, BuiltInSignature, Continuation, ContinuationMark,
            SteelThread,
        },
    },
    values::{
        closed::{HeapRef, HeapVec, MarkAndSweepContext},
        functions::{BoxedDynFunction, ByteCodeLambda},
        lists::Pair,
        port::{SendablePort, SteelPort},
        serde::call_deserializer_by_name,
        structs::{
            create_struct_spec, fetch_from_type_map, SerializableUserDefinedStruct,
            StructConstructorRefSpec, StructRef, StructTypeDescriptor, UserDefinedStruct,
        },
        transducers::{Reducer, Transducer},
        HashMapConsumingIter, HashSetConsumingIter, SteelPortRepr, VectorConsumingIter,
    },
};
use alloc::vec::IntoIter;
use serde::{Deserialize, Serialize};
use std::{
    any::{Any, TypeId},
    cell::RefCell,
    cmp::Ordering,
    convert::TryInto,
    fmt,
    future::Future,
    hash::{Hash, Hasher},
    io::Write,
    ops::Deref,
    pin::Pin,
    rc::Rc,
    result,
    sync::{Arc, Mutex},
};
use thin_vec::ThinVec;

// TODO
#[macro_export]
macro_rules! list {
    () => { $crate::rvals::SteelVal::ListV(
        im_lists::list![]
    ) };

    ( $($x:expr),* ) => {{
        $crate::rvals::SteelVal::ListV(vec![$(
            $crate::rvals::IntoSteelVal::into_steelval($x).unwrap()
        ), *].into())
    }};

    ( $($x:expr ,)* ) => {{
        $crate::rvals::SteelVal::ListV(im_lists::list![$(
            $crate::rvals::IntoSteelVal::into_steelval($x).unwrap()
        )*])
    }};
}

use bigdecimal::BigDecimal;
use parking_lot::RwLock;
use smallvec::SmallVec;
use SteelVal::*;

use crate::values::{HashMap, HashSet, Vector};

use futures_task::noop_waker_ref;
use futures_util::future::Shared;
use futures_util::FutureExt;

use crate::values::lists::List;
use crate::values::lock::SpinLock;
use num_bigint::{BigInt, ToBigInt};
use num_rational::{BigRational, Rational32};
use num_traits::{FromPrimitive, Signed, ToPrimitive, Zero};
use steel_parser::tokens::{IntLiteral, RealLiteral};

use self::cycles::{CycleDetector, IterativeDropHandler};

pub type RcRefSteelVal = Rc<RefCell<SteelVal>>;
pub fn new_rc_ref_cell(x: SteelVal) -> RcRefSteelVal {
    Rc::new(RefCell::new(x))
}

pub type Result<T> = result::Result<T, SteelErr>;
pub type FunctionSignature = fn(&[SteelVal]) -> Result<SteelVal>;
pub type MutFunctionSignature = fn(&mut [SteelVal]) -> Result<SteelVal>;

#[cfg(not(feature = "sync"))]
pub type BoxedAsyncFunctionSignature =
    crate::gc::Shared<Box<dyn Fn(&[SteelVal]) -> Result<FutureResult>>>;

#[cfg(feature = "sync")]
pub type BoxedAsyncFunctionSignature =
    crate::gc::Shared<Box<dyn Fn(&[SteelVal]) -> Result<FutureResult> + Send + Sync + 'static>>;

pub type AsyncSignature = fn(&[SteelVal]) -> FutureResult;

#[cfg(not(feature = "sync"))]
pub type BoxedFutureResult = Pin<Box<dyn Future<Output = Result<SteelVal>>>>;

#[cfg(feature = "sync")]
pub type BoxedFutureResult = Pin<Box<dyn Future<Output = Result<SteelVal>> + Send + 'static>>;

// TODO: Why can't I put sync here?
// #[cfg(feature = "sync")]
// pub type BoxedFutureResult = Pin<Box<dyn Future<Output = Result<SteelVal>> + Send + 'static>>;

#[derive(Clone)]
pub struct FutureResult(
    // Taken as it drops. See `Drop for FutureResult`.
    core::mem::ManuallyDrop<Shared<BoxedFutureResult>>,
    // A completer's state, whose value the collector sees before anything has polled it
    Option<crate::primitives::futures::Held>,
);

// What the future finished with can be a future that finished, and so on
impl Drop for FutureResult {
    fn drop(&mut self) {
        // Dropped only here
        let future = unsafe { core::mem::ManuallyDrop::take(&mut self.0) };
        crate::rvals::cycles::drop_nested((future, self.1.take()));
    }
}

impl FutureResult {
    pub fn new(fut: BoxedFutureResult) -> Self {
        FutureResult(core::mem::ManuallyDrop::new(fut.shared()), None)
    }

    pub(crate) fn held(fut: BoxedFutureResult, held: crate::primitives::futures::Held) -> Self {
        FutureResult(core::mem::ManuallyDrop::new(fut.shared()), Some(held))
    }

    pub fn into_shared(self) -> Shared<BoxedFutureResult> {
        let mut this = core::mem::ManuallyDrop::new(self);
        drop(this.1.take());
        // It isn't dropped, so nothing else takes it
        unsafe { core::mem::ManuallyDrop::take(&mut this.0) }
    }

    /// The value it finished with, or its completer holds, for the collector
    pub(crate) fn values_for_collector(&self) -> Option<SteelVal> {
        // A completer's future finishes with what its completer holds
        self.1
            .as_ref()
            .and_then(crate::primitives::futures::held_value)
            .or_else(|| match self.0.peek() {
                Some(Ok(value)) => Some(value.clone()),
                _ => None,
            })
    }
}

// This is an attempt to one off poll a future
// This should enable us to use embedded async functions
// Will require using call/cc w/ a thread queue in steel, however it should be possible
pub(crate) fn poll_future(mut fut: Shared<BoxedFutureResult>) -> Option<Result<SteelVal>> {
    crate::primitives::futures::poll_with(&mut fut, noop_waker_ref())
}

/// Attempt to cast this custom type down to the underlying type
pub fn as_underlying_type<T: 'static>(value: &dyn CustomType) -> Option<&T> {
    value.as_any_ref().downcast_ref::<T>()
}

pub fn as_underlying_type_mut<T: 'static>(value: &mut dyn CustomType) -> Option<&mut T> {
    value.as_any_ref_mut().downcast_mut::<T>()
}

pub trait Custom: private::Sealed {
    fn fmt(&self) -> Option<core::result::Result<String, core::fmt::Error>> {
        None
    }

    #[cfg(feature = "dylibs")]
    fn fmt_ffi(&self) -> Option<abi_stable::std_types::RString> {
        None
    }

    fn into_serializable_steelval(&mut self) -> Option<SerializableSteelVal> {
        None
    }

    fn as_iterator(&self) -> Option<Box<dyn Iterator<Item = SteelVal>>> {
        None
    }

    fn gc_drop_mut(&mut self, _drop_handler: &mut IterativeDropHandler) {}

    fn gc_visit_children(&self, _context: &mut MarkAndSweepContext) {}

    fn visit_equality(&self, _visitor: &mut cycles::EqualityVisitor) {}

    fn equality_hint(&self, _other: &dyn CustomType) -> bool {
        true
    }

    fn equality_hint_general(&self, _other: &SteelVal) -> bool {
        false
    }

    #[cfg(feature = "custom-hash")]
    fn try_as_dyn_hash(&self) -> Option<&dyn DynHash> {
        None
    }

    #[doc(hidden)]
    fn into_error(self) -> core::result::Result<SteelErr, Self>
    where
        Self: Sized,
    {
        Err(self)
    }
}

#[cfg(not(feature = "sync"))]
pub trait MaybeSendSyncStatic: 'static {}

#[cfg(not(feature = "sync"))]
impl<T: 'static> MaybeSendSyncStatic for T {}

#[cfg(feature = "sync")]
pub trait MaybeSendSyncStatic: Send + Sync + 'static {}

#[cfg(feature = "sync")]
impl<T: Send + Sync + 'static> MaybeSendSyncStatic for T {}

/// Dyn compatible version of [Hash]
#[cfg(feature = "custom-hash")]
pub trait DynHash {
    fn dyn_hash(&self, h: &mut dyn ::core::hash::Hasher);
}

#[cfg(feature = "custom-hash")]
impl<T: ::core::hash::Hash> DynHash for T {
    fn dyn_hash(&self, h: &mut dyn ::core::hash::Hasher) {
        self.hash(&mut Box::new(h))
    }
}

#[cfg(feature = "sync")]
pub trait CustomType: MaybeSendSyncStatic {
    fn as_any_ref(&self) -> &dyn Any;
    fn as_any_ref_mut(&mut self) -> &mut dyn Any;
    fn name(&self) -> &str {
        core::any::type_name::<Self>()
    }
    fn inner_type_id(&self) -> TypeId;
    fn display(&self) -> core::result::Result<String, core::fmt::Error> {
        Ok(format!("#<{}>", self.name()))
    }
    fn as_serializable_steelval(&mut self) -> Option<SerializableSteelVal> {
        None
    }

    fn as_serializable_steelval_with_ctx(
        &mut self,
        ctx: &mut SerializationContext,
    ) -> Option<Result<SerializableSteelVal>> {
        use crate::values::serde::call_serializer;
        call_serializer::<Self>(ctx, &self).map(|x| {
            x.map(|x| {
                SerializableSteelVal::NativeStruct(core::any::type_name::<Self>().to_string(), x)
            })
        })
    }

    fn drop_mut(&mut self, _drop_handler: &mut IterativeDropHandler) {}
    fn visit_children(&self, _context: &mut MarkAndSweepContext) {}
    // TODO: Add this back at some point
    // fn visit_children_ref_queue(&self, _context: &mut MarkAndSweepContextRefQueue) {}
    fn visit_children_for_equality(&self, _visitor: &mut cycles::EqualityVisitor) {}
    fn check_equality_hint(&self, _other: &dyn CustomType) -> bool {
        true
    }
    fn check_equality_hint_general(&self, _other: &SteelVal) -> bool {
        false
    }

    #[cfg(feature = "custom-hash")]
    fn try_as_dyn_hash(&self) -> Option<&dyn DynHash> {
        None
    }

    #[doc(hidden)]
    fn into_error_(self) -> core::result::Result<SteelErr, Self>
    where
        Self: Sized,
    {
        Err(self)
    }
}

#[cfg(not(feature = "sync"))]
pub trait CustomType {
    fn as_any_ref(&self) -> &dyn Any;
    fn as_any_ref_mut(&mut self) -> &mut dyn Any;
    fn name(&self) -> &str {
        core::any::type_name::<Self>()
    }
    fn inner_type_id(&self) -> TypeId;
    fn display(&self) -> core::result::Result<String, core::fmt::Error> {
        Ok(format!("#<{}>", self.name()))
    }
    fn as_serializable_steelval(&mut self) -> Option<SerializableSteelVal> {
        None
    }

    fn as_serializable_steelval_with_ctx(
        &mut self,
        ctx: &mut SerializationContext,
    ) -> Option<Result<SerializableSteelVal>>
    where
        Self: 'static,
    {
        use crate::values::serde::call_serializer;
        call_serializer::<Self>(ctx, &self).map(|x| {
            x.map(|x| {
                SerializableSteelVal::NativeStruct(core::any::type_name::<Self>().to_string(), x)
            })
        })
    }

    fn drop_mut(&mut self, _drop_handler: &mut IterativeDropHandler) {}
    fn visit_children(&self, _context: &mut MarkAndSweepContext) {}
    fn visit_children_for_equality(&self, _visitor: &mut cycles::EqualityVisitor) {}
    fn check_equality_hint(&self, _other: &dyn CustomType) -> bool {
        true
    }
    fn check_equality_hint_general(&self, _other: &SteelVal) -> bool {
        false
    }

    #[cfg(feature = "custom-hash")]
    fn try_as_dyn_hash(&self) -> Option<&dyn DynHash> {
        None
    }

    #[doc(hidden)]
    fn into_error_(self) -> core::result::Result<SteelErr, Self>
    where
        Self: Sized,
    {
        Err(self)
    }
}

impl<T: Custom + MaybeSendSyncStatic> CustomType for T {
    fn as_any_ref(&self) -> &dyn Any {
        self as &dyn Any
    }
    fn as_any_ref_mut(&mut self) -> &mut dyn Any {
        self as &mut dyn Any
    }
    fn inner_type_id(&self) -> TypeId {
        core::any::TypeId::of::<Self>()
    }
    fn display(&self) -> core::result::Result<String, core::fmt::Error> {
        if let Some(formatted) = self.fmt() {
            formatted
        } else {
            Ok(format!("#<{}>", self.name()))
        }
    }

    fn as_serializable_steelval(&mut self) -> Option<SerializableSteelVal> {
        <T as Custom>::into_serializable_steelval(self)
    }

    fn drop_mut(&mut self, drop_handler: &mut IterativeDropHandler) {
        self.gc_drop_mut(drop_handler)
    }

    fn visit_children(&self, context: &mut MarkAndSweepContext) {
        self.gc_visit_children(context)
    }

    // TODO: Equality visitor
    fn visit_children_for_equality(&self, visitor: &mut cycles::EqualityVisitor) {
        self.visit_equality(visitor)
    }

    fn check_equality_hint(&self, other: &dyn CustomType) -> bool {
        self.equality_hint(other)
    }

    fn check_equality_hint_general(&self, other: &SteelVal) -> bool {
        self.equality_hint_general(other)
    }

    fn into_error_(self) -> core::result::Result<SteelErr, Self>
    where
        Self: Sized,
    {
        self.into_error()
    }

    #[cfg(feature = "custom-hash")]
    fn try_as_dyn_hash(&self) -> Option<&dyn DynHash> {
        Custom::try_as_dyn_hash(self)
    }
}

impl<T: CustomType + 'static> IntoSteelVal for T {
    const RETURN_TYPE: crate::value_type::ValueType = crate::value_type::ValueType::Custom(
        crate::value_type::CustomTypeName::Of(core::any::type_name::<T>),
    );

    fn into_steelval(self) -> Result<SteelVal> {
        Ok(SteelVal::Custom(Gc::new_mut(Box::new(self))))
    }

    fn as_error(self) -> core::result::Result<SteelErr, Self> {
        T::into_error_(self)
    }
}

pub trait IntoSerializableSteelVal {
    fn into_serializable_steelval(val: &SteelVal) -> Result<SerializableSteelVal>;
}

impl<T: CustomType + Clone + Send + Sync + 'static> IntoSerializableSteelVal for T {
    fn into_serializable_steelval(val: &SteelVal) -> Result<SerializableSteelVal> {
        if let SteelVal::Custom(v) = val {
            let left = v.read().as_any_ref().downcast_ref::<T>().cloned();
            let _lifted = left.ok_or_else(|| {
                let error_message = format!(
                    "Type Mismatch: Type of SteelVal: {:?}, did not match the given type: {}",
                    val,
                    core::any::type_name::<Self>()
                );
                SteelErr::new(ErrorKind::ConversionError, error_message)
            });

            todo!()
        } else {
            let error_message = format!(
                "Type Mismatch: Type of SteelVal: {:?} did not match the given type, expecting opaque struct: {}",
                val,
                core::any::type_name::<Self>()
            );

            Err(SteelErr::new(ErrorKind::ConversionError, error_message))
        }
    }
}

// TODO: Marshalling out of the type could also try to yoink from a native steel struct.
// If possible, we can try to line the constructor up with the fields
impl<T: CustomType + Clone + 'static> FromSteelVal for T {
    const ARG_TYPE: crate::value_type::ArgType =
        crate::value_type::ArgType(&[crate::value_type::ValueType::Custom(
            crate::value_type::CustomTypeName::Of(core::any::type_name::<T>),
        )]);

    fn from_steelval(val: &SteelVal) -> Result<Self> {
        if let SteelVal::Custom(v) = val {
            // let left_type = v.borrow().as_any_ref();
            // TODO: @Matt - dylibs cause issues here, as the underlying type ids are different
            // across workspaces and builds
            let left = v.read().as_any_ref().downcast_ref::<T>().cloned();
            left.ok_or_else(|| {
                let error_message = format!(
                    "Type Mismatch: Type of SteelVal: {:?}, did not match the given type: {}",
                    val,
                    core::any::type_name::<Self>()
                );
                SteelErr::new(ErrorKind::ConversionError, error_message)
            })
        } else {
            let error_message = format!(
                "Type Mismatch: Type of SteelVal: {:?} did not match the given type, expecting opaque struct: {}",
                val,
                core::any::type_name::<Self>()
            );

            Err(SteelErr::new(ErrorKind::ConversionError, error_message))
        }
    }
}

/// The entry point for turning values into SteelVals
/// The is implemented for most primitives and collections
/// You can also manually implement this for any type, or can optionally
/// get this implementation for a custom struct by using the custom
/// steel derive.
pub trait IntoSteelVal: Sized {
    /// What every successful conversion produces, for the signature of a
    /// function registered with `register_fn`. Only claim what always holds.
    const RETURN_TYPE: crate::value_type::ValueType = crate::value_type::ValueType::Any;

    fn into_steelval(self) -> Result<SteelVal>;

    #[doc(hidden)]
    fn as_error(self) -> core::result::Result<SteelErr, Self> {
        Err(self)
    }
}

/// The exit point for turning SteelVals into outside world values
/// This is implement for most primitives and collections
/// You can also manually implement this for any type, or can optionally
/// get this implementation for a custom struct by using the custom
/// steel derive.
pub trait FromSteelVal: Sized {
    /// What a successful conversion proves the value was, for the signature
    /// of a function registered with `register_fn`. Only claim what always
    /// holds, since a value outside it must fail to convert.
    const ARG_TYPE: crate::value_type::ArgType = crate::value_type::ArgType::ANY;

    fn from_steelval(val: &SteelVal) -> Result<Self>;
}

pub trait PrimitiveAsRef<'a>: Sized {
    fn primitive_as_ref(val: &'a SteelVal) -> Result<Self>;
    fn maybe_primitive_as_ref(val: &'a SteelVal) -> Option<Self>;
}

pub trait PrimitiveAsRefMut<'a>: Sized {
    fn primitive_as_ref(val: &'a mut SteelVal) -> Result<Self>;
    fn maybe_primitive_as_ref(val: &'a mut SteelVal) -> Option<Self>;
}

pub struct RestArgsIter<'a, T>(
    pub core::iter::Map<core::slice::Iter<'a, SteelVal>, fn(&'a SteelVal) -> Result<T>>,
);

impl<'a, T: PrimitiveAsRef<'a> + 'a> RestArgsIter<'a, T> {
    pub fn new(
        args: core::iter::Map<core::slice::Iter<'a, SteelVal>, fn(&'a SteelVal) -> Result<T>>,
    ) -> Self {
        RestArgsIter(args)
    }

    pub fn from_slice(args: &'a [SteelVal]) -> Result<Self> {
        Ok(RestArgsIter(args.iter().map(T::primitive_as_ref)))
    }
}

impl<'a, T> Iterator for RestArgsIter<'a, T> {
    type Item = Result<T>;

    fn next(&mut self) -> Option<Self::Item> {
        self.0.next()
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        self.0.size_hint()
    }
}

impl<'a, T> ExactSizeIterator for RestArgsIter<'a, T> {}

pub struct RestArgs<T: FromSteelVal>(pub Vec<T>);

impl<T: FromSteelVal> RestArgs<T> {
    pub fn new(args: Vec<T>) -> Self {
        RestArgs(args)
    }

    pub fn from_slice(args: &[SteelVal]) -> Result<Self> {
        args.iter()
            .map(|x| T::from_steelval(x))
            .collect::<Result<Vec<_>>>()
            .map(RestArgs)
    }
}

impl<T: FromSteelVal> core::ops::Deref for RestArgs<T> {
    type Target = [T];

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

mod private {

    use core::any::Any;

    pub trait Sealed {}

    impl<T: Any> Sealed for T {}
}

pub enum SRef<'b, T: ?Sized + 'b> {
    Temporary(&'b T),
    Owned(MappedScopedReadContainer<'b, T>),
}

impl<'b, T: ?Sized + 'b> Deref for SRef<'b, T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        match self {
            SRef::Temporary(inner) => inner,
            SRef::Owned(inner) => inner,
        }
    }
}

// Can you take a steel val and execute operations on it by reference
pub trait AsRefSteelVal: Sized {
    type Nursery: Default;

    /// What a successful borrow proves the value was, like
    /// [`FromSteelVal::ARG_TYPE`].
    const ARG_TYPE: crate::value_type::ArgType = crate::value_type::ArgType::ANY;

    fn as_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<SRef<'b, Self>>;
}

pub trait AsSlice<T> {
    fn as_slice_repr(&self) -> &[T];
}

impl<T> AsSlice<T> for Vec<T> {
    fn as_slice_repr(&self) -> &[T] {
        self.as_slice()
    }
}

// TODO: Try to incorporate these all into one trait if possible
pub trait AsRefSteelValFromUnsized<T>: Sized {
    type Output: AsSlice<T>;

    fn as_ref_from_unsized(val: &SteelVal) -> Result<Self::Output>;
}

pub trait AsRefMutSteelVal: Sized {
    /// What a successful borrow proves the value was, like
    /// [`FromSteelVal::ARG_TYPE`].
    const ARG_TYPE: crate::value_type::ArgType = crate::value_type::ArgType::ANY;

    fn as_mut_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<MappedScopedWriteContainer<'b, Self>>;
}

pub(crate) trait AsRefMutSteelValFromRef: Sized {
    fn as_mut_ref_from_ref(val: &SteelVal) -> crate::rvals::Result<TemporaryMutableView<Self>>;
}

pub(crate) trait AsRefSteelValFromRef: Sized {
    fn as_ref_from_ref(val: &SteelVal) -> crate::rvals::Result<TemporaryReadonlyView<Self>>;
}

impl AsRefSteelVal for StructRef {
    type Nursery = ();

    fn as_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<SRef<'b, Self>> {
        if let SteelVal::CustomStruct(l) = val {
            Ok(SRef::Temporary(l))
        } else {
            stop!(TypeMismatch => "Value cannot be referenced as a list")
        }
    }
}

impl<T: CustomType + MaybeSendSyncStatic> AsRefSteelVal for T {
    type Nursery = ();

    const ARG_TYPE: crate::value_type::ArgType =
        crate::value_type::ArgType(&[crate::value_type::ValueType::Custom(
            crate::value_type::CustomTypeName::Of(core::any::type_name::<T>),
        )]);

    fn as_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<SRef<'b, Self>> {
        if let SteelVal::Custom(v) = val {
            let res = ScopedReadContainer::map(v.read(), |x| x.as_any_ref());

            if res.is::<T>() {
                Ok(SRef::Owned(MappedScopedReadContainer::map(res, |x| {
                    x.downcast_ref::<T>().unwrap()
                })))
            } else {
                let error_message = format!(
                    "Type Mismatch: Type of SteelVal: {} did not match the given type: {}",
                    val,
                    core::any::type_name::<Self>()
                );
                Err(SteelErr::new(ErrorKind::ConversionError, error_message))
            }
            // res
        } else {
            let error_message = format!(
                "Type Mismatch: Type of SteelVal: {} did not match the given type: {}",
                val,
                core::any::type_name::<Self>()
            );

            Err(SteelErr::new(ErrorKind::ConversionError, error_message))
        }
    }
}

impl<T: CustomType + MaybeSendSyncStatic> AsRefMutSteelVal for T {
    const ARG_TYPE: crate::value_type::ArgType =
        crate::value_type::ArgType(&[crate::value_type::ValueType::Custom(
            crate::value_type::CustomTypeName::Of(core::any::type_name::<T>),
        )]);

    fn as_mut_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<MappedScopedWriteContainer<'b, Self>> {
        if let SteelVal::Custom(v) = val {
            let res = ScopedWriteContainer::map(v.write(), |x| x.as_any_ref_mut());

            if res.is::<T>() {
                Ok(MappedScopedWriteContainer::map(res, |x| {
                    x.downcast_mut::<T>().unwrap()
                }))
            } else {
                let error_message = format!(
                    "Type Mismatch: Type of SteelVal: {} did not match the given type: {}",
                    val,
                    core::any::type_name::<Self>()
                );
                Err(SteelErr::new(ErrorKind::ConversionError, error_message))
            }
            // res
        } else {
            let error_message = format!(
                "Type Mismatch: Type of SteelVal: {} did not match the given type: {}",
                val,
                core::any::type_name::<Self>()
            );

            Err(SteelErr::new(ErrorKind::ConversionError, error_message))
        }
    }
}

impl ast::TryFromSteelValVisitorForExprKind {
    pub fn visit_syntax_object(&mut self, value: &Syntax) -> Result<ExprKind> {
        // A template's syntax has no scopes until the kernel gives it the expansion's, so it
        // doesn't take those of the list it's in
        let scopes = value.scopes.clone();

        let outer_scopes = core::mem::replace(&mut self.scopes, scopes.clone());
        let mut expr = self.syntax_object_to_expr(value);
        self.scopes = outer_scopes;

        // Literals and lists keep their own scopes too, so `datum->syntax` can use them as
        // context
        match &mut expr {
            Ok(ExprKind::Atom(a)) if a.syn.scopes.is_empty() => a.syn.scopes = scopes.clone(),
            Ok(ExprKind::List(l)) if l.scopes.is_empty() => l.scopes = value.scopes.clone(),
            _ => {}
        }
        // A list keeps where it's written, whichever way it was converted
        if let Ok(ExprKind::List(l)) = &mut expr {
            if l.location.source_id().is_none() && value.span.source_id().is_some() {
                l.location = value.span;
            }
        }

        expr
    }

    fn syntax_object_to_expr(&mut self, value: &Syntax) -> Result<ExprKind> {
        let span = value.span;

        // dbg!(&span);
        // let source = self.source.clone();
        match &value.syntax {
            // Mutual recursion case
            SyntaxObject(s) => self.visit_syntax_object(s),
            BoolV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::BooleanLiteral(*x),
                span,
            )))),
            NumV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                RealLiteral::Float((*x).into()).into(),
                span,
            )))),
            IntV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                RealLiteral::Int(IntLiteral::Small(*x)).into(),
                span,
            )))),
            VectorV(lst) => {
                let items: Result<ThinVec<ExprKind>> = lst.iter().map(|x| self.visit(x)).collect();
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span,
                }))
            }
            MutableVector(v) => {
                let items = self.visit_mutable_vector(v);
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span,
                }))
            }
            StringV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::StringLiteral(x.as_str().into()),
                span,
            )))),

            KeywordV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::Keyword(keyword_spelling(x).into()),
                span,
            )))),
            SymbolV(x) if keyword_argument_symbol(x).is_some() => {
                Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                    Datum::Keyword(keyword_argument_symbol(x).unwrap().into()),
                    span,
                ))))
            }

            SymbolV(x) => {
                let mut syn = SyntaxObject::new(Datum::Identifier(x.as_str().into()), span);
                syn.scopes = value.scopes.clone();
                Ok(ExprKind::Atom(Atom::new(syn)))
            }

            ListV(l) => {
                if let Some(data) = self.visit_data_list(l) {
                    return data;
                }

                // Rooted - things operate as normal
                if self.qq_depth == 0 {
                    let maybe_special_form = l.first().and_then(|x| {
                        x.as_symbol()
                            .or_else(|| x.as_syntax_object().and_then(|x| x.syntax.as_symbol()))
                    });

                    match maybe_special_form {
                        Some(x) if x.as_str() == "quote" => {
                            if self.quoted {
                                let items: core::result::Result<ThinVec<ExprKind>, _> =
                                    l.iter().map(|x| self.visit(x)).collect();

                                return Ok(ExprKind::List(ast::List::new(items?)));
                            }

                            self.quoted = true;

                            let return_value = l
                                .into_iter()
                                .map(|x| self.visit(x))
                                .collect::<core::result::Result<ThinVec<_>, _>>()?
                                .try_into()?;

                            self.quoted = false;

                            return Ok(return_value);
                        }
                        // A procedural macro's definition stays a list for the kernel
                        Some(x)
                            if x.as_str() == "define-syntax"
                                // In quoted data it's data
                                && (self.quoted
                                    || self.in_transformer
                                    || !l.get(2).is_some_and(ast::is_syntax_rules)) =>
                        {
                            let in_transformer = core::mem::replace(&mut self.in_transformer, true);
                            let items: core::result::Result<ThinVec<ExprKind>, _> =
                                l.iter().map(|x| self.visit(x)).collect();
                            self.in_transformer = in_transformer;

                            return Ok(ExprKind::List(ast::List::new(items?)));
                        } // "quasiquote" => {
                        //     self.qq_depth += 1;
                        // }
                        // None => {
                        // return Ok(ExprKind::empty());
                        // }
                        _ => {}
                    }
                }

                if self.force_hir {
                    let items: core::result::Result<ThinVec<ExprKind>, _> =
                        l.iter().map(|x| self.visit(x)).collect();

                    return Ok(ExprKind::List(ast::List::new(items?)));
                }

                // Code stays a list, like written code, so its head means what it's bound to
                // where it's expanded, not what it's spelled like
                let items = l
                    .into_iter()
                    .map(|x| self.visit(x))
                    .collect::<core::result::Result<ThinVec<_>, _>>()?;
                let mut list = ast::List::new(items);
                list.location = span;
                Ok(ExprKind::List(list))
            }

            Pair(p) => {
                let (items, improper) = improper_list_elements(p);
                let items: Result<ThinVec<ExprKind>> =
                    items.iter().map(|x| self.visit(x)).collect();
                Ok(ExprKind::List(
                    crate::parser::ast::List::new_maybe_improper(items?, improper),
                ))
            }
            CharV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::CharacterLiteral(*x),
                span,
            )))),
            _ => stop!(ConversionError => "unable to convert {:?} to expression", &value.syntax),
        }
    }
}

// The elements of an improper list, with whether the last one is its tail
pub(crate) fn improper_list_elements(pair: &crate::values::lists::Pair) -> (Vec<SteelVal>, bool) {
    let mut items = vec![pair.car()];
    let mut tail = pair.cdr();

    loop {
        match tail {
            Pair(p) => {
                items.push(p.car());
                tail = p.cdr();
            }
            ListV(l) => {
                items.extend(l.iter().cloned());
                return (items, false);
            }
            other => {
                items.push(other);
                return (items, true);
            }
        }
    }
}

// Gives each list `scopes` if it has none, then adds `use_site`, marking it as written at the
// macro use
pub(crate) fn with_list_scopes(
    value: &SteelVal,
    scopes: &steel_parser::scopes::ScopeSetId,
    use_site: steel_parser::scopes::Scope,
) -> SteelVal {
    let each = |items: &crate::values::lists::List<SteelVal>| -> SteelVal {
        ListV(
            items
                .iter()
                .map(|x| with_list_scopes(x, scopes, use_site))
                .collect(),
        )
    };
    match value {
        SyntaxObject(s) => match &s.syntax {
            ListV(items) => {
                let mut syntax = Syntax::clone(s);
                syntax.syntax = each(items);
                if syntax.scopes.is_empty() {
                    syntax.scopes = scopes.clone();
                }
                syntax.scopes = syntax.scopes.add(use_site);
                SyntaxObject(Gc::new(syntax))
            }
            _ => value.clone(),
        },
        ListV(items) => each(items),
        _ => value.clone(),
    }
}

#[derive(Debug, Clone)]
pub struct Syntax {
    pub(crate) raw: Option<SteelVal>,
    pub(crate) syntax: SteelVal,
    span: Span,
    scopes: steel_parser::scopes::ScopeSetId,
    // The syntax object id of the AST node this came from, when it came from one.
    // Compiler passes written in Steel get syntax with ids, so it can go back to the
    // same nodes (see compiler/passes/syntax_bridge.rs).
    id: Option<u32>,
}

impl Syntax {
    pub fn new(syntax: SteelVal, span: Span) -> Syntax {
        Self {
            raw: None,
            syntax,
            span,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            id: None,
        }
    }

    pub fn proto(raw: SteelVal, syntax: SteelVal, span: Span) -> Syntax {
        Self {
            raw: Some(raw),
            syntax,
            span,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            id: None,
        }
    }

    // Its datum is made from the syntax when it's asked for, rather than kept
    pub(crate) fn lazy(raw: Option<SteelVal>, syntax: SteelVal, span: Span) -> Syntax {
        Self {
            raw,
            syntax,
            span,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            id: None,
        }
    }

    pub(crate) fn with_scopes(mut self, scopes: steel_parser::scopes::ScopeSetId) -> Syntax {
        self.scopes = scopes;
        self
    }

    pub(crate) fn with_id(mut self, id: u32) -> Syntax {
        self.id = Some(id);
        self
    }

    pub(crate) fn id(&self) -> Option<u32> {
        self.id
    }

    // New contents for this syntax, keeping its span, scopes and id, so a compiler pass
    // that rebuilds a form still has the form it started from
    pub(crate) fn rebuilt(&self, syntax: SteelVal) -> Syntax {
        Syntax {
            raw: None,
            syntax,
            span: self.span,
            scopes: self.scopes.clone(),
            id: self.id,
        }
    }

    pub(crate) fn scopes(&self) -> steel_parser::scopes::ScopeSetId {
        self.scopes.clone()
    }

    pub fn syntax_e(&self) -> SteelVal {
        self.syntax.clone()
    }

    pub fn new_with_source(syntax: SteelVal, span: Span) -> Syntax {
        Self {
            raw: None,
            syntax,
            span,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            id: None,
        }
    }

    pub fn syntax_loc(&self) -> Span {
        self.span
    }

    pub fn syntax_datum_raw(&self) -> SteelVal {
        self.syntax_datum()
    }

    pub fn syntax_datum(&self) -> SteelVal {
        self.checked_datum(None).expect("only limit checks fail")
    }

    // `syntax_datum`, with `doing` checking the limits as it goes
    pub(crate) fn checked_datum(&self, doing: Option<&str>) -> Result<SteelVal> {
        use rebuild::{rebuild, Part};

        if let Some(raw) = &self.raw {
            return Ok(raw.clone());
        }

        let part = |value: &SteelVal| {
            Ok(match value {
                SyntaxObject(s) => match &s.raw {
                    Some(raw) => Part::Replace(raw.clone()),
                    None => Part::Rebuild(s.syntax.clone()),
                },
                ListV(_) | VectorV(_) => Part::Elements,
                _ => Part::Keep,
            })
        };
        let datum = rebuild(&self.syntax, doing, part, |_, new| new)?;
        Ok(datum.unwrap_or_else(|| self.syntax.clone()))
    }

    // Adds the scopes of `other`, marking this as written by a template
    pub(crate) fn with_mark_of(mut self, other: &Syntax) -> Syntax {
        self.scopes = self.scopes.union(&other.scopes);

        self
    }

    fn steelval_to_marked_exprkind(value: &SteelVal) -> Result<ExprKind> {
        let convert = Self::steelval_to_marked_exprkind;

        match value {
            // Mutual recursion case
            SyntaxObject(s) => s.to_exprkind(),
            BoolV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                Datum::BooleanLiteral(*x),
            )))),
            NumV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                RealLiteral::Float((*x).into()).into(),
            )))),
            IntV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                RealLiteral::Int(IntLiteral::Small(*x)).into(),
            )))),
            VectorV(lst) => {
                let items: Result<ThinVec<ExprKind>> = lst.iter().map(convert).collect();
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span: Span::default(),
                }))
            }
            MutableVector(v) => {
                let items: Result<ThinVec<ExprKind>> =
                    v.borrow(|x| x.clone()).iter().map(convert).collect();
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span: Span::default(),
                }))
            }
            StringV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                Datum::StringLiteral(x.as_str().into()),
            )))),
            // LambdaV(_) => Err("Can't convert from Lambda to expression!"),
            // MacroV(_) => Err("Can't convert from Macro to expression!"),
            SymbolV(x) => {
                let syn = SyntaxObject::default(Datum::Identifier(x.as_str().into()));
                Ok(ExprKind::Atom(Atom::new(syn)))
            }
            ListV(l) => {
                let items: Result<ThinVec<ExprKind>> = l.iter().map(convert).collect();

                Ok(ExprKind::List(crate::parser::ast::List::new(items?)))
            }
            Pair(p) => {
                let (items, improper) = improper_list_elements(p);
                let items: Result<ThinVec<ExprKind>> = items.iter().map(convert).collect();
                Ok(ExprKind::List(
                    crate::parser::ast::List::new_maybe_improper(items?, improper),
                ))
            }
            CharV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                Datum::CharacterLiteral(*x),
            )))),
            _ => stop!(ConversionError => "unable to convert {:?} to expression", value),
        }
    }

    // TODO: match on self.syntax. If its itself a syntax object, then just recur on that until we bottom out
    // Otherwise, reconstruct the ExprKind and replace the span and source information into the representation
    pub fn to_exprkind(&self) -> Result<ExprKind> {
        let span = self.span;
        // let source = self.source.clone();
        match &self.syntax {
            // Mutual recursion case
            SyntaxObject(s) => s.to_exprkind(),
            BoolV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::BooleanLiteral(*x),
                span,
            )))),
            NumV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                RealLiteral::Float((*x).into()).into(),
                span,
            )))),
            IntV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                RealLiteral::Int(IntLiteral::Small(*x)).into(),
                span,
            )))),
            VectorV(lst) => {
                let items: Result<ThinVec<ExprKind>> =
                    lst.iter().map(Self::steelval_to_marked_exprkind).collect();
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span,
                }))
            }
            MutableVector(v) => {
                let items: Result<ThinVec<ExprKind>> = v
                    .borrow(|x| x.clone())
                    .iter()
                    .map(Self::steelval_to_marked_exprkind)
                    .collect();
                Ok(ExprKind::Vector(crate::parser::ast::Vector {
                    args: items?,
                    bytes: false,
                    span,
                }))
            }
            StringV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::StringLiteral(x.as_str().into()),
                span,
            )))),
            // LambdaV(_) => Err("Can't convert from Lambda to expression!"),
            // MacroV(_) => Err("Can't convert from Macro to expression!"),
            SymbolV(x) => {
                let mut syn = SyntaxObject::new(Datum::Identifier(x.as_str().into()), span);
                syn.scopes = self.scopes.clone();
                Ok(ExprKind::Atom(Atom::new(syn)))
            }
            ListV(l) => {
                let items: Result<ThinVec<ExprKind>> =
                    l.iter().map(Self::steelval_to_marked_exprkind).collect();

                Ok(ExprKind::List(crate::parser::ast::List::new(items?)))
            }
            Pair(p) => {
                let (items, improper) = improper_list_elements(p);
                let items: Result<ThinVec<ExprKind>> = items
                    .iter()
                    .map(Self::steelval_to_marked_exprkind)
                    .collect();
                Ok(ExprKind::List(
                    crate::parser::ast::List::new_maybe_improper(items?, improper),
                ))
            }
            CharV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::CharacterLiteral(*x),
                span,
            )))),
            _ => stop!(ConversionError => "unable to convert {:?} to expression", &self.syntax),
        }
    }
}

impl IntoSteelVal for Syntax {
    fn into_steelval(self) -> Result<SteelVal> {
        Ok(SteelVal::SyntaxObject(Gc::new(self)))
    }
}

impl AsRefSteelVal for Syntax {
    type Nursery = ();

    fn as_ref<'b, 'a: 'b>(val: &'a SteelVal) -> Result<SRef<'b, Self>> {
        if let SteelVal::SyntaxObject(s) = val {
            Ok(SRef::Temporary(s))
        } else {
            stop!(TypeMismatch => "Value cannot be referenced as a syntax object: {}", val)
        }
    }
}

impl From<Syntax> for SteelVal {
    fn from(val: Syntax) -> Self {
        SteelVal::SyntaxObject(Gc::new(val))
    }
}

pub struct SerializedNativeStructSpec {}

mod serialization;
pub use serialization::*;

#[derive(Clone, Debug, PartialEq, Eq)]
#[repr(transparent)]
pub struct SteelMutableVector(pub(crate) Gc<RefCell<Vec<SteelVal>>>);

#[derive(Clone, Debug, PartialEq, Eq)]
#[repr(transparent)]
pub struct SteelVector(pub(crate) Gc<Vector<SteelVal>>);

impl FromIterator<SteelVal> for SteelVector {
    fn from_iter<T: IntoIterator<Item = SteelVal>>(iter: T) -> Self {
        let vec = Vector::from_iter(iter);
        SteelVector(Gc::new(vec))
    }
}

impl Deref for SteelVector {
    type Target = Vector<SteelVal>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl From<Gc<Vector<SteelVal>>> for SteelVector {
    fn from(value: Gc<Vector<SteelVal>>) -> Self {
        SteelVector(value)
    }
}

#[derive(Clone, Debug, PartialEq)]
#[repr(transparent)]
pub struct SteelHashMap(pub(crate) Gc<HashMap<SteelVal, SteelVal>>);

// Hashes a hash map's or a hash set's entries so that the order they come in
// doesn't matter, since two that are equal can iterate differently.
fn hash_unordered<T: Hash, H: Hasher>(len: usize, entries: impl Iterator<Item = T>, state: &mut H) {
    let mut sum = 0u64;
    for entry in entries {
        let mut hasher = rustc_hash::FxHasher::default();
        entry.hash(&mut hasher);
        sum = sum.wrapping_add(hasher.finish());
    }
    len.hash(state);
    sum.hash(state);
}

impl Hash for SteelHashMap {
    fn hash<H>(&self, state: &mut H)
    where
        H: Hasher,
    {
        hash_unordered(self.len(), self.iter(), state);
    }
}

impl Deref for SteelHashMap {
    type Target = HashMap<SteelVal, SteelVal>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl From<Gc<HashMap<SteelVal, SteelVal>>> for SteelHashMap {
    fn from(value: Gc<HashMap<SteelVal, SteelVal>>) -> Self {
        SteelHashMap(value)
    }
}

#[derive(Clone, Debug, PartialEq)]
#[repr(transparent)]
pub struct SteelHashSet(pub(crate) Gc<HashSet<SteelVal>>);

impl Hash for SteelHashSet {
    fn hash<H>(&self, state: &mut H)
    where
        H: Hasher,
    {
        hash_unordered(self.len(), self.iter(), state);
    }
}

impl Deref for SteelHashSet {
    type Target = HashSet<SteelVal>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl From<Gc<HashSet<SteelVal>>> for SteelHashSet {
    fn from(value: Gc<HashSet<SteelVal>>) -> Self {
        SteelHashSet(value)
    }
}

pub enum TypeKind {
    Any,
    Bool,
    Num,
    Int,
    Char,
    Vector(Box<TypeKind>),
    Void,
    String,
    Function,
    HashMap(Box<TypeKind>, Box<TypeKind>),
    HashSet(Box<TypeKind>),
    List(Box<TypeKind>),
}

/// What a strong box (`box-strong`) holds its value in
pub type StrongBox = Gc<crate::values::lock::SpinLock<BoxContents>>;

/// The value in a strong box. Laid out as the value itself, which the jit reads and
/// writes in place.
#[repr(transparent)]
#[derive(Debug)]
pub struct BoxContents(pub SteelVal);

impl core::ops::Deref for BoxContents {
    type Target = SteelVal;
    fn deref(&self) -> &SteelVal {
        &self.0
    }
}

impl core::ops::DerefMut for BoxContents {
    fn deref_mut(&mut self) -> &mut SteelVal {
        &mut self.0
    }
}

impl Drop for BoxContents {
    fn drop(&mut self) {
        crate::rvals::cycles::drop_nested(core::mem::take(&mut self.0));
    }
}

/// A value as represented in the runtime.
#[repr(C, u8)]
pub enum SteelVal {
    /// Represents a bytecode closure.
    Closure(Gc<ByteCodeLambda>),
    /// Represents a boolean value.
    BoolV(bool),
    /// Represents a number, currently only f64 numbers are supported.
    NumV(f64),
    /// Represents an integer.
    IntV(isize),
    /// Represents a rational number.
    Rational(Rational32),
    /// Represents a character type
    CharV(char),
    /// Vectors are represented as `steel_imbl` vectors, which are immutable
    /// data structures
    VectorV(SteelVector),
    /// Void return value
    Void,
    /// Represents strings
    StringV(SteelString),
    /// Represents built in rust functions
    FuncV(FunctionSignature),
    /// Represents a symbol, internally represented as `String`s
    SymbolV(SteelString),
    /// Container for a type that implements the `Custom Type` trait. (trait object)
    Custom(GcMut<Box<dyn CustomType>>), // TODO: @Matt - consider using just a mutex here, to relax some of the bounds?
    // Embedded HashMap
    HashMapV(SteelHashMap),
    // Embedded HashSet
    HashSetV(SteelHashSet),
    /// Represents a scheme-only struct
    CustomStruct(StructRef),
    /// Represents a port object
    PortV(SteelPort),
    /// Generic iterator wrapper
    IterV(Gc<Transducer>),
    /// Reducers
    ReducerV(Gc<Reducer>),
    /// Async Function wrapper
    FutureFunc(BoxedAsyncFunctionSignature),
    // Boxed Future Result
    FutureV(Gc<FutureResult>),
    /// Custom closure. The discriminant skips 20, which streams had, so that
    /// the tags after it are unchanged.
    BoxedFunction(Gc<BoxedDynFunction>) = 21,
    // Continuation
    ContinuationFunction(Continuation),
    // Function Pointer
    // #[cfg(feature = "jit")]
    // CompiledFunction(Box<JitFunctionPointer>),
    // List
    ListV(crate::values::lists::List<SteelVal>),
    // Holds a pair that contains 2 `SteelVal`.
    Pair(Gc<crate::values::lists::Pair>),
    // Mutable functions
    MutFunc(MutFunctionSignature),
    // Built in functions
    BuiltIn(BuiltInSignature),
    // Mutable vector
    MutableVector(HeapRef<HeapVec>),
    // This should delegate to the underlying iterator - can allow for faster raw iteration if possible
    // Should allow for polling just a raw "next" on underlying elements
    BoxedIterator(GcMut<OpaqueIterator>),
    // Contains a syntax object.
    SyntaxObject(Gc<Syntax>),
    // A strong box (`box-strong`): reference counted, not traced. Behind the
    // same spin lock as heap boxes and bytevectors, so the jit can read and
    // write it inline.
    Boxed(StrongBox),
    // Holds a SteelVal on the heap.
    HeapAllocated(HeapRef<SteelVal>),
    // TODO: This itself, needs to be boxed unfortunately.
    Reference(Gc<OpaqueReference<'static>>),
    // Like IntV but supports larger values.
    BigNum(Gc<BigInt>),
    // Like Rational but supports larger numerators and denominators.
    BigRational(Gc<BigRational>),
    // A complex number.
    Complex(Gc<SteelComplex>),
    // Byte vectors
    ByteVector(SteelByteVector),
    // A flat, immutable vector. This is a contiguous steel_vec::Vec instead of
    // an rrb tree like VectorV, so the jit can address elements directly. It is
    // immutable and so can't form a cycle, which is why it is reference counted
    // and not registered with the collector.
    FlatVector(Gc<steel_vec::Vec<SteelVal>>),
    // A struct whose fields can be assigned. Laid out like CustomStruct, but
    // owned by the heap, since assignment can make a cycle.
    MutableStruct(crate::values::structs::MutableStructRef),
    // A keyword, `#:k`, by its name without the `#:`. Not a symbol, as in Racket: the symbol
    // spelled `#:k` is another value.
    KeywordV(SteelString),
}

impl Clone for SteelVal {
    #[inline(always)]
    fn clone(&self) -> Self {
        match self {
            Closure(gc) => Self::Closure(Gc::clone(gc)),
            BoolV(b) => Self::BoolV(*b),
            NumV(n) => Self::NumV(*n),
            IntV(i) => Self::IntV(*i),
            Rational(ratio) => Self::Rational(*ratio),
            CharV(c) => Self::CharV(*c),
            VectorV(steel_vector) => Self::VectorV(steel_vector.clone()),
            Void => Self::Void,
            StringV(steel_string) => Self::StringV(steel_string.clone()),
            FuncV(f) => Self::FuncV(*f),
            SymbolV(steel_string) => Self::SymbolV(steel_string.clone()),
            SteelVal::Custom(gc) => SteelVal::Custom(gc.clone()),
            HashMapV(steel_hash_map) => SteelVal::HashMapV(steel_hash_map.clone()),
            HashSetV(steel_hash_set) => SteelVal::HashSetV(steel_hash_set.clone()),
            CustomStruct(gc) => SteelVal::CustomStruct(gc.clone()),
            MutableStruct(s) => SteelVal::MutableStruct(s.clone()),
            PortV(steel_port) => SteelVal::PortV(steel_port.clone()),
            IterV(gc) => SteelVal::IterV(gc.clone()),
            ReducerV(gc) => SteelVal::ReducerV(gc.clone()),
            FutureFunc(f) => SteelVal::FutureFunc(f.clone()),
            FutureV(gc) => SteelVal::FutureV(gc.clone()),
            BoxedFunction(gc) => SteelVal::BoxedFunction(gc.clone()),
            ContinuationFunction(continuation) => {
                SteelVal::ContinuationFunction(continuation.clone())
            }
            ListV(generic_list) => SteelVal::ListV(generic_list.clone()),
            SteelVal::Pair(gc) => SteelVal::Pair(gc.clone()),
            MutFunc(f) => SteelVal::MutFunc(*f),
            BuiltIn(f) => SteelVal::BuiltIn(*f),
            MutableVector(heap_ref) => SteelVal::MutableVector(heap_ref.clone()),
            BoxedIterator(gc) => SteelVal::BoxedIterator(gc.clone()),
            SteelVal::SyntaxObject(gc) => SteelVal::SyntaxObject(gc.clone()),
            Boxed(gc) => SteelVal::Boxed(gc.clone()),
            HeapAllocated(heap_ref) => SteelVal::HeapAllocated(heap_ref.clone()),
            Reference(gc) => SteelVal::Reference(gc.clone()),
            BigNum(gc) => SteelVal::BigNum(gc.clone()),
            SteelVal::BigRational(gc) => SteelVal::BigRational(gc.clone()),
            Complex(gc) => SteelVal::Complex(gc.clone()),
            ByteVector(steel_byte_vector) => SteelVal::ByteVector(steel_byte_vector.clone()),
            FlatVector(gc) => SteelVal::FlatVector(Gc::clone(gc)),
            KeywordV(name) => SteelVal::KeywordV(name.clone()),
        }
    }
}

impl Default for SteelVal {
    fn default() -> Self {
        SteelVal::Void
    }
}

// Avoid as much dropping as possible. Otherwise we thrash the drop impl
// on steel values.
#[cfg(feature = "sync")]
pub(crate) enum SteelValPointer {
    /// Represents a bytecode closure.
    Closure(*const ByteCodeLambda),
    VectorV(*const Vector<SteelVal>),
    Custom(*const RwLock<Box<dyn CustomType>>),
    HashMapV(*const HashMap<SteelVal, SteelVal>),
    HashSetV(*const HashSet<SteelVal>),
    CustomStruct(*const u8),
    MutableStruct(crate::values::structs::MutableStructCell),
    IterV(*const Transducer),
    ReducerV(*const Reducer),
    ContinuationFunction(*const RwLock<ContinuationMark>),
    ListV(crate::values::lists::CellPointer<SteelVal>),
    Pair(*const crate::values::lists::Pair),
    MutableVector(HeapRef<HeapVec>),
    SyntaxObject(*const Syntax),
    BoxedIterator(*const RwLock<OpaqueIterator>),
    Boxed(*const crate::values::lock::SpinLock<BoxContents>),
    HeapAllocated(HeapRef<SteelVal>),
}

#[cfg(feature = "sync")]
unsafe impl Sync for SteelValPointer {}
#[cfg(feature = "sync")]
unsafe impl Send for SteelValPointer {}

#[cfg(feature = "sync")]
impl SteelValPointer {
    pub(crate) fn from_value(value: &SteelVal) -> Option<Self> {
        match value {
            Closure(gc) => Some(Self::Closure(gc.as_ptr())),
            VectorV(steel_vector) => Some(Self::VectorV(steel_vector.0.as_ptr())),
            SteelVal::Custom(gc) => Some(Self::Custom(gc.as_ptr())),
            HashMapV(steel_hash_map) => Some(Self::HashMapV(steel_hash_map.0.as_ptr())),
            HashSetV(steel_hash_set) => Some(Self::HashSetV(steel_hash_set.0.as_ptr())),
            CustomStruct(gc) => Some(Self::CustomStruct(gc.as_ptr())),
            MutableStruct(s) => Some(Self::MutableStruct(s.cell())),
            IterV(gc) => Some(Self::IterV(gc.as_ptr())),
            ReducerV(gc) => Some(Self::ReducerV(gc.as_ptr())),
            ListV(generic_list) => Some(Self::ListV(generic_list.as_ptr())),
            Pair(gc) => Some(Self::Pair(gc.as_ptr())),
            SteelVal::ContinuationFunction(continuation) => Some(Self::ContinuationFunction(
                crate::gc::shared::StandardShared::as_ptr(&continuation.inner),
            )),
            // TODO: See if we can avoid these clones?
            MutableVector(heap_ref) => Some(Self::MutableVector(heap_ref.clone())),
            BoxedIterator(gc) => Some(Self::BoxedIterator(gc.as_ptr())),
            SteelVal::SyntaxObject(gc) => Some(Self::SyntaxObject(gc.as_ptr())),
            Boxed(gc) => Some(Self::Boxed(gc.as_ptr())),
            // TODO: See if we can avoid these clones?
            HeapAllocated(heap_ref) => Some(Self::HeapAllocated(heap_ref.clone())),
            _ => None,
        }
    }
}

#[cfg(feature = "sync")]
#[test]
fn check_send_sync() {
    let value = SteelVal::IntV(10);

    let handle = std::thread::spawn(move || value);

    handle.join().unwrap();
}

/// The bytes of a bytevector.
///
/// The jit addresses this by raw offset, which is why it uses `steel_vec::Vec`
/// and `SpinLock` instead of the std and parking_lot types. Both are `repr(C)`
/// and publish `const fn *_offset()`, the same as `MutableVector` (see the
/// offset constants in `native.rs`). This lets `bytes-ref` and `bytes-set!`
/// compile to a load and a store.
pub type ByteVectorStorage = Gc<SpinLock<steel_vec::Vec<u8>>>;

/// A bytevector. From Rust, read and change its bytes with
/// [`SteelByteVector::with_bytes`] and [`SteelByteVector::with_bytes_mut`],
/// or several at once with [`SteelByteVector::with_bytes_all`] and
/// [`SteelByteVector::with_bytes_mut_and`]. A function registered with
/// `register_fn` can take and return a `SteelByteVector`.
///
/// The bytes are not aligned, so read an `f32` element with
/// `f32::from_ne_bytes` over `chunks_exact(4)`, or
/// `ptr::read_unaligned`, not by casting the slice. Loops written that way
/// are vectorised by the compiler; the typed-array primitives
/// (`primitives/bytevectors/arrays.rs`) are written like that.
#[derive(Clone, Debug)]
pub struct SteelByteVector {
    pub(crate) vec: ByteVectorStorage,
}

impl SteelByteVector {
    /// Takes a `std::vec::Vec<u8>` since that is what callers have (ports,
    /// hashes, http, the ffi boundary and the `#u8(...)` reader). The
    /// conversion is the only copy.
    pub fn new(vec: Vec<u8>) -> Self {
        Self::from_storage(vec.into_iter().collect())
    }

    pub fn from_storage(vec: steel_vec::Vec<u8>) -> Self {
        Self {
            vec: Gc::new(SpinLock::new(vec)),
        }
    }

    /// The bytes, readable until the returned guard drops.
    ///
    /// The guard holds the bytevector's lock, which isn't reentrant. Don't
    /// run Steel code while holding it. Code that touches this bytevector
    /// would wait on the lock forever, or, compiled and with only one thread
    /// running, which skips the lock, write to the bytes while they're
    /// borrowed. [`SteelByteVector::with_bytes`] scopes the borrow to a
    /// closure, which makes that harder to get wrong.
    ///
    /// # Examples
    ///
    /// ```
    /// # use steel::rvals::SteelByteVector;
    /// let bytes = SteelByteVector::new(vec![1, 2, 3]);
    /// assert_eq!(&*bytes.bytes(), &[1, 2, 3]);
    /// ```
    pub fn bytes(&self) -> ByteVectorBytes<'_> {
        ByteVectorBytes(self.vec.read())
    }

    /// The bytes, writable until the returned guard drops. They can be
    /// changed but not added to or removed. The same rules as
    /// [`SteelByteVector::bytes`] apply.
    pub fn bytes_mut(&self) -> ByteVectorBytesMut<'_> {
        ByteVectorBytesMut(self.vec.write())
    }

    /// Calls `f` with the bytes. The same rules as [`SteelByteVector::bytes`]
    /// apply inside `f`.
    ///
    /// # Examples
    ///
    /// ```
    /// # use steel::rvals::SteelByteVector;
    /// let bytes = SteelByteVector::new(vec![1, 2, 3]);
    /// assert_eq!(bytes.with_bytes(|b| b.iter().map(|&x| x as u32).sum::<u32>()), 6);
    /// ```
    pub fn with_bytes<R>(&self, f: impl FnOnce(&[u8]) -> R) -> R {
        f(&self.bytes())
    }

    /// Calls `f` with the bytes, which it can change but not add to or
    /// remove. The same rules as [`SteelByteVector::bytes`] apply inside `f`.
    pub fn with_bytes_mut<R>(&self, f: impl FnOnce(&mut [u8]) -> R) -> R {
        f(&mut self.bytes_mut())
    }

    /// Whether `self` and `other` are the same bytevector, not just equal
    /// bytes. Two of them can't both be borrowed through [`bytes`] and
    /// [`bytes_mut`] at once if they're the same; see
    /// [`SteelByteVector::with_bytes_mut_and`].
    ///
    /// [`bytes`]: SteelByteVector::bytes
    /// [`bytes_mut`]: SteelByteVector::bytes_mut
    pub fn same(&self, other: &SteelByteVector) -> bool {
        Gc::ptr_eq(&self.vec, &other.vec)
    }

    /// Calls `f` with the bytes of every bytevector in `sources`, in order.
    /// A bytevector given more than once is locked once, and they're locked
    /// in a fixed order, so two calls over the same bytevectors can't wait
    /// on each other forever. The same rules as [`SteelByteVector::bytes`]
    /// apply inside `f`.
    ///
    /// # Examples
    ///
    /// ```
    /// # use steel::rvals::SteelByteVector;
    /// let a = SteelByteVector::new(vec![1, 2]);
    /// let b = SteelByteVector::new(vec![3, 4]);
    /// let dot = SteelByteVector::with_bytes_all([&a, &b, &a], |[a, b, _]| {
    ///     a.iter().zip(b).map(|(x, y)| x * y).sum::<u8>()
    /// });
    /// assert_eq!(dot, 11);
    /// ```
    pub fn with_bytes_all<const N: usize, R>(
        sources: [&SteelByteVector; N],
        f: impl FnOnce([&[u8]; N]) -> R,
    ) -> R {
        let (_, guards, links) = lock_in_order(None, sources);
        f(core::array::from_fn(|i| match links[i] {
            Link::Dest => unreachable!(),
            Link::Guard(j) => &guards[j].as_ref().unwrap()[..],
        }))
    }

    /// Calls `f` with the bytes of `self` to change, as
    /// [`SteelByteVector::with_bytes_mut`], and the bytes of each of
    /// `sources` to read, locked as in [`SteelByteVector::with_bytes_all`].
    /// A source that is `self` can't be borrowed twice, so it is given as
    /// [`ByteSource::Dest`]: read it from the bytes being changed.
    ///
    /// # Examples
    ///
    /// ```
    /// # use steel::rvals::{ByteSource, SteelByteVector};
    /// let dest = SteelByteVector::new(vec![1, 2]);
    /// let other = SteelByteVector::new(vec![10, 20]);
    /// // dest[i] += other[i] + dest[i]
    /// dest.with_bytes_mut_and([&other, &dest], |dest, [other, again]| {
    ///     let ByteSource::Bytes(other) = other else { unreachable!() };
    ///     assert!(matches!(again, ByteSource::Dest));
    ///     for (d, o) in dest.iter_mut().zip(other) {
    ///         *d += o + *d;
    ///     }
    /// });
    /// assert_eq!(dest.to_vec(), vec![12, 24]);
    /// ```
    pub fn with_bytes_mut_and<const N: usize, R>(
        &self,
        sources: [&SteelByteVector; N],
        f: impl FnOnce(&mut [u8], [ByteSource<'_>; N]) -> R,
    ) -> R {
        let (dest, guards, links) = lock_in_order(Some(self), sources);
        let places = core::array::from_fn(|i| match links[i] {
            Link::Dest => ByteSource::Dest,
            Link::Guard(j) => ByteSource::Bytes(&guards[j].as_ref().unwrap()[..]),
        });
        f(&mut dest.unwrap()[..], places)
    }

    /// A copy of the bytes.
    pub fn to_vec(&self) -> Vec<u8> {
        self.bytes().to_vec()
    }

    /// The number of bytes.
    pub fn len(&self) -> usize {
        self.vec.read().len()
    }

    /// Whether there are no bytes.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

/// A bytevector read in [`SteelByteVector::with_bytes_mut_and`]
#[derive(Clone, Copy, Debug)]
pub enum ByteSource<'a> {
    /// The bytevector being changed: read from its bytes
    Dest,
    /// Another one's bytes
    Bytes(&'a [u8]),
}

// Where a source's bytes are once locked: the destination's, or the guard
// at an index
#[derive(Clone, Copy)]
enum Link {
    Dest,
    Guard(usize),
}

type ByteGuard<'a> = crate::values::lock::SpinGuard<'a, steel_vec::Vec<u8>>;

// Locks `dest` (for writing) and `sources` (for reading), each bytevector
// once, in address order. The guard for a source is at the index of its
// first appearance.
fn lock_in_order<'a, const N: usize>(
    dest: Option<&'a SteelByteVector>,
    sources: [&'a SteelByteVector; N],
) -> (Option<ByteGuard<'a>>, [Option<ByteGuard<'a>>; N], [Link; N]) {
    let links: [Link; N] = core::array::from_fn(|i| {
        if dest.is_some_and(|d| d.same(sources[i])) {
            Link::Dest
        } else {
            Link::Guard((0..i).find(|&j| sources[j].same(sources[i])).unwrap_or(i))
        }
    });
    let address = |x: &SteelByteVector| Gc::as_ptr(&x.vec) as usize;
    let mut order: [usize; N] = core::array::from_fn(|i| i);
    order.sort_unstable_by_key(|&i| address(sources[i]));

    let mut dest_guard = None;
    let mut guards: [Option<ByteGuard<'a>>; N] = core::array::from_fn(|_| None);
    for i in order {
        if let Some(d) = dest {
            if dest_guard.is_none() && address(d) < address(sources[i]) {
                dest_guard = Some(d.vec.write());
            }
        }
        if matches!(links[i], Link::Guard(j) if j == i) {
            guards[i] = Some(sources[i].vec.read());
        }
    }
    if let Some(d) = dest {
        if dest_guard.is_none() {
            dest_guard = Some(d.vec.write());
        }
    }
    (dest_guard, guards, links)
}

impl FromSteelVal for SteelByteVector {
    const ARG_TYPE: crate::value_type::ArgType =
        crate::value_type::ArgType(&[crate::value_type::ValueType::ByteVector]);

    fn from_steelval(val: &SteelVal) -> Result<Self> {
        match val {
            SteelVal::ByteVector(bytes) => Ok(bytes.clone()),
            _ => stop!(ConversionError => "expected a bytevector, found: {}", val),
        }
    }
}

impl IntoSteelVal for SteelByteVector {
    const RETURN_TYPE: crate::value_type::ValueType = crate::value_type::ValueType::ByteVector;

    fn into_steelval(self) -> Result<SteelVal> {
        Ok(SteelVal::ByteVector(self))
    }
}

/// The bytes of a [`SteelByteVector`], from [`SteelByteVector::bytes`].
/// Holds the bytevector's lock until dropped.
#[must_use = "the lock is released as soon as the guard drops"]
pub struct ByteVectorBytes<'a>(crate::values::lock::SpinGuard<'a, steel_vec::Vec<u8>>);

impl core::ops::Deref for ByteVectorBytes<'_> {
    type Target = [u8];

    fn deref(&self) -> &[u8] {
        &self.0
    }
}

/// The bytes of a [`SteelByteVector`], from [`SteelByteVector::bytes_mut`].
/// Holds the bytevector's lock until dropped.
#[must_use = "the lock is released as soon as the guard drops"]
pub struct ByteVectorBytesMut<'a>(crate::values::lock::SpinGuard<'a, steel_vec::Vec<u8>>);

impl core::ops::Deref for ByteVectorBytesMut<'_> {
    type Target = [u8];

    fn deref(&self) -> &[u8] {
        &self.0
    }
}

impl core::ops::DerefMut for ByteVectorBytesMut<'_> {
    fn deref_mut(&mut self) -> &mut [u8] {
        &mut self.0
    }
}

impl PartialEq for SteelByteVector {
    fn eq(&self, other: &Self) -> bool {
        // The lock can't be taken twice
        Gc::ptr_eq(&self.vec, &other.vec) || *(self.vec.read()) == *(other.vec.read())
    }
}

impl Eq for SteelByteVector {}

impl Hash for SteelByteVector {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // `steel_vec::Vec` has no `Hash`, so hash the bytes as a slice, which
        // hashes the same as a `std::vec::Vec<u8>`.
        let guard = self.vec.read();
        let bytes: &[u8] = &guard;
        bytes.hash(state);
    }
}

/// Contains a complex number.
///
/// TODO: Optimize the contents of complex value. Holding `SteelVal` makes it easier to use existing
/// operations but a more specialized representation may be faster.
#[derive(Clone, Debug, Hash, PartialEq)]
pub struct SteelComplex {
    /// The real part of the complex number.
    pub re: SteelVal,
    /// The imaginary part of the complex number.
    pub im: SteelVal,
}

impl SteelComplex {
    pub fn new(real: SteelVal, imaginary: SteelVal) -> SteelComplex {
        SteelComplex {
            re: real,
            im: imaginary,
        }
    }

    /// Returns `true` if the imaginary part is negative.
    pub(crate) fn imaginary_is_negative(&self) -> bool {
        match &self.im {
            NumV(x) => x.is_negative(),
            IntV(x) => x.is_negative(),
            Rational(x) => x.is_negative(),
            BigNum(x) => x.is_negative(),
            SteelVal::BigRational(x) => x.is_negative(),
            _ => unreachable!(),
        }
    }

    pub(crate) fn imaginary_is_finite(&self) -> bool {
        match &self.im {
            NumV(x) => x.is_finite(),
            IntV(_) | Rational(_) | BigNum(_) | SteelVal::BigRational(_) => true,
            _ => unreachable!(),
        }
    }
}

impl IntoSteelVal for SteelComplex {
    const RETURN_TYPE: crate::value_type::ValueType = crate::value_type::ValueType::Number;
    #[inline(always)]
    fn into_steelval(self) -> Result<SteelVal> {
        Ok(match self.im {
            NumV(n) if n.is_zero() => self.re,
            IntV(0) => self.re,
            _ => SteelVal::Complex(Gc::new(self)),
        })
    }
}

impl fmt::Display for SteelComplex {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.imaginary_is_negative() || !self.imaginary_is_finite() {
            write!(f, "{re}{im}i", re = self.re, im = self.im)
        } else {
            write!(f, "{re}+{im}i", re = self.re, im = self.im)
        }
    }
}

impl SteelVal {
    // TODO: Re-evaluate this - should this be buffered?
    pub fn new_dyn_writer_port(port: impl Write + Send + Sync + 'static) -> SteelVal {
        SteelVal::PortV(SteelPort::new(SteelPortRepr::DynWriter(Arc::new(
            Mutex::new(port),
        ))))
    }

    pub fn anonymous_boxed_function(
        function: alloc::sync::Arc<
            dyn Fn(&[SteelVal]) -> crate::rvals::Result<SteelVal> + Send + Sync + 'static,
        >,
    ) -> SteelVal {
        SteelVal::BoxedFunction(Gc::new(BoxedDynFunction {
            function,
            name: None,
            arity: None,
            signature: None,
        }))
    }

    pub fn as_box(&self) -> Option<HeapRef<SteelVal>> {
        if let SteelVal::HeapAllocated(heap_ref) = self {
            Some(heap_ref.clone())
        } else {
            None
        }
    }

    pub fn as_box_to_inner(&self) -> Option<SteelVal> {
        self.as_box().map(|x| x.get())
    }

    pub fn as_ptr_usize(&self) -> Option<usize> {
        match self {
            Closure(l) => Some(l.as_ptr() as usize),
            VectorV(v) => Some(v.0.as_ptr() as usize),
            // Void => todo!(),
            StringV(s) => Some(s.0.as_ptr() as usize),
            FuncV(_) => todo!(),
            // SymbolV(_) => todo!(),
            // SteelVal::Custom(_) => todo!(),
            HashMapV(h) => Some(h.0.as_ptr() as usize),
            HashSetV(h) => Some(h.0.as_ptr() as usize),
            CustomStruct(c) => Some(c.as_ptr() as usize),
            // PortV(_) => todo!(),
            // IterV(_) => todo!(),
            // ReducerV(_) => todo!(),
            // FutureFunc(_) => todo!(),
            // FutureV(_) => todo!(),
            // BoxedFunction(_) => todo!(),
            // ContinuationFunction(_) => todo!(),
            ListV(l) => Some(l.as_ptr_usize()),
            MutableVector(v) => Some(v.as_ptr_usize()),
            MutableStruct(s) => Some(s.as_ptr() as usize),
            Custom(c) => Some(c.as_ptr() as usize),
            // BoxedIterator(_) => todo!(),
            // SteelVal::SyntaxObject(_) => todo!(),
            Boxed(b) => Some(b.as_ptr() as usize),
            HeapAllocated(h) => Some(h.as_ptr_usize()),
            Pair(p) => Some(p.as_ptr() as usize),
            SyntaxObject(s) => Some(s.as_ptr() as usize),
            // Reference(_) => todo!(),
            BigNum(b) => Some(b.as_ptr() as usize),
            _ => None,
        }
    }

    // pub(crate) fn children_mut<'a>(&'a mut self) -> impl IntoIterator<Item = SteelVal> {
    //     match self {
    //         Self::CustomStruct(inner) => {
    //             if let Some(inner) = inner.get_mut() {
    //                 core::mem::take(&mut inner.borrow_mut().fields)
    //             } else {
    //                 core::iter::empty()
    //             }
    //         }
    //         _ => todo!(),
    //     }
    // }
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(transparent)]
pub struct SteelString(pub(crate) Gc<String>);

impl Deref for SteelString {
    type Target = crate::gc::Shared<String>;

    fn deref(&self) -> &Self::Target {
        &self.0 .0
    }
}

#[cfg(not(feature = "sync"))]
impl From<Arc<String>> for SteelString {
    fn from(value: Arc<String>) -> Self {
        SteelString(Gc(Rc::new((*value).clone())))
    }
}

#[cfg(all(feature = "sync", feature = "triomphe", not(feature = "biased")))]
impl From<Arc<String>> for SteelString {
    fn from(value: Arc<String>) -> Self {
        SteelString(Gc(triomphe::Arc::new((*value).clone())))
    }
}

#[cfg(all(feature = "sync", feature = "biased", not(feature = "triomphe")))]
impl From<Arc<String>> for SteelString {
    fn from(value: Arc<String>) -> Self {
        SteelString(Gc(steel_rc::BiasedRc::new((*value).clone())))
    }
}

impl From<&str> for SteelString {
    fn from(val: &str) -> Self {
        SteelString(Gc::new(val.to_string()))
    }
}

impl From<&String> for SteelString {
    fn from(val: &String) -> Self {
        SteelString(Gc::new(val.to_owned()))
    }
}

impl From<String> for SteelString {
    fn from(val: String) -> Self {
        SteelString(Gc::new(val))
    }
}

impl From<crate::gc::Shared<String>> for SteelString {
    fn from(val: crate::gc::Shared<String>) -> Self {
        SteelString(Gc(val))
    }
}

impl From<Gc<String>> for SteelString {
    fn from(val: Gc<String>) -> Self {
        SteelString(val)
    }
}

impl From<SteelString> for crate::gc::Shared<String> {
    fn from(value: SteelString) -> Self {
        value.0 .0
    }
}

impl From<SteelString> for Gc<String> {
    fn from(value: SteelString) -> Self {
        value.0
    }
}

impl core::fmt::Display for SteelString {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0.as_str())
    }
}

impl core::fmt::Debug for SteelString {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", self.0.as_str())
    }
}

// Check that steel values aren't growing without us knowing
const _ASSERT_SMALL: () = assert!(core::mem::size_of::<SteelVal>() <= 16);

#[test]
fn check_size_of_steelval() {
    assert_eq!(core::mem::size_of::<SteelVal>(), 16);
}

pub struct Chunks {
    remaining: IntoIter<char>,
}

impl Chunks {
    fn new(s: SteelString) -> Self {
        Chunks {
            remaining: s.chars().collect::<Vec<_>>().into_iter(),
        }
    }
}

pub struct OpaqueIterator {
    pub(crate) root: SteelVal,
    iterator: BuiltInDataStructureIterator,
}

// It and what it iterates over can hold an iterator, and so on
impl Drop for OpaqueIterator {
    fn drop(&mut self) {
        let empty = BuiltInDataStructureIterator::String(Chunks {
            remaining: Vec::new().into_iter(),
        });
        let iterator = core::mem::replace(&mut self.iterator, empty);
        crate::rvals::cycles::drop_nested((core::mem::take(&mut self.root), iterator));
    }
}

impl Custom for OpaqueIterator {
    fn fmt(&self) -> Option<core::result::Result<String, core::fmt::Error>> {
        Some(Ok("#<iterator>".to_owned()))
    }
}

// TODO: Convert this to just a generic custom type. This does not have to be
// a special enum variant.
pub enum BuiltInDataStructureIterator {
    List(crate::values::lists::ConsumingIterator<SteelVal>),
    Vector(VectorConsumingIter<SteelVal>),
    Set(HashSetConsumingIter<SteelVal>),
    Map(HashMapConsumingIter<SteelVal, SteelVal>),
    String(Chunks),
    #[cfg(not(feature = "sync"))]
    Opaque(Box<dyn Iterator<Item = SteelVal>>),
    #[cfg(feature = "sync")]
    Opaque(Box<dyn Iterator<Item = SteelVal> + Send + Sync + 'static>),
}

impl BuiltInDataStructureIterator {
    pub fn into_boxed_iterator(self, value: SteelVal) -> SteelVal {
        SteelVal::BoxedIterator(Gc::new_mut(OpaqueIterator {
            root: value,
            iterator: self,
        }))
    }
}

impl BuiltInDataStructureIterator {
    pub fn from_iterator<
        T: IntoSteelVal + MaybeSendSyncStatic,
        I: Iterator<Item = T> + MaybeSendSyncStatic,
        S: IntoIterator<Item = T, IntoIter = I> + MaybeSendSyncStatic,
    >(
        value: S,
    ) -> Self {
        Self::Opaque(Box::new(
            value
                .into_iter()
                .map(|x| x.into_steelval().expect("This shouldn't fail!")),
        ))
    }
}

impl Iterator for BuiltInDataStructureIterator {
    type Item = SteelVal;

    fn next(&mut self) -> Option<SteelVal> {
        match self {
            Self::List(l) => l.next(),
            Self::Vector(v) => v.next(),
            Self::String(s) => s.remaining.next().map(SteelVal::CharV),
            Self::Set(s) => s.next(),
            Self::Map(s) => s
                .next()
                .map(|x| SteelVal::Pair(Gc::new(Pair::cons(x.0, x.1)))),
            Self::Opaque(s) => s.next(),
        }
    }
}

pub fn value_into_iterator(val: SteelVal) -> Option<SteelVal> {
    let root = val.clone();
    match val {
        SteelVal::ListV(l) => Some(BuiltInDataStructureIterator::List(l.into_iter())),
        SteelVal::VectorV(v) => Some(BuiltInDataStructureIterator::Vector(
            (*v).clone().into_iter(),
        )),
        SteelVal::StringV(s) => Some(BuiltInDataStructureIterator::String(Chunks::new(s))),
        SteelVal::HashSetV(s) => Some(BuiltInDataStructureIterator::Set((*s).clone().into_iter())),
        SteelVal::HashMapV(m) => Some(BuiltInDataStructureIterator::Map((*m).clone().into_iter())),
        // TODO: Add byte vectors here
        _ => None,
    }
    .map(|iterator| BuiltInDataStructureIterator::into_boxed_iterator(iterator, root))
}

steel_parser::process_state! {
    #[state(Constant)]
    thread_local! {
        pub static ITERATOR_FINISHED: SteelVal = SteelVal::SymbolV("done".into());
    }
}

pub fn iterator_next(args: &[SteelVal]) -> Result<SteelVal> {
    let [iterator] = args else {
        stop!(ArityMismatch => "iter-next! expects 1 argument, found: {}", args.len());
    };
    match iterator {
        SteelVal::BoxedIterator(b) => match b.write().iterator.next() {
            Some(v) => Ok(v),
            None => Ok(ITERATOR_FINISHED.with(|x| x.clone())),
        },
        _ => stop!(TypeMismatch => "Unexpected argument"),
    }
}

impl SteelVal {
    pub fn boxed(value: SteelVal) -> SteelVal {
        SteelVal::Boxed(Gc::new(crate::values::lock::SpinLock::new(BoxContents(value))))
    }

    pub(crate) fn ptr_eq(&self, other: &SteelVal) -> bool {
        match (self, other) {
            // Integers are a special case of ptr eq -> if integers are equal? they are also eq?
            (IntV(l), IntV(r)) => l == r,
            (NumV(l), NumV(r)) => l == r,
            (BoolV(l), BoolV(r)) => l == r,
            (CharV(l), CharV(r)) => l == r,
            (VectorV(l), VectorV(r)) => Gc::ptr_eq(&l.0, &r.0),
            (FlatVector(l), FlatVector(r)) => Gc::ptr_eq(l, r),
            (Void, Void) => true,
            (StringV(l), StringV(r)) => crate::gc::Shared::ptr_eq(l, r),
            (FuncV(l), FuncV(r)) => *l as usize == *r as usize,
            (SymbolV(l), SymbolV(r)) => crate::gc::Shared::ptr_eq(l, r),
            // Keywords are interned in Racket. Two with one name are the same keyword here too.
            (KeywordV(l), KeywordV(r)) => l == r,
            (SteelVal::Custom(l), SteelVal::Custom(r)) => Gc::ptr_eq(l, r),
            (HashMapV(l), HashMapV(r)) => Gc::ptr_eq(&l.0, &r.0),
            (HashSetV(l), HashSetV(r)) => Gc::ptr_eq(&l.0, &r.0),
            (PortV(l), PortV(r)) => Gc::ptr_eq(&l.port, &r.port),
            (Closure(l), Closure(r)) => Gc::ptr_eq(l, r),
            (IterV(l), IterV(r)) => Gc::ptr_eq(l, r),
            (ReducerV(l), ReducerV(r)) => Gc::ptr_eq(l, r),
            (FutureFunc(l), FutureFunc(r)) => crate::gc::Shared::ptr_eq(l, r),
            (FutureV(l), FutureV(r)) => Gc::ptr_eq(l, r),
            (BoxedFunction(l), BoxedFunction(r)) => Gc::ptr_eq(l, r),
            (ContinuationFunction(l), ContinuationFunction(r)) => Continuation::ptr_eq(l, r),
            (ListV(l), ListV(r)) => {
                // Happy path
                l.ptr_eq(r) || l.storage_ptr_eq(r) || (l.is_empty() && r.is_empty()) || {
                    slow_path_eq_lists(l, r)
                }
            }
            (MutFunc(l), MutFunc(r)) => *l as usize == *r as usize,
            (BuiltIn(l), BuiltIn(r)) => *l as usize == *r as usize,
            (MutableVector(l), MutableVector(r)) => HeapRef::ptr_eq(l, r),
            (HeapAllocated(l), HeapAllocated(r)) => HeapRef::ptr_eq(l, r),
            (MutableStruct(l), MutableStruct(r)) => l.ptr_eq(r),
            (BigNum(l), BigNum(r)) => Gc::ptr_eq(l, r),
            // Numbers are the same number wherever they are kept.
            (Rational(l), Rational(r)) => l == r,
            (BigRational(l), BigRational(r)) => Gc::ptr_eq(l, r) || l == r,
            (ByteVector(l), ByteVector(r)) => Gc::ptr_eq(&l.vec, &r.vec),
            (Pair(l), Pair(r)) => Gc::ptr_eq(l, r),
            (CustomStruct(l), CustomStruct(r)) => l.ptr_eq(r),
            (_, _) => {
                // dbg!(pointers);
                false
            }
        }
    }
}

// How can we keep track of the provenance of where the pointers go?
// for pointer equality?
#[inline]
fn slow_path_eq_lists(
    _l: &crate::values::lists::List<SteelVal>,
    _r: &crate::values::lists::List<SteelVal>,
) -> bool {
    // The commented out body below fixes `eq?` on a tail reached twice, but
    // makes `(eq? (cons 0 l) (cons 0 l))` return true even though the two
    // conses are distinct pairs. The same next pointer and contents can't tell
    // a shared tail from two identical ones built separately, so stay
    // conservative.
    false

    /*

    // If the next pointers are the same,
    // then we need to check the values of the
    // current node for equality. There is now the possibility
    // that the previous version of this doesn't match up, and
    // we need to keep the history of the previous values in order
    // to do this properly.
    //
    // I think we can only really do this _if_ the next pointer
    // exists. Otherwise this doesn't really make sense
    let left_next = l.next_ptr_as_usize();
    let right_next = r.next_ptr_as_usize();

    if left_next.is_some() && right_next.is_some() && left_next == right_next && l.len() == r.len()
    {
        let left_iter = l.current_node_iter();
        let right_iter = r.current_node_iter();

        for (l, r) in left_iter.zip(right_iter) {
            if l != r {
                return false;
            }
        }

        true
    } else {
        false
    }

    */
}

// The vector representations compare equal to one another, so they have to
// hash alike. They share this tag in place of their discriminants.
const VECTOR_HASH_TAG: u8 = 0xFE;

fn hash_vector_elements<'a, H: Hasher>(
    len: usize,
    values: impl Iterator<Item = &'a SteelVal>,
    state: &mut H,
) {
    len.hash(state);
    for value in values {
        value.hash(state);
    }
}

// How many values holding others one hash goes through before it starts
// keeping what each came to.
const SHARED_HASH_AFTER: usize = 4096;

// How deep in values holding others a hash recurses before it goes through the rest with a
// worklist, which data nested deeper than the stack has room for needs
const HASH_RECURSION_LIMIT: u32 = 256;

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        // How many values that hold others the hash under way has gone through.
        static HASH_VISITS: core::cell::Cell<u32> = const { core::cell::Cell::new(0) };
    }
    #[state(Runtime)]
    thread_local! {
        // How many of them it's in
        static HASH_DEPTH: core::cell::Cell<u32> = const { core::cell::Cell::new(0) };
    }
    #[state(Runtime)]
    thread_local! {
        static SHARED_HASHES: RefCell<rustc_hash::FxHashMap<(usize, usize), u64>> =
            RefCell::new(rustc_hash::FxHashMap::default());
    }
}

#[cold]
fn shared_hash(identity: (usize, usize)) -> Option<u64> {
    SHARED_HASHES
        .try_with(|hashes| hashes.borrow().get(&identity).copied())
        .ok()
        .flatten()
}

#[cold]
fn keep_shared_hash(identity: (usize, usize), hash: u64) {
    let _ = SHARED_HASHES.try_with(|hashes| hashes.borrow_mut().insert(identity, hash));
}

// Ends the outermost hash, even if hashing the contents panics, or what is
// kept would outlast the values it was kept for.
struct OutermostHash;

impl Drop for OutermostHash {
    #[inline]
    fn drop(&mut self) {
        let visits = HASH_VISITS
            .try_with(|visits| visits.replace(0))
            .unwrap_or(0);
        if visits as usize > SHARED_HASH_AFTER {
            let _ = SHARED_HASHES.try_with(|hashes| hashes.borrow_mut().clear());
        }
    }
}

// Hashes a value that holds others by itself, and feeds the result to
// `state`. A value can hold the same value many times over, and hashed
// through it would be gone through once for each way there is to reach it. So
// past a point one hash keeps what each value came to, by `identity`.
#[inline(always)]
fn hash_container<H: Hasher>(
    identity: impl Fn() -> Option<(usize, usize)>,
    state: &mut H,
    contents: impl FnOnce(&mut rustc_hash::FxHasher),
) {
    // A thread on its way out has nowhere to count.
    let visits = HASH_VISITS
        .try_with(|visits| {
            let before = visits.get();
            visits.set(before.wrapping_add(1));
            before
        })
        .unwrap_or(1);
    let _outermost = (visits == 0).then(|| OutermostHash);
    let sharing = visits as usize >= SHARED_HASH_AFTER;

    if sharing {
        if let Some(hash) = identity().and_then(shared_hash) {
            return hash.hash(state);
        }
    }

    let mut hasher = rustc_hash::FxHasher::default();
    {
        let _deeper = HashDepth::enter();
        contents(&mut hasher);
    }
    let hash = hasher.finish();

    if sharing {
        if let Some(identity) = identity() {
            keep_shared_hash(identity, hash);
        }
    }

    hash.hash(state);
}

// One level deeper in a hash, until it's dropped
struct HashDepth;

impl HashDepth {
    #[inline(always)]
    fn enter() -> Self {
        let _ = HASH_DEPTH.try_with(|depth| depth.set(depth.get() + 1));
        HashDepth
    }

    #[inline(always)]
    fn too_deep() -> bool {
        HASH_DEPTH
            .try_with(|depth| depth.get() >= HASH_RECURSION_LIMIT)
            .unwrap_or(false)
    }
}

impl Drop for HashDepth {
    #[inline(always)]
    fn drop(&mut self) {
        let _ = HASH_DEPTH.try_with(|depth| depth.set(depth.get().saturating_sub(1)));
    }
}

// What a value that holds others hashes, besides the values it holds
enum HashFrameKind {
    Ordered,
    // A hash map's or set's entries, whose order doesn't count: each is hashed by itself
    // and the sum of them is
    Unordered { len: usize, sum: u64 },
    // One of those entries
    Entry,
}

struct HashFrame {
    hasher: rustc_hash::FxHasher,
    // What's left to hash, last first
    pending: smallvec::SmallVec<[HashItem; 2]>,
    kind: HashFrameKind,
    // What a hash that keeps what values came to keeps this one's by
    keep: Option<(usize, usize)>,
}

enum HashItem {
    Value(SteelVal),
    Entry(SteelVal, Option<SteelVal>),
}

impl HashFrame {
    fn new(
        hasher: rustc_hash::FxHasher,
        items: impl Iterator<Item = SteelVal>,
        keep: Option<(usize, usize)>,
    ) -> Self {
        let mut pending: smallvec::SmallVec<[HashItem; 2]> = items.map(HashItem::Value).collect();
        pending.reverse();

        HashFrame {
            hasher,
            pending,
            kind: HashFrameKind::Ordered,
            keep,
        }
    }
}

// What's left of a value once `hash_shallow` has started it
enum Shallow {
    Done,
    // Its contents, hashed by themselves
    Contents(HashFrame),
    // What a box holds, hashed into the same state
    Within(SteelVal),
}

// Hashes `value` into `state` as `Hash` does, and returns what a value that holds others
// needs hashed for its contents, when it isn't kept already. Without `contents`, only what
// it is counts.
fn hash_shallow<H: Hasher>(value: &SteelVal, state: &mut H, contents: bool) -> Shallow {
    use rustc_hash::FxHasher;

    // Everything else hashes without holding others
    if !hashes_contents(value) {
        value.hash(state);
        return Shallow::Done;
    }

    if let Boxed(_) | HeapAllocated(_) = value {
        core::mem::discriminant(value).hash(state);
        return match value {
            Boxed(v) if contents => Shallow::Within(v.read().clone()),
            HeapAllocated(v) if contents => Shallow::Within(v.get()),
            _ => Shallow::Done,
        };
    }

    let identity = match value {
        VectorV(v) => Some((v.0.as_ptr() as usize, 0)),
        FlatVector(v) => Some((Gc::as_ptr(v) as usize, 0)),
        MutableVector(v) => Some((v.as_ptr_usize(), 0)),
        HashMapV(hm) => Some((hm.0.as_ptr() as usize, 0)),
        HashSetV(hs) => Some((hs.0.as_ptr() as usize, 0)),
        CustomStruct(s) => Some((s.as_ptr() as usize, 0)),
        MutableStruct(s) => Some((s.as_ptr() as usize, 0)),
        ListV(l) => (!l.is_empty()).then(|| l.identity_tuple()),
        Pair(p) => Some((p.as_ptr() as usize, 0)),
        _ => unreachable!(),
    };

    match value {
        VectorV(_) | FlatVector(_) | MutableVector(_) => VECTOR_HASH_TAG.hash(state),
        _ => core::mem::discriminant(value).hash(state),
    }

    // As `hash_container` counts and keeps them
    let visits = HASH_VISITS
        .try_with(|visits| {
            let before = visits.get();
            visits.set(before.wrapping_add(1));
            before
        })
        .unwrap_or(1);
    let sharing = visits as usize >= SHARED_HASH_AFTER;

    if sharing {
        if let Some(hash) = identity.and_then(shared_hash) {
            hash.hash(state);
            return Shallow::Done;
        }
    }

    if !contents {
        return Shallow::Done;
    }

    let keep = identity.filter(|_| sharing);
    let mut hasher = FxHasher::default();

    let frame = match value {
        VectorV(v) => {
            v.len().hash(&mut hasher);
            HashFrame::new(hasher, v.iter().cloned(), keep)
        }
        FlatVector(v) => {
            v.len().hash(&mut hasher);
            HashFrame::new(hasher, v.iter().cloned(), keep)
        }
        MutableVector(v) => {
            let items = v.borrow(|v| v.iter().cloned().collect::<Vec<_>>());
            items.len().hash(&mut hasher);
            HashFrame::new(hasher, items.into_iter(), keep)
        }
        HashMapV(hm) => HashFrame {
            hasher,
            pending: hm
                .iter()
                .map(|(k, v)| HashItem::Entry(k.clone(), Some(v.clone())))
                .collect(),
            kind: HashFrameKind::Unordered {
                len: hm.len(),
                sum: 0,
            },
            keep,
        },
        HashSetV(hs) => HashFrame {
            hasher,
            pending: hs
                .iter()
                .map(|k| HashItem::Entry(k.clone(), None))
                .collect(),
            kind: HashFrameKind::Unordered {
                len: hs.len(),
                sum: 0,
            },
            keep,
        },
        CustomStruct(s) => {
            let equality = s.descriptor().equality();
            s.descriptor().hash(&mut hasher);
            let fields = s.fields();
            let fields = fields
                .iter()
                .enumerate()
                .filter(|(i, _)| equality.compares(*i))
                .map(|(_, x)| x.clone());
            HashFrame::new(hasher, fields, keep)
        }
        MutableStruct(s) => {
            let equality = s.descriptor().equality();
            s.descriptor().hash(&mut hasher);
            let fields = s.fields();
            let fields = fields
                .iter()
                .enumerate()
                .filter(|(i, _)| equality.compares(*i))
                .map(|(_, x)| x.clone());
            HashFrame::new(hasher, fields, keep)
        }
        ListV(l) => HashFrame::new(hasher, l.iter().cloned(), keep),
        Pair(p) => HashFrame::new(hasher, [p.car(), p.cdr()].into_iter(), keep),
        _ => unreachable!(),
    };

    Shallow::Contents(frame)
}

// How many values holding others a hash goes into with a worklist. Past it, they count by
// what they are, which ends one that holds itself. Equal values are cut off the same way.
const HASH_WORK_LIMIT: usize = 1 << 18;

// Hashes a value that holds others with a worklist, the same as recursing would
#[cold]
fn hash_deep<H: Hasher>(value: &SteelVal, state: &mut H) {
    let mut work = 0usize;
    let mut value = value.clone();

    let frame = loop {
        match hash_shallow(&value, state, work < HASH_WORK_LIMIT) {
            Shallow::Done => return,
            Shallow::Contents(frame) => break frame,
            Shallow::Within(inner) => {
                work += 1;
                value = inner;
            }
        }
    };

    let mut frames = vec![frame];

    while let Some(frame) = frames.last_mut() {
        match frame.pending.pop() {
            Some(HashItem::Value(value)) => {
                let contents = work < HASH_WORK_LIMIT;
                match hash_shallow(&value, &mut frame.hasher, contents) {
                    Shallow::Done => {}
                    Shallow::Contents(inner) => {
                        work += 1;
                        frames.push(inner);
                    }
                    // Next, into the same state
                    Shallow::Within(inner) => {
                        work += 1;
                        frame.pending.push(HashItem::Value(inner));
                    }
                }
            }
            Some(HashItem::Entry(key, value)) => {
                let items = [Some(key), value].into_iter().flatten();
                let mut entry = HashFrame::new(rustc_hash::FxHasher::default(), items, None);
                entry.kind = HashFrameKind::Entry;
                frames.push(entry);
            }
            None => {
                let mut frame = frames.pop().unwrap();

                let hash = match frame.kind {
                    HashFrameKind::Unordered { len, sum } => {
                        len.hash(&mut frame.hasher);
                        sum.hash(&mut frame.hasher);
                        frame.hasher.finish()
                    }
                    _ => frame.hasher.finish(),
                };

                if let HashFrameKind::Entry = frame.kind {
                    if let Some(HashFrame {
                        kind: HashFrameKind::Unordered { sum, .. },
                        ..
                    }) = frames.last_mut()
                    {
                        *sum = sum.wrapping_add(hash);
                    }
                    continue;
                }

                if let Some(identity) = frame.keep {
                    keep_shared_hash(identity, hash);
                }

                match frames.last_mut() {
                    Some(parent) => hash.hash(&mut parent.hasher),
                    None => hash.hash(state),
                }
            }
        }
    }
}

// Whether a value's hash is of the values it holds, as `hash_shallow` goes through them
fn hashes_contents(value: &SteelVal) -> bool {
    match value {
        VectorV(_) | FlatVector(_) | MutableVector(_) | HashMapV(_) | HashSetV(_) | ListV(_)
        | Pair(_) | Boxed(_) | HeapAllocated(_) => true,
        CustomStruct(s) => s.descriptor().equality().transparent,
        MutableStruct(s) => s.descriptor().equality().transparent,
        _ => false,
    }
}

impl Hash for SteelVal {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if hashes_contents(self) && HashDepth::too_deep() {
            return hash_deep(self, state);
        }

        match self {
            VectorV(_) | FlatVector(_) | MutableVector(_) => VECTOR_HASH_TAG.hash(state),
            _ => core::mem::discriminant(self).hash(state),
        }

        match self {
            Closure(b) => b.hash(state),
            BoolV(b) => b.hash(state),
            // Hash the bits, with -0.0 folded into 0.0 since the two are equal.
            NumV(n) => (if *n == 0.0 { 0.0f64 } else { *n }).to_bits().hash(state),
            IntV(i) => i.hash(state),
            Rational(f) => f.hash(state),
            CharV(c) => c.hash(state),
            VectorV(v) => hash_container(
                || Some((v.0.as_ptr() as usize, 0)),
                state,
                |state| hash_vector_elements(v.len(), v.iter(), state),
            ),
            FlatVector(v) => hash_container(
                || Some((Gc::as_ptr(v) as usize, 0)),
                state,
                |state| hash_vector_elements(v.len(), v.iter(), state),
            ),
            Void => {}
            StringV(s) => s.hash(state),
            FuncV(s) => s.hash(state),
            SymbolV(sym) => sym.hash(state),
            KeywordV(name) => name.hash(state),
            #[cfg(feature = "custom-hash")]
            Custom(v) => match v.read().try_as_dyn_hash() {
                Some(x) => x.dyn_hash(state),
                _ => Gc::as_ptr(v).hash(state),
            },
            #[cfg(not(feature = "custom-hash"))]
            Custom(v) => Gc::as_ptr(v).hash(state),
            HashMapV(hm) => hash_container(
                || Some((hm.0.as_ptr() as usize, 0)),
                state,
                |state| hm.hash(state),
            ),
            HashSetV(hs) => hash_container(
                || Some((hs.0.as_ptr() as usize, 0)),
                state,
                |state| hs.hash(state),
            ),
            // As `equal?` sees them: an opaque struct by its identity, and a
            // transparent one by its type and the fields it compares
            CustomStruct(s) => {
                let equality = s.descriptor().equality();
                if equality.transparent {
                    hash_container(
                        || Some((s.as_ptr() as usize, 0)),
                        state,
                        |state| {
                            s.descriptor().hash(state);
                            for (i, field) in s.fields().iter().enumerate() {
                                if equality.compares(i) {
                                    field.hash(state);
                                }
                            }
                        },
                    )
                } else {
                    (s.as_ptr() as usize).hash(state)
                }
            }
            MutableStruct(s) => {
                let equality = s.descriptor().equality();
                if equality.transparent {
                    hash_container(
                        || Some((s.as_ptr() as usize, 0)),
                        state,
                        |state| {
                            s.descriptor().hash(state);
                            for (i, field) in s.fields().iter().enumerate() {
                                if equality.compares(i) {
                                    field.hash(state);
                                }
                            }
                        },
                    )
                } else {
                    (s.as_ptr() as usize).hash(state)
                }
            }
            PortV(port) => port.hash(state),
            IterV(s) => s.hash(state),
            ReducerV(r) => r.hash(state),
            FutureFunc(fun) => crate::gc::Shared::as_ptr(fun).hash(state),
            FutureV(f) => Gc::as_ptr(f).hash(state),
            BoxedFunction(fun) => Gc::as_ptr(fun).hash(state),
            ContinuationFunction(cont) => StandardShared::as_ptr(&cont.inner).hash(state),
            ListV(l) => hash_container(
                || (!l.is_empty()).then(|| l.identity_tuple()),
                state,
                |state| l.hash(state),
            ),
            Pair(p) => hash_container(
                || Some((p.as_ptr() as usize, 0)),
                state,
                |state| (**p).hash(state),
            ),
            MutFunc(fun) => fun.hash(state),
            BuiltIn(fun) => fun.hash(state),
            MutableVector(vec) => hash_container(
                || Some((vec.as_ptr_usize(), 0)),
                state,
                // Out of the vector first, which can hold itself
                |state| {
                    let items = vec.borrow(|vec| vec.iter().cloned().collect::<Vec<_>>());
                    hash_vector_elements(items.len(), items.iter(), state)
                },
            ),
            BoxedIterator(iter) => Gc::as_ptr(iter).hash(state),
            SyntaxObject(s) => s.syntax_datum().hash(state),
            Boxed(val) => {
                let _deeper = HashDepth::enter();
                val.read().hash(state)
            }
            HeapAllocated(v) => {
                let _deeper = HashDepth::enter();
                v.get().hash(state)
            }
            Reference(v) => Gc::as_ptr(v).hash(state),
            BigNum(n) => n.hash(state),
            BigRational(f) => f.hash(state),
            Complex(x) => x.hash(state),
            ByteVector(v) => (*v).hash(state),
        }
    }
}

impl SteelVal {
    #[inline(always)]
    pub fn is_truthy(&self) -> bool {
        match &self {
            SteelVal::BoolV(false) => false,
            _ => true,
        }
    }

    #[inline(always)]
    pub fn is_future(&self) -> bool {
        matches!(self, SteelVal::FutureV(_))
    }

    pub fn is_function(&self) -> bool {
        matches!(
            self,
            BoxedFunction(_)
                | Closure(_)
                | FuncV(_)
                // | ContractedFunction(_)
                | BuiltIn(_)
                | MutFunc(_)
        )
    }

    // pub fn is_contract(&self) -> bool {
    //     matches!(self, Contract(_))
    // }

    pub fn empty_hashmap() -> SteelVal {
        SteelVal::HashMapV(Gc::new(HashMap::new()).into())
    }
}

impl SteelVal {
    // pub fn res_iterator

    pub fn list_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<&List<SteelVal>, E> {
        match self {
            Self::ListV(v) => Ok(v),
            _ => Err(err()),
        }
    }

    pub fn list(&self) -> Option<&List<SteelVal>> {
        match self {
            Self::ListV(l) => Some(l),
            _ => None,
        }
    }

    pub fn pair(&self) -> Option<&Gc<crate::values::lists::Pair>> {
        match self {
            Self::Pair(p) => Some(p),
            _ => None,
        }
    }

    pub fn bool_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<bool, E> {
        match self {
            Self::BoolV(v) => Ok(*v),
            _ => Err(err()),
        }
    }

    pub fn int_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<isize, E> {
        match self {
            Self::IntV(v) => Ok(*v),
            _ => Err(err()),
        }
    }

    pub fn num_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<f64, E> {
        match self {
            Self::NumV(v) => Ok(*v),
            _ => Err(err()),
        }
    }

    pub fn char_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<char, E> {
        match self {
            Self::CharV(v) => Ok(*v),
            _ => Err(err()),
        }
    }

    /// Vector does copy on the value to return
    pub fn vector_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<Vector<SteelVal>, E> {
        match self {
            Self::VectorV(v) => Ok(v.0.unwrap()),
            _ => Err(err()),
        }
    }

    pub fn void_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<(), E> {
        match self {
            Self::Void => Ok(()),
            _ => Err(err()),
        }
    }

    pub fn string_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<&str, E> {
        match self {
            Self::StringV(v) => Ok(v),
            _ => Err(err()),
        }
    }

    pub fn func_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<&FunctionSignature, E> {
        match self {
            Self::FuncV(v) => Ok(v),
            _ => Err(err()),
        }
    }

    pub fn boxed_func_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<&BoxedDynFunction, E> {
        match self {
            Self::BoxedFunction(v) => Ok(v),
            _ => Err(err()),
        }
    }

    // pub fn contract_or_else<E, F: FnOnce() -> E>(
    //     &self,
    //     err: F,
    // ) -> core::result::Result<Gc<ContractType>, E> {
    //     match self {
    //         Self::Contract(c) => Ok(c.clone()),
    //         _ => Err(err()),
    //     }
    // }

    pub fn closure_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<Gc<ByteCodeLambda>, E> {
        match self {
            Self::Closure(c) => Ok(c.clone()),
            _ => Err(err()),
        }
    }

    pub fn symbol_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<&str, E> {
        match self {
            Self::SymbolV(v) => Ok(v),
            _ => Err(err()),
        }
    }

    pub fn clone_symbol_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<String, E> {
        match self {
            Self::SymbolV(v) => Ok(v.to_string()),
            _ => Err(err()),
        }
    }

    pub fn as_isize(&self) -> Option<isize> {
        match self {
            Self::IntV(i) => Some(*i),
            _ => None,
        }
    }

    pub fn as_usize(&self) -> Option<usize> {
        self.as_isize()
            .and_then(|x| if x >= 0 { Some(x as usize) } else { None })
    }

    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Self::BoolV(b) => Some(*b),
            _ => None,
        }
    }

    pub fn as_future(&self) -> Option<Shared<BoxedFutureResult>> {
        match self {
            Self::FutureV(v) => Some(v.clone().unwrap().into_shared()),
            _ => None,
        }
    }

    pub fn as_string(&self) -> Option<&SteelString> {
        match self {
            Self::StringV(s) => Some(s),
            _ => None,
        }
    }

    pub fn as_symbol(&self) -> Option<&SteelString> {
        match self {
            Self::SymbolV(s) => Some(s),
            _ => None,
        }
    }

    pub fn as_syntax_object(&self) -> Option<&Syntax> {
        match self {
            Self::SyntaxObject(s) => Some(s),
            _ => None,
        }
    }

    // pub fn custom_or_else<E, F: FnOnce() -> E>(
    //     &self,
    //     err: F,
    // ) -> core::result::Result<&Box<dyn CustomType>, E> {
    //     match self {
    //         Self::Custom(v) => Ok(&v),
    //         _ => Err(err()),
    //     }
    // }

    // pub fn struct_or_else<E, F: FnOnce() -> E>(
    //     &self,
    //     err: F,
    // ) -> core::result::Result<&SteelStruct, E> {
    //     match self {
    //         Self::StructV(v) => Ok(v),
    //         _ => Err(err()),
    //     }
    // }

    pub fn closure_arity(&self) -> Option<usize> {
        if let SteelVal::Closure(c) = self {
            Some(c.arity())
        } else {
            None
        }
    }
}

impl SteelVal {
    pub const INT_ZERO: SteelVal = SteelVal::IntV(0);
    pub const INT_ONE: SteelVal = SteelVal::IntV(1);
    pub const INT_TWO: SteelVal = SteelVal::IntV(2);

    pub const CLOSURE_TAG: u8 = 0;
    pub const BOOL_TAG: u8 = 1;
    pub const FLOAT_TAG: u8 = 2;
    pub const INT_TAG: u8 = 3;
    pub const RATIO_TAG: u8 = 4;
    pub const CHAR_TAG: u8 = 5;
    pub const VECTOR_TAG: u8 = 6;
    pub const VOID_TAG: u8 = 7;
    pub const STRING_TAG: u8 = 8;
    pub const FUNCTION_POINTER_TAG: u8 = 9;
    pub const SYMBOL_TAG: u8 = 10;
    pub const CUSTOM_TAG: u8 = 11;
    pub const HASHMAP_TAG: u8 = 12;
    pub const HASHSET_TAG: u8 = 13;
    pub const STRUCT_TAG: u8 = 14;
    pub const PORT_TAG: u8 = 15;
    pub const ITER_TAG: u8 = 16;
    pub const REDUCER_TAG: u8 = 17;
    pub const ASYNC_FUNCTION_POINTER_TAG: u8 = 18;
    pub const BOXED_FUTURE_TAG: u8 = 19;
    pub const BOXED_FUNCTION_TAG: u8 = 21;
    pub const CONTINUATION_TAG: u8 = 22;
    pub const LIST_TAG: u8 = 23;
    pub const PAIR_TAG: u8 = 24;
    pub const MUT_FUNCTION_TAG: u8 = 25;
    pub const BUILTIN_FUNCTION_TAG: u8 = 26;
    pub const HEAP_REF_VECTOR_TAG: u8 = 27;
    pub const BOXED_ITERATOR_TAG: u8 = 28;
    pub const SYNTAX_OBJECT_TAG: u8 = 29;
    pub const BOXED_VALUE_TAG: u8 = 30;
    pub const HEAP_REF_VALUE_TAG: u8 = 31;
    pub const OPAQUE_TAG: u8 = 32;
    pub const BIG_NUM_TAG: u8 = 33;
    pub const BIG_RATIONAL_TAG: u8 = 34;
    pub const COMPLEX_TAG: u8 = 35;
    pub const BYTEVECTOR_TAG: u8 = 36;
    pub const FLAT_VECTOR_TAG: u8 = 37;
    pub const MUTABLE_STRUCT_TAG: u8 = 38;
    pub const KEYWORD_TAG: u8 = 39;

    pub const SPECIAL_RC_TAGS: [u8; 26] = [
        SteelVal::KEYWORD_TAG,
        SteelVal::MUTABLE_STRUCT_TAG,
        SteelVal::CLOSURE_TAG,
        SteelVal::VECTOR_TAG,
        SteelVal::STRING_TAG,
        SteelVal::SYMBOL_TAG,
        SteelVal::CUSTOM_TAG,
        SteelVal::HASHMAP_TAG,
        SteelVal::HASHSET_TAG,
        SteelVal::STRUCT_TAG,
        SteelVal::PORT_TAG,
        SteelVal::ITER_TAG,
        SteelVal::REDUCER_TAG,
        SteelVal::ASYNC_FUNCTION_POINTER_TAG,
        SteelVal::BOXED_FUTURE_TAG,
        SteelVal::LIST_TAG,
        SteelVal::PAIR_TAG,
        SteelVal::BOXED_ITERATOR_TAG,
        SteelVal::SYNTAX_OBJECT_TAG,
        SteelVal::BOXED_VALUE_TAG,
        SteelVal::OPAQUE_TAG,
        SteelVal::BIG_NUM_TAG,
        SteelVal::BIG_RATIONAL_TAG,
        SteelVal::COMPLEX_TAG,
        SteelVal::BYTEVECTOR_TAG,
        SteelVal::BOXED_FUNCTION_TAG,
    ];

    pub const STANDARD_RC_TAGS: [u8; 3] = [
        Self::CONTINUATION_TAG,
        Self::HEAP_REF_VECTOR_TAG,
        Self::HEAP_REF_VALUE_TAG,
    ];

    pub const WEAK_STEEL_RC_TAGS: [u8; 2] = [Self::HEAP_REF_VECTOR_TAG, Self::HEAP_REF_VALUE_TAG];

    pub const UNBOXED_TAGS: [u8; 9] = [
        Self::BOOL_TAG,
        Self::FLOAT_TAG,
        Self::INT_TAG,
        Self::RATIO_TAG,
        Self::CHAR_TAG,
        Self::VOID_TAG,
        Self::MUT_FUNCTION_TAG,
        Self::FUNCTION_POINTER_TAG,
        Self::BUILTIN_FUNCTION_TAG,
    ];

    pub const UNBOXED_MASK: u64 = (1 << SteelVal::BOOL_TAG)
        | (1 << SteelVal::FLOAT_TAG)
        | (1 << SteelVal::INT_TAG)
        | (1 << SteelVal::RATIO_TAG)
        | (1 << SteelVal::CHAR_TAG)
        | (1 << SteelVal::VOID_TAG)
        | (1 << SteelVal::MUT_FUNCTION_TAG)
        | (1 << SteelVal::FUNCTION_POINTER_TAG)
        | (1 << SteelVal::BUILTIN_FUNCTION_TAG);

    pub const STANDARD_RC_MASK: u64 = (1 << SteelVal::CONTINUATION_TAG)
        | (1 << SteelVal::HEAP_REF_VECTOR_TAG)
        | (1 << SteelVal::HEAP_REF_VALUE_TAG);

    pub const SPECIAL_RC_MASK: u64 = (1 << SteelVal::CLOSURE_TAG)
        | (1 << SteelVal::VECTOR_TAG)
        | (1 << SteelVal::STRING_TAG)
        | (1 << SteelVal::SYMBOL_TAG)
        | (1 << SteelVal::CUSTOM_TAG)
        | (1 << SteelVal::HASHMAP_TAG)
        | (1 << SteelVal::HASHSET_TAG)
        | (1 << SteelVal::STRUCT_TAG)
        | (1 << SteelVal::PORT_TAG)
        | (1 << SteelVal::ITER_TAG)
        | (1 << SteelVal::REDUCER_TAG)
        | (1 << SteelVal::ASYNC_FUNCTION_POINTER_TAG)
        | (1 << SteelVal::BOXED_FUTURE_TAG)
        | (1 << SteelVal::LIST_TAG)
        | (1 << SteelVal::PAIR_TAG)
        | (1 << SteelVal::BOXED_ITERATOR_TAG)
        | (1 << SteelVal::SYNTAX_OBJECT_TAG)
        | (1 << SteelVal::BOXED_VALUE_TAG)
        | (1 << SteelVal::OPAQUE_TAG)
        | (1 << SteelVal::BIG_NUM_TAG)
        | (1 << SteelVal::BIG_RATIONAL_TAG)
        | (1 << SteelVal::COMPLEX_TAG)
        | (1 << SteelVal::BYTEVECTOR_TAG)
        | (1 << SteelVal::BOXED_FUNCTION_TAG)
        | (1 << SteelVal::MUTABLE_STRUCT_TAG)
        | (1 << SteelVal::KEYWORD_TAG);

    pub const WEAK_RC_MASK: u64 =
        (1 << SteelVal::HEAP_REF_VECTOR_TAG) | (1 << SteelVal::HEAP_REF_VALUE_TAG);
}

impl Eq for SteelVal {}

// An exact number as a big rational
fn exact_rational(value: &SteelVal) -> Option<BigRational> {
    match value {
        IntV(x) => Some(BigRational::from_integer((*x).into())),
        BigNum(x) => Some(BigRational::from_integer(x.as_ref().clone())),
        Rational(x) => Some(BigRational::new_raw(
            (*x.numer()).into(),
            (*x.denom()).into(),
        )),
        BigRational(x) => Some(x.as_ref().clone()),
        _ => None,
    }
}

// An exact number against a float. A float that's neither infinite nor NaN is an exact
// rational, so this loses nothing.
fn exact_float_cmp(exact: &SteelVal, float: f64) -> Option<Ordering> {
    if float.is_nan() {
        return None;
    }

    if float.is_infinite() {
        return Some(if float > 0.0 {
            Ordering::Less
        } else {
            Ordering::Greater
        });
    }

    exact_rational(exact)?.partial_cmp(&BigRational::from_float(float)?)
}

fn integer_float_equality(int: isize, float: f64) -> bool {
    // Past the integers' range the conversion saturates, and would equal the largest one
    if !(float >= isize::MIN as f64 && float < -(isize::MIN as f64)) {
        return false;
    }

    let converted = float as isize;

    if float == converted as f64 {
        int == converted
    } else {
        false
    }
}

/// Whether all the numbers are equal, `(= z1 z2 ...)`
#[steel_derive::native(
    name = "=",
    constant = true,
    arity = AtLeast(1),
    returns = Bool,
    args(Number, rest = Number)
)]
pub fn number_equality_many(args: &[SteelVal]) -> Result<SteelVal> {
    match args {
        // Any one number, NaN too
        [x @ (IntV(_) | NumV(_) | Rational(_) | BigNum(_) | BigRational(_) | Complex(_))] => {
            let _ = x;
            Ok(BoolV(true))
        }
        [x] => number_equality(x, x),
        [x, rest @ ..] => {
            // Every argument has to be a number, also after one that differs
            let mut equal = true;
            let mut left = x;

            for right in rest {
                equal &= number_equality(left, right)? == BoolV(true);
                left = right;
            }

            Ok(BoolV(equal))
        }
        _ => stop!(ArityMismatch => "=: expected at least one argument"),
    }
}

#[inline(always)]
pub fn number_equality(left: &SteelVal, right: &SteelVal) -> Result<SteelVal> {
    let result = match (left, right) {
        (IntV(l), IntV(r)) => l == r,
        (NumV(l), NumV(r)) => l == r,
        (IntV(l), NumV(r)) | (NumV(r), IntV(l)) => integer_float_equality(*l, *r),
        (Rational(l), Rational(r)) => l == r,
        (Rational(_), NumV(r)) => exact_float_cmp(left, *r) == Some(Ordering::Equal),
        (NumV(r), Rational(_)) => exact_float_cmp(right, *r) == Some(Ordering::Equal),
        (BigNum(l), BigNum(r)) => l == r,
        (BigNum(_), NumV(r)) => exact_float_cmp(left, *r) == Some(Ordering::Equal),
        (NumV(r), BigNum(_)) => exact_float_cmp(right, *r) == Some(Ordering::Equal),
        (BigRational(l), BigRational(r)) => l == r,
        (BigRational(_), NumV(r)) => exact_float_cmp(left, *r) == Some(Ordering::Equal),
        (NumV(r), BigRational(_)) => exact_float_cmp(right, *r) == Some(Ordering::Equal),
        // The below should be impossible as integers/bignums freely convert into each
        // other. Similar for int/bignum/rational/bigrational.
        (Rational(_), IntV(_))
        | (IntV(_), Rational(_))
        | (Rational(_), BigNum(_))
        | (BigNum(_), Rational(_))
        | (Rational(_), BigRational(_))
        | (BigRational(_), Rational(_)) => false,
        (BigRational(_), IntV(_))
        | (IntV(_), BigRational(_))
        | (BigRational(_), BigNum(_))
        | (BigNum(_), BigRational(_)) => false,
        (IntV(_), BigNum(_)) | (BigNum(_), IntV(_)) => false,
        (Complex(x), Complex(y)) => {
            number_equality(&x.re, &y.re)? == BoolV(true)
                && number_equality(&x.im, &y.im)? == BoolV(true)
        }
        (Complex(x), other @ (IntV(_) | NumV(_) | Rational(_) | BigNum(_) | BigRational(_)))
        | (other @ (IntV(_) | NumV(_) | Rational(_) | BigNum(_) | BigRational(_)), Complex(x)) => {
            number_equality(&x.re, other)? == BoolV(true)
                && number_equality(&x.im, &IntV(0))? == BoolV(true)
        }
        _ => stop!(TypeMismatch => "= expects two numbers, found: {:?} and {:?}", left, right),
    };
    Ok(BoolV(result))
}

/// How a keyword written as an argument, `#:k` in a call, is passed: a symbol of its own, so
/// the symbol `'#:k` is a value like any other, as in Racket.
pub(crate) const KEYWORD_ARGUMENT_PREFIX: &str = "#%";

pub(crate) fn keyword_argument(keyword: &str) -> SteelVal {
    SteelVal::SymbolV(format!("{KEYWORD_ARGUMENT_PREFIX}{keyword}").into())
}

/// The keyword, `#:k`, a keyword argument passes
pub(crate) fn keyword_argument_name(value: &SteelVal) -> Option<&str> {
    match value {
        SteelVal::SymbolV(s) => keyword_argument_symbol(s),
        _ => None,
    }
}

/// The keyword value a keyword, written `#:k`, is
pub(crate) fn keyword_value(spelled: &str) -> SteelVal {
    SteelVal::KeywordV(spelled.strip_prefix("#:").unwrap_or(spelled).into())
}

/// How a keyword value is written, `#:k`
pub(crate) fn keyword_spelling(name: &str) -> String {
    format!("#:{name}")
}

/// The keyword a keyword argument's symbol passes
pub(crate) fn keyword_argument_symbol(symbol: &str) -> Option<&str> {
    symbol
        .strip_prefix(KEYWORD_ARGUMENT_PREFIX)
        .filter(|x| x.starts_with("#:"))
}

impl PartialOrd for SteelVal {
    #[inline(always)]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        // TODO: Attempt to avoid converting to f64 for cases below as it may lead to precision loss
        // at tiny and large values.
        match (self, other) {
            // Comparison of matching `SteelVal` variants:
            (IntV(x), IntV(y)) => x.partial_cmp(y),
            (BigNum(x), BigNum(y)) => x.partial_cmp(y),
            (Rational(x), Rational(y)) => x.partial_cmp(y),
            (BigRational(x), BigRational(y)) => x.partial_cmp(y),
            (NumV(x), NumV(y)) => x.partial_cmp(y),
            // An exact number against a float compares exactly, as Racket does. An integer
            // that converts without loss takes the fast way.
            (IntV(x), NumV(y)) if x.unsigned_abs() <= 1 << 53 => (*x as f64).partial_cmp(y),
            (NumV(x), IntV(y)) if y.unsigned_abs() <= 1 << 53 => x.partial_cmp(&(*y as f64)),
            (IntV(_) | BigNum(_) | Rational(_) | BigRational(_), NumV(y)) => {
                exact_float_cmp(self, *y)
            }
            (NumV(x), IntV(_) | BigNum(_) | Rational(_) | BigRational(_)) => {
                exact_float_cmp(other, *x).map(Ordering::reverse)
            }
            (StringV(s), StringV(o)) => s.partial_cmp(o),
            (CharV(l), CharV(r)) => l.partial_cmp(r),

            // Comparison of `IntV`, means promoting to the rhs type
            (IntV(x), BigNum(y)) => x
                .to_bigint()
                .expect("integers are representable by bigint")
                .partial_cmp(y),
            (IntV(x), Rational(y)) => {
                // Since we have platform-dependent type for rational conditional compilation is required to find
                // the common ground
                #[cfg(target_pointer_width = "32")]
                {
                    let x_rational = num_rational::Rational32::new_raw(*x as i32, 1);
                    x_rational.partial_cmp(y)
                }
                #[cfg(target_pointer_width = "64")]
                {
                    let x_rational = num_rational::Rational64::new_raw(*x as i64, 1);
                    x_rational.partial_cmp(&num_rational::Rational64::new_raw(
                        *y.numer() as i64,
                        *y.denom() as i64,
                    ))
                }
            }
            (IntV(x), BigRational(y)) => {
                let x_rational = BigRational::from_integer(
                    x.to_bigint().expect("integers are representable by bigint"),
                );
                x_rational.partial_cmp(y)
            }

            // BigNum comparisons means promoting to BigInt for integers, BigRational for ratios,
            // or Decimal otherwise
            (BigNum(x), IntV(y)) => x
                .as_ref()
                .partial_cmp(&y.to_bigint().expect("integers are representable by bigint")),
            (BigNum(x), Rational(y)) => {
                let x_big_rational = BigRational::from_integer(x.unwrap());
                let y_big_rational = BigRational::new_raw(
                    y.numer()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                    y.denom()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                );
                x_big_rational.partial_cmp(&y_big_rational)
            }
            (BigNum(x), BigRational(y)) => {
                let x_big_rational = BigRational::from_integer(x.unwrap());
                x_big_rational.partial_cmp(y)
            }

            // Rationals require rationals, regular or bigger versions; for float it will be divided to float as well
            (Rational(x), IntV(y)) => {
                // Same as before, but opposite direction
                #[cfg(target_pointer_width = "32")]
                {
                    let y_rational = num_rational::Rational32::new_raw(*y as i32, 1);
                    x.partial_cmp(&y_rational)
                }
                #[cfg(target_pointer_width = "64")]
                {
                    let y_rational = num_rational::Rational64::new_raw(*y as i64, 1);
                    num_rational::Rational64::new_raw(*x.numer() as i64, *x.denom() as i64)
                        .partial_cmp(&y_rational)
                }
            }
            (Rational(x), BigNum(y)) => {
                let x_big_rational = BigRational::new_raw(
                    x.numer()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                    x.denom()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                );
                let y_big_rational = BigRational::from_integer(y.unwrap());
                x_big_rational.partial_cmp(&y_big_rational)
            }
            (Rational(x), BigRational(y)) => {
                let x_big_rational = BigRational::new_raw(
                    x.numer()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                    x.denom()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                );
                x_big_rational.partial_cmp(y)
            }

            // The most capacious set, but need to cover float case with BigDecimal anyways
            (BigRational(x), IntV(y)) => {
                let y_rational = BigRational::from_integer(
                    y.to_bigint().expect("integers are representable by bigint"),
                );
                x.as_ref().partial_cmp(&y_rational)
            }
            (BigRational(x), BigNum(y)) => {
                let y_big_rational = BigRational::from_integer(y.unwrap());
                x.as_ref().partial_cmp(&y_big_rational)
            }
            (BigRational(x), Rational(y)) => {
                let y_big_rational = BigRational::new_raw(
                    y.numer()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                    y.denom()
                        .to_bigint()
                        .expect("integers are representable by bigint"),
                );
                x.as_ref().partial_cmp(&y_big_rational)
            }

            // The opposite of all float cases above
            (l, r) => {
                // All real numbers (not complex) should have order defined.
                debug_assert!(
                    !(realp(l) && realp(r)),
                    "Numbers {l:?} and {r:?} should implement partial_cmp"
                );
                // Unimplemented for other types
                None
            }
        }
    }
}

pub(crate) struct SteelValDisplay<'a>(pub(crate) &'a SteelVal);

impl<'a> fmt::Display for SteelValDisplay<'a> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        CycleDetector::detect_and_display_cycles(self.0, f, false)
    }
}

impl fmt::Display for SteelVal {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        CycleDetector::detect_and_display_cycles(self, f, true)
    }
}

impl fmt::Debug for SteelVal {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        // at the top level, print a ' if we are
        // trying to print a symbol or list
        match self {
            SymbolV(_) | ListV(_) | VectorV(_) => write!(f, "'")?,
            _ => (),
        };
        // display_helper(self, f)

        CycleDetector::detect_and_display_cycles(self, f, true)
    }
}

#[cfg(test)]
mod deep_hash_tests {
    use super::*;
    use core::hash::{Hash, Hasher};

    // Each from nothing kept by an earlier one
    fn fresh() {
        HASH_VISITS.with(|visits| visits.set(0));
        SHARED_HASHES.with(|hashes| hashes.borrow_mut().clear());
    }

    fn recursive(value: &SteelVal) -> u64 {
        fresh();
        let mut hasher = rustc_hash::FxHasher::default();
        value.hash(&mut hasher);
        hasher.finish()
    }

    fn worklist(value: &SteelVal) -> u64 {
        fresh();
        let mut hasher = rustc_hash::FxHasher::default();
        hash_deep(value, &mut hasher);
        let hash = hasher.finish();
        fresh();
        hash
    }

    fn list(items: Vec<SteelVal>) -> SteelVal {
        SteelVal::ListV(items.into_iter().collect())
    }

    fn vector(items: Vec<SteelVal>) -> SteelVal {
        SteelVal::VectorV(items.into_iter().collect())
    }

    fn map(entries: Vec<(SteelVal, SteelVal)>) -> SteelVal {
        SteelVal::HashMapV(Gc::new(entries.into_iter().collect::<HashMap<_, _>>()).into())
    }

    fn set(items: Vec<SteelVal>) -> SteelVal {
        SteelVal::HashSetV(Gc::new(items.into_iter().collect::<HashSet<_>>()).into())
    }

    fn pair(car: SteelVal, cdr: SteelVal) -> SteelVal {
        crate::values::lists::Pair::cons(car, cdr).into()
    }

    fn values() -> Vec<SteelVal> {
        let atoms = vec![
            SteelVal::IntV(1),
            SteelVal::NumV(-0.0),
            SteelVal::BoolV(true),
            SteelVal::CharV('x'),
            SteelVal::StringV("text".into()),
            SteelVal::SymbolV("sym".into()),
            SteelVal::Void,
        ];

        let mut values = atoms.clone();
        values.push(list(vec![]));
        values.push(list(atoms.clone()));
        values.push(vector(atoms.clone()));
        values.push(vector(vec![]));
        values.push(pair(SteelVal::IntV(1), SteelVal::IntV(2)));
        values.push(map(vec![
            (SteelVal::IntV(1), list(atoms.clone())),
            (
                SteelVal::SymbolV("k".into()),
                vector(vec![set(atoms.clone())]),
            ),
        ]));
        values.push(set(vec![list(vec![SteelVal::IntV(3)]), SteelVal::IntV(4)]));

        // Nested every way, deep enough that recursing goes through the worklist part way
        let mut nested = list(atoms.clone());
        for i in 0..400 {
            nested = match i % 5 {
                0 => list(vec![SteelVal::IntV(i), nested]),
                1 => vector(vec![nested, SteelVal::IntV(i)]),
                2 => map(vec![(SteelVal::IntV(i), nested)]),
                3 => pair(nested, SteelVal::IntV(i)),
                _ => set(vec![nested]),
            };
        }
        values.push(nested);

        // One value held many times over, which a hash keeps what it came to for
        let shared = vector(vec![
            list(atoms.clone()),
            map(vec![(SteelVal::IntV(1), SteelVal::IntV(2))]),
        ]);
        values.push(list((0..6000).map(|_| shared.clone()).collect()));

        values
    }

    #[test]
    fn worklist_hashes_as_recursing_does() {
        for value in values() {
            assert_eq!(worklist(&value), recursive(&value), "{value}");
        }
    }

    #[test]
    fn deeper_than_the_stack() {
        let mut nested = list(vec![]);
        for i in 0..200_000 {
            nested = if i % 2 == 0 {
                list(vec![nested])
            } else {
                vector(vec![nested])
            };
        }
        assert_eq!(worklist(&nested), recursive(&nested));
    }
}

#[cfg(test)]
mod or_else_tests {

    use super::*;

    use steel_imbl::generic_vector as vector;

    #[test]
    fn bool_or_else_test_good() {
        let input = SteelVal::BoolV(true);
        assert_eq!(input.bool_or_else(throw!(Generic => "test")).unwrap(), true);
    }

    #[test]
    fn bool_or_else_test_bad() {
        let input = SteelVal::CharV('f');
        assert!(input.bool_or_else(throw!(Generic => "test")).is_err());
    }

    #[test]
    fn num_or_else_test_good() {
        let input = SteelVal::NumV(10.0);
        assert_eq!(input.num_or_else(throw!(Generic => "test")).unwrap(), 10.0);
    }

    #[test]
    fn num_or_else_test_bad() {
        let input = SteelVal::CharV('f');
        assert!(input.num_or_else(throw!(Generic => "test")).is_err());
    }

    #[test]
    fn char_or_else_test_good() {
        let input = SteelVal::CharV('f');
        assert_eq!(input.char_or_else(throw!(Generic => "test")).unwrap(), 'f');
    }

    #[test]
    fn char_or_else_test_bad() {
        let input = SteelVal::NumV(10.0);
        assert!(input.char_or_else(throw!(Generic => "test")).is_err());
    }

    #[test]
    fn vector_or_else_test_good() {
        let input: SteelVal = vector![SteelVal::IntV(1)].into();
        assert_eq!(
            input.vector_or_else(throw!(Generic => "test")).unwrap(),
            vector![SteelVal::IntV(1)]
        );
    }

    #[test]
    fn vector_or_else_bad() {
        let input = SteelVal::CharV('f');
        assert!(input.vector_or_else(throw!(Generic => "test")).is_err());
    }

    #[test]
    fn void_or_else_test_good() {
        let input = SteelVal::Void;
        assert_eq!(input.void_or_else(throw!(Generic => "test")).unwrap(), ())
    }

    #[test]
    fn void_or_else_test_bad() {
        let input = SteelVal::StringV("foo".into());
        assert!(input.void_or_else(throw!(Generic => "test")).is_err());
    }

    #[test]
    fn string_or_else_test_good() {
        let input = SteelVal::StringV("foo".into());
        assert_eq!(
            input.string_or_else(throw!(Generic => "test")).unwrap(),
            "foo".to_string()
        );
    }

    #[test]
    fn string_or_else_test_bad() {
        let input = SteelVal::Void;
        assert!(input.string_or_else(throw!(Generic => "test")).is_err())
    }

    #[test]
    fn symbol_or_else_test_good() {
        let input = SteelVal::SymbolV("foo".into());
        assert_eq!(
            input.symbol_or_else(throw!(Generic => "test")).unwrap(),
            "foo".to_string()
        );
    }

    #[test]
    fn symbol_or_else_test_bad() {
        let input = SteelVal::Void;
        assert!(input.symbol_or_else(throw!(Generic => "test")).is_err())
    }

    #[test]
    fn num_and_char_are_not_ordered() {
        assert_eq!(SteelVal::IntV(0).partial_cmp(&SteelVal::CharV('0')), None);
        assert_eq!(SteelVal::NumV(0.0).partial_cmp(&SteelVal::CharV('0')), None);
        assert_eq!(
            SteelVal::BigNum(Gc::new(BigInt::default())).partial_cmp(&SteelVal::CharV('0')),
            None
        );
    }

    #[test]
    fn number_cmp() {
        let less_cases = [
            (SteelVal::IntV(-10), SteelVal::IntV(1)),
            (
                SteelVal::IntV(-10),
                SteelVal::BigNum(Gc::new(BigInt::from(1))),
            ),
            (SteelVal::NumV(-10.0), SteelVal::IntV(1)),
            (SteelVal::IntV(-10), SteelVal::NumV(1.0)),
            (
                SteelVal::BigNum(Gc::new(BigInt::from(-10))),
                SteelVal::BigNum(Gc::new(BigInt::from(1))),
            ),
            (
                SteelVal::NumV(-10.0),
                SteelVal::BigNum(Gc::new(BigInt::from(1))),
            ),
        ];
        for (l, r) in less_cases {
            assert_eq!(l.partial_cmp(&r), Some(Ordering::Less));
            assert_eq!(r.partial_cmp(&l), Some(Ordering::Greater));
        }
        let equal_cases = [
            SteelVal::IntV(-10),
            SteelVal::NumV(-10.0),
            SteelVal::BigNum(Gc::new(BigInt::from(-10))),
            // Added to test that the number is equal even if it points to a different object.
            SteelVal::BigNum(Gc::new(BigInt::from(-10))),
        ]
        .into_iter();
        for (l, r) in equal_cases.clone().zip(equal_cases.clone()) {
            assert_eq!(l.partial_cmp(&r), Some(Ordering::Equal));
        }
    }

    #[test]
    fn boxed_functions_in_lists_compare_by_pointer() {
        let f = SteelVal::anonymous_boxed_function(alloc::sync::Arc::new(|_: &[SteelVal]| {
            Ok(SteelVal::Void)
        }));
        let g = SteelVal::anonymous_boxed_function(alloc::sync::Arc::new(|_: &[SteelVal]| {
            Ok(SteelVal::Void)
        }));
        let list = |v: &SteelVal| SteelVal::ListV(vec![v.clone()].into());
        assert_eq!(list(&f), list(&f));
        assert_ne!(list(&f), list(&g));
    }
}

/// Where the lists of a datum taken from syntax were written, so code built from the datum
/// can be compiled with them: the kernel reads `define-syntax` forms as data, and its errors
/// would otherwise point at the whole form
pub(crate) struct DatumSpans {
    // A list's span, and its elements'
    spans: rustc_hash::FxHashMap<(usize, usize), (Span, Vec<Option<Span>>)>,
    // Keeps the lists, so their addresses aren't reused while this is alive
    _lists: Vec<List<SteelVal>>,
}

impl Custom for DatumSpans {}

fn list_key(l: &List<SteelVal>) -> (usize, usize) {
    (l.as_ptr_usize(), l.elements_as_ptr_usize())
}

impl DatumSpans {
    /// Pairs the lists of `datum`, made from `syntax`, with where they're written
    pub(crate) fn of(syntax: &SteelVal, datum: &SteelVal) -> DatumSpans {
        fn walk(syntax: &SteelVal, span: Option<Span>, datum: &SteelVal, out: &mut DatumSpans) {
            match (syntax, datum) {
                (SyntaxObject(s), _) => walk(&s.syntax, Some(s.span), datum, out),
                (ListV(written), ListV(l)) if !l.is_empty() && written.len() == l.len() => {
                    if let Some(span) = span.filter(|x| x.source_id().is_some()) {
                        let elements = written
                            .iter()
                            .map(|x| match x {
                                SyntaxObject(s) if s.span.source_id().is_some() => Some(s.span),
                                _ => None,
                            })
                            .collect();
                        out.spans.insert(list_key(l), (span, elements));
                        out._lists.push(l.clone());
                    }
                    for (s, d) in written.iter().zip(l.iter()) {
                        walk(s, None, d, out);
                    }
                }
                _ => {}
            }
        }

        let mut out = DatumSpans {
            spans: Default::default(),
            _lists: Vec::new(),
        };
        walk(syntax, None, datum, &mut out);
        out
    }

    /// `value` with each list that's one of these wrapped in syntax carrying its span. Quoted
    /// data and templates are left alone, so what they make doesn't change.
    pub(crate) fn apply(&self, value: &SteelVal) -> SteelVal {
        const LEFT_ALONE: &[&str] = &[
            "quote",
            "quasiquote",
            "syntax",
            "quasisyntax",
            "quote-syntax",
        ];

        match value {
            ListV(l) if !l.is_empty() => {
                if let Some(SymbolV(head)) = l.first() {
                    let unprefixed = crate::parser::expand_visitor::unmangled(head.as_str());
                    if LEFT_ALONE.contains(&unprefixed) {
                        return value.clone();
                    }
                }
                match self.spans.get(&list_key(l)).filter(|(_, x)| x.len() == l.len()) {
                    Some((span, elements)) => {
                        let rebuilt = l
                            .iter()
                            .zip(elements)
                            .map(|(x, at)| match (x, at) {
                                (ListV(_), _) | (_, None) => self.apply(x),
                                (atom, Some(at)) => {
                                    SyntaxObject(Gc::new(Syntax::new(atom.clone(), *at)))
                                }
                            })
                            .collect();
                        SyntaxObject(Gc::new(Syntax::new(ListV(rebuilt), *span)))
                    }
                    None => ListV(l.iter().map(|x| self.apply(x)).collect()),
                }
            }
            other => other.clone(),
        }
    }
}

pub(crate) fn syntax_spans(syntax: SteelVal, datum: SteelVal) -> SteelVal {
    DatumSpans::of(&syntax, &datum).into_steelval().unwrap()
}

pub(crate) fn with_spans(value: SteelVal, spans: SteelVal) -> Result<SteelVal> {
    Ok(DatumSpans::as_ref(&spans)?.apply(&value))
}
