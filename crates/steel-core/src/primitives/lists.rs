use core::cmp::Ordering;
use core::sync::atomic::AtomicU64;
#[cfg(feature = "jit2")]
use std::hint::unreachable_unchecked;
use std::sync::{LazyLock, OnceLock};

use crate::rvals::{IntoSteelVal, Result, SteelVal};
use crate::{
    gc::Gc,
    steel_vm::{builtin::BuiltInModule, vm::APPLY_DEFINITION},
    values::lists::Pair,
};
use crate::{stop, throw};

use crate::values::lists::List;

use crate::core::utils::{arity_check, declare_const_mut_ref_functions};

declare_const_mut_ref_functions! {
    PUSH_BACK => push_back,
}

pub struct UnRecoverableResult(Result<SteelVal>);

impl IntoSteelVal for UnRecoverableResult {
    #[inline(always)]
    fn into_steelval(self) -> Result<SteelVal> {
        self.into()
    }
}

impl From<UnRecoverableResult> for Result<SteelVal> {
    fn from(value: UnRecoverableResult) -> Self {
        value.0
    }
}

impl From<Result<SteelVal>> for UnRecoverableResult {
    fn from(value: Result<SteelVal>) -> Self {
        UnRecoverableResult(value)
    }
}

/// Lists in Steel have an interface that matches those of classic schemes or lisps.
/// At face value, they appear to be implemented as cons cells - however, under the hood
/// they are actually implemented as unrolled linked lists.
///
/// This means that for most practical purposes, interaction with lists is the same.
/// That being said, there are no improper lists, meaning, pairs are actually just lists of two elements.
///
/// Indexing into a list also takes O(n/64) - which means you'll get constant time indexing on small lists.
///
/// ```scheme
/// (list 10 20 30 40) ;; => '(10 20 30 40)
/// ```
#[steel_derive::define_module(name = "steel/lists")]
pub fn list_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/lists");

    module
        .register_native_fn_definition(NEW_DEFINITION)
        .register_native_fn_definition(NEW_CONST_DEFINITION)
        .register_native_fn_definition(CONS_DEFINITION)
        .register_native_fn_definition(RANGE_DEFINITION)
        .register_native_fn_definition(LENGTH_DEFINITION)
        .register_native_fn_definition(LAST_DEFINITION)
        .register_native_fn_definition(IS_EMPTY_DEFINITION)
        .register_native_fn_definition(FIRST_DEFINITION)
        .register_native_fn_definition(CAR_DEFINITION)
        .register_native_fn_definition(CDR_DEFINITION)
        .register_native_fn_definition(REST_DEFINITION)
        .register_native_fn_definition(APPEND_DEFINITION)
        .register_native_fn_definition(REVERSE_DEFINITION)
        .register_native_fn_definition(LIST_REF_DEFINITION)
        .register_native_fn_definition(TRY_LIST_REF_DEFINITION)
        .register_native_fn_definition(LIST_TO_STRING_DEFINITION)
        .register_value("push-back", crate::primitives::lists::PUSH_BACK)
        .register_native_fn_definition(PAIR_DEFINITION)
        .register_native_fn_definition(IMPROPER_PAIR_DEFINITION)
        .register_native_fn_definition(APPLY_DEFINITION)
        .register_native_fn_definition(SECOND_DEFINITION)
        .register_native_fn_definition(THIRD_DEFINITION)
        .register_native_fn_definition(TAKE_DEFINITION)
        .register_native_fn_definition(LIST_TAIL_DEFINITION)
        .register_native_fn_definition(CDR_IS_NULL_DEFINITION)
        .register_native_fn_definition(LIST_TO_VECTOR_DEFINITION)
        .register_native_fn_definition(PLIST_GET_DEFINITION)
        .register_native_fn_definition(PLIST_TRY_GET_DEFINITION)
        .register_native_fn_definition(PLIST_GET_CONTEXT_DEFINITION)
        .register_native_fn_definition(PLIST_GET_POSITIONAL_DEFINITION)
        .register_native_fn_definition(PLIST_TRY_GET_POSITIONAL_DEFINITION)
        .register_native_fn_definition(PLIST_HAS_POSITIONAL_DEFINITION)
        .register_native_fn_definition(PLIST_HAS_KWARG_DEFINITION)
        .register_native_fn_definition(PLIST_GET_POSITIONAL_LIST_DEFINITION)
        .register_native_fn_definition(PLIST_VALIDATE_ARGS_DEFINITION)
        .register_native_fn_definition(PLIST_CHECK_KEYWORDS_DEFINITION)
        .register_native_fn_definition(DROP_START_DEFINITION)
        .register_native_fn_definition(CHUNKS_DEFINITION)
        .register_native_fn_definition(MEMBER_DEFINITION)
        .register_native_fn_definition(MEMQ_DEFINITION)
        .register_native_fn_definition(LIST_CONTAINS_DEFINITION)
        .register_native_fn_definition(LIST_SORT_DEFINITION);

    module
}

#[steel_derive::function(name = "#%list-sort", returns = List, args(List, Procedure))]
pub fn list_sort(value: &List<SteelVal>, func: SteelVal) -> Result<SteelVal> {
    let mut values = value.iter().cloned().collect::<Vec<_>>();

    let mut error = None;

    match func {
        SteelVal::FuncV(f) => {
            values.sort_by(|x, y| {
                if error.is_some() {
                    return Ordering::Equal;
                }

                let res = f(&[x.clone(), y.clone()]);

                match res {
                    Ok(SteelVal::BoolV(b)) => {
                        if b {
                            Ordering::Less
                        } else {
                            Ordering::Greater
                        }
                    }

                    Ok(v) => {
                        error = Some(throw!(TypeMismatch => "sort expects a function that returns a boolean, found: {}", v)());
                        Ordering::Equal
                    },

                    Err(e) => {
                        error = Some(e);
                        Ordering::Equal
                    }
                }
            });
        }

        SteelVal::MutFunc(f) => {
            values.sort_by(|x, y| {
                if error.is_some() {
                    return Ordering::Equal;
                }

                let res = f(&mut [x.clone(), y.clone()]);

                match res {
                    Ok(SteelVal::BoolV(b)) => {
                        if b {
                            Ordering::Less
                        } else {
                            Ordering::Greater
                        }
                    }

                    Ok(v) => {
                        error = Some(throw!(TypeMismatch => "sort expects a function that returns a boolean, found: {}", v)());
                        Ordering::Equal
                    },

                    Err(e) => {
                        error = Some(e);
                        Ordering::Equal
                    }
                }
            });
        }

        SteelVal::BoxedFunction(f) => {
            values.sort_by(|x, y| {
                if error.is_some() {
                    return Ordering::Equal;
                }

                let res = (f.func())(&[x.clone(), y.clone()]);

                match res {
                    Ok(SteelVal::BoolV(b)) => {
                        if b {
                            Ordering::Less
                        } else {
                            Ordering::Greater
                        }
                    }

                    Ok(v) => {
                        error = Some(throw!(TypeMismatch => "sort expects a function that returns a boolean, found: {}", v)());
                        Ordering::Equal
                    },

                    Err(e) => {
                        error = Some(e);
                        Ordering::Equal
                    }
                }
            });
        }

        _ => {
            stop!(TypeMismatch => "#%list-sort expects a native function that doesn't require the context, found: {}", func);
        }
    }

    if let Some(error) = error {
        Err(error)
    } else {
        Ok(SteelVal::ListV(values.into()))
    }
}

/// Return the first tail of the list, where the car is `equal?` to the given obj.
/// Returns `#f`, if no element is found.
///
/// (member obj lst) -> (or/c list? #f)
///
/// * obj : any/c
/// * lst : list?
///
/// ```scheme
/// (member #\c '(#\a #\b #\c #\d #\e)) ;; => '(#\c #\d #\e)
/// (member 5 '(0 1 2 3 4)) ;; => #f
/// ```
#[steel_derive::function(name = "member", args(Any, List), raises = BadArgs)]
pub fn member(value: &SteelVal, list: &List<SteelVal>) -> Result<SteelVal> {
    let mut list = list.clone();
    while let Some(first) = list.first() {
        if first == value {
            return Ok(SteelVal::ListV(list));
        }

        list.cdr_mut();
    }

    Ok(SteelVal::BoolV(false))
}

/// Return the first tail of the list, where the car is `eq?` to the given obj.
/// Returns `#f`, if no element is found.
///
/// This procedure is equivalent to `member`, but using `eq?` instead of `equal?`.
///
/// (memq obj lst) -> (or/c list? #f)
///
/// * obj : any/c
/// * lst : list?
///
/// ```scheme
/// (memq #\c '(#\a #\b #\c #\d #\e)) ;; => '(#\c #\d #\e)
/// (memq 5 '(0 1 2 3 4)) ;; => #f
/// ```
#[steel_derive::function(name = "memq", args(Any, List), raises = BadArgs)]
pub fn memq(value: &SteelVal, list: &List<SteelVal>) -> Result<SteelVal> {
    let mut list = list.clone();
    while let Some(first) = list.first() {
        if SteelVal::ptr_eq(first, value) {
            return Ok(SteelVal::ListV(list));
        }

        list.cdr_mut();
    }

    Ok(SteelVal::BoolV(false))
}

#[steel_derive::function(
    name = "list-contains",
    returns = Bool,
    args(Any, List),
    raises = BadArgs
)]
pub fn list_contains(value: &SteelVal, list: &List<SteelVal>) -> Result<SteelVal> {
    for item in list.iter() {
        if item == value {
            return Ok(SteelVal::BoolV(true));
        }
    }

    Ok(SteelVal::BoolV(false))
}

#[steel_derive::function(
    name = "list-chunks",
    constant = true,
    returns = List,
    args(List),
    raises = BadArgs
)]
pub fn chunks(list: &List<SteelVal>) -> Result<SteelVal> {
    let nodes = list.nodes();

    Ok(SteelVal::ListV(
        nodes.into_iter().map(|x| SteelVal::ListV(x)).collect(),
    ))
}

/// Get the second element of the list. Raises an error if the list does not have an element in the second position.
///
/// (second l) -> any/c
///
/// * l : list?
///
/// # Examples
///
/// ```scheme
/// > (second '(1 2 3)) ;; => 2
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (second '())
///   │  ^^^^^^ second: index out of bounds - list did not have an element in the second position: []
/// ```
#[steel_derive::function(name = "second", constant = true, args(List))]
pub fn second(list: &List<SteelVal>) -> Result<SteelVal> {
    list.get(1).cloned().ok_or_else(throw!(Generic => "second: index out of bounds - list did not have an element in the second position: {:?}", list))
}

/// Get the third element of the list. Raises an error if the list does not have an element in the third position.
///
/// (third l) -> any/c
///
/// * l : list?
///
/// # Examples
/// ```scheme
/// > (third '(1 2 3)) ;; => 3
/// > (third '())
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (third '())
///   │  ^^^^^ third: Index out of bounds - list did not have an element in the second position: []
/// ```
#[steel_derive::function(name = "third", constant = true, args(List))]
pub(crate) fn third(list: &List<SteelVal>) -> Result<SteelVal> {
    list.get(2).cloned().ok_or_else(throw!(Generic => "third: Index out of bounds - list did not have an element in the second position: {:?}", list))
}

/// Same as `list-drop`, except raise an error if `n` is greater than the length of `lst`.
///
/// (list-tail lst n) -> any/c
///
/// * lst : list?
/// * n : int?
///
/// # Examples
/// ```scheme
/// > (list-tail '(1 2 3 4 5) 2) ;; => '(3 4 5)
/// > (list-tail '() 3)
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (list-tail '() 3)
///   │  ^^^^^^^^^ list-tail expects at least 3
///                     elements in the list, found: 0
/// ```
#[steel_derive::function(name = "list-tail", args(Any, Number))]
pub fn list_tail(list_or_pair: &SteelVal, pos: usize) -> Result<SteelVal> {
    match list_or_pair {
        SteelVal::ListV(l) => l
            .tail(pos)
            .ok_or_else(throw!(Generic => format!("list-tail expects at least {}
                    elements in the list, found: {}", pos, l.len())))
            .map(SteelVal::ListV),
        SteelVal::Pair(p) => {
            let mut value = p.cdr();
            let mut count = 1;

            while count < pos {
                count += 1;
                value = value
                    .pair()
                    .map(|x| x.cdr())
                    .ok_or_else(throw!(Generic => format!("list-tail: index reached a
                        non-pair: index: {} in {}", count, list_or_pair)))?;
            }

            Ok(value)
        }

        _ if pos == 0 => Ok(list_or_pair.clone()),

        _ => {
            stop!(TypeMismatch => format!("list-tail expects either a list or a pair, found: {}", list_or_pair))
        }
    }
}

/// Returns a newly allocated list containing the vs as its elements.
///
/// (list v ...) -> list?
///
/// * v : any/c
///
/// # Examples
///
/// ```scheme
/// > (list 1 2 3 4 5) ;; => '(1 2 3 4 5)
/// > (list (list 1 2) (list 3 4)) ;; => '((1 2) (3 4))
/// ```
#[steel_derive::native(
    name = "list",
    arity = AtLeast(0),
    returns = List,
    args(rest = Any),
    raises = Never
)]
pub fn new(args: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::ListV(args.iter().cloned().collect()))
}

/// Returns a list containing the vs as its elements.
///
/// Note, this function is eligible to be evaluated at compile time.
///
/// (#%const-list v ...) -> list?
///
/// * v : any/c
///
/// # Examples
///
/// ```scheme
/// > (#%const-list 1 2 3 4 5) ;; => '(1 2 3 4 5)
/// > (#%const-list (#%const-list 1 2) (#%const-list 3 4)) ;; => '((1 2) (3 4))
/// ```
#[steel_derive::native_mut(
    name = "#%const-list",
    arity = AtLeast(0),
    returns = List,
    args(rest = Any),
    raises = Never
)]
pub fn new_const(args: &mut [SteelVal]) -> Result<SteelVal> {
    // Note: This signature needs to be different than the above list
    // in order to not have issues with function pointer comparison
    log::trace!("calling const list");
    Ok(SteelVal::ListV(
        args.iter_mut()
            .map(|x| std::mem::replace(x, SteelVal::Void))
            .collect(),
    ))
}

/// Checks if the list is empty
///
/// (empty? lst) -> bool?
///
/// * lst: list?
///
/// # Examples
///
/// ```scheme
/// > (empty? (list 1 2 3 4 5)) ;; => #false
/// > (empty? '()) ;; => #true
/// ```
#[steel_derive::function(name = "empty?", args(Any), raises = Never)]
pub fn is_empty(list: &SteelVal) -> bool {
    list.list().map(|x| x.is_empty()).unwrap_or_default()
}

/// Checks if the given value can be treated as a pair.
///
/// (pair? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (pair? '(10 20)) ;; => #true
/// > (pair? '(10)) ;; => #true
/// > (pair? '()) ;; => #false
/// ```
#[steel_derive::function(name = "pair?", args(Any), raises = Never)]
pub fn pair(list: &SteelVal) -> bool {
    match list {
        SteelVal::ListV(l) => !l.is_empty(),
        SteelVal::Pair(_) => true,
        _ => false,
    }
}

/// Checks if the given value is a pair that is not a proper list, the result
/// of `cons` onto something other than a list.
///
/// (improper-pair? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (improper-pair? (cons 1 2)) ;; => #true
/// > (improper-pair? '(1 2)) ;; => #false
/// > (improper-pair? '()) ;; => #false
/// ```
#[steel_derive::function(name = "improper-pair?", constant = true, args(Any), raises = Never)]
pub fn improper_pair(value: &SteelVal) -> bool {
    matches!(value, SteelVal::Pair(_))
}

/// Returns a newly allocated list whose first element is `a` and second element is `d`.
///
/// (cons a d) -> list?
///
/// * a : any/c
/// * d : any/c
///
/// # Examples
/// ```scheme
/// > (cons 1 2) ;; => '(1 . 2)
/// > (cons 1 '()) ;; => '(1)
/// ```
#[steel_derive::function(name = "cons", arity = Exact(2), args(Any, Any), raises = Never)]
pub fn cons(arg: &mut SteelVal, arg2: &mut SteelVal) -> Result<SteelVal> {
    match (
        core::mem::replace(arg, SteelVal::Void),
        core::mem::replace(arg2, SteelVal::Void),
    ) {
        (left, SteelVal::ListV(mut right)) => {
            right.cons_mut(left);

            // Consider moving in a default value instead of cloning?
            Ok(SteelVal::ListV(right))
        }
        // Silly, but this then gives us a special "pair" that is different
        // from a real bonafide list
        (left, right) => Ok(SteelVal::Pair(Gc::new(Pair::cons(left, right.clone())))),
    }
}

#[macro_export]
/// `panic!()` in debug builds, optimization hint in release.
macro_rules! debug_unreachable {
    () => {
        if cfg!(debug_assertions) {
            std::hint::unreachable_unchecked()
        } else {
            unreachable!();
        }
    };
    ($e:expr) => {
        if cfg!(debug_assertions) {
            std::hint::unreachable_unchecked()
        } else {
            unreachable!($e);
        }
    };
}

// Warning: here be dragons
// This is really just for use cases where we absolutely, 100% know, that within the body of a function,
// it is _not possible_ for the value to be anything but a list. Eliding these checks in hot loops
// can prove to be beneficial.

// pub(crate) fn unsafe_cons(args: &mut [SteelVal]) -> Result<SteelVal> {
//     match (args[0].clone(), &mut args[1]) {
//         (left, SteelVal::ListV(right)) => {
//             right.cons_mut(left);
//             // Consider moving in a default value instead of cloning?
//             Ok(SteelVal::ListV(right.clone()))
//         }
//         _ => unsafe { debug_unreachable!() },
//     }
// }

/// Returns a newly allocated list of the elements in the range [n, m) or [0, m) when n is not given.
///
/// (range m)   -> (listof int?)  
/// (range n m) -> (listof int?)
///
/// * n : int?
/// * m : int?
///
/// ```scheme
/// > (range 4) ;; => '(0 1 2 3)
/// > (range 4 10) ;; => '(4 5 6 7 8 9)
/// ```
#[steel_derive::native(
    name = "range",
    arity = Range(1,2),
    returns = List,
    args(Int, rest = Int)
)]
fn range(args: &[SteelVal]) -> Result<SteelVal> {
    let (lower, upper) = match args {
        [SteelVal::IntV(upper)] => (0, *upper),
        [SteelVal::IntV(lower), SteelVal::IntV(upper)] => (*lower, *upper),
        [invalid] | [SteelVal::IntV(_), invalid] | [invalid, _] => {
            stop!(TypeMismatch => "range expects integer, got {}", invalid)
        }
        _ => stop!(ArityMismatch => "range expected one or two arguments, got {}", args.len()),
    };

    if lower < 0 || upper < 0 {
        stop!(Generic => "range expects a positive integer");
    }
    crate::limits::reserve_values("range", (upper - lower).max(0) as usize)?;

    Ok(SteelVal::ListV(
        (lower..upper).map(SteelVal::IntV).collect(),
    ))
}

/// Returns the length of the list.
///
/// (length l) -> int?
///
/// * l : list?
///
/// # Examples
///
/// ```scheme
/// > (length (list 10 20 30)) ;; => 3
/// ```
#[steel_derive::function(
    name = "length",
    constant = true,
    returns = Int,
    args(List),
    raises = BadArgs
)]
fn length(list: &List<SteelVal>) -> usize {
    list.len()
}

/// Returns a list that has the same elements as `lst`, but in reverse order.
/// This function takes time proportional to the length of `lst`.
///
/// (reverse lst) -> list?
///
/// * lst : list?
///
/// # Examples
/// ```scheme
/// > (reverse (list 1 2 3 4)) ;; '(4 3 2 1)
/// ```
#[steel_derive::function(
    name = "reverse",
    constant = true,
    returns = List,
    args(List),
    raises = BadArgs
)]
pub(crate) fn reverse(arg: &mut SteelVal) -> Result<SteelVal> {
    let replaced = core::mem::replace(arg, SteelVal::Void);
    if let SteelVal::ListV(l) = replaced {
        Ok(SteelVal::ListV(l.reverse()))
    } else {
        stop!(TypeMismatch => "reverse expects a list, found: {}", replaced)
    }
}

/// Returns the last element in the list. Takes time proportional to the length of the list.
///
/// (last l) -> any/c
///
/// * l : list?
///
/// # Examples
/// ```scheme
/// > (list (list 1 2 3 4)) ;; => 4
/// ```
#[steel_derive::function(name = "last", constant = true, args(List))]
pub fn last(list: &List<SteelVal>) -> Result<SteelVal> {
    list.last()
        .cloned()
        .ok_or_else(throw!(Generic => "last resulted in an error - empty list"))
}

/// Returns the first element of the list l.
///
/// (first l) -> any/c
///
/// * l : list?
///
/// # Examples
///
/// ```scheme
/// > (first '(1 2)) ;; => 1
/// > (first (cons 2 3)) ;; => 2
/// ```
#[steel_derive::function(name = "first", constant = true, args(List))]
fn first(list: &List<SteelVal>) -> Result<SteelVal> {
    list.car()
        .ok_or_else(throw!(Generic => "first resulted in an error - empty list"))
}

/// Returns the first element of the list l.
///
/// (car l) -> any/c
///
/// * l : list?
///
/// # Examples
///
/// ```scheme
/// > (car '(1 2)) ;; => 1
/// > (car (cons 2 3)) ;; => 2
/// ```
#[steel_derive::function(name = "car", constant = true, args(List | Pair))]
pub(crate) fn car(list: &SteelVal) -> Result<SteelVal> {
    match list {
        // Cloned from a reference, straight into the result: an `Option` from
        // `l.car()` gets copied whole, which stalls on the clone's narrower stores
        SteelVal::ListV(l) => match l.first() {
            Some(value) => Ok(value.clone()),
            None => stop!(Generic => "car resulted in an error - empty list"),
        },

        SteelVal::Pair(p) => Ok(p.car()),

        _ => stop!(TypeMismatch => "car expected a list or pair, found: {}", list),
    }
}

#[cfg(feature = "jit2")]
pub(crate) unsafe fn unchecked_car(list: &SteelVal) -> SteelVal {
    match list {
        SteelVal::ListV(l) => l.car().unwrap_unchecked(),
        SteelVal::Pair(p) => p.car(),
        _ => unsafe { unreachable_unchecked() },
    }
}

// Optimistic check to see if the rest is null before making an allocation
#[steel_derive::native(
    name = "cdr-null?",
    constant = true,
    arity = Exact(1),
    returns = Bool,
    args(List)
)]
fn cdr_is_null(args: &[SteelVal]) -> Result<SteelVal> {
    match &args[0] {
        SteelVal::ListV(l) => {
            if l.is_empty() {
                stop!(Generic => "cdr-null? expects a non empty list");
            }
            Ok(SteelVal::BoolV(!l.cdr_exists()))
        }
        other => {
            stop!(TypeMismatch => "cdr-null? expects a list, found: {}", other);
        }
    }
}

/// Returns the rest of the list. Will raise an error if the list is empty.
///
/// (cdr l) -> list?
///
/// * l : list?
///
/// # Examples
/// ```scheme
/// > (cdr (list 10 20 30)) ;; => '(20 30)
/// > (cdr (list 10)) ;; => '()
/// > (cdr '())
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (cdr '())
///   │  ^^^ cdr expects a non empty list
/// ```
#[steel_derive::function(name = "cdr", constant = true, args(List | Pair))]
#[inline(always)]
pub(crate) fn cdr(arg: &mut SteelVal) -> Result<SteelVal> {
    match core::mem::replace(arg, SteelVal::Void) {
        SteelVal::ListV(mut l) => {
            if l.is_empty() {
                stop!(Generic => "cdr expects a non empty list");
            }

            match l.rest_mut() {
                Some(_) => Ok(SteelVal::ListV(l)),
                None => Ok(SteelVal::ListV(l)),
            }
        }

        SteelVal::Pair(p) => Ok(p.cdr()),
        arg => {
            stop!(TypeMismatch => format!("cdr expects a list, found: {}", arg))
        }
    }
}

#[cfg(feature = "jit2")]
pub(crate) unsafe fn cdr_no_check_two(arg: &mut SteelVal) {
    match arg {
        SteelVal::ListV(l) => {
            l.rest_mut();
        }

        // `cons` with a non-list cdr builds a Pair rather than a ListV, so this
        // has to handle it the same way unchecked_car and cdr_no_check do.
        SteelVal::Pair(_) => {
            let SteelVal::Pair(p) = core::mem::replace(arg, SteelVal::Void) else {
                unsafe { unreachable_unchecked() }
            };

            *arg = p.cdr();
        }

        _ => unsafe {
            unreachable_unchecked();
        },
    }
}

#[cfg(feature = "jit2")]
pub(crate) unsafe fn cdr_no_check(arg: &mut SteelVal) -> SteelVal {
    match core::mem::replace(arg, SteelVal::Void) {
        SteelVal::ListV(mut l) => {
            l.rest_mut();
            SteelVal::ListV(l)
        }

        SteelVal::Pair(p) => p.cdr(),
        _ => unsafe {
            unreachable_unchecked();
        },
    }
}

/// Returns the rest of the list. Will raise an error if the list is empty.
///
/// (rest l) -> list?
///
/// * l : list?
///
/// # Examples
/// ```scheme
/// > (rest (list 10 20 30)) ;; => '(20 30)
/// > (rest (list 10)) ;; => '()
/// > (rest '())
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (rest '())
///   │  ^^^^ rest expects a non empty list
/// ```
#[steel_derive::function(
    name = "rest",
    constant = true,
    arity = Exact(1),
    returns = List,
    args(List)
)]
fn rest(arg: &mut SteelVal) -> Result<SteelVal> {
    if let SteelVal::ListV(mut l) = core::mem::replace(arg, SteelVal::Void) {
        if l.is_empty() {
            stop!(Generic => "rest expects a non empty list");
        }

        match l.rest_mut() {
            Some(l) => Ok(SteelVal::ListV(l.clone())),
            None => Ok(SteelVal::ListV(l.clone())),
        }
    } else {
        stop!(TypeMismatch => "rest expects a list")
    }
}

/// Returns the first n elements of the list l as a new list.
///
/// (take l n) -> list?
///
/// * l : list?
/// * n : (and/c positive? int?)
///
/// # Examples
///
/// ```scheme
/// > (take '(1 2 3 4) 2) ;; => '(0 1)
/// > (take (range 0 10) 4) ;; => '(0 1 2 3)
/// ```
#[steel_derive::function(name = "take", constant = true, returns = List, args(List, Int))]
fn take(list: &List<SteelVal>, n: isize) -> Result<SteelVal> {
    if n < 0 {
        stop!(Generic => "take expects a positive integer")
    } else {
        Ok(SteelVal::ListV(list.take(n as usize)))
    }
}

/// Appends the given lists together. If provided with no lists, will return
/// the empty list.
///
/// If the last element is not a list, an improper list will be returned
///
/// (append lst ...) -> list?  
/// (append lst ... v) -> any/c
///
/// * lst : list?
/// * v : any/c
///
/// # Examples
/// ```scheme
/// > (append (list 1 2) (list 3 4)) ;; => '(1 2 3 4)
/// > (append) ;; => '()
/// > (append (list 1 2) (cons 3 4)) ;; => '(1 2 3 . 4)
/// > (append '() 'a) ;; => 'a
/// ```
#[steel_derive::native_mut(name = "append", constant = true, arity = AtLeast(0))]
fn append(args: &mut [SteelVal]) -> Result<SteelVal> {
    if let Some((last, rest)) = args
        .split_last_mut()
        .filter(|(val, _)| !matches!(*val, SteelVal::ListV(_)))
    {
        let mut last = last.clone();
        for value in rest.iter().rev() {
            if let SteelVal::ListV(lst) = value {
                // Checked as it goes: the same list can be passed many
                // times. Each item becomes a pair.
                crate::limits::reserve_values("append", lst.len().saturating_mul(2))?;
                // TODO: potentially save this allocation
                for item in lst.clone().reverse().into_iter() {
                    last = SteelVal::Pair(Gc::new(Pair::cons(item, last)));
                }
            } else {
                stop!(TypeMismatch => "append expects a list, found: {}", value);
            }
        }

        Ok(last)
    } else if let Some((first, rest)) = args.split_first_mut() {
        let initial = if let SteelVal::ListV(ref mut l) = first {
            l
        } else {
            stop!(TypeMismatch => "append expects a list, found: {}", &args[0]);
        };

        for value in rest {
            if let SteelVal::ListV(r) = value {
                // Checked as it goes: the same list can be passed many times
                crate::limits::reserve_values("append", r.len())?;
                initial.append_mut(r.clone());
            } else {
                stop!(TypeMismatch => "append expects a list, found: {}", value);
            }
        }

        Ok(SteelVal::ListV(initial.clone()))
    } else {
        Ok(SteelVal::ListV(List::new()))
    }
}

#[steel_derive::function(name = "try-list-ref", constant = true, args(List, Int))]
pub fn try_list_ref(list: &List<SteelVal>, index: isize) -> Result<SteelVal> {
    if index < 0 {
        stop!(Generic => "list-ref expects a positive integer")
    } else if let Some(l) = list.get(index as usize) {
        Ok(l.clone())
    } else {
        Ok(SteelVal::BoolV(false))
    }
}

/// Remove a certain number of elements (`n`) from the front of `lst`.
///
/// (list-drop lst n) -> any/c
///
/// * lst : list?
/// * n : int?
///
/// # Examples
/// ```scheme
/// > (list-drop '(1 2 3 4 5) 2) ;; => '(3 4 5)
/// > (list-drop '() 3) ;; => '()
/// ```
#[steel_derive::function(
    name = "list-drop",
    constant = true,
    returns = List,
    args(List, Number)
)]
pub fn drop_start(list: &List<SteelVal>, skip: usize) -> Result<SteelVal> {
    let mut list = list.clone();
    for _ in 0..skip {
        list.cdr_mut();
    }
    Ok(SteelVal::ListV(list))
}

#[steel_derive::function(name = "plist-get", constant = true, args(List, Any))]
pub fn plist_get(list: &List<SteelVal>, key: &SteelVal) -> Result<SteelVal> {
    plist_get_impl(list.iter(), key)
}

pub(crate) fn plist_get_impl<'a>(
    mut iter: impl Iterator<Item = &'a SteelVal>,
    key: &SteelVal,
) -> Result<SteelVal> {
    let symbol = iter.find(|x| *x == key);
    let value = iter.next();
    match (symbol, value) {
        (None, _) => stop!(Generic => format!("Key not found: {}", key)),
        (Some(_), None) => stop!(Generic => format!("Missing value for key: {}", key)),
        (Some(_), Some(v)) => Ok(v.clone()),
    }
}

pub trait KeywordDictionary<'a> {
    fn get(self, key: &'a SteelVal) -> Option<&'a SteelVal>;
}

impl<'a, T> KeywordDictionary<'a> for T
where
    T: Iterator<Item = &'a SteelVal>,
{
    fn get(mut self, key: &'a SteelVal) -> Option<&'a SteelVal> {
        let symbol = self.find(|x| *x == key);
        let value = self.next();
        match (symbol, value) {
            (Some(_), Some(v)) => Some(v),
            _ => None,
        }
    }
}

// Find the arg by index, skipping keyword pairs
#[steel_derive::function(
    name = "plist-get-positional-arg-list",
    constant = true,
    returns = List,
    args(List, Number)
)]
pub fn plist_get_positional_list(list: &List<SteelVal>, index: usize) -> Result<SteelVal> {
    let mut iter = list.iter();
    let mut positional_arg_offset = 0;

    while let Some(next) = iter.next() {
        if crate::rvals::keyword_argument_name(next).is_some() {
            // If we found a keyword, skip the next one.
            iter.next();
            continue;
        }

        if index == positional_arg_offset {
            // The rest list leaves out keyword arguments, as in Racket
            let mut rest = vec![next.clone()];
            while let Some(next) = iter.next() {
                if crate::rvals::keyword_argument_name(next).is_some() {
                    iter.next();
                } else {
                    rest.push(next.clone());
                }
            }

            return Ok(SteelVal::ListV(rest.into()));
        }

        positional_arg_offset += 1;
    }

    Ok(SteelVal::ListV(List::new()))
}

// Note: This is important that this is constant,
// because we want these values to get eliminated via constant folding
// in the event this is a list.
#[steel_derive::function(
    name = "plist-validate-args",
    constant = true,
    args(List, Number, Number, Number, Number, Bool)
)]
pub fn plist_validate_args(
    list: &List<SteelVal>,
    required_keyword_arg_count: usize,
    required_positional_arg_count: usize,
    optional_keyword_arg_count: usize,
    optional_positional_arg_count: usize,
    is_rest: bool,
) -> bool {
    // Count each item
    let mut iter = list.iter();

    let mut found_keyword = 0;
    let mut found_positional = 0;

    while let Some(next) = iter.next() {
        if crate::rvals::keyword_argument_name(next).is_some() {
            // If we found a keyword, skip the next one.
            let value = iter.next();
            if value.is_none() {
                return false;
            }

            found_keyword += 1;
            continue;
        }

        found_positional += 1;
    }

    // What is the range of arguments that we could expect?
    // we should see at least
    found_positional >= required_positional_arg_count
        && (is_rest
            || found_positional <= (required_positional_arg_count + optional_positional_arg_count))
        && found_keyword >= required_keyword_arg_count
        && (is_rest || found_keyword <= (required_keyword_arg_count + optional_keyword_arg_count))
}

// Every keyword given is one the function takes, given once. Not constant, so a call that's
// wrong raises when it runs, not when it's compiled.
#[steel_derive::function(name = "plist-check-keywords", args(List, List, Any))]
pub fn plist_check_keywords(
    list: &List<SteelVal>,
    declared: &List<SteelVal>,
    func: &SteelVal,
) -> Result<SteelVal> {
    let mut iter = list.iter();
    let mut seen: smallvec::SmallVec<[&SteelVal; 4]> = smallvec::SmallVec::new();

    while let Some(next) = iter.next() {
        let Some(name) = crate::rvals::keyword_argument_name(next) else {
            continue;
        };

        if !declared
            .iter()
            .any(|x| matches!(x, SteelVal::KeywordV(s) if name.strip_prefix("#:") == Some(s.as_str())))
        {
            stop!(Generic => format!(
                "{}: procedure does not expect an argument with given keyword: {}",
                func, name
            ));
        }

        if seen.contains(&next) {
            stop!(Generic => format!("{}: duplicate keyword in arguments: {}", func, name));
        }

        seen.push(next);
        iter.next();
    }

    Ok(SteelVal::BoolV(true))
}

// Find the arg by index, skipping keyword pairs
#[steel_derive::function(name = "plist-get-positional-arg", constant = true, args(List, Number))]
pub fn plist_get_positional(list: &List<SteelVal>, index: usize) -> Result<SteelVal> {
    let mut iter = list.iter();
    let mut positional_arg_offset = 0;

    while let Some(next) = iter.next() {
        if crate::rvals::keyword_argument_name(next).is_some() {
            // If we found a keyword, skip the next one.
            iter.next();
            continue;
        }

        if index == positional_arg_offset {
            return Ok(next.clone());
        }

        positional_arg_offset += 1;
    }

    stop!(Generic => "Missing positional arg")
}

// Find the arg by index, skipping keyword pairs
#[steel_derive::function(
    name = "plist-try-get-positional-arg",
    constant = true,
    args(List, Number, Any)
)]
pub fn plist_try_get_positional(
    list: &List<SteelVal>,
    index: usize,
    default_value: SteelVal,
) -> Result<SteelVal> {
    let mut iter = list.iter();
    let mut positional_arg_offset = 0;

    while let Some(next) = iter.next() {
        if crate::rvals::keyword_argument_name(next).is_some() {
            // If we found a keyword, skip the next one.
            iter.next();
        } else {
            if index == positional_arg_offset {
                return Ok(next.clone());
            }

            positional_arg_offset += 1;
        }
    }

    Ok(default_value)
}

// Whether there is a positional arg at the index, skipping keyword pairs
#[steel_derive::function(
    name = "plist-has-positional-arg?",
    constant = true,
    args(List, Number)
)]
pub fn plist_has_positional(list: &List<SteelVal>, index: usize) -> bool {
    let mut iter = list.iter();
    let mut positional_arg_offset = 0;

    while let Some(next) = iter.next() {
        if crate::rvals::keyword_argument_name(next).is_some() {
            // If we found a keyword, skip the next one.
            iter.next();
        } else {
            if index == positional_arg_offset {
                return true;
            }

            positional_arg_offset += 1;
        }
    }

    false
}

// The same keyword argument, also when one wasn't interned, as after deserializing
fn same_keyword(x: &SteelVal, key: &SteelVal) -> bool {
    x.ptr_eq(key)
        || crate::rvals::keyword_argument_name(x)
            .is_some_and(|x| crate::rvals::keyword_argument_name(key) == Some(x))
}

// Whether the keyword is there with a value after it
#[steel_derive::function(name = "plist-has-kwarg?", constant = true, args(List, Any))]
pub fn plist_has_kwarg(list: &List<SteelVal>, key: &SteelVal) -> bool {
    let mut iter = list.iter();
    iter.find(|x| same_keyword(x, key)).is_some() && iter.next().is_some()
}

#[steel_derive::function(name = "plist-get-kwarg", constant = true, args(List, Any, Any))]
pub fn plist_get_context(
    list: &List<SteelVal>,
    key: &SteelVal,
    func: &SteelVal,
) -> Result<SteelVal> {
    let mut iter = list.iter();
    let symbol = iter.find(|x| same_keyword(x, key));
    let value = iter.next();
    match (symbol, value) {
        (None, _) => stop!(Generic => format!("{} : Key not found: {}", func, key)),
        (Some(_), None) => stop!(Generic => format!("{} : Missing value for key: {}", func, key)),
        (Some(_), Some(v)) => Ok(v.clone()),
    }
}

#[steel_derive::function(
    name = "plist-try-get",
    constant = true,
    args(List, Any, Any),
    raises = BadArgs
)]
pub fn plist_try_get(
    list: &List<SteelVal>,
    key: &SteelVal,
    default_value: SteelVal,
) -> Result<SteelVal> {
    plist_try_get_impl(list.iter(), key, default_value)
}

pub(crate) fn plist_try_get_impl<'a>(
    mut iter: impl Iterator<Item = &'a SteelVal>,
    key: &SteelVal,
    default_value: SteelVal,
) -> Result<SteelVal> {
    Ok(iter
        .find(|x| same_keyword(x, key))
        .and_then(|_| iter.next().cloned())
        .unwrap_or(default_value))
}

/// Returns the value located at the given index. Will raise an error if you try to index out of bounds.
///
/// Note: Runs in time proportional to the length of the list, however lists in Steel are implemented in such a fashion that the
/// time complexity is O(n/64). Meaning, for small lists this can be constant.
///
/// (list-ref lst index) -> list?
///
/// * lst : list?
/// * index : (and/c int? positive?)
///
/// # Examples
/// ```scheme
/// > (list-ref (list 1 2 3 4) 2) ;; => 3
/// > (list-ref (range 0 100) 42) ;; => 42
/// > (list-ref (list 1 2 3 4) 10)
/// error[E11]: Generic
///   ┌─ :1:2
///   │
/// 1 │ (list-ref (list 1 2 3 4) 10)
///   │  ^^^^^^^^ out of bounds index in list-ref - list length: 4, index: 10
/// ```
#[steel_derive::function(name = "list-ref", constant = true, args(List, Int))]
pub fn list_ref(list: &List<SteelVal>, index: isize) -> Result<SteelVal> {
    if index < 0 {
        stop!(Generic => "list-ref expects a positive integer, found: {}", index);
    }

    list.get(index as usize)
        .cloned()
        .ok_or_else(throw!(Generic => format!("out of bounds index in list-ref - list length: {}, index: {}", list.len(), index)))
}

/// Convert a list of charecters to a string.
///
/// (list->string lst) -> string?
///
/// * lst : (listof char?)
///
/// # Examples
/// ```scheme
/// (list->string '(#\a #\b #\c)) ;; => "abc"
/// ```
#[steel_derive::function(
    name = "list->string",
    constant = true,
    returns = String,
    args(ListOf(Char)),
    raises = BadArgs
)]
fn list_to_string(list: &List<SteelVal>) -> Result<SteelVal> {
    list.iter()
        .map(|x| {
            x.char_or_else(throw!(TypeMismatch => "list->string expected a list of characters"))
        })
        .collect::<Result<String>>()
        .map(|x| x.into())
        .map(SteelVal::StringV)
}

#[steel_derive::function(
    name = "list->vector",
    returns = Vector,
    args(List),
    raises = BadArgs
)]
fn list_to_vector(list: &List<SteelVal>) -> SteelVal {
    let args: crate::values::Vector<_> = list.iter().cloned().collect();

    SteelVal::VectorV(Gc::new(args).into())
}

// TODO this could be broken using &mut
// need to think about it more
fn push_back(args: &mut [SteelVal]) -> Result<SteelVal> {
    arity_check!(push_back, args, 2);

    let arg = args[1].clone();

    if let SteelVal::ListV(l) = &mut args[0] {
        l.push_back(arg);

        Ok(args[0].clone())
    } else {
        stop!(TypeMismatch => "push-back expects a list")
    }
}

impl From<List<SteelVal>> for SteelVal {
    fn from(l: List<SteelVal>) -> Self {
        SteelVal::ListV(l)
    }
}

#[cfg(test)]
mod list_operation_tests {

    use super::*;
    use crate::rerrs::ErrorKind;

    #[test]
    fn cons_test_normal_input() {
        let mut args = [SteelVal::IntV(1), SteelVal::IntV(2)];
        let res = steel_cons(&mut args);

        let expected = SteelVal::Pair(Gc::new(Pair::cons(SteelVal::IntV(1), SteelVal::IntV(2))));

        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn cons_single_input() {
        let mut args = [SteelVal::IntV(1)];
        let res = steel_cons(&mut args);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn cons_no_input() {
        let res = steel_cons(&mut []);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn cons_with_empty_list() {
        let mut args = [SteelVal::IntV(1), SteelVal::ListV(List::new())];
        let res = steel_cons(&mut args);

        let expected = crate::list![1i32];

        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn cons_with_non_empty_vector() {
        let mut args = [
            SteelVal::IntV(1),
            SteelVal::ListV(vec![SteelVal::IntV(2)].into()),
        ];
        let res = steel_cons(&mut args);
        let expected = crate::list![1i32, 2i32];
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn car_normal_input() {
        let args = [crate::list![1i32, 2i32]];
        let res = steel_car(&args);
        let expected = SteelVal::IntV(1);
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn car_bad_input() {
        let args = [SteelVal::IntV(1)];
        let res = steel_car(&args);
        let expected = ErrorKind::TypeMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn car_too_many_args() {
        let args = [SteelVal::IntV(1), SteelVal::IntV(2)];
        let res = steel_car(&args);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn cdr_normal_input_2_elements() {
        let mut args = [crate::list![1i32, 2i32]];
        let res = steel_cdr(&mut args);
        let expected = crate::list![2i32];
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn cdr_normal_input_3_elements() {
        let mut args = [crate::list![1i32, 2i32, 3i32]];
        let res = steel_cdr(&mut args);
        let expected = crate::list![2i32, 3i32];
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn cdr_bad_input() {
        let mut args = [SteelVal::IntV(1)];
        let res = steel_cdr(&mut args);
        let expected = ErrorKind::TypeMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn cdr_too_many_args() {
        let mut args = [SteelVal::NumV(1.0), SteelVal::NumV(2.0)];
        let res = steel_cdr(&mut args);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn cdr_single_element_list() {
        let mut args = [SteelVal::ListV(vec![SteelVal::NumV(1.0)].into())];
        let res = steel_cdr(&mut args);
        let expected = SteelVal::ListV(List::new());
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn range_tests_arity_too_few() {
        let args = [];
        let res = range(&args);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn range_tests_type_mismatch() {
        let args = [SteelVal::StringV("test".into()), SteelVal::IntV(1)];
        let res = range(&args);
        let expected = ErrorKind::TypeMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn range_test_arity_too_many() {
        let args = [
            SteelVal::NumV(1.0),
            SteelVal::NumV(2.0),
            SteelVal::NumV(3.0),
        ];
        let res = range(&args);
        let expected = ErrorKind::ArityMismatch;
        assert_eq!(res.unwrap_err().kind(), expected);
    }

    #[test]
    fn range_tests_single_element() {
        let args = [SteelVal::IntV(2)];
        let res = range(&args);
        let expected = SteelVal::ListV(vec![SteelVal::IntV(0), SteelVal::IntV(1)].into());
        assert_eq!(res.unwrap(), expected);
    }

    #[test]
    fn range_test_normal_input() {
        let args = [SteelVal::IntV(2), SteelVal::IntV(5)];
        let res = range(&args);
        let expected =
            SteelVal::ListV(vec![SteelVal::IntV(2), SteelVal::IntV(3), SteelVal::IntV(4)].into());
        assert_eq!(res.unwrap(), expected);
    }
}
