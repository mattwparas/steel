// Operations on a whole typed array in one call: a bytevector read as
// elements of one type, `'u8 's8 'u16 's16 'u32 's32 'u64 's64 'f32 'f64`,
// in the machine's byte order. The public names (`bytevector-add!` and the
// rest) are in scheme/modules/typed-arrays.scm.
//
// The loops are written so LLVM vectorises them. Elements are read and
// written with unaligned loads and stores (a bytevector's bytes have no
// alignment), and each loop is compiled once for each kind of source: a
// number, the destination's own element, or elements somewhere else. For
// the last, LLVM checks at run time whether the ranges overlap, and if they
// do runs its scalar loop, which does the elements in order from the first.
// That is the result promised for overlapping ranges.

use num_bigint::BigInt;

use crate::{
    gc::Gc,
    rvals::{ByteSource, RestArgsIter, Result, SteelByteVector},
    stop, SteelVal,
};

const LANES: usize = 8;

trait Elem: Copy + Default + PartialEq + 'static {
    const WIDTH: usize;
    const FLOAT: bool;
    const NAME: &'static str;
    // Saturating conversions to and from i64 are exact for every type but
    // u64, which goes through i128
    const U64: bool;

    // None when the value is the wrong kind of number or doesn't fit
    fn from_value(value: &SteelVal) -> Option<Self>;
    fn to_value(self) -> SteelVal;

    fn to_f64(self) -> f64;
    fn to_f32(self) -> f32;
    fn to_i64(self) -> i64;
    fn to_i128(self) -> i128;
    // `as`: floats to integers truncate and saturate, NaN gives 0
    fn from_f64(x: f64) -> Self;
    fn from_f32(x: f32) -> Self;
    // Integers saturate; floats round to nearest
    fn from_i64(x: i64) -> Self;
    fn from_i128(x: i128) -> Self;

    fn add(self, other: Self) -> Self;
    fn sub(self, other: Self) -> Self;
    fn mul(self, other: Self) -> Self;
    // An integer divided by zero gives 0. Callers check for zero first.
    fn div(self, other: Self) -> Self;
    fn min(self, other: Self) -> Self;
    fn max(self, other: Self) -> Self;
    fn is_zero(self) -> bool;

    // Integers only; floats never get here
    fn and(self, other: Self) -> Self;
    fn or(self, other: Self) -> Self;
    fn xor(self, other: Self) -> Self;
    fn not(self) -> Self;
    // Left by `n` bits, or right by `-n`: arithmetic for signed types
    fn shift(self, n: i64) -> Self;
    // A shift count read from an element
    fn count(self) -> i64;

    // Integers wrap
    fn abs(self) -> Self;
    fn negate(self) -> Self;

    // Floats only; integers never get here
    fn sqrt(self) -> Self;
    fn floor(self) -> Self;
    fn ceiling(self) -> Self;
    fn round(self) -> Self;
    fn truncate(self) -> Self;
}

macro_rules! int_elem {
    ($($t:ty, $name:literal, $u64:literal);*) => {$(
        impl Elem for $t {
            const WIDTH: usize = core::mem::size_of::<$t>();
            const FLOAT: bool = false;
            const NAME: &'static str = $name;
            const U64: bool = $u64;

            fn from_value(value: &SteelVal) -> Option<Self> {
                match value {
                    SteelVal::IntV(n) => <$t>::try_from(*n).ok(),
                    SteelVal::BigNum(n) => <$t>::try_from(n.as_ref()).ok(),
                    _ => None,
                }
            }
            fn to_value(self) -> SteelVal {
                int_value(self as i128)
            }

            #[inline(always)]
            fn to_f64(self) -> f64 { self as f64 }
            #[inline(always)]
            fn to_f32(self) -> f32 { self as f32 }
            #[inline(always)]
            fn to_i64(self) -> i64 { self as i64 }
            #[inline(always)]
            fn to_i128(self) -> i128 { self as i128 }
            // What `as` does, written so it vectorises: for 8 and 16 bits
            // both bounds are floats, so clamping first leaves an in-range
            // float to truncate
            #[inline(always)]
            fn from_f64(x: f64) -> Self {
                if Self::WIDTH <= 2 {
                    if x.is_nan() {
                        0
                    } else {
                        // Safety: not NaN, and clamped to the type's range
                        unsafe { x.clamp(<$t>::MIN as f64, <$t>::MAX as f64).to_int_unchecked::<$t>() }
                    }
                } else {
                    x as $t
                }
            }
            #[inline(always)]
            fn from_f32(x: f32) -> Self {
                if Self::WIDTH <= 2 {
                    if x.is_nan() {
                        0
                    } else {
                        // Safety: as in from_f64
                        unsafe { x.clamp(<$t>::MIN as f32, <$t>::MAX as f32).to_int_unchecked::<$t>() }
                    }
                } else {
                    x as $t
                }
            }
            #[inline(always)]
            fn from_i64(x: i64) -> Self {
                let high = if <$t>::MAX as u128 > i64::MAX as u128 { i64::MAX } else { <$t>::MAX as i64 };
                x.clamp(<$t>::MIN as i64, high) as $t
            }
            #[inline(always)]
            fn from_i128(x: i128) -> Self {
                x.clamp(<$t>::MIN as i128, <$t>::MAX as i128) as $t
            }

            #[inline(always)]
            fn add(self, other: Self) -> Self { self.wrapping_add(other) }
            #[inline(always)]
            fn sub(self, other: Self) -> Self { self.wrapping_sub(other) }
            #[inline(always)]
            fn mul(self, other: Self) -> Self { self.wrapping_mul(other) }
            #[inline(always)]
            fn div(self, other: Self) -> Self {
                if other == 0 { 0 } else { self.wrapping_div(other) }
            }
            #[inline(always)]
            fn min(self, other: Self) -> Self { Ord::min(self, other) }
            #[inline(always)]
            fn max(self, other: Self) -> Self { Ord::max(self, other) }
            #[inline(always)]
            fn is_zero(self) -> bool { self == 0 }

            #[inline(always)]
            fn and(self, other: Self) -> Self { self & other }
            #[inline(always)]
            fn or(self, other: Self) -> Self { self | other }
            #[inline(always)]
            fn xor(self, other: Self) -> Self { self ^ other }
            #[inline(always)]
            fn not(self) -> Self { !self }
            #[inline(always)]
            fn shift(self, n: i64) -> Self {
                const BITS: u64 = <$t>::BITS as u64;
                let by = n.unsigned_abs();
                if n >= 0 {
                    if by >= BITS { 0 } else { self << by }
                } else if by >= BITS {
                    // Every bit shifted out: the sign is what is left
                    if <$t>::MIN == 0 { 0 } else { self >> (BITS - 1) }
                } else {
                    self >> by
                }
            }
            #[inline(always)]
            fn count(self) -> i64 {
                if $u64 { (self as u128).min(i64::MAX as u128) as i64 } else { self as i64 }
            }

            #[inline(always)]
            #[allow(unused_comparisons)]
            fn abs(self) -> Self {
                if self < 0 { self.wrapping_neg() } else { self }
            }
            #[inline(always)]
            fn negate(self) -> Self { (self as $t).wrapping_neg() }

            fn sqrt(self) -> Self { self }
            fn floor(self) -> Self { self }
            fn ceiling(self) -> Self { self }
            fn round(self) -> Self { self }
            fn truncate(self) -> Self { self }
        }
    )*};
}

int_elem!(u8, "u8", false; i8, "s8", false; u16, "u16", false; i16, "s16", false;
          u32, "u32", false; i32, "s32", false; u64, "u64", true; i64, "s64", false);

macro_rules! float_elem {
    ($($t:ty, $name:literal, $fraction:literal);*) => {$(
        impl Elem for $t {
            const WIDTH: usize = core::mem::size_of::<$t>();
            const FLOAT: bool = true;
            const NAME: &'static str = $name;
            const U64: bool = false;

            fn from_value(value: &SteelVal) -> Option<Self> {
                crate::primitives::numbers::real_to_f64(value).map(|x| x as $t)
            }
            fn to_value(self) -> SteelVal {
                SteelVal::NumV(self as f64)
            }

            #[inline(always)]
            fn to_f64(self) -> f64 { self as f64 }
            #[inline(always)]
            fn to_f32(self) -> f32 { self as f32 }
            #[inline(always)]
            fn to_i64(self) -> i64 { self as i64 }
            #[inline(always)]
            fn to_i128(self) -> i128 { self as i128 }
            #[inline(always)]
            fn from_f64(x: f64) -> Self { x as $t }
            #[inline(always)]
            fn from_f32(x: f32) -> Self { x as $t }
            #[inline(always)]
            fn from_i64(x: i64) -> Self { x as $t }
            #[inline(always)]
            fn from_i128(x: i128) -> Self { x as $t }

            #[inline(always)]
            fn add(self, other: Self) -> Self { self + other }
            #[inline(always)]
            fn sub(self, other: Self) -> Self { self - other }
            #[inline(always)]
            fn mul(self, other: Self) -> Self { self * other }
            #[inline(always)]
            fn div(self, other: Self) -> Self { self / other }
            #[inline(always)]
            fn min(self, other: Self) -> Self { <$t>::min(self, other) }
            #[inline(always)]
            fn max(self, other: Self) -> Self { <$t>::max(self, other) }
            #[inline(always)]
            fn is_zero(self) -> bool { false }

            fn and(self, _: Self) -> Self { self }
            fn or(self, _: Self) -> Self { self }
            fn xor(self, _: Self) -> Self { self }
            fn not(self) -> Self { self }
            fn shift(self, _: i64) -> Self { self }
            fn count(self) -> i64 { 0 }

            #[inline(always)]
            fn abs(self) -> Self { <$t>::abs(self) }
            #[inline(always)]
            fn negate(self) -> Self { -self }

            #[inline(always)]
            fn sqrt(self) -> Self { <$t>::sqrt(self) }
            // The four roundings with adds and compares, which vectorise,
            // where `floor` and the rest are a call each without SSE4.1.
            // Each keeps the sign of `self`, as the IEEE ones do, which
            // also gives -0.0 where they do.
            #[inline(always)]
            fn floor(self) -> Self {
                let r = <$t as Elem>::round(self);
                <$t>::copysign(if r > self { r - 1.0 } else { r }, self)
            }
            #[inline(always)]
            fn ceiling(self) -> Self {
                let r = <$t as Elem>::round(self);
                <$t>::copysign(if r < self { r + 1.0 } else { r }, self)
            }
            // Ties to even, as Scheme's `round`: adding 2^fraction leaves
            // no bits below the point, and the add rounds to even. Bigger
            // numbers, infinities and NaN are already whole or stay as
            // they are.
            #[inline(always)]
            fn round(self) -> Self {
                const BIG: $t = (1u64 << $fraction) as $t;
                let magnitude = <$t>::abs(self);
                if magnitude < BIG {
                    <$t>::copysign((magnitude + BIG) - BIG, self)
                } else {
                    self
                }
            }
            #[inline(always)]
            fn truncate(self) -> Self {
                <$t>::copysign(<$t as Elem>::floor(<$t>::abs(self)), self)
            }
        }
    )*};
}

float_elem!(f32, "f32", 23; f64, "f64", 52);

fn int_value(x: i128) -> SteelVal {
    match isize::try_from(x) {
        Ok(n) => SteelVal::IntV(n),
        Err(_) => SteelVal::BigNum(Gc::new(BigInt::from(x))),
    }
}

// One element type to another, as `bytevector-convert!` does it. Each
// branch is one `as` (or a clamp), so it vectorises.
#[inline(always)]
fn cast<S: Elem, D: Elem>(x: S) -> D {
    if S::FLOAT {
        // From f32 directly, which vectorises better; f32 to f64 is exact,
        // so the result is the same
        if S::WIDTH == 4 {
            D::from_f32(x.to_f32())
        } else {
            D::from_f64(x.to_f64())
        }
    } else if D::FLOAT {
        // Straight from the integer, so it is rounded once
        if D::WIDTH == 4 {
            D::from_f32(x.to_f32())
        } else {
            D::from_f64(x.to_f64())
        }
    } else if S::U64 || D::U64 {
        D::from_i128(x.to_i128())
    } else {
        D::from_i64(x.to_i64())
    }
}

#[derive(Clone, Copy)]
enum Type {
    U8,
    S8,
    U16,
    S16,
    U32,
    S32,
    U64,
    S64,
    F32,
    F64,
}

fn element_type(who: &str, value: &SteelVal) -> Result<Type> {
    if let SteelVal::SymbolV(name) = value {
        let ty = match name.as_str() {
            "u8" => Some(Type::U8),
            "s8" => Some(Type::S8),
            "u16" => Some(Type::U16),
            "s16" => Some(Type::S16),
            "u32" => Some(Type::U32),
            "s32" => Some(Type::S32),
            "u64" => Some(Type::U64),
            "s64" => Some(Type::S64),
            "f32" => Some(Type::F32),
            "f64" => Some(Type::F64),
            _ => None,
        };
        if let Some(ty) = ty {
            return Ok(ty);
        }
    }
    stop!(TypeMismatch => "{}: expected an element type, one of 'u8 's8 'u16 's16 'u32 's32 'u64 's64 'f32 'f64, found: {}", who, value)
}

// Runs `$body` with `$T` the Rust type of an element type
macro_rules! with_type {
    ($ty:expr, $T:ident => $body:expr) => {
        match $ty {
            Type::U8 => { type $T = u8; $body }
            Type::S8 => { type $T = i8; $body }
            Type::U16 => { type $T = u16; $body }
            Type::S16 => { type $T = i16; $body }
            Type::U32 => { type $T = u32; $body }
            Type::S32 => { type $T = i32; $body }
            Type::U64 => { type $T = u64; $body }
            Type::S64 => { type $T = i64; $body }
            Type::F32 => { type $T = f32; $body }
            Type::F64 => { type $T = f64; $body }
        }
    };
}

// A number to store, of type T
fn scalar<T: Elem>(who: &str, value: &SteelVal) -> Result<T> {
    if let Some(x) = T::from_value(value) {
        return Ok(x);
    }
    match value {
        SteelVal::IntV(_) | SteelVal::BigNum(_) => {
            stop!(ConversionError => "{}: {} does not fit a {} element", who, value, T::NAME)
        }
        _ if T::FLOAT => stop!(TypeMismatch => "{}: expected a real number, found: {}", who, value),
        _ => stop!(TypeMismatch => "{}: expected an exact integer, found: {}", who, value),
    }
}

// A source as given: a bytevector, or a number standing for that value at
// every element
enum Arg<'a, T> {
    Value(T),
    Bytes(&'a SteelByteVector),
}

impl<'a, T: Elem> Arg<'a, T> {
    fn new(who: &str, value: &'a SteelVal) -> Result<Self> {
        match value {
            SteelVal::ByteVector(bytes) => Ok(Arg::Bytes(bytes)),
            _ => scalar(who, value).map(Arg::Value),
        }
    }

    fn bytes(&self) -> Option<&'a SteelByteVector> {
        match self {
            Arg::Value(_) => None,
            Arg::Bytes(bytes) => Some(bytes),
        }
    }
}

// The optional exact non-negative integers at the end of a call
fn indexes<const N: usize>(
    who: &str,
    rest: &mut RestArgsIter<'_, &SteelVal>,
) -> Result<[Option<usize>; N]> {
    let mut out = [None; N];
    for slot in out.iter_mut() {
        match rest.next().transpose()? {
            None => break,
            Some(SteelVal::IntV(n)) if *n >= 0 => *slot = Some(*n as usize),
            Some(other) => {
                stop!(TypeMismatch => "{}: expected an exact non-negative integer index, found: {}", who, other)
            }
        }
    }
    if rest.next().is_some() {
        stop!(ArityMismatch => "{}: too many arguments", who);
    }
    Ok(out)
}

// How many elements a call covers: `count`, or as many as every bytevector
// has from its start. Each part is (start, length in elements if a
// bytevector, element type).
fn span(who: &str, count: Option<usize>, parts: &[(usize, Option<usize>, &str)]) -> Result<usize> {
    let count = count.unwrap_or_else(|| {
        parts
            .iter()
            .filter_map(|(start, length, _)| length.map(|l| l.saturating_sub(*start)))
            .min()
            .unwrap_or(0)
    });
    for (start, length, name) in parts {
        if let Some(length) = *length {
            if start.checked_add(count).is_none_or(|end| end > length) {
                stop!(Generic => "{}: index out of bounds: elements {}..{} of a bytevector of {} {} elements",
                    who, start, start.saturating_add(count), length, name);
            }
        }
    }
    Ok(count)
}

fn range(who: &str, name: &str, length: usize, start: Option<usize>, end: Option<usize>) -> Result<(usize, usize)> {
    let start = start.unwrap_or(0);
    let end = end.unwrap_or(length);
    if start > end || end > length {
        stop!(Generic => "{}: index out of bounds: elements {}..{} of a bytevector of {} {} elements", who, start, end, length, name);
    }
    Ok((start, end))
}

// Where a source's elements are, once the bytevectors are locked
#[derive(Clone, Copy)]
enum Place<'a> {
    Number,
    Dest,
    Bytes(&'a [u8]),
}

// Locks `dest` for writing and the bytevectors among the sources for
// reading, as `with_bytes_mut_and` does
fn with_locked<R>(
    dest: &SteelByteVector,
    sources: [Option<&SteelByteVector>; 2],
    body: impl FnOnce(&mut [u8], [Place<'_>; 2]) -> Result<R>,
) -> Result<R> {
    let [a, b] = sources;
    // A number's slot is filled with `dest`, which locks nothing more
    dest.with_bytes_mut_and([a.unwrap_or(dest), b.unwrap_or(dest)], |bytes, [pa, pb]| {
        let place = |source: Option<&SteelByteVector>, found| match (source, found) {
            (None, _) => Place::Number,
            (Some(_), ByteSource::Dest) => Place::Dest,
            (Some(_), ByteSource::Bytes(bytes)) => Place::Bytes(bytes),
        };
        body(bytes, [place(a, pa), place(b, pb)])
    })
}

// Two bytevectors locked for reading
fn with_read<R>(
    a: &SteelByteVector,
    b: &SteelByteVector,
    body: impl FnOnce(&[u8], &[u8]) -> Result<R>,
) -> Result<R> {
    SteelByteVector::with_bytes_all([a, b], |[a, b]| body(a, b))
}

// Element `i` of `bytes`, which has more than `i`
#[inline(always)]
fn element<T: Elem>(bytes: &[u8], i: usize) -> T {
    debug_assert!((i + 1) * T::WIDTH <= bytes.len());
    // Safety: in bounds, and every bit pattern is a T
    unsafe { core::ptr::read_unaligned(bytes.as_ptr().add(i * T::WIDTH) as *const T) }
}

// A source while the loop runs: a number, the destination's own element, or
// elements from a pointer (into the destination's bytes or another's)
#[derive(Clone, Copy)]
enum Src<T> {
    Value(T),
    Own,
    At(*const u8),
}

trait Source<T: Elem>: Copy {
    // Element i, with `dest` the destination's first element
    unsafe fn get(self, dest: *const u8, i: usize) -> T;
}

#[derive(Clone, Copy)]
struct Splat<T>(T);
#[derive(Clone, Copy)]
struct Own;
#[derive(Clone, Copy)]
struct At(*const u8);

impl<T: Elem> Source<T> for Splat<T> {
    #[inline(always)]
    unsafe fn get(self, _: *const u8, _: usize) -> T {
        self.0
    }
}

impl<T: Elem> Source<T> for Own {
    #[inline(always)]
    unsafe fn get(self, dest: *const u8, i: usize) -> T {
        unsafe { core::ptr::read_unaligned(dest.add(i * T::WIDTH) as *const T) }
    }
}

impl<T: Elem> Source<T> for At {
    #[inline(always)]
    unsafe fn get(self, _: *const u8, i: usize) -> T {
        unsafe { core::ptr::read_unaligned(self.0.add(i * T::WIDTH) as *const T) }
    }
}

// dest[i] = f(a[i], b[i]) for `count` elements
#[inline(always)]
unsafe fn run<T: Elem, U: Elem>(
    dest: *mut u8,
    count: usize,
    a: impl Source<U>,
    b: impl Source<U>,
    mut f: impl FnMut(U, U) -> T,
) {
    for i in 0..count {
        unsafe {
            let value = f(a.get(dest, i), b.get(dest, i));
            core::ptr::write_unaligned(dest.add(i * T::WIDTH) as *mut T, value);
        }
    }
}

// `run` for each kind of source `b` is
#[inline(always)]
unsafe fn run_b<T: Elem, U: Elem>(
    dest: *mut u8,
    count: usize,
    a: impl Source<U>,
    b: Src<U>,
    f: impl FnMut(U, U) -> T,
) {
    unsafe {
        match b {
            Src::Value(v) => run(dest, count, a, Splat(v), f),
            Src::Own => run(dest, count, a, Own, f),
            Src::At(p) => run(dest, count, a, At(p), f),
        }
    }
}

// `run` for each kind of source `a` is, and of `b` if `PAIR`
#[inline(always)]
unsafe fn run_ab<T: Elem, U: Elem, const PAIR: bool>(
    dest: *mut u8,
    count: usize,
    a: Src<U>,
    b: Src<U>,
    f: impl FnMut(U, U) -> T,
) {
    let b = if PAIR { b } else { Src::Value(U::default()) };
    unsafe {
        match (a, PAIR) {
            (Src::Value(v), true) => run_b(dest, count, Splat(v), b, f),
            (Src::Own, true) => run_b(dest, count, Own, b, f),
            (Src::At(p), true) => run_b(dest, count, At(p), b, f),
            (Src::Value(v), false) => run(dest, count, Splat(v), Splat(U::default()), f),
            (Src::Own, false) => run(dest, count, Own, Splat(U::default()), f),
            (Src::At(p), false) => run(dest, count, At(p), Splat(U::default()), f),
        }
    }
}

// Every elementwise call: dest[i] = f(a[i], b[i]) over the range the starts
// and count give. `check` sees b's elements before anything is written. If
// not `PAIR`, b is ignored.
#[allow(clippy::too_many_arguments)]
fn elementwise<T: Elem, U: Elem, const PAIR: bool>(
    who: &str,
    dest: &SteelByteVector,
    a: Arg<'_, U>,
    b: Arg<'_, U>,
    starts: [Option<usize>; 3],
    count: Option<usize>,
    check: impl FnOnce(&Arg<'_, U>, Option<&[u8]>) -> Result<()>,
    f: impl FnMut(U, U) -> T,
) -> Result<()> {
    let [d0, a0, b0] = starts.map(|s| s.unwrap_or(0));
    with_locked(dest, [a.bytes(), b.bytes()], |bytes, [pa, pb]| {
        let length = |place: Place<'_>| match place {
            Place::Number => None,
            Place::Dest => Some(bytes.len() / U::WIDTH),
            Place::Bytes(b) => Some(b.len() / U::WIDTH),
        };
        let count = span(
            who,
            count,
            &[
                (d0, Some(bytes.len() / T::WIDTH), T::NAME),
                (a0, length(pa), U::NAME),
                (b0, length(pb), U::NAME),
            ],
        )?;
        let b_elements = match pb {
            Place::Number => None,
            Place::Dest => Some(&bytes[b0 * U::WIDTH..][..count * U::WIDTH]),
            Place::Bytes(b) => Some(&b[b0 * U::WIDTH..][..count * U::WIDTH]),
        };
        check(&b, b_elements)?;

        let at = d0 * T::WIDTH;
        let base = bytes.as_mut_ptr();
        let source = |arg: &Arg<'_, U>, place: Place<'_>, start: usize| match (arg, place) {
            (Arg::Value(v), _) => Src::Value(*v),
            (_, Place::Dest) if start * U::WIDTH == at && U::WIDTH == T::WIDTH => Src::Own,
            // Safety: `span` checked the start is in the bytevector
            (_, Place::Dest) => Src::At(unsafe { base.add(start * U::WIDTH) }),
            (_, Place::Bytes(b)) => Src::At(unsafe { b.as_ptr().add(start * U::WIDTH) }),
            (_, Place::Number) => unreachable!(),
        };
        let (sa, sb) = (source(&a, pa, a0), source(&b, pb, b0));
        // Safety: `span` checked that every range is inside its bytevector,
        // and the locks are held
        unsafe { run_ab::<T, U, PAIR>(base.add(at), count, sa, sb, f) };
        Ok(())
    })
}

/// Sets elements `start` to `end` of a typed array to a value. The public
/// form, which also takes R6RS's `(bytevector-fill! bv fill)`, is
/// `bytevector-fill!` in `steel/typed-arrays`.
///
/// (#%bytevector-fill! type bv value [start end]) -> void?
#[steel_derive::function(name = "#%bytevector-fill!", args(Symbol, ByteVector, Any, rest = Int))]
pub fn bytevector_fill(
    ty: &SteelVal,
    bytes: &SteelByteVector,
    value: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-fill!";
    let ty = element_type(WHO, ty)?;
    let [start, end] = indexes(WHO, &mut rest)?;
    with_type!(ty, T => {
        let value: T = scalar(WHO, value)?;
        let mut guard = bytes.vec.write();
        let (start, end) = range(WHO, T::NAME, guard.len() / T::WIDTH, start, end)?;
        let base = guard.as_mut_ptr();
        for i in start..end {
            // Safety: `range` checked end is in the bytevector
            unsafe { core::ptr::write_unaligned(base.add(i * T::WIDTH) as *mut T, value) };
        }
    });
    Ok(SteelVal::Void)
}

#[derive(Clone, Copy)]
enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Min,
    Max,
    And,
    Or,
    Xor,
    Shift,
}

fn binop<T: Elem>(
    who: &str,
    op: BinOp,
    dest: &SteelByteVector,
    a: &SteelVal,
    b: &SteelVal,
    [d0, a0, b0, count]: [Option<usize>; 4],
) -> Result<()> {
    if T::FLOAT && matches!(op, BinOp::And | BinOp::Or | BinOp::Xor | BinOp::Shift) {
        stop!(TypeMismatch => "{}: expected an integer element type, found: {}", who, T::NAME);
    }
    let starts = [d0, a0, b0];
    if let (BinOp::Shift, false) = (op, matches!(b, SteelVal::ByteVector(_))) {
        // A count is any exact integer, whatever the element type
        let n = match b {
            SteelVal::IntV(n) => *n as i64,
            SteelVal::BigNum(n) if n.sign() == num_bigint::Sign::Minus => i64::MIN,
            SteelVal::BigNum(_) => i64::MAX,
            _ => stop!(TypeMismatch => "{}: expected an exact integer shift count, found: {}", who, b),
        };
        let a = Arg::<T>::new(who, a)?;
        return elementwise::<T, T, false>(who, dest, a, Arg::Value(T::default()), starts, count, no_check,
            |x: T, _| <T as Elem>::shift(x, n));
    }
    let (a, b) = (Arg::<T>::new(who, a)?, Arg::<T>::new(who, b)?);
    match op {
        BinOp::And => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, <T as Elem>::and),
        BinOp::Or => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, <T as Elem>::or),
        BinOp::Xor => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, <T as Elem>::xor),
        BinOp::Shift => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check,
            |x: T, n: T| <T as Elem>::shift(x, <T as Elem>::count(n))),
        BinOp::Add => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::add),
        BinOp::Sub => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::sub),
        BinOp::Mul => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::mul),
        BinOp::Min => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::min),
        BinOp::Max => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::max),
        BinOp::Div if T::FLOAT => elementwise::<T, T, true>(who, dest, a, b, starts, count, no_check, T::div),
        BinOp::Div => {
            // Checked before anything is written. A divisor in the
            // destination's own bytes can still become 0 part way, which
            // `zero` catches.
            let mut zero = false;
            let check = |divisor: &Arg<'_, T>, elements: Option<&[u8]>| {
                let found = match (divisor, elements) {
                    (Arg::Value(v), _) => v.is_zero(),
                    (_, Some(bytes)) => any_zero::<T>(bytes),
                    (_, None) => false,
                };
                if found {
                    stop!(Generic => "{}: division by zero", who);
                }
                Ok(())
            };
            elementwise::<T, T, true>(who, dest, a, b, starts, count, check, |x: T, y: T| {
                zero |= y.is_zero();
                x.div(y)
            })?;
            if zero {
                stop!(Generic => "{}: division by zero", who);
            }
            Ok(())
        }
    }
}

fn no_check<U>(_: &Arg<'_, U>, _: Option<&[u8]>) -> Result<()> {
    Ok(())
}

fn any_zero<T: Elem>(bytes: &[u8]) -> bool {
    (0..bytes.len() / T::WIDTH).fold(false, |found, i| found | element::<T>(bytes, i).is_zero())
}

/// `dest[i] = a[i] op b[i]`, for `op` one of `'add 'sub 'mul 'div 'min
/// 'max`, or for integers `'and 'or 'xor 'shift` (`b` a count of bits,
/// negative to shift right). `a` and `b` are bytevectors or numbers. The public names are
/// `bytevector-add!` and the rest, in `steel/typed-arrays`.
///
/// (#%bytevector-binop! op type dest a b [dest-start a-start b-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-binop!", args(Symbol, Symbol, ByteVector, Any, Any, rest = Int))]
pub fn bytevector_binop(
    op: &SteelVal,
    ty: &SteelVal,
    dest: &SteelByteVector,
    a: &SteelVal,
    b: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let (op, who) = match op {
        SteelVal::SymbolV(s) => match s.as_str() {
            "add" => (BinOp::Add, "bytevector-add!"),
            "sub" => (BinOp::Sub, "bytevector-sub!"),
            "mul" => (BinOp::Mul, "bytevector-mul!"),
            "div" => (BinOp::Div, "bytevector-div!"),
            "min" => (BinOp::Min, "bytevector-min!"),
            "max" => (BinOp::Max, "bytevector-max!"),
            "and" => (BinOp::And, "bytevector-and!"),
            "or" => (BinOp::Or, "bytevector-or!"),
            "xor" => (BinOp::Xor, "bytevector-xor!"),
            "shift" => (BinOp::Shift, "bytevector-shift!"),
            _ => stop!(TypeMismatch => "#%bytevector-binop!: unknown operation: {}", op),
        },
        _ => stop!(TypeMismatch => "#%bytevector-binop!: expected an operation symbol, found: {}", op),
    };
    let ty = element_type(who, ty)?;
    let indexes = indexes(who, &mut rest)?;
    with_type!(ty, T => binop::<T>(who, op, dest, a, b, indexes))?;
    Ok(SteelVal::Void)
}

/// `dest[i] = a[i] * x + y[i]`, with `x` a number and `a` and `y`
/// bytevectors or numbers. Public as `bytevector-scale-add!`.
///
/// (#%bytevector-scale-add! type dest a x y [dest-start a-start y-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-scale-add!", args(Symbol, ByteVector, Any, Any, Any, rest = Int))]
pub fn bytevector_scale_add(
    ty: &SteelVal,
    dest: &SteelByteVector,
    a: &SteelVal,
    x: &SteelVal,
    y: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-scale-add!";
    let ty = element_type(WHO, ty)?;
    let [d0, a0, y0, count] = indexes(WHO, &mut rest)?;
    with_type!(ty, T => {
        let x: T = scalar(WHO, x)?;
        let (a, y) = (Arg::<T>::new(WHO, a)?, Arg::<T>::new(WHO, y)?);
        elementwise::<T, T, true>(WHO, dest, a, y, [d0, a0, y0], count, no_check,
            |a: T, y: T| a.mul(x).add(y))?;
    });
    Ok(SteelVal::Void)
}

/// Copies elements from one type to another: `dest[i] = src[i]` converted.
/// Floats to integers truncate toward zero and saturate (NaN gives 0),
/// integers saturate at the destination's range, and numbers round to the
/// nearest float. Public as `bytevector-convert!`.
///
/// (#%bytevector-convert! dest-type dest src-type src [dest-start src-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-convert!", args(Symbol, ByteVector, Symbol, Any, rest = Int))]
pub fn bytevector_convert(
    dest_ty: &SteelVal,
    dest: &SteelByteVector,
    src_ty: &SteelVal,
    src: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-convert!";
    let dest_ty = element_type(WHO, dest_ty)?;
    let src_ty = element_type(WHO, src_ty)?;
    let [d0, s0, count] = indexes(WHO, &mut rest)?;
    with_type!(dest_ty, D => with_type!(src_ty, S => {
        let src = Arg::<S>::new(WHO, src)?;
        elementwise::<D, S, false>(WHO, dest, src, Arg::Value(S::default()), [d0, s0, None], count,
            no_check, |x: S, _| cast::<S, D>(x))?;
    }));
    Ok(SteelVal::Void)
}

/// `dest[i] = op(a[i])`, for `op` one of `'abs 'negate`, for integers
/// `'not`, and for floats `'sqrt 'floor 'ceiling 'round 'truncate`. `a` is
/// a bytevector or a number. Integers wrap: the `abs` of the least `'s8`
/// is itself. The public names are `bytevector-abs!` and the rest, in
/// `steel/typed-arrays`.
///
/// (#%bytevector-map! op type dest a [dest-start a-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-map!", args(Symbol, Symbol, ByteVector, Any, rest = Int))]
pub fn bytevector_map(
    op: &SteelVal,
    ty: &SteelVal,
    dest: &SteelByteVector,
    a: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    // (name, public name, for integers, for floats)
    const OPS: [(&str, &str, bool, bool); 8] = [
        ("abs", "bytevector-abs!", true, true),
        ("negate", "bytevector-negate!", true, true),
        ("not", "bytevector-not!", true, false),
        ("sqrt", "bytevector-sqrt!", false, true),
        ("floor", "bytevector-floor!", false, true),
        ("ceiling", "bytevector-ceiling!", false, true),
        ("round", "bytevector-round!", false, true),
        ("truncate", "bytevector-truncate!", false, true),
    ];
    let found = match op {
        SteelVal::SymbolV(s) => OPS.iter().position(|(name, ..)| *name == s.as_str()),
        _ => None,
    };
    let Some(which) = found else {
        stop!(TypeMismatch => "#%bytevector-map!: unknown operation: {}", op);
    };
    let (_, who, ints, floats) = OPS[which];
    let ty = element_type(who, ty)?;
    let [d0, a0, count] = indexes(who, &mut rest)?;
    with_type!(ty, T => {
        if T::FLOAT && !floats {
            stop!(TypeMismatch => "{}: expected an integer element type, found: {}", who, T::NAME);
        }
        if !T::FLOAT && !ints {
            stop!(TypeMismatch => "{}: expected a float element type, found: {}", who, T::NAME);
        }
        let a = Arg::<T>::new(who, a)?;
        let b = Arg::Value(T::default());
        let starts = [d0, a0, None];
        macro_rules! apply {
            ($f:expr) => {
                elementwise::<T, T, false>(who, dest, a, b, starts, count, no_check, |x: T, _| $f(x))?
            };
        }
        match which {
            0 => apply!(<T as Elem>::abs),
            1 => apply!(<T as Elem>::negate),
            2 => apply!(<T as Elem>::not),
            3 => apply!(<T as Elem>::sqrt),
            4 => apply!(<T as Elem>::floor),
            5 => apply!(<T as Elem>::ceiling),
            6 => apply!(<T as Elem>::round),
            _ => apply!(<T as Elem>::truncate),
        }
    });
    Ok(SteelVal::Void)
}

/// `dest[i]` is `a[i]` kept between `low` and `high`, two numbers. For
/// floats a NaN becomes `low`. Public as `bytevector-clamp!`.
///
/// (#%bytevector-clamp! type dest a low high [dest-start a-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-clamp!", args(Symbol, ByteVector, Any, Any, Any, rest = Int))]
pub fn bytevector_clamp(
    ty: &SteelVal,
    dest: &SteelByteVector,
    a: &SteelVal,
    low: &SteelVal,
    high: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-clamp!";
    let ty = element_type(WHO, ty)?;
    let [d0, a0, count] = indexes(WHO, &mut rest)?;
    with_type!(ty, T => {
        let (low, high): (T, T) = (scalar(WHO, low)?, scalar(WHO, high)?);
        // Also false for a NaN bound
        if !(low.to_f64() <= high.to_f64() && (T::FLOAT || low.to_i128() <= high.to_i128())) {
            stop!(Generic => "{}: the low bound is above the high one: {:?} {:?}", WHO, low.to_value(), high.to_value());
        }
        let a = Arg::<T>::new(WHO, a)?;
        elementwise::<T, T, false>(WHO, dest, a, Arg::Value(T::default()), [d0, a0, None], count,
            no_check, |x: T, _| <T as Elem>::min(<T as Elem>::max(x, low), high))?;
    });
    Ok(SteelVal::Void)
}

/// How many of elements `start` to `end` equal `value`. For floats `=` is
/// used: a NaN equals nothing, and -0.0 equals 0.0. Public as
/// `bytevector-count`.
///
/// (#%bytevector-count type bv value [start end]) -> int?
#[steel_derive::function(name = "#%bytevector-count", args(Symbol, ByteVector, Any, rest = Int))]
pub fn bytevector_count(
    ty: &SteelVal,
    bytes: &SteelByteVector,
    value: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-count";
    let ty = element_type(WHO, ty)?;
    let [start, end] = indexes(WHO, &mut rest)?;
    let total = with_type!(ty, T => {
        let value: T = scalar(WHO, value)?;
        let guard = bytes.vec.read();
        let (start, end) = range(WHO, T::NAME, guard.len() / T::WIDTH, start, end)?;
        count_equal(&guard[start * T::WIDTH..end * T::WIDTH], value)
    });
    Ok(SteelVal::IntV(total as isize))
}

// Counted in u32 lanes, a block at a time so they can't overflow
fn count_equal<T: Elem>(bytes: &[u8], value: T) -> usize {
    const BLOCK: usize = 1 << 20;
    let n = bytes.len() / T::WIDTH;
    let mut total = 0;
    let mut at = 0;
    while at < n {
        let end = n.min(at + BLOCK);
        let block = &bytes[at * T::WIDTH..end * T::WIDTH];
        total += (0..end - at).fold(0u32, |c, i| c + (element::<T>(block, i) == value) as u32) as usize;
        at = end;
    }
    total
}

/// `dest[i] = src[indexes[i]]`: elements of `src` looked up by the elements
/// of `indexes`, an array of `index-type`, an integer type. Every index
/// is checked before anything is written. `src` is read from its first
/// element. Public as `bytevector-take!`.
///
/// (#%bytevector-take! type dest src index-type indexes [dest-start indexes-start count]) -> void?
#[steel_derive::function(name = "#%bytevector-take!", args(Symbol, ByteVector, ByteVector, Symbol, ByteVector, rest = Int))]
pub fn bytevector_take(
    ty: &SteelVal,
    dest: &SteelByteVector,
    src: &SteelByteVector,
    index_ty: &SteelVal,
    indexes_bv: &SteelByteVector,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-take!";
    let ty = element_type(WHO, ty)?;
    let index_ty = element_type(WHO, index_ty)?;
    let [d0, i0, count] = indexes(WHO, &mut rest)?;
    let (d0, i0) = (d0.unwrap_or(0), i0.unwrap_or(0));
    with_type!(ty, T => with_type!(index_ty, I => {
        if I::FLOAT {
            stop!(TypeMismatch => "{}: expected an integer index type, found: {}", WHO, I::NAME);
        }
        dest.with_bytes_mut_and([src, indexes_bv], |bytes, [s, x]| {
            let length = bytes.len();
            fn read(place: ByteSource<'_>) -> Option<&[u8]> {
                match place {
                    ByteSource::Dest => None,
                    ByteSource::Bytes(b) => Some(b),
                }
            }
            let (src_bytes, index_bytes) = (read(s), read(x));
            let index_len = index_bytes.map_or(length, <[u8]>::len) / I::WIDTH;
            let count = span(WHO, count, &[
                (d0, Some(length / T::WIDTH), T::NAME),
                (i0, Some(index_len), I::NAME),
            ])?;
            let elements = src_bytes.map_or(length, <[u8]>::len) / T::WIDTH;
            let bad = |k: i128| stop!(Generic => "{}: index {} is outside a bytevector of {} {} elements", WHO, k, elements, T::NAME);
            // Every index checked first, so a bad one writes nothing
            let all = index_bytes.unwrap_or(&*bytes);
            let all = &all[i0 * I::WIDTH..(i0 + count) * I::WIDTH];
            let (lowest, highest) = (0..count).fold((i128::MAX, i128::MIN), |(lo, hi), i| {
                let k = element::<I>(all, i).to_i128();
                (lo.min(k), hi.max(k))
            });
            if count > 0 && lowest < 0 {
                return bad(lowest);
            }
            if count > 0 && highest >= elements as i128 {
                return bad(highest);
            }

            let base = bytes.as_mut_ptr();
            let src_ptr = src_bytes.map_or(base as *const u8, <[u8]>::as_ptr);
            let index_ptr = index_bytes.map_or(base as *const u8, <[u8]>::as_ptr);
            // Safety: the ranges and indexes are checked
            unsafe fn gather<T: Elem, I: Elem>(dest: *mut u8, src: *const u8, indexes: *const u8, count: usize) {
                for i in 0..count {
                    unsafe {
                        let k = core::ptr::read_unaligned(indexes.add(i * I::WIDTH) as *const I).to_i64() as usize;
                        let value = core::ptr::read_unaligned(src.add(k * T::WIDTH) as *const T);
                        core::ptr::write_unaligned(dest.add(i * T::WIDTH) as *mut T, value);
                    }
                }
            }
            if index_bytes.is_some() {
                unsafe { gather::<T, I>(base.add(d0 * T::WIDTH), src_ptr, index_ptr.add(i0 * I::WIDTH), count) };
                return Ok(());
            }
            for i in 0..count {
                // Safety: as `gather`, with each index checked again here,
                // since writing into the indexes' own bytes can change one
                // that is still to come
                unsafe {
                    let k = core::ptr::read_unaligned(index_ptr.add((i0 + i) * I::WIDTH) as *const I).to_i128();
                    if k < 0 || k >= elements as i128 {
                        return bad(k);
                    }
                    let value = core::ptr::read_unaligned(src_ptr.add(k as usize * T::WIDTH) as *const T);
                    core::ptr::write_unaligned(base.add((d0 + i) * T::WIDTH) as *mut T, value);
                }
            }
            Ok(())
        })?;
    }));
    Ok(SteelVal::Void)
}

// The reductions keep running results in lanes, each over every L-th
// element, so that the lanes are independent and the loop vectorises.
// Float sums are added in that order, not one by one.

fn sum_floats<T: Elem>(bytes: &[u8]) -> f64 {
    let n = bytes.len() / T::WIDTH;
    let rows = n / LANES;
    let mut acc = [0.0f64; LANES];
    for row in 0..rows {
        for (l, lane) in acc.iter_mut().enumerate() {
            *lane += element::<T>(bytes, row * LANES + l).to_f64();
        }
    }
    let tail: f64 = (rows * LANES..n).map(|i| element::<T>(bytes, i).to_f64()).sum();
    lanes_total(acc) + tail
}

fn lanes_total(acc: [f64; LANES]) -> f64 {
    ((acc[0] + acc[4]) + (acc[1] + acc[5])) + ((acc[2] + acc[6]) + (acc[3] + acc[7]))
}

// A lane of an integer sum
trait Lane: Copy + Default {
    fn of<T: Elem>(x: T) -> Self;
    fn plus(self, other: Self) -> Self;
    fn times(self, other: Self) -> Self;
    fn wide(self) -> i128;
}

macro_rules! lane {
    ($($t:ty),*) => {$(
        impl Lane for $t {
            #[inline(always)]
            fn of<T: Elem>(x: T) -> Self { x.to_i64() as $t }
            // Never wraps: the lanes are emptied before they could
            #[inline(always)]
            fn plus(self, other: Self) -> Self { self.wrapping_add(other) }
            #[inline(always)]
            fn times(self, other: Self) -> Self { self.wrapping_mul(other) }
            #[inline(always)]
            fn wide(self) -> i128 { self as i128 }
        }
    )*};
}

lane!(i32, i64);

// The sum of a's elements, or if `DOT` of a[i] * b[i], in L lanes of type A,
// which are added into the total every `flush` rows so that none overflows
fn int_lanes<T: Elem, A: Lane, const L: usize, const DOT: bool>(a: &[u8], b: &[u8], flush: usize) -> i128 {
    let n = a.len() / T::WIDTH;
    let rows = n / L;
    let mut total = 0i128;
    let mut row = 0;
    while row < rows {
        let end = (row + flush).min(rows);
        let mut acc = [A::default(); L];
        for r in row..end {
            for (l, lane) in acc.iter_mut().enumerate() {
                let i = r * L + l;
                let x = A::of(element::<T>(a, i));
                *lane = lane.plus(if DOT { x.times(A::of(element::<T>(b, i))) } else { x });
            }
        }
        total += acc.iter().map(|x| x.wide()).sum::<i128>();
        row = end;
    }
    for i in rows * L..n {
        let x = element::<T>(a, i).to_i128();
        total += if DOT { x * element::<T>(b, i).to_i128() } else { x };
    }
    total
}

fn sum_ints<T: Elem>(bytes: &[u8]) -> i128 {
    // Each lane takes at most 2^8, 2^16 or 2^32 a row
    match T::WIDTH {
        1 => int_lanes::<T, i32, 32, false>(bytes, bytes, 1 << 20),
        2 => int_lanes::<T, i32, 32, false>(bytes, bytes, 1 << 15),
        4 => int_lanes::<T, i64, 8, false>(bytes, bytes, 1 << 28),
        _ => (0..bytes.len() / 8).map(|i| element::<T>(bytes, i).to_i128()).sum(),
    }
}

fn extreme<T: Elem>(bytes: &[u8], pick: impl Fn(T, T) -> T) -> T {
    const L: usize = 16;
    let n = bytes.len() / T::WIDTH;
    let rows = n / L;
    let mut acc = [element::<T>(bytes, 0); L];
    for row in 0..rows {
        for (l, lane) in acc.iter_mut().enumerate() {
            *lane = pick(*lane, element::<T>(bytes, row * L + l));
        }
    }
    let mut result = acc.into_iter().reduce(&pick).unwrap();
    for i in rows * L..n {
        result = pick(result, element::<T>(bytes, i));
    }
    result
}

/// The sum, least or greatest of elements `start` to `end`, for `op` one of
/// `'sum 'min 'max`. Integer sums are exact. Float sums are added in eight
/// interleaved runs, not one by one, and an f32 sum is added as f64. Public
/// as `bytevector-sum`, `bytevector-min` and `bytevector-max`.
///
/// (#%bytevector-reduce op type bv [start end]) -> number?
#[steel_derive::function(name = "#%bytevector-reduce", args(Symbol, Symbol, ByteVector, rest = Int))]
pub fn bytevector_reduce(
    op: &SteelVal,
    ty: &SteelVal,
    bytes: &SteelByteVector,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let (op, who) = match op {
        SteelVal::SymbolV(s) => match s.as_str() {
            "sum" => (0, "bytevector-sum"),
            "min" => (1, "bytevector-min"),
            "max" => (2, "bytevector-max"),
            _ => stop!(TypeMismatch => "#%bytevector-reduce: unknown operation: {}", op),
        },
        _ => stop!(TypeMismatch => "#%bytevector-reduce: expected an operation symbol, found: {}", op),
    };
    let ty = element_type(who, ty)?;
    let [start, end] = indexes(who, &mut rest)?;
    with_type!(ty, T => {
        let guard = bytes.vec.read();
        let (start, end) = range(who, T::NAME, guard.len() / T::WIDTH, start, end)?;
        let bytes = &guard[start * T::WIDTH..end * T::WIDTH];
        if op == 0 {
            return Ok(if T::FLOAT {
                SteelVal::NumV(sum_floats::<T>(bytes))
            } else {
                int_value(sum_ints::<T>(bytes))
            });
        }
        if bytes.is_empty() {
            stop!(Generic => "{}: no elements in the range", who);
        }
        Ok(if op == 1 {
            extreme::<T>(bytes, <T as Elem>::min).to_value()
        } else {
            extreme::<T>(bytes, <T as Elem>::max).to_value()
        })
    })
}

fn dot_floats<T: Elem>(a: &[u8], b: &[u8]) -> f64 {
    let n = a.len() / T::WIDTH;
    let rows = n / LANES;
    let mut acc = [0.0f64; LANES];
    for row in 0..rows {
        for (l, lane) in acc.iter_mut().enumerate() {
            let i = row * LANES + l;
            *lane += element::<T>(a, i).to_f64() * element::<T>(b, i).to_f64();
        }
    }
    let tail: f64 = (rows * LANES..n)
        .map(|i| element::<T>(a, i).to_f64() * element::<T>(b, i).to_f64())
        .sum();
    lanes_total(acc) + tail
}

fn dot_ints<T: Elem>(a: &[u8], b: &[u8]) -> SteelVal {
    let n = a.len() / T::WIDTH;
    let pairs = || (0..n).map(|i| (element::<T>(a, i), element::<T>(b, i)));
    match T::WIDTH {
        // Products under 2^16 and 2^32
        1 => return int_value(int_lanes::<T, i32, 32, true>(a, b, 1 << 15)),
        2 => return int_value(int_lanes::<T, i64, 8, true>(a, b, 1 << 28)),
        // Products under 2^64, so an i128 sum
        4 => return int_value(pairs().map(|(x, y)| x.to_i128() * y.to_i128()).sum()),
        _ => {}
    }
    // 64-bit products can overflow an i128 sum, and then it is done again
    // with bignums
    let checked = pairs().try_fold(0i128, |total, (x, y)| {
        x.to_i128().checked_mul(y.to_i128()).and_then(|p| total.checked_add(p))
    });
    match checked {
        Some(total) => int_value(total),
        None => {
            let total: BigInt = pairs().map(|(x, y)| BigInt::from(x.to_i128()) * BigInt::from(y.to_i128())).sum();
            SteelVal::BigNum(Gc::new(total))
        }
    }
}

/// The sum of `a[i] * b[i]`. Integer results are exact; floats are added
/// as in `#%bytevector-reduce`. Public as `bytevector-dot`.
///
/// (#%bytevector-dot type a b [a-start b-start count]) -> number?
#[steel_derive::function(name = "#%bytevector-dot", args(Symbol, ByteVector, ByteVector, rest = Int))]
pub fn bytevector_dot(
    ty: &SteelVal,
    a: &SteelByteVector,
    b: &SteelByteVector,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "bytevector-dot";
    let ty = element_type(WHO, ty)?;
    let [a0, b0, count] = indexes(WHO, &mut rest)?;
    let (a0, b0) = (a0.unwrap_or(0), b0.unwrap_or(0));
    with_type!(ty, T => with_read(a, b, |a, b| {
        let count = span(WHO, count, &[
            (a0, Some(a.len() / T::WIDTH), T::NAME),
            (b0, Some(b.len() / T::WIDTH), T::NAME),
        ])?;
        let a = &a[a0 * T::WIDTH..][..count * T::WIDTH];
        let b = &b[b0 * T::WIDTH..][..count * T::WIDTH];
        Ok(if T::FLOAT { SteelVal::NumV(dot_floats::<T>(a, b)) } else { dot_ints::<T>(a, b) })
    }))
}
