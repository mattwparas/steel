// Paths the model test doesn't reach: panics, iterator details and growth

use std::panic::catch_unwind;
use steel_vec::Vec;

fn from(xs: &[i32]) -> Vec<i32> {
    xs.iter().copied().collect()
}

#[test]
fn reserve_exact_grows_exactly() {
    let mut v = Vec::<u64>::new();
    v.reserve_exact(5);
    assert_eq!(v.capacity(), 5);
    v.push(1);
    v.reserve_exact(10);
    assert_eq!(v.capacity(), 11);
    v.reserve_exact(3);
    assert_eq!(v.capacity(), 11);
    assert_eq!(v[0], 1);
}

#[test]
fn reserve_is_amortized() {
    let mut v = Vec::<u64>::new();
    v.reserve(5);
    assert_eq!(v.capacity(), 5);
    v.reserve(6);
    assert_eq!(v.capacity(), 10);
    v.reserve(30);
    assert_eq!(v.capacity(), 30);
}

#[test]
fn repeated_extend_and_append_reallocate_logarithmically() {
    let mut v = Vec::<u64>::new();
    let mut caps = std::collections::BTreeSet::new();
    for i in 0..1000 {
        v.extend([i]);
        caps.insert(v.capacity());
    }
    assert!(caps.len() <= 12, "{} reallocations", caps.len());

    let mut v = Vec::<u64>::new();
    let mut caps = std::collections::BTreeSet::new();
    for i in 0..1000 {
        let mut other: Vec<u64> = [i, i].into_iter().collect();
        v.append(&mut other);
        caps.insert(v.capacity());
    }
    assert_eq!(v.len(), 2000);
    assert!(caps.len() <= 13, "{} reallocations", caps.len());
}

#[test]
fn reserve_overflow_panics_and_leaves_the_vec_alone() {
    let mut v = from(&[1, 2]);
    assert!(catch_unwind(std::panic::AssertUnwindSafe(|| v.reserve_exact(usize::MAX))).is_err());
    assert!(catch_unwind(std::panic::AssertUnwindSafe(|| v.reserve(usize::MAX))).is_err());
    // Fits in usize but not in isize::MAX bytes
    assert!(catch_unwind(std::panic::AssertUnwindSafe(|| v.reserve_exact(usize::MAX / 8))).is_err());
    assert_eq!(&v[..], &[1, 2]);

    let mut z = Vec::<()>::new();
    z.push(());
    assert!(catch_unwind(std::panic::AssertUnwindSafe(|| z.reserve(usize::MAX))).is_err());
    assert_eq!(z.len(), 1);
}

#[test]
fn grow_capacity_doubles() {
    let mut v = Vec::<u8>::new();
    v.grow_capacity();
    assert_eq!(v.capacity(), 1);
    v.grow_capacity();
    v.grow_capacity();
    assert_eq!(v.capacity(), 4);
    assert!(catch_unwind(|| Vec::<()>::new().grow_capacity()).is_err());
}

#[test]
fn from_elem_and_bitwise() {
    let v = Vec::from_elem(String::from("x"), 3);
    assert_eq!(&v[..], &["x", "x", "x"]);
    assert!(Vec::from_elem(String::new(), 0).is_empty());
    let b = unsafe { Vec::from_elem_bitwise(7u32, 4) };
    assert_eq!(&b[..], &[7, 7, 7, 7]);
    assert_eq!(unsafe { Vec::from_elem_bitwise(7u32, 0) }.capacity(), 0);
}

#[test]
fn drain_partially_consumed() {
    let mut v = from(&[0, 1, 2, 3, 4, 5]);
    let mut d = v.drain(1..5);
    assert_eq!(d.size_hint(), (4, Some(4)));
    assert_eq!(d.next(), Some(1));
    assert_eq!(d.next_back(), Some(4));
    assert_eq!(d.as_slice(), &[2, 3]);
    assert_eq!(format!("{d:?}"), "Drain([2, 3])");
    drop(d);
    assert_eq!(&v[..], &[0, 5]);
}

#[test]
fn drain_bounds() {
    use std::ops::Bound::*;
    let mut v = from(&[0, 1, 2, 3, 4]);
    assert_eq!(v.drain(1..=2).collect::<std::vec::Vec<_>>(), [1, 2]);
    assert_eq!(&v[..], &[0, 3, 4]);
    assert_eq!(v.drain((Excluded(0), Unbounded)).collect::<std::vec::Vec<_>>(), [3, 4]);
    assert_eq!(v.drain(..=0).collect::<std::vec::Vec<_>>(), [0]);
    assert!(v.is_empty());

    let bad: [Box<dyn Fn(&mut Vec<i32>) + std::panic::RefUnwindSafe>; 4] = [
        Box::new(|v| drop(v.drain(4..))),
        Box::new(|v| drop(v.drain(..4))),
        Box::new(|v| drop(v.drain(..=3))),
        #[allow(clippy::reversed_empty_ranges)]
        Box::new(|v| drop(v.drain(2..1))),
    ];
    for f in bad {
        let r = catch_unwind(|| {
            let mut v = from(&[0, 1, 2]);
            f(&mut v)
        });
        assert!(r.is_err());
    }
}

#[test]
fn leaked_drain_keeps_the_head() {
    let mut v = from(&[0, 1, 2, 3]);
    std::mem::forget(v.drain(1..3));
    assert_eq!(&v[..], &[0]);
}

#[test]
fn zero_sized_partial_drain() {
    let mut v = Vec::<()>::new();
    for _ in 0..5 {
        v.push(());
    }
    let mut d = v.drain(1..4);
    assert_eq!(d.next(), Some(()));
    drop(d);
    assert_eq!(v.len(), 2);
    drop(v.drain(1..2));
    assert_eq!(v.len(), 1);
}

#[test]
fn into_iter_from_both_ends() {
    let mut it = from(&[1, 2, 3, 4]).into_iter();
    assert_eq!(it.len(), 4);
    assert_eq!(it.next_back(), Some(4));
    assert_eq!(it.next(), Some(1));
    assert_eq!(it.as_slice(), &[2, 3]);
    assert_eq!(format!("{it:?}"), "IntoIter([2, 3])");
    assert_eq!(it.size_hint(), (2, Some(2)));
    assert_eq!(it.collect::<std::vec::Vec<_>>(), [2, 3]);

    let mut z = Vec::<()>::new();
    z.push(());
    z.push(());
    let mut it = z.into_iter();
    assert_eq!(it.as_slice().len(), 2);
    assert_eq!(it.next_back(), Some(()));
    assert_eq!(it.len(), 1);
}

#[test]
fn insert_and_remove_out_of_bounds_panic() {
    assert!(catch_unwind(|| from(&[1]).insert(2, 0)).is_err());
    assert!(catch_unwind(|| from(&[1]).remove(1)).is_err());
    assert!(catch_unwind(|| Vec::<i32>::new().remove(0)).is_err());
}

#[test]
fn traits() {
    let v = from(&[1, 2]);
    assert_eq!(format!("{v:?}"), "[1, 2]");
    assert_eq!(v, from(&[1, 2]));
    assert_ne!(v, from(&[1]));
    assert!(Vec::<i32>::default().is_empty());
    const EMPTY: Vec<i32> = Vec::new();
    assert!(EMPTY.is_empty());

    fn send_sync<T: Send + Sync>() {}
    send_sync::<Vec<i32>>();
    send_sync::<steel_vec::IntoIter<i32>>();
}

// An iterator whose size_hint is wrong in both directions
struct Liar(u32, usize);
impl Iterator for Liar {
    type Item = u32;
    fn next(&mut self) -> Option<u32> {
        (self.0 > 0).then(|| {
            self.0 -= 1;
            self.0
        })
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.1, Some(self.1))
    }
}

#[test]
fn extend_with_a_lying_size_hint() {
    let mut v = Vec::new();
    v.extend(Liar(10, 2));
    assert_eq!(v.len(), 10);
    v.extend(Liar(1, 50));
    assert_eq!(v.len(), 11);
    assert_eq!(v[10], 0);
}
