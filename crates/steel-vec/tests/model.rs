// Random operation sequences run against both steel_vec::Vec and
// std::vec::Vec, checking contents, the layout invariants the jit relies on,
// and that every element is dropped exactly once. See TESTING.md.

use proptest::prelude::*;
use std::cell::Cell;
use std::rc::Rc;
use steel_vec::Vec as SVec;

// Counts live instances, so leaks and double drops show up
#[derive(Debug)]
struct T {
    v: u32,
    live: Rc<Cell<isize>>,
}

impl T {
    fn new(v: u32, live: &Rc<Cell<isize>>) -> T {
        live.set(live.get() + 1);
        T {
            v,
            live: live.clone(),
        }
    }
}

impl Clone for T {
    fn clone(&self) -> T {
        T::new(self.v, &self.live)
    }
}

impl Drop for T {
    fn drop(&mut self) {
        self.live.set(self.live.get() - 1);
    }
}

impl PartialEq for T {
    fn eq(&self, o: &T) -> bool {
        self.v == o.v
    }
}

#[derive(Debug, Clone)]
enum Op {
    Push(u32),
    Pop,
    Insert(usize, u32),
    Remove(usize),
    Truncate(usize),
    Clear,
    // start, length, how many to take, from the back
    Drain(usize, usize, usize, bool),
    SplitOff(usize),
    Append(Vec<u32>),
    Extend(Vec<u32>),
    Reserve(usize),
    ReserveExact(usize),
    ShrinkToFit,
    Clone,
    IntoIterPartial(usize),
    GrowCapacity,
    FromElem(u32, usize),
    // What jitted code does: bump the length, reserve if past capacity, then
    // write the new slots directly
    JitPush(Vec<u32>, bool),
}

fn op() -> impl Strategy<Value = Op> {
    let values = || prop::collection::vec(any::<u32>(), 0..8);
    prop_oneof![
        4 => any::<u32>().prop_map(Op::Push),
        2 => Just(Op::Pop),
        2 => (any::<usize>(), any::<u32>()).prop_map(|(i, v)| Op::Insert(i, v)),
        2 => any::<usize>().prop_map(Op::Remove),
        1 => any::<usize>().prop_map(Op::Truncate),
        1 => Just(Op::Clear),
        2 => (any::<usize>(), any::<usize>(), 0..8usize, any::<bool>())
            .prop_map(|(a, b, n, back)| Op::Drain(a, b, n, back)),
        1 => any::<usize>().prop_map(Op::SplitOff),
        1 => values().prop_map(Op::Append),
        1 => values().prop_map(Op::Extend),
        1 => (0..32usize).prop_map(Op::Reserve),
        1 => (0..32usize).prop_map(Op::ReserveExact),
        1 => Just(Op::ShrinkToFit),
        1 => Just(Op::Clone),
        1 => (0..8usize).prop_map(Op::IntoIterPartial),
        1 => Just(Op::GrowCapacity),
        1 => (any::<u32>(), 0..8usize).prop_map(|(v, n)| Op::FromElem(v, n)),
        2 => (prop::collection::vec(any::<u32>(), 1..5), any::<bool>())
            .prop_map(|(xs, exact)| Op::JitPush(xs, exact)),
    ]
}

fn config() -> ProptestConfig {
    ProptestConfig {
        cases: if cfg!(miri) { 16 } else { 2000 },
        failure_persistence: None,
        ..ProptestConfig::default()
    }
}

proptest! {
    #![proptest_config(config())]

    #[test]
    fn matches_std(ops in prop::collection::vec(op(), 0..64)) {
        let live = Rc::new(Cell::new(0isize));
        let mut s: SVec<T> = SVec::new();
        let mut m: Vec<T> = Vec::new();
        let t = |v| T::new(v, &live);

        for o in ops {
            let cap_before = s.capacity();
            let ptr_before = s.as_ptr();
            // Ops that remove elements must leave the buffer alone
            let mut removes_only = false;
            let mut may_shrink = false;

            match o {
                Op::Push(v) => {
                    s.push(t(v));
                    m.push(t(v));
                }
                Op::Pop => {
                    removes_only = true;
                    prop_assert_eq!(s.pop(), m.pop());
                }
                Op::Insert(i, v) => {
                    let i = i % (m.len() + 1);
                    s.insert(i, t(v));
                    m.insert(i, t(v));
                }
                Op::Remove(i) => {
                    removes_only = true;
                    if !m.is_empty() {
                        let i = i % m.len();
                        prop_assert_eq!(s.remove(i), m.remove(i));
                    }
                }
                Op::Truncate(n) => {
                    removes_only = true;
                    let n = n % (m.len() + 2);
                    s.truncate(n);
                    m.truncate(n);
                }
                Op::Clear => {
                    removes_only = true;
                    s.clear();
                    m.clear();
                }
                Op::Drain(a, b, n, back) => {
                    removes_only = true;
                    let a = a % (m.len() + 1);
                    let b = a + b % (m.len() - a + 1);
                    let mut ds = s.drain(a..b);
                    let mut dm = m.drain(a..b);
                    for _ in 0..n {
                        if back {
                            prop_assert_eq!(ds.next_back(), dm.next_back());
                        } else {
                            prop_assert_eq!(ds.next(), dm.next());
                        }
                    }
                    prop_assert_eq!(ds.size_hint(), dm.size_hint());
                    prop_assert_eq!(ds.as_slice(), dm.as_slice());
                }
                Op::SplitOff(at) => {
                    removes_only = true;
                    let at = at % (m.len() + 1);
                    let a = s.split_off(at);
                    let b = m.split_off(at);
                    prop_assert_eq!(&a[..], &b[..]);
                }
                Op::Append(xs) => {
                    let mut a: SVec<T> = xs.iter().map(|&v| t(v)).collect();
                    let mut b: Vec<T> = xs.iter().map(|&v| t(v)).collect();
                    s.append(&mut a);
                    m.append(&mut b);
                    prop_assert!(a.is_empty());
                }
                Op::Extend(xs) => {
                    s.extend(xs.iter().map(|&v| t(v)));
                    m.extend(xs.iter().map(|&v| t(v)));
                }
                Op::Reserve(n) => {
                    s.reserve(n);
                    prop_assert!(s.capacity() >= s.len() + n);
                    if s.capacity() != cap_before {
                        prop_assert!(s.capacity() >= 2 * cap_before);
                    }
                }
                Op::ReserveExact(n) => {
                    s.reserve_exact(n);
                    prop_assert_eq!(s.capacity(), cap_before.max(s.len() + n));
                }
                Op::ShrinkToFit => {
                    may_shrink = true;
                    s.shrink_to_fit();
                    m.shrink_to_fit();
                    prop_assert_eq!(s.capacity(), s.len());
                }
                Op::Clone => {
                    let c = s.clone();
                    prop_assert_eq!(&c[..], &m[..]);
                    prop_assert_eq!(c.capacity(), c.len());
                }
                Op::IntoIterPartial(n) => {
                    let mut it = s.clone().into_iter();
                    let mut mi = m.clone().into_iter();
                    for _ in 0..n {
                        prop_assert_eq!(it.next(), mi.next());
                        prop_assert_eq!(it.next_back(), mi.next_back());
                        prop_assert_eq!(it.size_hint(), mi.size_hint());
                        prop_assert_eq!(it.as_slice(), mi.as_slice());
                    }
                }
                Op::GrowCapacity => {
                    s.grow_capacity();
                    prop_assert_eq!(s.capacity(), (2 * cap_before).max(1));
                }
                Op::FromElem(v, n) => {
                    let a = SVec::from_elem(t(v), n);
                    let b = vec![t(v); n];
                    prop_assert_eq!(&a[..], &b[..]);
                }
                Op::JitPush(xs, exact) => {
                    let len = s.len();
                    unsafe { s.set_len(len + xs.len()) };
                    if s.len() > s.capacity() {
                        if exact {
                            s.reserve_exact(xs.len());
                        } else {
                            s.reserve(xs.len());
                        }
                    }
                    // Checked only after the writes, since failing with the new
                    // slots uninitialized would drop garbage
                    let room = s.capacity() >= s.len();
                    if room {
                        for (i, &v) in xs.iter().enumerate() {
                            unsafe { s.as_mut_ptr().add(len + i).write(t(v)) };
                            m.push(t(v));
                        }
                    } else {
                        unsafe { s.set_len(len) };
                    }
                    prop_assert!(room, "reserve left len past capacity");
                }
            }

            if !may_shrink {
                prop_assert!(s.capacity() >= cap_before, "capacity shrank");
            }
            if removes_only {
                prop_assert_eq!(s.capacity(), cap_before);
                prop_assert_eq!(s.as_ptr(), ptr_before);
            }
            prop_assert_eq!(&s[..], &m[..]);
            prop_assert!(s.len() <= s.capacity());
            prop_assert!(!s.as_ptr().is_null());
            prop_assert_eq!(live.get() as usize, 2 * m.len(), "live count");
        }

        drop(s);
        drop(m);
        prop_assert_eq!(live.get(), 0);
    }

    #[test]
    fn zero_sized_matches_std(ops in prop::collection::vec((0..7u8, any::<usize>(), 0..4usize), 0..64)) {
        let mut s: SVec<()> = SVec::new();
        let mut m: Vec<()> = Vec::new();
        for (k, x, n) in ops {
            match k {
                0 => {
                    s.push(());
                    m.push(());
                }
                1 => prop_assert_eq!(s.pop(), m.pop()),
                2 => {
                    let i = x % (m.len() + 1);
                    s.insert(i, ());
                    m.insert(i, ());
                }
                3 => {
                    let n = x % (m.len() + 2);
                    s.truncate(n);
                    m.truncate(n);
                }
                4 => {
                    // Partly consumed drains, which used to panic in Drain::drop
                    let a = x % (m.len() + 1);
                    let mut ds = s.drain(a..);
                    let mut dm = m.drain(a..);
                    for _ in 0..n {
                        prop_assert_eq!(ds.next(), dm.next());
                    }
                }
                5 => {
                    let mut it = s.clone().into_iter();
                    let mut mi = m.clone().into_iter();
                    for _ in 0..n {
                        prop_assert_eq!(it.next_back(), mi.next_back());
                    }
                    prop_assert_eq!(it.len(), mi.len());
                }
                _ => {
                    let at = x % (m.len() + 1);
                    prop_assert_eq!(s.split_off(at).len(), m.split_off(at).len());
                }
            }
            prop_assert_eq!(s.len(), m.len());
            prop_assert_eq!(s.capacity(), usize::MAX);
        }
    }
}
