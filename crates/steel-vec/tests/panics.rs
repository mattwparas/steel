// What happens when an element's Clone or Drop panics part way through an
// operation. Nothing may be dropped twice, and like std nothing should leak:
// every element is dropped exactly once even when one of their Drops panics.

use std::cell::Cell;
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::rc::Rc;
use steel_vec::Vec;

// Counts drops, and panics in Drop (after counting) when `panic_on_drop`
// matches its id, or in Clone when `panic_on_clone` matches the clone count
#[derive(Debug)]
struct Elem {
    id: u32,
    state: Rc<State>,
}

#[derive(Default, Debug)]
struct State {
    live: Cell<isize>,
    clones: Cell<u32>,
    panic_on_drop: Cell<Option<u32>>,
    panic_on_clone: Cell<Option<u32>>,
}

impl Elem {
    fn new(id: u32, state: &Rc<State>) -> Self {
        state.live.set(state.live.get() + 1);
        Elem {
            id,
            state: state.clone(),
        }
    }
}

impl Clone for Elem {
    fn clone(&self) -> Self {
        let n = self.state.clones.get();
        self.state.clones.set(n + 1);
        if self.state.panic_on_clone.get() == Some(n) {
            panic!("clone {n}");
        }
        Elem::new(self.id, &self.state)
    }
}

impl Drop for Elem {
    fn drop(&mut self) {
        self.state.live.set(self.state.live.get() - 1);
        if self.state.panic_on_drop.get() == Some(self.id) {
            panic!("drop {}", self.id);
        }
    }
}

fn filled(n: u32, state: &Rc<State>) -> Vec<Elem> {
    let mut v = Vec::new();
    for i in 0..n {
        v.push(Elem::new(i, state));
    }
    v
}

// Runs `f` on a vector of 5 whose element `bad` panics on drop, and checks
// the panic got out and every element was dropped exactly once
fn drops_all_despite_panic(bad: u32, f: impl FnOnce(Vec<Elem>)) {
    let state = Rc::new(State::default());
    let v = filled(5, &state);
    state.panic_on_drop.set(Some(bad));
    let result = catch_unwind(AssertUnwindSafe(|| f(v)));
    assert!(result.is_err(), "the drop panic should propagate");
    assert_eq!(state.live.get(), 0, "leaked or double dropped");
}

#[test]
fn vec_drop() {
    for bad in 0..5 {
        drops_all_despite_panic(bad, drop);
    }
}

// Unlike std, which drops front to back. See Vec's Drop impl for why
#[test]
fn vec_drops_back_to_front() {
    let order = Rc::new(std::cell::RefCell::new(std::vec::Vec::new()));
    struct D(u32, Rc<std::cell::RefCell<std::vec::Vec<u32>>>);
    impl Drop for D {
        fn drop(&mut self) {
            self.1.borrow_mut().push(self.0);
        }
    }
    let mut v = Vec::new();
    for i in 0..4 {
        v.push(D(i, order.clone()));
    }
    drop(v);
    assert_eq!(*order.borrow(), [3, 2, 1, 0]);
}

#[test]
fn into_iter_drop() {
    for bad in 1..5 {
        drops_all_despite_panic(bad, |v| {
            let mut it = v.into_iter();
            drop(it.next());
            drop(it);
        });
    }
}

#[test]
fn truncate_and_clear() {
    for bad in 2..5 {
        drops_all_despite_panic(bad, |mut v| {
            let r = catch_unwind(AssertUnwindSafe(|| v.truncate(2)));
            // The rest of v is still intact and dropped normally afterwards
            assert_eq!(v.len(), 2);
            if let Err(e) = r {
                std::panic::resume_unwind(e);
            }
        });
    }
    for bad in 0..5 {
        drops_all_despite_panic(bad, |mut v| v.clear());
    }
}

#[test]
fn drain_drop() {
    for bad in 1..4 {
        let state = Rc::new(State::default());
        let mut v = filled(5, &state);
        state.panic_on_drop.set(Some(bad));
        let r = catch_unwind(AssertUnwindSafe(|| drop(v.drain(1..4))));
        assert!(r.is_err());
        // The tail is moved back even though dropping the drained part panicked
        assert_eq!(v.iter().map(|e| e.id).collect::<std::vec::Vec<_>>(), [0, 4]);
        drop(v);
        assert_eq!(state.live.get(), 0);
    }
}

#[test]
fn from_elem_clone_panic() {
    for bad in 0..4 {
        let state = Rc::new(State::default());
        state.panic_on_clone.set(Some(bad));
        let elem = Elem::new(0, &state);
        let r = catch_unwind(AssertUnwindSafe(|| Vec::from_elem(elem, 5)));
        assert!(r.is_err());
        assert_eq!(state.live.get(), 0, "clones before the panic leaked");
    }
}

#[test]
fn clone_panic() {
    for bad in 0..5 {
        let state = Rc::new(State::default());
        let v = filled(5, &state);
        state.panic_on_clone.set(Some(bad));
        assert!(catch_unwind(AssertUnwindSafe(|| v.clone())).is_err());
        assert_eq!(state.live.get(), 5);
        drop(v);
        assert_eq!(state.live.get(), 0);
    }
}

#[test]
fn extend_from_panicking_iterator() {
    let state = Rc::new(State::default());
    let mut v = filled(2, &state);
    let s = state.clone();
    let r = catch_unwind(AssertUnwindSafe(|| {
        v.extend((10..20).map(|i| {
            if i == 13 {
                panic!("iterator");
            }
            Elem::new(i, &s)
        }))
    }));
    assert!(r.is_err());
    assert_eq!(v.len(), 5);
    drop(v);
    assert_eq!(state.live.get(), 0);
}
