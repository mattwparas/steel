// The biased counting protocol across threads: values queued for their owner,
// owners that exit, threads without an id. Each test is a case that was once
// freed twice, freed while still queued, or never freed.

use std::panic::{catch_unwind, AssertUnwindSafe};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;
use steel_rc::{BiasedRc, PackedRc, QueueHandle};

#[derive(Debug)]
struct Tracked(Arc<AtomicUsize>);

impl Drop for Tracked {
    fn drop(&mut self) {
        self.0.fetch_add(1, Ordering::SeqCst);
    }
}

fn counter() -> Arc<AtomicUsize> {
    Arc::new(AtomicUsize::new(0))
}

// The owner thread clones `r` for another thread, which drops it: the shared
// count goes below zero and the value is queued on the owner. Then a reference
// cloned on another thread (shared count back to zero) comes home. Returns the
// owner's references, with the value still queued.
fn queued_with_a_reference_back<T: Send + Sync + 'static>(
    r1: BiasedRc<T>,
) -> (BiasedRc<T>, BiasedRc<T>, BiasedRc<T>) {
    let r2 = r1.clone();
    std::thread::spawn(move || drop(r2)).join().unwrap();
    let r4 = r1.clone();
    let (r4, r5) = std::thread::spawn(move || {
        let r5 = r4.clone();
        (r4, r5)
    })
    .join()
    .unwrap();
    (r1, r4, r5)
}

// The owner's biased count reaching zero used to merge with the shared count
// at zero and free the value, with the queue still pointing at it
#[test]
fn a_queued_value_is_not_freed_by_its_owner() {
    QueueHandle::register_thread();
    let drops = counter();
    let (r1, r4, r5) = queued_with_a_reference_back(BiasedRc::new(Tracked(drops.clone())));
    drop(r5);
    drop(r4);
    drop(r1);
    assert_eq!(drops.load(Ordering::SeqCst), 0, "freed while still queued");

    QueueHandle::run_explicit_merge();
    assert_eq!(drops.load(Ordering::SeqCst), 1);
}

// The same, with another thread still holding a reference when the owner lets
// go. That thread's drop used to free the value before the queue was drained.
#[test]
fn a_queued_value_is_not_freed_by_another_thread() {
    QueueHandle::register_thread();
    let drops = counter();
    let (r1, r4, r5) = queued_with_a_reference_back(BiasedRc::new(Tracked(drops.clone())));
    let r6 = std::thread::spawn({
        let r4 = r4.clone();
        move || r4.clone()
    })
    .join()
    .unwrap();
    drop(r5);
    drop(r4);
    drop(r1);
    std::thread::spawn(move || drop(r6)).join().unwrap();
    assert_eq!(drops.load(Ordering::SeqCst), 0, "freed while still queued");

    QueueHandle::run_explicit_merge();
    assert_eq!(drops.load(Ordering::SeqCst), 1);
}

#[test]
fn a_queued_value_is_not_taken_by_try_unwrap() {
    QueueHandle::register_thread();
    let drops = counter();
    let (r1, r4, r5) = queued_with_a_reference_back(BiasedRc::new(Tracked(drops.clone())));
    drop(r5);
    drop(r4);
    let r1 = BiasedRc::try_unwrap(r1).expect_err("still queued");
    drop(r1);

    QueueHandle::run_explicit_merge();
    assert_eq!(drops.load(Ordering::SeqCst), 1);
}

#[test]
fn a_queued_packed_value_is_not_freed_by_its_owner() {
    struct Elem(Arc<AtomicUsize>);
    impl Drop for Elem {
        fn drop(&mut self) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    QueueHandle::register_thread();
    let drops = counter();
    let p1: PackedRc<u32, Elem> = PackedRc::new(0, [Elem(drops.clone())].into_iter());
    let p2 = p1.clone();
    std::thread::spawn(move || drop(p2)).join().unwrap();
    let p4 = p1.clone();
    let (p4, p5) = std::thread::spawn(move || {
        let p5 = p4.clone();
        (p4, p5)
    })
    .join()
    .unwrap();
    drop(p5);
    drop(p4);
    drop(p1);
    assert_eq!(drops.load(Ordering::SeqCst), 0, "freed while still queued");

    QueueHandle::run_explicit_merge();
    assert_eq!(drops.load(Ordering::SeqCst), 1);
}

// A thread with no id (here, one in thread local teardown after its id went
// back) used to own what it made, and nothing ever freed it
#[test]
fn values_made_without_an_id_are_freed() {
    static DROPS: AtomicUsize = AtomicUsize::new(0);
    struct Counted;
    impl Drop for Counted {
        fn drop(&mut self) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }
    }
    struct Late;
    impl Drop for Late {
        fn drop(&mut self) {
            let v = BiasedRc::new(Counted);
            let w = v.clone();
            drop(v);
            drop(w);
        }
    }
    thread_local! { static LATE: Late = const { Late }; }

    for _ in 0..10 {
        std::thread::spawn(|| {
            // Registered first, so destroyed after the id is given back
            LATE.with(|_| ());
            let _ = steel_rc::ThreadId::current_thread();
        })
        .join()
        .unwrap();
    }
    assert_eq!(DROPS.load(Ordering::SeqCst), 10);
}

// A value dropped on another thread after its owner merged for the last time
// but before the owner exited used to wait on a queue nobody read
#[test]
fn values_queued_while_the_owner_exits_are_freed() {
    for _ in 0..if cfg!(miri) { 5 } else { 200 } {
        let drops = counter();
        let (send, recv) = std::sync::mpsc::channel();
        let (done, wait) = std::sync::mpsc::channel::<()>();
        let owner = steel_rc::with_explicit_merge({
            let drops = drops.clone();
            move || {
                let v = BiasedRc::new(Tracked(drops));
                send.send(v.clone()).unwrap();
                wait.recv().unwrap();
                drop(v);
            }
        });
        let theirs = recv.recv().unwrap();
        done.send(()).unwrap();
        // Races with the owner's exit
        drop(theirs);
        owner.join().unwrap();

        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while drops.load(Ordering::SeqCst) == 0 && std::time::Instant::now() < deadline {
            QueueHandle::run_explicit_merge();
            std::thread::yield_now();
        }
        assert_eq!(drops.load(Ordering::SeqCst), 1);
    }
}

// with_explicit_merge used to skip its final merge if the function panicked
#[test]
fn a_panicking_thread_still_merges() {
    let drops = counter();
    let (send, recv) = std::sync::mpsc::channel();
    let (done, wait) = std::sync::mpsc::channel::<()>();
    let owner = steel_rc::with_explicit_merge({
        let drops = drops.clone();
        move || {
            let v = BiasedRc::new(Tracked(drops));
            send.send(v.clone()).unwrap();
            drop(v);
            wait.recv().unwrap();
            panic!("on purpose");
        }
    });
    let theirs = recv.recv().unwrap();
    drop(theirs);
    done.send(()).unwrap();
    assert!(owner.join().is_err());
    QueueHandle::run_explicit_merge();
    assert_eq!(drops.load(Ordering::SeqCst), 1);
}

// `len` is a safe trait method, so it can't be trusted for the block's size
#[test]
fn packed_new_with_a_lying_iterator() {
    struct Liar {
        yields: usize,
        claims: usize,
    }
    impl Iterator for Liar {
        type Item = String;
        fn next(&mut self) -> Option<String> {
            (self.yields > 0).then(|| {
                self.yields -= 1;
                self.yields.to_string()
            })
        }
    }
    impl ExactSizeIterator for Liar {
        fn len(&self) -> usize {
            self.claims
        }
    }

    // More than it says: only what it said is taken
    let p: PackedRc<u64, String> = PackedRc::new(0, Liar { yields: 64, claims: 2 });
    assert_eq!(p.as_slice(), &["63", "62"]);

    // Fewer: a panic, with what was written dropped and the block freed
    let short = catch_unwind(AssertUnwindSafe(|| {
        PackedRc::<String, String>::new(String::from("header"), Liar { yields: 1, claims: 5 })
    }));
    assert!(short.is_err());
}

#[test]
fn owner_and_another_thread_at_once() {
    for _ in 0..if cfg!(miri) { 3 } else { 50 } {
        let drops = counter();
        let r = BiasedRc::new(Tracked(drops.clone()));
        let other = r.clone();
        let t = std::thread::spawn(move || {
            for _ in 0..100 {
                drop(other.clone());
            }
            drop(other);
        });
        for _ in 0..100 {
            drop(r.clone());
        }
        t.join().unwrap();
        drop(r);
        QueueHandle::run_explicit_merge();
        assert_eq!(drops.load(Ordering::SeqCst), 1);
    }
}
