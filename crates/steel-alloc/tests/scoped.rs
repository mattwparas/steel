use std::alloc::Layout;
use std::sync::atomic::{AtomicUsize, Ordering};

use steel_alloc::{try_reserve, unscoped, Budget, Dispatch, CHUNK};

#[global_allocator]
static ALLOC: Dispatch = Dispatch::system();

// What a block of `size` bytes aligned to 8 or less is charged
fn charged(size: usize) -> usize {
    size + 8
}

fn budget() -> Budget {
    Budget::new(None).unwrap()
}

#[test]
fn only_allocations_in_the_scope_are_charged() {
    let budget = budget();
    let outside = vec![1u8; 100];
    assert_eq!(budget.live(), 0);
    let inside = budget.run(|| vec![2u8; 1000]);
    assert_eq!(budget.live(), charged(1000));
    let after = vec![3u8; 100];
    assert_eq!(budget.live(), charged(1000));
    drop((outside, after));
    assert_eq!(budget.live(), charged(1000));
    drop(inside);
    assert_eq!(budget.live(), 0);
}

#[test]
fn live_is_exact_on_the_thread_inside_the_scope() {
    let budget = budget();
    budget.run(|| {
        let a = vec![0u8; 10];
        assert_eq!(budget.live(), charged(10));
        let b = vec![0u8; 3 * CHUNK];
        assert_eq!(budget.live(), charged(10) + charged(3 * CHUNK));
        drop(b);
        assert_eq!(budget.live(), charged(10));
        drop(a);
        assert_eq!(budget.live(), 0);
    });
}

#[test]
fn frees_credit_the_owner_after_the_scope_and_from_other_threads() {
    let budget = budget();
    let (here, there) = budget.run(|| (vec![0u8; 64], vec![0u8; 64]));
    let watch = budget.watch();
    drop(budget);
    assert_eq!(watch.live(), 2 * charged(64));
    drop(here);
    assert_eq!(watch.live(), charged(64));
    std::thread::spawn(move || drop(there)).join().unwrap();
    assert!(watch.released());
    assert_eq!(watch.live(), 0);
}

#[test]
fn a_budget_is_released_once_its_last_block_is_freed() {
    let budget = budget();
    let watch = budget.watch();
    let block = budget.run(|| vec![0u8; 64]);
    drop(budget);
    assert!(!watch.released(), "released with a block alive");
    drop(block);
    assert!(watch.released(), "kept after its last block");
    // A free slot is used again; the old watch doesn't see the new budget
    let _others: Vec<Budget> = (0..4).map(|_| self::budget()).collect();
    assert!(watch.released());
    assert_eq!(watch.live(), 0);
}

#[test]
fn growing_a_block_charges_its_owner() {
    let a = budget();
    let b = budget();
    let mut v: Vec<u8> = a.run(|| Vec::with_capacity(4));
    b.run(|| v.extend(std::iter::repeat_n(7, 5000)));
    assert_eq!(b.live(), 0);
    assert_eq!(a.live(), charged(v.capacity()));
    v.extend(std::iter::repeat_n(7, 50_000));
    assert_eq!(a.live(), charged(v.capacity()));
    v.truncate(10);
    v.shrink_to_fit();
    assert_eq!(a.live(), charged(v.capacity()));
    // A block from outside any scope is charged to no one when it grows
    let mut w: Vec<u8> = Vec::with_capacity(4);
    b.run(|| w.extend(std::iter::repeat_n(1, 4096)));
    assert_eq!(b.live(), 0);
    drop(v);
    assert_eq!(a.live(), 0);
}

#[test]
fn alignment_up_to_a_page() {
    let budget = budget();
    let mut align = 1;
    while align <= 4096 {
        for scoped in [false, true] {
            let layout = Layout::from_size_align(align * 3 + 1, align).unwrap();
            let ptr = if scoped {
                budget.run(|| unsafe { std::alloc::alloc(layout) })
            } else {
                unsafe { std::alloc::alloc(layout) }
            };
            assert!(!ptr.is_null());
            assert_eq!(ptr as usize % align, 0, "align {align}");
            if scoped {
                assert_eq!(budget.live(), layout.size() + align.max(8));
            }
            unsafe {
                ptr.write_bytes(0xab, layout.size());
                let grown = Layout::from_size_align(layout.size() * 2, align).unwrap();
                let ptr = std::alloc::realloc(ptr, layout, grown.size());
                assert_eq!(ptr as usize % align, 0, "realloc align {align}");
                assert_eq!(*ptr.add(layout.size() - 1), 0xab);
                std::alloc::dealloc(ptr, grown);
            }
            assert_eq!(budget.live(), 0);
        }
        align *= 2;
    }
}

#[test]
fn zeroed_allocations_are_zero() {
    let budget = budget();
    for scoped in [false, true] {
        let layout = Layout::from_size_align(4096, 64).unwrap();
        let ptr = if scoped {
            budget.run(|| unsafe { std::alloc::alloc_zeroed(layout) })
        } else {
            unsafe { std::alloc::alloc_zeroed(layout) }
        };
        // Otherwise the optimiser drops the allocation, knowing it is zero
        let ptr = std::hint::black_box(ptr);
        unsafe {
            assert!(std::slice::from_raw_parts(ptr, 4096).iter().all(|&b| b == 0));
            std::alloc::dealloc(ptr, layout);
        }
    }
    assert_eq!(budget.peak(), 4096 + 64 + CHUNK);
}

static EXCEEDED: AtomicUsize = AtomicUsize::new(0);

fn count(context: usize) {
    unsafe { &*(context as *const AtomicUsize) }.fetch_add(1, Ordering::SeqCst);
}

#[test]
fn going_over_the_limit_calls_the_hook_and_allocations_still_succeed() {
    let budget = Budget::new(Some(1 << 20)).unwrap();
    budget.on_exceeded(Some(count), &EXCEEDED as *const AtomicUsize as usize);
    let small = budget.run(|| vec![0u8; 1000]);
    assert_eq!(EXCEEDED.load(Ordering::SeqCst), 0);
    assert!(!budget.is_over());
    let big = budget.run(|| vec![1u8; 2 << 20]);
    assert_eq!(big.len(), 2 << 20);
    assert!(EXCEEDED.load(Ordering::SeqCst) >= 1);
    assert!(budget.is_over());
    drop(big);
    assert!(!budget.is_over());
    drop(small);
}

static LOWERED: AtomicUsize = AtomicUsize::new(0);

#[test]
fn the_limit_can_change_at_any_time() {
    let budget = budget();
    budget.on_exceeded(Some(count), &LOWERED as *const AtomicUsize as usize);
    let block = budget.run(|| vec![0u8; 1 << 20]);
    assert_eq!(budget.limit(), None);
    budget.set_limit(Some(512 << 10));
    assert_eq!(budget.limit(), Some(512 << 10));
    assert!(budget.is_over());
    assert_eq!(LOWERED.load(Ordering::SeqCst), 1);
    budget.set_limit(None);
    assert!(!budget.is_over());
    drop(block);
}

#[test]
fn try_reserve_checks_the_current_budget() {
    assert!(try_reserve(usize::MAX).is_ok());
    let budget = Budget::new(Some(1 << 20)).unwrap();
    budget.run(|| {
        let _held = vec![0u8; 512 << 10];
        let err = try_reserve(1 << 20).unwrap_err();
        assert_eq!(err.limit, 1 << 20);
        assert_eq!(err.live, charged(512 << 10));
        assert!(try_reserve(1024).is_ok());
        assert!(unscoped(|| try_reserve(usize::MAX)).is_ok());
    });
}

#[test]
fn unscoped_and_nested_scopes() {
    let a = budget();
    let b = budget();
    let blocks = a.run(|| {
        let skipped = unscoped(|| {
            let inner = b.run(|| vec![0u8; 10]);
            (vec![0u8; 10], inner)
        });
        let after = vec![0u8; 20];
        (skipped, after)
    });
    assert_eq!(a.live(), charged(20));
    assert_eq!(b.live(), charged(10));
    // Back in the scope after an unwind out of `unscoped`
    let more = a.run(|| {
        let result = std::panic::catch_unwind(|| unscoped(|| panic!("out")));
        assert!(result.is_err());
        vec![0u8; 30]
    });
    assert!(a.live() >= charged(20) + charged(30));
    drop((blocks, more));
}

#[test]
fn nested_entries_of_one_budget() {
    let budget = budget();
    let (outer, inner) = budget.run(|| {
        let outer = vec![0u8; 8];
        let (inner, freed_inside) = budget.run(|| (vec![0u8; 8], vec![0u8; 8]));
        drop(freed_inside);
        (outer, inner)
    });
    assert_eq!(budget.live(), 2 * charged(8));
    drop((outer, inner));
    assert_eq!(budget.live(), 0);
}

#[test]
fn current_is_shared_with_another_thread() {
    let budget = budget();
    assert!(Budget::current().is_none());
    let current = budget.run(Budget::current).unwrap();
    assert_eq!(current.id(), budget.id());
    let v = std::thread::spawn(move || current.run(|| vec![0u8; 50]))
        .join()
        .unwrap();
    assert_eq!(budget.live(), charged(50));
    drop(v);
    assert_eq!(budget.live(), 0);
}

#[test]
fn many_threads_share_one_budget() {
    let budget = budget();
    let threads: Vec<_> = (0..8)
        .map(|t| {
            let budget = budget.clone();
            std::thread::spawn(move || {
                budget.run(|| {
                    let mut kept = Vec::new();
                    for i in 0..5000 {
                        let v = vec![t as u8; 1 + i % 300];
                        if i % 3 == 0 {
                            kept.push(v);
                        }
                    }
                    kept
                })
            })
        })
        .collect();
    let kept: Vec<Vec<Vec<u8>>> = threads.into_iter().map(|t| t.join().unwrap()).collect();
    // The outer vectors grew inside the scope too
    let expected: usize = kept
        .iter()
        .map(|vs| charged(vs.capacity() * 24) + vs.iter().map(|v| charged(v.len())).sum::<usize>())
        .sum();
    assert_eq!(budget.live(), expected);
    // Freed on this thread, outside the scope
    drop(kept);
    assert_eq!(budget.live(), 0);
}

#[test]
fn the_last_free_and_the_last_handle_race() {
    use std::sync::{Arc, Barrier};
    for round in 0..2000 {
        let budget = budget();
        let watch = budget.watch();
        let blocks = budget.run(|| (Box::new(round), vec![0u8; 24]));
        let other = budget.clone();
        let barrier = Arc::new(Barrier::new(2));
        let waiting = barrier.clone();
        let freeing = std::thread::spawn(move || {
            waiting.wait();
            // One freed inside the scope on this thread, one outside it
            other.run(|| drop(blocks.0));
            drop(other);
            drop(blocks.1);
        });
        barrier.wait();
        drop(budget);
        freeing.join().unwrap();
        assert!(watch.released(), "round {round}");
    }
}

#[test]
fn an_owned_scope_outlives_the_handle_it_came_from() {
    let budget = budget();
    let watch = budget.watch();
    let scope = budget.scope();
    drop(budget);
    let block = vec![0u8; 100];
    drop(scope);
    assert_eq!(watch.live(), charged(100));
    drop(block);
    assert!(watch.released());
}
