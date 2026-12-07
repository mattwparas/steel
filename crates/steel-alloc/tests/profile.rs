// One test, since profiling counts are process-wide
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

use steel_alloc::profile;
use steel_alloc::Dispatch;

#[global_allocator]
static ALLOC: Dispatch = Dispatch::system();

static SAMPLED: AtomicUsize = AtomicUsize::new(0);
static LIVE_SAMPLES: Mutex<Vec<usize>> = Mutex::new(Vec::new());

fn on_sample(address: usize, bytes: usize, _tag: u16) {
    SAMPLED.fetch_add(bytes, Ordering::Relaxed);
    LIVE_SAMPLES.lock().unwrap().push(address);
}

fn on_free(address: usize) {
    let mut live = LIVE_SAMPLES.lock().unwrap();
    if let Some(i) = live.iter().position(|a| *a == address) {
        live.swap_remove(i);
    }
}

#[test]
fn tags_count_and_sampling_reports() {
    let before = vec![0u8; 1000];
    profile::start(0);

    // Counted under the tag current when made, credited when freed
    let a = {
        let _tag = profile::enter(7);
        vec![1u8; 4000]
    };
    let counts = profile::counts(7);
    assert_eq!(counts.live, 4008);
    assert_eq!(counts.blocks, 1);
    assert_eq!(counts.allocated, 4008);

    // Blocks made before profiling started aren't counted
    drop(before);
    assert_eq!(profile::counts(7).live, 4008);

    // A realloc stays with its tag
    let mut a = a;
    a.reserve_exact(4000);
    assert_eq!(profile::counts(7).live, a.capacity() + 8);
    drop(a);
    let counts = profile::counts(7);
    assert_eq!((counts.live, counts.blocks), (0, 0));
    assert!(counts.peak >= 8008);

    // What tag 8 had at the total's peak, not after
    let b = {
        let _tag = profile::enter(8);
        vec![2u8; 1 << 20]
    };
    drop(b);
    let counts = profile::counts(8);
    assert_eq!(counts.live, 0);
    assert_eq!(counts.at_peak, (1 << 20) + 8);

    // Stopped: new blocks aren't counted, counted ones still credited
    let c = {
        let _tag = profile::enter(9);
        vec![3u8; 100]
    };
    profile::stop();
    let d = {
        let _tag = profile::enter(9);
        vec![4u8; 100]
    };
    drop(c);
    drop(d);
    assert_eq!(profile::counts(9).live, 0);
    assert_eq!(profile::counts(9).allocated, 108);

    // Sampling about every 64 KiB reports about the bytes made
    profile::set_hooks(Some(on_sample), Some(on_free));
    profile::start(64 << 10);
    let blocks: Vec<Vec<u8>> = (0..4000).map(|_| vec![5u8; 1000]).collect();
    let sampled = SAMPLED.load(Ordering::Relaxed);
    let live = profile::quiet(|| LIVE_SAMPLES.lock().unwrap().len());
    assert!(sampled > 0 && live > 0, "sampled {sampled} bytes, {live} live");
    // 4 MB at a 64 KiB mean is about 61 samples
    assert!((20..200).contains(&live), "{live} samples");
    drop(blocks);
    let left = profile::quiet(|| LIVE_SAMPLES.lock().unwrap().len());
    assert!(left < 5, "{left} sampled blocks still live after the free");
    profile::stop();
    profile::set_hooks(None, None);
}
