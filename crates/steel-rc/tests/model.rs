// Model-based random op sequences over one value and several worker threads.
// Ops run one at a time (the coordinator waits for each), so a failing seed is
// a deterministic, replayable interleaving.
use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::mpsc::{channel, Receiver, Sender};
#[allow(unused_imports)] use std::sync::Arc;
use steel_rc::{BiasedRc, QueueHandle};

// Freed blocks of the canary's size are zeroed and never reused, so a use
// after free reads a zero count deterministically and shows up as a second
// drop (or a drop of a zeroed canary).
struct Quarantine;
const MAGIC: u64 = 0x5eed_cafe_f00d_beef;
static BAD_DROPS: AtomicUsize = AtomicUsize::new(0);
unsafe impl std::alloc::GlobalAlloc for Quarantine {
    unsafe fn alloc(&self, l: std::alloc::Layout) -> *mut u8 { std::alloc::System.alloc(l) }
    unsafe fn dealloc(&self, p: *mut u8, l: std::alloc::Layout) {
        // Miri finds a use after free itself, and would report these as leaks
        if !cfg!(miri) && l.size() == std::mem::size_of::<steel_rc_box_probe::Box>() { std::ptr::write_bytes(p, 0, l.size()); return; }
        std::alloc::System.dealloc(p, l)
    }
}
#[global_allocator]
static GLOBAL: Quarantine = Quarantine;
mod steel_rc_box_probe { #[repr(C)] pub struct Box { _w: u64, _a: u64, _m: u64 } }
struct Canary(&'static AtomicUsize, u64);
impl Drop for Canary {
    fn drop(&mut self) {
        if self.1 != MAGIC { BAD_DROPS.fetch_add(1, Ordering::SeqCst); return; }
        self.1 = 0;
        self.0.fetch_add(1, Ordering::SeqCst);
    }
}
type H = BiasedRc<Canary>;

enum Cmd {
    New(u32, &'static AtomicUsize),
    Clone(u32, u32),
    Drop(u32),
    Take(u32, Sender<H>),
    Give(u32, H),
    TryUnwrap(u32, Sender<bool>),
    GetMut(u32, Sender<bool>),
    Count(u32, Sender<usize>),
    Merge,
    Exit,
}

fn worker(rx: Receiver<Cmd>, ack: Sender<()>) {
    let mut held: HashMap<u32, H> = HashMap::new();
    for cmd in rx {
        match cmd {
            Cmd::New(h, d) => { held.insert(h, BiasedRc::new(Canary(d, MAGIC))); }
            Cmd::Clone(from, to) => { let c = held[&from].clone(); held.insert(to, c); }
            Cmd::Drop(h) => { held.remove(&h); }
            Cmd::Take(h, back) => { back.send(held.remove(&h).unwrap()).unwrap(); }
            Cmd::Give(h, v) => { held.insert(h, v); }
            Cmd::TryUnwrap(h, back) => {
                let v = held.remove(&h).unwrap();
                match BiasedRc::try_unwrap(v) {
                    Ok(c) => { drop(c); back.send(true).unwrap(); }
                    Err(v) => { held.insert(h, v); back.send(false).unwrap(); }
                }
            }
            Cmd::GetMut(h, back) => { back.send(BiasedRc::get_mut(held.get_mut(&h).unwrap()).is_some()).unwrap(); }
            Cmd::Count(h, back) => { back.send(BiasedRc::strong_count(&held[&h])).unwrap(); }
            Cmd::Merge => { QueueHandle::run_explicit_merge(); }
            Cmd::Exit => { assert!(held.is_empty()); ack.send(()).unwrap(); return; }
        }
        ack.send(()).unwrap();
    }
}

struct W { tx: Sender<Cmd>, ack: Receiver<()>, join: std::thread::JoinHandle<()> }
fn spawn(explicit: bool) -> W {
    let (tx, rx) = channel();
    let (atx, ack) = channel();
    let join = if explicit {
        steel_rc::with_explicit_merge(move || worker(rx, atx))
    } else {
        std::thread::spawn(move || worker(rx, atx))
    };
    W { tx, ack, join }
}
impl W {
    fn send(&self, c: Cmd) { self.tx.send(c).unwrap(); self.ack.recv().unwrap(); }
}

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 { self.0 ^= self.0 << 13; self.0 ^= self.0 >> 7; self.0 ^= self.0 << 17; self.0 }
    fn below(&mut self, n: usize) -> usize { (self.next() % n as u64) as usize }
}

fn run(seed: u64, nthreads: usize, steps: usize, log: &mut Vec<String>) -> Result<(), String> {
    let mut rng = Rng(seed.wrapping_mul(0x9E3779B97F4A7C15) | 1);
    let drops: &'static AtomicUsize = Box::leak(Box::new(AtomicUsize::new(0)));
    let mut ws: Vec<W> = (0..nthreads).map(|_| spawn(true)).collect();
    // handle id -> worker index
    let mut where_: HashMap<u32, usize> = HashMap::new();
    let mut next_h = 1u32;
    ws[0].send(Cmd::New(0, drops));
    where_.insert(0, 0);
    let mut freed = false;
    for _ in 0..steps {
        if where_.is_empty() { break; }
        let hs: Vec<u32> = { let mut v: Vec<_> = where_.keys().copied().collect(); v.sort(); v };
        let h = hs[rng.below(hs.len())];
        let w = where_[&h];
        let op = rng.below(9);
        match op {
            0 | 1 => { log.push(format!("t{w}: clone h{h} -> h{next_h}")); ws[w].send(Cmd::Clone(h, next_h)); where_.insert(next_h, w); next_h += 1; }
            2 => { log.push(format!("t{w}: drop h{h}")); ws[w].send(Cmd::Drop(h)); where_.remove(&h); }
            3 | 4 => {
                let to = rng.below(nthreads);
                log.push(format!("move h{h} t{w} -> t{to}"));
                let (btx, brx) = channel();
                ws[w].send(Cmd::Take(h, btx));
                let v = brx.recv().unwrap();
                ws[to].send(Cmd::Give(h, v));
                where_.insert(h, to);
            }
            5 => {
                log.push(format!("t{w}: try_unwrap h{h}"));
                let (btx, brx) = channel();
                ws[w].send(Cmd::TryUnwrap(h, btx));
                if brx.recv().unwrap() {
                    if where_.len() != 1 { return Err(format!("try_unwrap succeeded with {} handles live", where_.len())); }
                    where_.remove(&h);
                    freed = true;
                }
            }
            6 => {
                log.push(format!("t{w}: get_mut h{h}"));
                let (btx, brx) = channel();
                ws[w].send(Cmd::GetMut(h, btx));
                if brx.recv().unwrap() && where_.len() != 1 { return Err(format!("get_mut Some with {} handles live", where_.len())); }
            }
            7 => {
                let (btx, brx) = channel();
                ws[w].send(Cmd::Count(h, btx));
                let c = brx.recv().unwrap();
                log.push(format!("t{w}: strong_count h{h} = {c}"));
                if c < where_.len() { return Err(format!("strong_count {c} < live {}", where_.len())); }
            }
            _ => {
                let t = rng.below(nthreads);
                log.push(format!("t{t}: merge"));
                ws[t].send(Cmd::Merge);
            }
        }
        if !where_.is_empty() && drops.load(Ordering::SeqCst) != 0 {
            return Err(format!("dropped while {} handles live", where_.len()));
        }
        // Occasionally retire an empty worker and start a new one (ids recycle).
        if rng.below(20) == 0 {
            let t = rng.below(nthreads);
            if !where_.values().any(|&x| x == t) {
                log.push(format!("t{t}: exit + respawn"));
                let old = std::mem::replace(&mut ws[t], spawn(rng.below(2) == 0));
                old.tx.send(Cmd::Exit).unwrap(); old.ack.recv().unwrap(); old.join.join().unwrap();
            }
        }
    }
    // Drop what's left, merge everywhere, shut down.
    let rest: Vec<_> = where_.drain().collect();
    for (h, w) in rest { log.push(format!("t{w}: drop h{h}")); ws[w].send(Cmd::Drop(h)); }
    for w in &ws { w.send(Cmd::Merge); }
    QueueHandle::run_explicit_merge();
    let _ = freed;
    let d = drops.load(Ordering::SeqCst);
    for w in ws { w.tx.send(Cmd::Exit).unwrap(); w.ack.recv().unwrap(); w.join.join().unwrap(); }
    let bad = BAD_DROPS.swap(0, Ordering::SeqCst);
    if bad != 0 { return Err(format!("{bad} drops of a freed canary")); }
    if d != 1 { return Err(format!("dropped {d} times after everything merged")); }
    // Every handle is gone, so nothing refers to the counter any more
    drop(unsafe { Box::from_raw(drops as *const AtomicUsize as *mut AtomicUsize) });
    Ok(())
}

#[test]
fn model_random_sequences() {
    let seeds: u64 = std::env::var("SEEDS").ok().and_then(|s| s.parse().ok()).unwrap_or(if cfg!(miri) { 4 } else { 300 });
    let start: u64 = std::env::var("SEED_START").ok().and_then(|s| s.parse().ok()).unwrap_or(0);
    let steps: usize = std::env::var("STEPS").ok().and_then(|s| s.parse().ok()).unwrap_or(40);
    let mut failures = 0;
    for seed in start..start + seeds {
        let mut log = Vec::new();
        if let Err(e) = run(seed, std::env::var("THREADS").ok().and_then(|s| s.parse().ok()).unwrap_or(3), steps, &mut log) {
            failures += 1;
            if failures <= 3 {
                eprintln!("seed {seed}: {e}\n  {}", log.join("\n  "));
            }
        }
    }
    assert_eq!(failures, 0, "{failures} failing seeds");
}
