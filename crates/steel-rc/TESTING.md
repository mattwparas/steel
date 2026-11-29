# Testing steel-rc

steel-rc is the reference counting under every Steel value: `BiasedRc` (biased
reference counting, PACT'18), `PackedRc` (a header and elements in one block,
same protocol), and `weak::Arc`/`Weak` (plain atomic counts, used for the
heap's cells). Jitted code reads and writes the counts directly, so their
layout is part of the contract too.

All commands run from the repository root.

## The protocol, and what the tests check

Each value has an owner thread. The owner changes its half of the count (the
biased half) without atomics; every other thread uses the shared half
atomically. The true count is biased + shared.

- A non-owner whose decrement takes the shared count below zero sets
  `queued` and hands its handle to the owner's queue. The queue holds the
  value without a reference.
- The owner merges a queued value when it drains its queue (a collection,
  `run_explicit_merge`, or thread exit): it adds the biased count into
  shared, sets `merged`, clears its id, and frees the value at zero.
- When the owner's biased count reaches zero on its own, it merges in place
  (sets `merged`, frees at zero), unless the value is queued, which it
  leaves to the queue.
- After `merged` the shared count is the whole count. Nothing frees or takes
  a value that isn't merged, except the owner on its fast path.
- An owner id of zero without `merged` is an owner in the middle of merging.
  A non-owner that would queue it then waits for the merge to show.
- A thread exiting drains its queue and frees its id with the free list
  locked, which a thread queueing a value also holds. A value queued for an
  exited owner (id on the free list) is merged by the thread that queued it.
  Values the exit merge leaves at zero go to `ORPHANS`, freed by the next
  merge on any thread, so destructors don't run during thread local teardown.
- A thread with no id (past 16382 live threads, or during thread local
  teardown) owns nothing: what it allocates starts out merged.
- Saturated counts (shared at its 30 bit limits) never move again, merges
  included, so a lost count can only leak.

## Unit and integration tests

```sh
cargo test -p steel-rc
```

| Where | What |
| --- | --- |
| `src/lib.rs` tests | count packing, saturation, cross thread drops and unwraps, id recycling, packed blocks, kept blocks, layout offsets |
| `src/weak.rs` tests | `Arc`/`Weak` basics |
| `tests/protocol.rs` | one test per protocol bug fixed: queued values freed early (owner, other thread, `try_unwrap`, packed), threads without ids, values queued during owner exit, panicking `with_explicit_merge` threads, lying `ExactSizeIterator`s |
| `tests/model.rs` | random multi thread sequences (below). Own binary: installs a quarantining global allocator |
| `tests/queued_for_an_unregistered_owner.rs` | racing creation of an owner's queue |

The steel-core tests exercise the same paths through real programs
(threads, the jit's inline counts): `cargo nextest run -p steel-core --lib
--features 'sync,rooted-instructions,imbl,jit2,biased,stacker'`, with
`STEEL_JIT_BACKGROUND=0`, `=1` and `STEEL_JIT=false`.

## The model test

`tests/model.rs` drives worker threads one operation at a time (clone, drop,
move to another thread, `try_unwrap`, `get_mut`, `strong_count`, merge, exit
and respawn so ids recycle), so a failing seed is a deterministic
interleaving of whole operations. It checks that the value is never dropped
while a handle is live, that `try_unwrap`/`get_mut` only succeed with one
handle, that `strong_count` never undercounts, and that it's dropped exactly
once. Freed blocks are zeroed and never reused, so a use after free shows up
as a second drop.

```sh
cargo test -p steel-rc --test model                       # 300 seeds
SEEDS=30000 THREADS=6 STEPS=200 cargo test --release -p steel-rc --test model
SEED_START=1234 SEEDS=1 cargo test -p steel-rc --test model -- --nocapture   # replay
```

It doesn't interleave inside an operation, so it checks the protocol's
logic, not its memory orderings. That's for Miri and ThreadSanitizer.

## Miri

Miri checks for undefined behaviour, including data races, and explores
some thread interleavings.

```sh
MIRIFLAGS="-Zmiri-disable-isolation" cargo +nightly miri test -p steel-rc
MIRIFLAGS="-Zmiri-disable-isolation -Zmiri-tree-borrows" cargo +nightly miri test -p steel-rc
```

- `-Zmiri-disable-isolation`: some tests wait with a deadline (`Instant`).
- Not `-Zmiri-strict-provenance`: dashmap's lock (parking_lot) turns
  integers into pointers.
- `-Zmiri-many-seeds=0..32` reruns each test with different scheduling and
  addresses. Worth it for `--test protocol` and `--test model`.
- Long loops are cut down under Miri (`iterations(native, miri)` in the unit
  tests, `cfg!(miri)` in the integration tests).
- Set `CARGO_TARGET_DIR` elsewhere to keep Miri's build from invalidating the
  normal one.

## ThreadSanitizer

Finds data races in the real, optimized code with real threads:

```sh
RUSTFLAGS=-Zsanitizer=thread cargo +nightly test -Zbuild-std \
  --target x86_64-unknown-linux-gnu -p steel-rc
```

Don't run it under `ulimit -v`, TSan reserves a lot of address space (cap
memory with a cgroup or `systemd-run --user -p MemoryMax=...` instead). TSan
doesn't see accesses from jitted code.

## loom and shuttle

Not set up. They would check orderings (loom) and longer protocol
interleavings (shuttle) exhaustively or randomly at the level of single
atomic operations, which the model test can't. It would take a shim module
swapping in their `AtomicU32`, `Mutex`, `thread_local!` and `thread::spawn`,
resettable statics (`FREE_TIDS`, `NEXT_TID`, `QUEUE`, `ORPHANS`), and
replacing dashmap with a `Mutex<HashMap>` under the shim. Scenarios worth
modelling: the owner's merge racing a non-owner's last decrement; a value
queued, then the owner's count reaching zero; a non-owner queueing while the
owner exits; `try_unwrap`/`get_mut` racing the owner's drop; a weak upgrade
racing the last strong drop.

## The jit contract

steel-core's jit reads and writes counts inline. If any of this changes,
update the jit (`jit2/cgen.rs`, `jit2/cgen/native.rs`):

| What | Where it's defined | Used by |
| --- | --- | --- |
| The `RcWord` is at offset 0 of every `RcBox`/`PackedHeader` | `biased_offset`, `shared_offset` | `biased_word_offset` in cgen.rs |
| Owner id in the low `TID_BITS` (14), count above it | `biased_tid_mask`, `biased_counter_shift`, `biased_counter_one`, `biased_counter_max` | `check_value_tl`, inline increment/decrement, `byte_vec_unshared` |
| Inline decrement to zero calls back into `fast_decrement_post_ref_count_dec`, a non-owner's into `raw_slow_decrement` | `BiasedRc`, `PackedRc` | `vm/jit/refcount.rs` |
| `weak::Arc` header: strong `u32` at 0, weak `u32` at `weak_offset` (4) | `weak.rs` | `inline_weak_decrement` |
| Thread ids: `VmCore::thread_id` is the raw `ThreadId`; an unowned value has id 0 and a thread never has id 0 | `ThreadId` | `check_value_tl` |

Pinned by the `rcword_layout` and `packed_rc_tests` unit tests.
