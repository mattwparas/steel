# Testing steel-vec

`steel_vec::Vec` is a growable array whose fields the steel jit reads and
writes by offset. The tests cover three things: it behaves like
`std::vec::Vec`, it never drops anything twice or touches uninitialized
memory (including when an element's `Clone` or `Drop` panics), and its layout
matches what the jit assumes.

All commands run from the repository root.

## Unit and integration tests

```sh
cargo test -p steel-vec
```

| File | What it covers |
| --- | --- |
| `src/lib.rs` (unit) | `shrink_to_fit` |
| `tests/behaviour.rs` | basic operations, zero sized types, `split_off`, `drain`, `append` |
| `tests/coverage.rs` | growth (`reserve`, `reserve_exact`, `grow_capacity`), overflow panics, partly consumed `Drain`/`IntoIter`, range bounds, `Debug`/`Send` |
| `tests/panics.rs` | panicking `Drop`/`Clone`/iterators: nothing leaks or drops twice |
| `tests/layout.rs` | the jit layout contract (see below) |
| `tests/model.rs` | property tests against `std::vec::Vec` |
| `tests/allocation_accounting.rs` | every allocation is freed. Installs a counting global allocator, so it has to stay its own test binary |

## Property tests

`tests/model.rs` runs random sequences of operations on a `steel_vec::Vec`
and a `std::vec::Vec` side by side, with an element type that counts live
instances. After every operation it checks:

- the contents match
- `len <= capacity`, and the pointer isn't null
- capacity never shrinks except through `shrink_to_fit`, and operations that
  only remove elements leave the pointer and capacity unchanged
- `reserve` at least doubles when it grows, `reserve_exact` grows exactly
- the live count equals what both vectors hold, and is zero at the end

One operation mimics jitted code: bump the length with `set_len`, call
`reserve`/`reserve_exact` while the length is past the capacity, then write
the new slots through the raw pointer. A second test runs the same kind of
sequences on `Vec<()>`.

```sh
cargo test -p steel-vec --test model
PROPTEST_CASES=100000 cargo test --release -p steel-vec --test model   # soak run
```

Failures print a minimal failing sequence. Failure persistence is off, so
there's no `proptest-regressions/` directory. Add a failing case to
`tests/coverage.rs` as a plain test instead.

## Miri

Miri checks for undefined behaviour: use after free, out of bounds access,
uninitialized reads, and aliasing violations under Stacked or Tree Borrows.
It needs a nightly toolchain with the `miri` component
(`rustup +nightly component add miri`).

```sh
# Stacked Borrows (the default)
MIRIFLAGS="-Zmiri-strict-provenance -Zmiri-disable-isolation" \
  cargo +nightly miri test -p steel-vec

# Tree Borrows
MIRIFLAGS="-Zmiri-strict-provenance -Zmiri-disable-isolation -Zmiri-tree-borrows" \
  cargo +nightly miri test -p steel-vec
```

- `-Zmiri-strict-provenance` rejects integer-to-pointer casts, which this crate
  never needs.
- `-Zmiri-disable-isolation` lets proptest seed its RNG. Without it, run
  everything except `--test model`.
- Under Miri the property tests run 16 cases instead of 2000 (`cfg!(miri)`).
- Set `CARGO_TARGET_DIR` to somewhere else to keep Miri's build from
  invalidating the normal one.
- `-Zmiri-many-seeds=0..16` reruns each test with different allocation
  addresses. The crate has no threads, so this only varies allocator
  behaviour. It's cheap insurance, not a requirement.

Each borrow model takes about 5 minutes, nearly all of it the property tests.

## The jit layout contract

Jitted code addresses a `Vec` by field offset, so its layout and some
invariants are part of the API. The doc comment on `Vec` ("Layout") is the
reference:

- data pointer at `buf_offset()` (0), capacity at `capacity_offset()` (8),
  length at `len_offset()` (16), 24 bytes total
- the pointer is never null; a zero sized `T` has capacity `usize::MAX`
- `len <= capacity`, except while the jit has bumped the length and is about
  to call `reserve`/`reserve_exact`, which only read the length
- removing elements never shrinks or moves the buffer

These are pinned by `const` asserts at the top of `src/lib.rs` and by
`tests/layout.rs`. If you change `Vec` or `RawVec`, recheck the jit's uses in
steel-core:

- `jit2/cgen.rs`: value stack and frame stack loads/stores, multi-slot pushes
  that bump the length first (`push_to_many_vm_stack_let_var_new`,
  `truncate_stack_with_args`), and a hard-coded 16 byte stride for `SteelVal`
- `jit2/cgen/native.rs`: inlined vector and bytevector access
- `steel_vm/vm/jit/frames.rs`: the slow-path helpers (`stack_ensure_capacity`
  calls `reserve`)
- `values/closed.rs`: `read_shared`, which reads the length and pointer of a
  vector another thread may be writing, under a seqlock with volatile reads.
  That relies on writers calling `reserve_shared` before any push that would
  reallocate (a reallocating `push` frees the old buffer immediately). Note
  that plain stores racing volatile reads are still a data race under the Rust
  memory model. This belongs to steel-core and isn't tested here.

## Panic safety

When an element's `Clone` or `Drop` panics, every operation leaves the
vector valid and nothing is dropped twice. Like `std`, nothing leaks either:
`truncate`, `clear`, `IntoIter`'s drop and `Drain`'s drop drop the whole range
as one slice, which keeps going past a panicking element, and `Vec`'s drop
keeps popping while unwinding. `Vec` drops back to front, unlike `std` (the
slice drop measured slower in the interpreter, see its `Drop` impl).
`clone` and `from_elem` drop the clones made before the panic. `tests/panics.rs`
checks each case with an element type that counts drops.

## Concurrency

There's none in this crate (`Vec` is `Send`/`Sync` when `T` is), so loom and
shuttle don't apply. The cross-thread `read_shared` above should be covered in
steel-core.
