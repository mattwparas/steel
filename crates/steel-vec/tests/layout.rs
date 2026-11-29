// The parts of Vec's layout and invariants the jit relies on, see "Layout" in
// the crate docs. The jit reads these fields by offset in steel-core
// (jit2/cgen.rs, jit2/cgen/native.rs, values/closed.rs, vm/jit/frames.rs).

use std::mem::size_of;
use steel_vec::Vec;

// Reads a usize field at `offset` the way jitted code does
fn field(v: &Vec<u64>, offset: usize) -> usize {
    unsafe { *((v as *const Vec<u64> as *const u8).add(offset) as *const usize) }
}

#[test]
fn offsets() {
    assert_eq!(Vec::<u64>::buf_offset(), 0);
    assert_eq!(Vec::<u64>::capacity_offset(), size_of::<usize>());
    assert_eq!(Vec::<u64>::len_offset(), 2 * size_of::<usize>());
    assert_eq!(size_of::<Vec<u64>>(), 3 * size_of::<usize>());

    // Same for any element type
    assert_eq!(Vec::<u8>::len_offset(), Vec::<[u64; 2]>::len_offset());
    assert_eq!(Vec::<()>::capacity_offset(), Vec::<u64>::capacity_offset());
}

#[test]
fn fields_are_where_the_offsets_say() {
    let mut v = Vec::<u64>::with_capacity(5);
    v.push(7);
    v.push(8);

    assert_eq!(field(&v, Vec::<u64>::capacity_offset()), 5);
    assert_eq!(field(&v, Vec::<u64>::len_offset()), 2);

    // Loaded as a pointer, not a usize, so it keeps its provenance
    let data = unsafe {
        *((&v as *const Vec<u64> as *const u8).add(Vec::<u64>::buf_offset()) as *const *const u64)
    };
    assert_eq!(data, v.as_ptr());
    assert_eq!(unsafe { *data.add(1) }, 8);
}

#[test]
fn pointer_is_never_null() {
    assert!(!Vec::<u64>::new().as_ptr().is_null());
    assert!(!Vec::<u64>::with_capacity(0).as_ptr().is_null());
    assert!(!Vec::<()>::new().as_ptr().is_null());

    let mut v = Vec::<u64>::with_capacity(4);
    v.push(1);
    v.pop();
    v.shrink_to_fit();
    assert!(!v.as_ptr().is_null());
}

#[test]
fn zero_sized_capacity_is_max() {
    assert_eq!(Vec::<()>::new().capacity(), usize::MAX);
    assert_eq!(Vec::<()>::with_capacity(3).capacity(), usize::MAX);
}

#[test]
fn removing_elements_never_shrinks_or_moves() {
    let mut v = Vec::<u64>::new();
    for i in 0..32 {
        v.push(i);
    }
    let cap = v.capacity();
    let ptr = v.as_ptr();

    v.pop();
    v.remove(3);
    v.truncate(20);
    drop(v.drain(2..5));
    let _ = v.split_off(10);
    v.clear();

    assert_eq!(v.capacity(), cap);
    assert_eq!(v.as_ptr(), ptr);
}

// The jit bumps the length first and asks for room after
#[test]
fn reserve_after_bumping_len_past_capacity() {
    for exact in [false, true] {
        let mut v = Vec::<u64>::new();
        for i in 0..1000u64 {
            let len = v.len();
            unsafe { v.set_len(len + 3) };
            if v.len() > v.capacity() {
                if exact {
                    v.reserve_exact(3);
                } else {
                    v.reserve(3);
                }
            }
            assert!(v.capacity() >= v.len());
            unsafe {
                let p = v.as_mut_ptr().add(len);
                p.write(i);
                p.add(1).write(i + 1);
                p.add(2).write(i + 2);
            }
        }
        assert_eq!(v.len(), 3000);
        assert_eq!(v[2997], 999);
        assert_eq!(v[2999], 1001);
    }
}
