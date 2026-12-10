use crate::rvals::{ByteSource, SteelByteVector, SteelVal};
use crate::steel_vm::engine::Engine;
use crate::steel_vm::register_fn::RegisterFn;

fn host_engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_fn("host-sum-bytes", |value: SteelVal| -> isize {
        match value {
            SteelVal::ByteVector(bytes) => {
                bytes.with_bytes(|bytes| bytes.iter().map(|&x| x as isize).sum())
            }
            _ => -1,
        }
    });
    engine.register_fn("host-double-bytes!", |value: SteelVal| {
        if let SteelVal::ByteVector(bytes) = value {
            bytes.with_bytes_mut(|bytes| {
                for byte in bytes {
                    *byte = byte.wrapping_mul(2);
                }
            })
        }
    });
    engine
}

#[test]
fn host_functions_read_and_write_the_bytes() {
    let mut engine = host_engine();
    engine
        .compile_and_run_raw_program(
            r#"
            (define b (bytes 1 2 3))
            (assert! (= (host-sum-bytes b) 6))
            (host-double-bytes! b)
            (assert! (equal? b (bytes 2 4 6)))

            ;; Compiled reads and writes of the same bytevector around the host's
            (define (fill! v i n)
              (when (< i n)
                (bytes-set! v i (modulo i 256))
                (fill! v (+ i 1) n)))
            (define (round v)
              (fill! v 0 (bytes-length v))
              (host-double-bytes! v)
              (+ (host-sum-bytes v) (bytes-ref v 3)))
            (define big (make-bytes 1000 0))
            (define (rounds k acc)
              (if (= k 0) acc (rounds (- k 1) (round big))))
            (assert! (= (rounds 200 0) (round big)))
            (assert! (= (bytes-ref big 3) 6))
            "#,
        )
        .unwrap();
}

#[test]
fn the_bytes_of_a_value_from_steel() {
    let mut engine = Engine::new();
    let values = engine
        .compile_and_run_raw_program("(bytes 10 20 30)")
        .unwrap();
    let Some(SteelVal::ByteVector(bytes)) = values.last() else {
        panic!("expected a bytevector, found {:?}", values.last());
    };

    assert_eq!(&*bytes.bytes(), &[10, 20, 30]);
    assert_eq!(bytes.len(), 3);
    assert_eq!(bytes.to_vec(), vec![10, 20, 30]);

    bytes.bytes_mut()[1] = 21;
    assert_eq!(bytes.to_vec(), vec![10, 21, 30]);

    // The copy the program still holds sees the change
    engine.register_value("from-host", SteelVal::ByteVector(bytes.clone()));
    engine
        .compile_and_run_raw_program("(assert! (equal? from-host (bytes 10 21 30)))")
        .unwrap();
}

// dest[i] = a[i] + 2 * b[i] over f32 elements, any of the three the same
fn f32_axpy(dest: SteelByteVector, a: SteelByteVector, b: SteelByteVector) {
    dest.with_bytes_mut_and([&a, &b], |dest, [a, b]| {
        let count = dest.len() / 4;
        let element = |bytes: &[u8], i: usize| f32::from_ne_bytes(bytes[i * 4..i * 4 + 4].try_into().unwrap());
        for i in 0..count {
            let read = |source: ByteSource<'_>, dest: &[u8]| match source {
                ByteSource::Dest => element(dest, i),
                ByteSource::Bytes(bytes) => element(bytes, i),
            };
            let value = read(a, dest) + 2.0 * read(b, dest);
            dest[i * 4..i * 4 + 4].copy_from_slice(&value.to_ne_bytes());
        }
    })
}

#[test]
fn host_functions_take_several_bytevectors() {
    let mut engine = Engine::new();
    engine.register_fn("host-axpy!", f32_axpy);
    engine.register_fn("host-copy", |b: SteelByteVector| SteelByteVector::new(b.to_vec()));
    engine
        .compile_and_run_raw_program(
            r#"
            (define (f32s . xs)
              (let ([b (make-bytes (* 4 (length xs)) 0)])
                (let loop ([xs xs] [i 0])
                  (unless (null? xs)
                    (real->floating-point-bytes (car xs) 4 (system-big-endian?) b (* i 4))
                    (loop (cdr xs) (+ i 1))))
                b))
            (define dest (f32s 0 0))
            (define a (f32s 1 2))
            (define b (f32s 10 20))
            (host-axpy! dest a b)
            (assert! (equal? dest (f32s 21 42)))
            ;; The destination as a source, and one source twice
            (host-axpy! a a b)
            (assert! (equal? a (f32s 21 42)))
            (host-axpy! dest b b)
            (assert! (equal? dest (f32s 30 60)))
            (host-axpy! b b b)
            (assert! (equal? b (f32s 30 60)))
            (define copy (host-copy b))
            (assert! (and (bytes? copy) (equal? copy b) (not (eq? copy b))))
            (assert! (equal? 'error (with-handler (lambda (e) 'error) (host-axpy! dest 1 b))))
            "#,
        )
        .unwrap();
}

// Two threads locking the same pair in opposite orders, which would wait on
// each other forever if the order followed the arguments
#[cfg(feature = "sync")]
#[test]
fn locking_several_in_opposite_orders() {
    let x = SteelByteVector::new(vec![0; 64]);
    let y = SteelByteVector::new(vec![0; 64]);
    let threads: Vec<_> = [(x.clone(), y.clone()), (y.clone(), x.clone())]
        .into_iter()
        .map(|(first, second)| {
            std::thread::spawn(move || {
                for _ in 0..20000 {
                    first.with_bytes_mut_and([&second], |dest, [_]| dest[0] = dest[0].wrapping_add(1));
                    SteelByteVector::with_bytes_all([&second, &first], |[a, b]| a.len() + b.len());
                }
            })
        })
        .collect();
    for thread in threads {
        thread.join().unwrap();
    }
    assert_eq!(x.bytes()[0].wrapping_add(y.bytes()[0]), (40000 % 256) as u8);
}
