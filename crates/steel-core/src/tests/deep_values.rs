use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::register_fn::RegisterFn;
use crate::tests::{error_message, last_value};

// Without `stacker`, code this deep overflows the native stack
#[cfg(feature = "stacker")]
#[test]
fn deeply_nested_code_is_an_error() {
    let depth = 100_000;
    let mut engine = Engine::new_sandboxed();
    let deep = format!("{}{}", "(".repeat(2 * depth), ")".repeat(2 * depth));
    let error = error_message(&mut engine, &deep);
    assert!(error.contains("empty function application"), "{error}");

    let deep = format!("{}1{}", "(".repeat(depth), ")".repeat(depth));
    let error = error_message(&mut engine, &deep);
    assert!(error.contains("not a procedure"), "{error}");
}

#[test]
fn cyclic_values_stop() {
    let mut engine = Engine::new_sandboxed();
    let cyclic = "(define v (mutable-vector 1)) (vector-set! v 0 v)";
    let error = error_message(&mut engine, &format!("{cyclic} (eval v)"));
    assert!(error.contains("contains itself"), "{error}");
    let error = error_message(&mut engine, &format!("{cyclic} (mutable-vector->string v)"));
    assert!(error.contains("expected a vector of chars"), "{error}");
    assert_eq!(
        last_value(
            &mut engine,
            "(define a (box 1)) (set-box! a a) (define b (box 1)) (set-box! b b) (equal? a b)"
        ),
        SteelVal::BoolV(true)
    );
}

#[test]
fn deep_drops_after_a_drop_panics() {
    use std::sync::atomic::{AtomicUsize, Ordering};

    steel_parser::process_state! {
        #[state(Host)]
        static DROPPED: AtomicUsize = AtomicUsize::new(0);
    }
    #[derive(Clone)]
    struct Counted;
    impl crate::rvals::Custom for Counted {}
    impl Drop for Counted {
        fn drop(&mut self) {
            DROPPED.fetch_add(1, Ordering::SeqCst);
        }
    }
    #[derive(Clone)]
    struct Bomb;
    impl crate::rvals::Custom for Bomb {}
    impl Drop for Bomb {
        fn drop(&mut self) {
            panic!("dropped");
        }
    }

    let mut engine = Engine::new();
    engine.register_fn("make-counted", || Counted);
    engine.register_fn("make-bomb", || Bomb);
    last_value(
        &mut engine,
        "(define (build n)
           (let loop ([i 0] [f (lambda () 0)])
             (if (= i n) f (loop (+ i 1) (let ([g f] [c (make-counted)]) (lambda () (g) c))))))",
    );
    let bomb = last_value(
        &mut engine,
        "(let ([b (make-bomb)]) (let ([f (lambda () b)]) (lambda () (f))))",
    );
    assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| drop(bomb))).is_err());
    let before = DROPPED.load(Ordering::SeqCst);
    drop(last_value(&mut engine, "(build 200)"));
    assert_eq!(DROPPED.load(Ordering::SeqCst) - before, 200);
}

#[test]
fn deeply_nested_values_drop() {
    let kinds = [
        "(let ([x acc]) (lambda () x))",
        "(list (lambda () acc))",
        "(box-strong acc)",
        "(let ([b (box-strong acc)]) (list (make-weak-box b) b))",
        "(box acc)",
        "(ready-future acc)",
        "(let ([c (make-completer)]) (complete! c acc) c)",
        "(let ([c (channels/new)]) (channel/send (channels-sender c) acc) c)",
        "(value->iterator (list acc))",
        "(mapping (lambda (x) acc))",
        "(compose (mapping (lambda (x) acc)) (taking 1))",
        "(stream-cons 1 (lambda () acc))",
        "(call/cc (lambda (k) (let ([x acc]) k)))",
        "(#%make-custom-output-port \"p\" (lambda (s) acc) (lambda () acc))",
        "(let ([x acc]) (make-tls x))",
        "(datum->syntax #'x (list acc))",
        "(list acc)",
        "(cons acc 1)",
        "(hash 1 acc)",
        "(immutable-vector acc)",
        "(vector acc)",
    ];
    for kind in kinds {
        // A stack overflow aborts before any assert can name the kind
        eprintln!("{kind}");
        let mut engine = Engine::new_sandboxed();
        let program = format!(
            "(define (nest n acc) (if (= n 0) acc (nest (- n 1) {kind})))
             (define (go) (nest 300000 '()) 1)
             (go)"
        );
        assert_eq!(
            last_value(&mut engine, &program),
            SteelVal::IntV(1),
            "{kind}"
        );
    }
}

#[test]
fn datum_to_syntax_of_deep_and_shared_data() {
    let mut engine = Engine::new_sandboxed();
    last_value(
        &mut engine,
        "(define (nest n acc) (if (= n 0) acc (nest (- n 1) (list acc))))
         (define (dbl x n) (if (= n 0) x (dbl (list x x) (- n 1))))
         (define deep (datum->syntax #'x (nest 300000 '())))
         (define shared (datum->syntax #'x (dbl 'a 40)))
         (assert! (syntax? shared))
         ;; And back, which also renamed each symbol
         (assert! (equal? (syntax->datum deep) (nest 300000 '())))
         (define back (syntax->datum shared))
         (define (leftmost x) (if (pair? x) (leftmost (car x)) x))
         (assert! (eq? (leftmost back) 'a))
         ;; Still shared
         (assert! (eq? (car back) (cadr back)))
         (assert! (equal? (syntax->datum (datum->syntax #'x '(a #(b 1) \"c\"))) '(a #(b 1) \"c\")))
         (assert! (eq? (car (syntax->datum (datum->syntax #'x '(a b)))) 'a))",
    );
}
