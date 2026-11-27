#[cfg(test)]
mod call_cc_tests {
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    #[test]
    fn test_async() {
        async fn test_function() -> usize {
            10 + await_within().await
        }

        async fn await_within() -> usize {
            25
        }

        let mut vm = Engine::new();

        // You can even register async finctions
        vm.register_fn("test", test_function);

        let contents = r#"
        ; *thread-queue* : list[continuation]
        (define *thread-queue* '())

        ; halt : continuation
        (define halt #f)

        ; current-continuation : -> continuation
        (define (current-continuation)
            (call/cc
                (lambda (cc)
                    (cc cc))))

        ; await : future -> value
        ; yield the current thread and loop until the value is completed
        (define (await future)
            (define output (poll! future))
            (if output
                output
                (begin
                    (yield)
                    (await future))))

        ; spawn : (-> anything) -> void
        (define (spawn thunk)
        (let ((cc (current-continuation)))
            (if (continuation? cc)
                (set! *thread-queue* (append *thread-queue* (list cc)))
                (begin
                    (thunk)
                    (quit)))))

        ; yield : value -> void
        (define (yield)
        (let ((cc (current-continuation)))
            (if (and (continuation? cc) (pair? *thread-queue*))
                (let ((next-thread (car *thread-queue*)))
                (set! *thread-queue* (append (cdr *thread-queue*) (list cc)))
                (next-thread 'resume))
                void)))

        ; quit : -> ...
        (define (quit)
        (if (pair? *thread-queue*)
            (let ((next-thread (car *thread-queue*)))
                (set! *thread-queue* (cdr *thread-queue*))
                (next-thread 'resume))
            (halt)))

        ; start-threads : -> ...
        (define (start-threads)
        (let ((cc (current-continuation)))
            (if cc
                (begin
                (set! halt (lambda () (cc #f)))
                (if (null? *thread-queue*)
                    void
                    (begin
                        (let ((next-thread (car *thread-queue*)))
                        (set! *thread-queue* (cdr *thread-queue*))
                        (next-thread 'resume)))))
                void)))


        ;; Example cooperatively threaded program
        (define counter 10)

        (define (make-thread-thunk name)
        (define (loop)
                (when (< counter 0)
                    (quit))
                (display "in thread ")
                (display name)
                (display "; counter = ")
                (display counter)
                (newline)
                (set! counter (- counter 1))
                (define output (await (test))) ;; block the execution of this thread on this future
                (display "Future done!: ")
                (display output)
                (newline)
                (yield)
                (loop))
        loop)

        (spawn (make-thread-thunk 'a))
        (spawn (make-thread-thunk 'b))
        (spawn (make-thread-thunk 'c))

        (start-threads)
        "#;

        let res = vm.compile_and_run_raw_program(contents);

        if let Err(e) = res {
            vm.raise_error(e);
            panic!();
        }

        assert_eq!(vm.extract::<isize>("counter").unwrap(), -1);
    }
}

#[cfg(test)]
mod register_fn_tests {
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    fn external_function(arg1: usize, arg2: usize) -> usize {
        arg1 + arg2
    }

    fn option_function(arg1: Option<String>) -> Option<String> {
        arg1
    }

    fn result_function(arg1: Option<String>) -> Result<String, String> {
        if let Some(inner) = arg1 {
            Ok(inner)
        } else {
            Err("Got a none".to_string())
        }
    }

    fn add_one(arg: usize) -> usize {
        arg + 1
    }

    fn always_true(_arg: usize) -> bool {
        true
    }

    fn empty_function() {}

    #[test]
    fn test_register_fn() {
        let mut vm = Engine::new();

        // Here we can register functions
        // Any function can accept parameters that implement `FromSteelVal` and
        // return values that implement `IntoSteelVal`
        vm.register_fn("external-function", external_function);

        // See the docs for more information about `FromSteelVal` and `IntoSteelVal`
        // but we can see even functions that accept/return Option<T> or Result<T,E>
        // can be registered
        vm.register_fn("option-function", option_function);

        // Result values will map directly to errors in the VM and bubble back up
        vm.register_fn("result-function", result_function);

        // functions that return () return void
        vm.register_fn("empty-function", empty_function);

        vm.register_fn("adding-one", add_one);
        vm.register_fn("always-true", always_true);

        vm.compile_and_run_raw_program(
            r#"
        (define foo (external-function 10 25))
        (define bar (option-function "applesauce"))
        (define baz (result-function "bananas"))
        (define res (transduce (range 0 10)
                               (taking 5)
                               (into-reducer external-function 0)))
        (assert! (equal? (map adding-one '(0 1 2 3)) '(1 2 3 4)))
        (assert! (equal? (filter always-true '(0 1 2 3)) '(0 1 2 3)))
        (empty-function)
    "#,
        )
        .unwrap();

        let foo = vm.extract::<usize>("foo").unwrap();
        assert_eq!(35, foo);

        // Can also extract a value by specifying the type on the variable
        let bar: String = vm.extract("bar").unwrap();
        assert_eq!("applesauce".to_string(), bar);

        let baz: String = vm.extract("baz").unwrap();
        assert_eq!("bananas".to_string(), baz);

        let res: usize = vm.extract("res").unwrap();
        assert_eq!(10, res);
    }
}

#[cfg(test)]
mod register_type_tests {
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    // In order to register a type with Steel,
    // it must implement Clone, Debug, and Steel
    #[derive(Clone, Debug, PartialEq)]
    pub struct ExternalStruct {
        foo: usize,
        bar: String,
        baz: f64,
    }

    impl crate::rvals::Custom for ExternalStruct {}

    impl ExternalStruct {
        pub fn new(foo: usize, bar: String, baz: f64) -> Self {
            ExternalStruct { foo, bar, baz }
        }

        // Embedding functions that take self must take by value
        pub fn method_by_value(self) -> usize {
            self.foo
        }

        // Setters should update the value and return a new instance (functional set)
        pub fn set_foo(mut self, foo: usize) -> Self {
            self.foo = foo;
            self
        }
    }
    #[test]
    fn register_type_test() {
        let mut vm = Engine::new();

        // Registering a type gives access to a predicate for the type
        vm.register_type::<ExternalStruct>("ExternalStruct?");

        // Structs in steel typically have a constructor that is the name of the struct
        vm.register_fn("ExternalStruct", ExternalStruct::new);

        // register_fn can be chained
        vm.register_fn("method-by-value", ExternalStruct::method_by_value)
            .register_fn("set-foo", ExternalStruct::set_foo);

        let external_struct = ExternalStruct::new(1, "foo".to_string(), 12.4);

        // Registering an external value is fallible if the conversion fails for some reason
        // For instance, registering an Err(T) is fallible. However, most implementation outside of manual
        // ones should not fail
        vm.register_external_value("external-struct", external_struct)
            .unwrap();

        let _ = vm
            .compile_and_run_raw_program(
                r#"
            (define new-external-struct (set-foo external-struct 100))
            (define get-output (method-by-value external-struct))
            (define second-new-external-struct (ExternalStruct 50 "bananas" 72.6))
            "last-result"
        "#,
            )
            .unwrap();

        let new_external_struct = vm.extract::<ExternalStruct>("new-external-struct").unwrap();
        assert_eq!(
            ExternalStruct::new(100, "foo".to_string(), 12.4),
            new_external_struct
        );

        // Can also extract a value by specifying the type on the variable
        let get_output: usize = vm.extract("get-output").unwrap();
        assert_eq!(1, get_output);

        let second_new_external_struct: ExternalStruct =
            vm.extract("second-new-external-struct").unwrap();
        assert_eq!(
            ExternalStruct::new(50, "bananas".to_string(), 72.6),
            second_new_external_struct
        );
    }
}

#[cfg(test)]
mod contract_tests {
    use crate::steel_vm::test_util::{assert_script, assert_script_error};

    #[test]
    fn simple_flat_contract() {
        let script = r#"
          (define/contract (test x y)
            (->/c even? even? odd?)
            (+ x y 1))

          (assert! (equal? (test 2 2) 5))
        "#;
        assert_script(script);
    }

    #[test]
    fn simple_flat_contract_domain_violation() {
        let script = r#"
          (define/contract (test x y)
            (->/c even? even? odd?)
            (+ x y 1))

          (test 1 2)
        "#;
        assert_script_error(script);
    }

    #[test]
    fn simple_higher_order_contract() {
        let script = r#"
          (define/contract (blagh func y)
            (->/c (->/c even? odd?) even? even?)
            (+ 1 (func y)))

          (assert! (equal? (blagh (lambda (x) (+ x 1)) 2) 4))
        "#;
        assert_script(script);
    }

    #[test]
    fn simple_higher_order_contract_violation() {
        let script = r#"
          (define/contract (blagh func y)
            (->/c (->/c even? odd?) even? even?)
            (+ 1 (func y)))

          (blagh (lambda (x) (+ x 2)) 2)
        "#;
        assert_script_error(script);
    }

    // TODO: This will fail on old contract implementation
    // #[test]
    // fn tail_call_mutual_recursion() {
    //     let script = r#"
    //     (define/contract (foo x)
    //       (->/c int? int?)
    //         (if (= x 100)
    //             x
    //             (bar (+ x 1))))

    //     (define/contract (bar x)
    //       (->/c int? int?)
    //         (if (= x 100)
    //             x
    //             (foo (+ x 1))))

    //     (assert! (equal? (foo 0) 100))
    //   "#;
    //     assert_script(script);
    // }

    #[test]
    fn tail_call_contract_still_works() {
        let script = r#"
          (define/contract (loop x)
            (->/c int? int?)
              (if (= x 100)
                  x
                  (loop (+ x 1))))

          (assert! (equal? (loop 0) 100))
        "#;
        assert_script(script);
    }

    #[test]
    fn contract_checking_on_application_success() {
        let script = r#"

        (define/contract (output)
            (->/c (->/c string? int?))
            (lambda (x) 10))

        (define/contract (accept func)
            (->/c (->/c string? int?) string?)
            "cool cool cool")

        (assert! (equal? (accept (output)) "cool cool cool"))
        "#;
        assert_script(script);
    }

    #[test]
    fn contract_checking_not_called_since_not_applied() {
        let script = r#"

        (define/contract (output)
            (->/c (->/c string? int?))
            (lambda (x) 10))

        (define/contract (accept func)
            (->/c (->/c string? string?) string?)
            "cool cool cool")

        (assert! (equal? (accept (output)) "cool cool cool"))
        "#;
        assert_script(script);
    }

    #[test]
    fn contract_checking_on_return_does_not_happen() {
        let script = r#"

        (define/contract (output)
            (->/c (->/c string? int?))
            (lambda (x) 10))

        (define/contract (accept)
            (->/c (->/c string? string?))
            (output))

        (accept)
        "#;

        assert_script(script);
    }

    #[test]
    fn contract_application_in_map() {
        let script = r#"
        (define (test x)
            (->/c int? int?)
            (+ x 1))
        (define result (map test (list 1 2 3 4)))
        (assert! (equal? result (list 2 3 4 5)))
        "#;
        assert_script(script);
    }

    #[test]
    fn contract_application_in_filter() {
        let script = r#"
        (define (test x)
            (->/c int? boolean?)
            (even? x))
        (define result (filter test (list 1 2 3 4)))
        (assert! (equal? result (list 2 4)))
        "#;
        assert_script(script);
    }

    #[test]
    fn contract_checking_with_weaker() {
        let script = r#"
        (define/contract (output)
            (->/c (->/c string? int?))
            (lambda (x) 10.1))

        (define/contract (accept)
            (->/c (->/c string? number?))
            (output))

        ((accept) "test")
        "#;

        assert_script_error(script)
    }

    #[test]
    fn contract_checking_pre_condition_later() {
        let script = r#"
        (define/contract (output)
            (->/c (->/c list? int?))
            (lambda (x) 10.0))

        (define/contract (accept)
            (->/c (->/c string? number?))
            (output))

        ((accept) "test")
        "#;

        assert_script_error(script);
    }

    #[test]
    fn three_levels_of_contracts() {
        let script = r#"
        (define (any? x) #t)

        (define/contract (level1)
            (->/c (->/c int?))
            (lambda () 10.2))

        (define/contract (level2)
            (->/c (->/c number?))
            (level1))

        (define/contract (level3)
            (->/c (->/c any?))
            (level2))

        ((level3))
        "#;

        assert_script_error(script);
    }

    #[test]
    fn contract_with_filter() {
        let script = r#"
        (define/contract (is-even? x)
            (->/c number? boolean?)
            (even? x))

        (define res (filter is-even? (range 0 10)))

        (assert! (equal? res '(0 2 4 6 8)))
        "#;

        assert_script(script);
    }

    #[test]
    fn contract_with_map() {
        let script = r#"
        (define/contract (adding1 x)
            (->/c number? number?)
            (+ x 1))

        (define res (map adding1 (range 0 5)))

        (assert! (equal? res '(1 2 3 4 5)))
        "#;

        assert_script(script);
    }

    #[test]
    fn contract_with_reduce() {
        let script = r#"
        (define/contract (reducer accum elem)
            (->/c number? number? number?)
            (+ accum elem))

        (define res (transduce (range 0 10) (taking 5) (into-reducer + 0)))

        (assert! (equal? res 10))
        "#;
        assert_script(script);
    }

    #[test]
    fn transducers_containing_contracts() {
        let script = r#"
        (define/contract (mapper x)
            (->/c number? number?)
            (+ x 1))

        (define/contract (is-even? x)
            (->/c number? boolean?)
            (even? x))

        (define x (mapping mapper))
        (define y (filtering is-even?))
        (define z (taking 10))

        (define xyz (compose x y z))

        (define exec-list (transduce (range 0 100) xyz (into-list)))
        (define exec-vector (transduce (range 0 100) xyz (into-vector)))
        (define my-sum (transduce (range 0 100) xyz (into-reducer + 0)))

        (assert! (equal? exec-list '(2 4 6 8 10 12 14 16 18 20)))
        (assert! (equal? exec-vector (vector 2 4 6 8 10 12 14 16 18 20)))
        (assert! (equal? my-sum 110))
        "#;
        assert_script(script);
    }
}

#[cfg(test)]
mod find_closest_match_tests {
    use crate::steel_vm::builtin::find_closest_match;

    #[test]
    fn similar_candidate_returns_similiar_candidate() {
        assert_eq!(
            find_closest_match("make-struct", ["unrelated", "--make-struct"]),
            Some("--make-struct")
        );
    }

    #[test]
    fn no_similar_strings_returns_none() {
        assert_eq!(
            find_closest_match("make-struct", ["unrelated", "make-tuple"]),
            None
        );
    }

    #[test]
    fn multiple_similar_strings_returns_most_similar() {
        assert_eq!(
            find_closest_match(
                "make-struct",
                ["unrelated", "--make-struct", "--make-stract"]
            ),
            Some("--make-struct")
        );
    }
}

#[cfg(test)]
mod expansion_tests {
    use crate::steel_vm::engine::Engine;
    use std::path::PathBuf;

    /// A main program, compiled with `compile_and_run_raw_program`, that requires
    /// a module and has a `case` clause whose datum names a special form.
    /// Expanding the required module's macros must not parse `(lambda)` inside
    /// the unexpanded `case` as a malformed lambda.
    #[test]
    fn case_datum_naming_a_special_form_in_a_program_with_requires() {
        let engine = || {
            let mut engine = Engine::new();
            engine.register_steel_module(
                "test/case-datum".to_string(),
                "(provide x) (define x 1)".to_string(),
            );
            engine
        };
        let src = r#"(require "test/case-datum")
            (define (f e) (case e ((lambda) 1) ((define) 2) (else 3)))
            (define result (list (f 'lambda) (f 'define) (f 'other)))"#;

        let mut run = engine();
        run.compile_and_run_raw_program(src).unwrap();
        assert_eq!(run.extract_value("result").unwrap().to_string(), "(1 2 3)");

        engine()
            .emit_expanded_ast_without_optimizations(src, None)
            .unwrap();

        // Malformed code is still an error.
        let bad = r#"(require "test/case-datum") (define (g) (lambda))"#;
        assert!(engine().compile_and_run_raw_program(bad).is_err());
    }

    /// A main program using a module's own `car` and `cdr` in a loop. Hoisting
    /// car before cdr must not replace the module's `(car u)` with
    /// `(#%prim.car u)`, which rejects the module's pairs.
    #[test]
    fn a_modules_car_is_not_the_builtin_car() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "test/vpairs".to_string(),
            "(provide vcons car cdr)
             (define (vcons a b) (vector a b))
             (define (car p) (if (vector? p) (vector-ref p 0) (#%prim.car p)))
             (define (cdr p) (if (vector? p) (vector-ref p 1) (#%prim.cdr p)))"
                .to_string(),
        );
        let src = r#"(require "test/vpairs")
            (define lst (vcons 1 (vcons 2 (vcons 3 '()))))
            (define (sum l)
              (let loop ([u l] [r 0])
                (if (null? u) r (loop (cdr u) (+ r (car u))))))
            (define result (sum lst))"#;
        engine.compile_and_run_raw_program(src).unwrap();
        assert_eq!(engine.extract_value("result").unwrap().to_string(), "6");
    }

    /// Allocates and drops enough boxes, collecting as it goes, for the heap
    /// to hand out the slots of anything it found unreachable again.
    const CHURN: &str = "(define (churn n)
                           (let loop ([i 0])
                             (when (< i n)
                               (box (list 'intruder i))
                               (loop (+ i 1)))))
                         (define (churn-and-collect)
                           (let loop ([round 0])
                             (when (< round 50)
                               (churn 5000)
                               (#%gc-collect)
                               (loop (+ round 1)))))";

    /// A weak box keeps its value while something else holds it, and reads
    /// the default once nothing does, even after the heap has reused slots.
    #[test]
    fn weak_boxes_follow_reachability() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(format!(
                "{CHURN}
                 (define held (list 1 2 3))
                 (define held-box (box 10))
                 (define weak-list (make-weak-box held))
                 (define weak-box (make-weak-box held-box))
                 (define weak-dropped (make-weak-box (list 'dropped)))
                 (define weak-dropped-box (make-weak-box (box 'dropped)))
                 (define weak-number (make-weak-box 42))
                 (churn-and-collect)
                 (define result
                   (list (weak-box-value weak-list)
                         (unbox (weak-box-value weak-box))
                         (weak-box-value weak-dropped)
                         (weak-box-value weak-dropped-box)
                         (weak-box-value weak-number)
                         (weak-box-value weak-dropped-box 'gone)))"
            ))
            .unwrap();
        assert_eq!(
            engine.extract_value("result").unwrap().to_string(),
            "((1 2 3) 10 #false #false 42 gone)"
        );
    }

    /// A box reachable only from a cycle through itself is emptied by a
    /// collection, which is what lets the cycle be freed.
    #[test]
    fn collections_break_cycles_through_boxes() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(format!(
                "{CHURN}
                 (define (make-cycle)
                   (let ([b (box #f)])
                     (set-box! b (lambda () b))
                     (make-weak-box b)))
                 (define weak (make-cycle))
                 (churn-and-collect)
                 (define result (weak-box-value weak))"
            ))
            .unwrap();
        assert_eq!(
            engine.extract_value("result").unwrap().to_string(),
            "#false"
        );
    }

    /// A will executor's finalizer runs on the value it registered, intact,
    /// including the boxes behind a mutable struct's fields, however long the
    /// value waited while the heap reused other slots.
    #[cfg(feature = "sync")]
    #[test]
    fn will_executors_see_their_values_intact() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(format!(
                "{CHURN}
                 (struct Resource (name handle) #:mutable)
                 (define executor (make-will-executor))
                 (define seen '())
                 (define (register!)
                   (will-register executor
                                  (box (list 'original 1 2 3))
                                  (lambda (b) (set! seen (cons (unbox b) seen))))
                   (will-register executor
                                  (Resource 'file (list 'fd 7))
                                  (lambda (r) (set! seen (cons (list (Resource-name r) (Resource-handle r)) seen)))))
                 (register!)
                 (churn-and-collect)
                 (will-execute executor)
                 (will-execute executor)
                 (define result seen)"
            ))
            .unwrap();
        let result = engine.extract_value("result").unwrap().to_string();
        assert!(result.contains("(original 1 2 3)"), "{result}");
        assert!(result.contains("(file (fd 7))"), "{result}");
    }

    /// Jitted code that reads a box, a struct or a list through a local, and
    /// passes it along in a tail call, leaves its count where it was. Each
    /// shape here once kept one reference per call.
    #[test]
    fn jitted_locals_release_what_they_hold() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(struct node (next) #:mutable)
                 (define B (box 0))
                 (define P (node '()))
                 (define CHAIN (node (node (node '()))))
                 (define (take3 a b c) a)

                 ;; set-box! on a box held in a local
                 (define (poke) (let ([b B]) (set-box! b 1) 0))
                 ;; a getter reading a struct moved out of a local
                 (define (peek) (let ([p P]) (node-next p)))
                 ;; a loop passing an argument through unchanged, next to one
                 ;; that is read and not moved
                 (define (walk s)
                   (let lp ([r s])
                     (let ([next (node-next r)])
                       (if (node? next) (lp next) (begin (if (eq? s s) 1 2) r)))))
                 ;; a tail call passing more arguments than this function
                 ;; takes, over a slot holding a let bound box
                 (define (spill x) (let ([t B]) (unbox t) (take3 x 1 2)))

                 (define (run n)
                   (when (> n 0)
                     (poke) (peek) (walk CHAIN) (spill 0)
                     (run (- n 1))))
                 (run 100)
                 (#%jit-drain)
                 (run 100000)",
            )
            .unwrap();

        let crate::rvals::SteelVal::HeapAllocated(b) = engine.extract_value("B").unwrap() else {
            panic!("B is a box")
        };
        assert!(b.inner.weak_count() <= 3, "B: {}", b.inner.weak_count());

        for name in ["P", "CHAIN"] {
            let count = match engine.extract_value(name).unwrap() {
                crate::rvals::SteelVal::CustomStruct(s) => s.strong_count(),
                crate::rvals::SteelVal::MutableStruct(s) => s.strong_count(),
                _ => panic!("{name} is a struct"),
            };
            assert!(count <= 3, "{name}: {count}");
        }
    }

    /// A jitted call to a closure the call produced itself, here out of a box in
    /// a local, hands the closure to the interpreter when it has no fixed arity
    /// code to enter. The call owns that closure, and has to release it there too.
    #[test]
    fn jitted_calls_release_an_owned_callee() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(define K (box (lambda (x . rest) x)))
                 (define (run b n)
                   (when (> n 0)
                     ((unbox b) n)
                     (run b (- n 1))))
                 (run K 100)
                 (#%jit-drain)
                 (run K 10000)",
            )
            .unwrap();

        let crate::rvals::SteelVal::HeapAllocated(b) = engine.extract_value("K").unwrap() else {
            panic!("K is a box")
        };
        let crate::rvals::SteelVal::Closure(c) = b.get() else {
            panic!("K holds a closure")
        };
        assert!(
            crate::gc::Gc::strong_count(&c) <= 3,
            "K: {}",
            crate::gc::Gc::strong_count(&c)
        );
    }

    /// Jitted `vector-ref`, `vector-set!` and `vector-length` on global vectors,
    /// closed and reassigned, leave the vectors' handle counts where they were.
    /// A leaked handle keeps the vector from ever being collected.
    #[test]
    fn jitted_vector_access_releases_the_vector() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(define G (vector 1 2 3))
                 (define H (vector 1 2 3))
                 (define L (vector 1 2 3))
                 (define S (vector 1 2 3))
                 (define (reset!) (set! S (vector 1 2 3)))
                 (define (go n acc)
                   (if (= n 0)
                       acc
                       (begin
                         (vector-set! H 1 5)
                         (go (- n 1) (+ acc (vector-ref G 1) (vector-ref S 1) (vector-length L))))))
                 (define result (go 100000 0))",
            )
            .unwrap();
        for name in ["G", "H", "L", "S"] {
            let crate::rvals::SteelVal::MutableVector(v) = engine.extract_value(name).unwrap()
            else {
                panic!("{name} is a vector")
            };
            // The global's own handle and the one extracted here.
            assert!(
                v.inner.weak_count() <= 3,
                "{name}: {}",
                v.inner.weak_count()
            );
        }
    }

    /// A module's private globals that are reassigned inside functions live in
    /// boxes. Reads, writes, closures over them, locals that shadow them, and
    /// the globals that stay plain (used by a macro, functions) all behave as
    /// before.
    #[test]
    fn mutated_module_globals_in_boxes() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "test/boxed-globals".to_string(),
            "(provide bump! count exported set-exported! read-in-macro swap-fn!
                      call-fn shadow make-reader data-ref)
             (define private 0)
             (define exported 10)
             (define macro-var 100)
             (define (f x) (* x 2))
             (define data (vector 1 2 3))
             (define (bump!) (set! private (+ private 1)) private)
             (define (count) private)
             (define (set-exported! v) (set! exported v))
             (define (set-macro-var! v) (set! macro-var v))
             (define-syntax read-in-macro
               (syntax-rules () [(_) (begin (set-macro-var! (+ macro-var 1)) macro-var)]))
             (define (swap-fn!) (set! f (lambda (x) (* x 3))))
             (define (call-fn x) (f x))
             (define (shadow private) (+ private 1000))
             (define (make-reader) (lambda () private))
             (define (data-ref i) (set! data (vector 7 8 9)) (vector-ref data i))
             (set! private (+ private 5))"
                .to_string(),
        );
        let src = r#"(require "test/boxed-globals")
            (define reader (make-reader))
            (define (loop n) (when (> n 0) (bump!) (loop (- n 1))))
            (loop 10000)
            (define counted (list (count) (reader)))
            (define macro-reads (list (read-in-macro) (read-in-macro)))
            (define calls (list (call-fn 5) (begin (swap-fn!) (call-fn 5))))
            (define others (list (shadow 1) (data-ref 1)))"#;
        engine.compile_and_run_raw_program(src).unwrap();
        let value = |name: &str| engine.extract_value(name).unwrap().to_string();
        assert_eq!(value("counted"), "(10005 10005)");
        assert_eq!(value("macro-reads"), "(101 102)");
        assert_eq!(value("calls"), "(10 15)");
        assert_eq!(value("others"), "(1001 8)");
    }

    /// `vector-ref` of a boxed module global reads the vector in place. It
    /// follows the box across `set!`, raises the usual errors, and leaves the
    /// vector's handle count where it was.
    #[test]
    fn vector_ref_of_a_boxed_module_global() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "test/boxed-vector".to_string(),
            "(provide resize! poison! at total table-now)
             (define table (vector 1 2 3))
             (define (resize! n) (set! table (make-vector n 2)))
             (define (poison! v) (set! table v))
             (define (at i) (vector-ref table i))
             (define (total n)
               (let loop ([i 0] [acc 0])
                 (if (< i n) (loop (+ i 1) (+ acc (vector-ref table i))) acc)))
             (define (table-now) table)"
                .to_string(),
        );
        engine
            .compile_and_run_raw_program(
                r#"(require "test/boxed-vector")
                   (define (run k) (when (> k 0) (total 3) (at 1) (run (- k 1))))
                   (run 100)
                   (#%jit-drain)
                   (run 100000)
                   (define before (list (total 3) (at 2)))
                   (resize! 10)
                   (define after (list (total 10) (at 9)))"#,
            )
            .unwrap();
        let value =
            |engine: &mut Engine, name: &str| engine.extract_value(name).unwrap().to_string();
        assert_eq!(value(&mut engine, "before"), "(6 3)");
        assert_eq!(value(&mut engine, "after"), "(20 2)");

        engine
            .compile_and_run_raw_program("(resize! 3) (run 100000) (define v (table-now))")
            .unwrap();
        let crate::rvals::SteelVal::MutableVector(v) = engine.extract_value("v").unwrap() else {
            panic!("the table is a vector")
        };
        assert!(v.inner.weak_count() <= 3, "table: {}", v.inner.weak_count());

        assert!(engine.compile_and_run_raw_program("(at 3)").is_err());
        assert!(engine.compile_and_run_raw_program("(at 'x)").is_err());
        engine
            .compile_and_run_raw_program("(poison! (list 1 2))")
            .unwrap();
        assert!(engine.compile_and_run_raw_program("(at 0)").is_err());
        engine.compile_and_run_raw_program("(resize! 2)").unwrap();
        engine
            .compile_and_run_raw_program("(define last (at 1))")
            .unwrap();
        assert_eq!(value(&mut engine, "last"), "2");
    }

    /// `vector-set!` on a vector in a local with a constant or a closed global
    /// as the value reads the vector in place, and leaves its handle count
    /// where it was. The inline float paths of `+` and `-` agree with the
    /// interpreter, overflow included.
    #[test]
    fn jitted_register_vector_set_and_float_arithmetic() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(define BLACK 7)
                 (define V (make-vector 8 0))
                 (define (fill v n)
                   (let loop ([i 0])
                     (when (< i n)
                       (if (even? i) (vector-set! v i 1) (vector-set! v i BLACK))
                       (loop (+ i 1)))))
                 (define (addf a b) (+ a b))
                 (define (sub a b) (- a b))
                 (define (sub-value a b) (- a (* b 1)))
                 (define (add4 a b c d) (+ a b c d))
                 (define (run k)
                   (when (> k 0)
                     (fill V 8) (addf 1.5 2.0) (sub 3.0 0.5) (sub-value 4 1) (add4 1 2 3 4)
                     (run (- k 1))))
                 (run 100)
                 (#%jit-drain)
                 (run 100000)
                 (define big (- 0 (expt 2 62) (expt 2 62)))
                 (define results
                   (list (addf 1.5 2.25) (addf 1 2.5) (sub 5.5 2.25) (sub-value 2.5 1)
                         (sub-value 2 1.5) (sub big 1) (sub-value big 1)
                         (add4 1 2 3 4) (add4 1.0 2.0 3.0 4.0) (add4 1 2.0 3 4)
                         (add4 (expt 2 62) (expt 2 62) 1 1)))
                 (define errors
                   (list (with-handler (lambda (e) 'err) (sub-value 1 'x))
                         (with-handler (lambda (e) 'err) (add4 1 2 \"x\" 3))
                         (with-handler (lambda (e) 'err) (fill 'not-a-vector 1))))",
            )
            .unwrap();

        let value = |name: &str| engine.extract_value(name).unwrap().to_string();
        assert_eq!(value("V"), "#(1 7 1 7 1 7 1 7)");
        assert_eq!(
            value("results"),
            "(3.75 3.5 3.25 1.5 0.5 -9223372036854775809 -9223372036854775809 10 10.0 10.0 9223372036854775810)"
        );
        assert_eq!(value("errors"), "(err err err)");

        let crate::rvals::SteelVal::MutableVector(v) = engine.extract_value("V").unwrap() else {
            panic!("V is a vector")
        };
        assert!(v.inner.weak_count() <= 3, "V: {}", v.inner.weak_count());
    }

    /// A reference's `builtin` flag comes from the definition it resolves to,
    /// so a program's own global named like a prelude function (`car`) can be
    /// `set!` without "cannot mutate module-required identifier".
    #[test]
    fn set_of_a_programs_own_car_is_allowed() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(define (car x) 1)
                 (set! car (lambda (x) 2))
                 (define result (car 0))",
            )
            .unwrap();
        assert_eq!(engine.extract_value("result").unwrap().to_string(), "2");

        // The real builtins are still protected.
        let mut engine = Engine::new();
        assert!(engine.compile_and_run_raw_program("(set! car 1)").is_err());
        let mut engine = Engine::new();
        assert!(engine
            .compile_and_run_raw_program(
                "(require-builtin steel/time)
                 (set! current-milliseconds 1)"
            )
            .is_err());
    }

    /// `(or (null? x) y)` may drop its binding only when `null?` is the
    /// builtin (boolean valued); a program's own `null?` can return anything.
    /// Guards `SimplifyOrBindings` against matching `null?` by name.
    #[test]
    fn a_programs_own_predicate_is_not_assumed_boolean() {
        let mut engine = Engine::new();
        engine
            .compile_and_run_raw_program(
                "(define (null? x) 'yes)
                 (define (f x) (or (null? x) 'no))
                 (define result (f 1))",
            )
            .unwrap();
        assert_eq!(engine.extract_value("result").unwrap().to_string(), "yes");
    }

    /// The unoptimized expansion (used by the language server) must turn internal
    /// defines into lets before renaming, so a reference to a later sibling
    /// define is renamed too.
    #[test]
    fn unoptimized_expansion_renames_forward_references_between_internal_defines() {
        let src = "(define (outer)
                     (define (even? n) (if (= n 0) #t (odd? (- n 1))))
                     (define (odd? n) (if (= n 0) #f (even? (- n 1))))
                     (even? 10))";
        let mut engine = Engine::new();
        let expanded = engine
            .emit_expanded_ast_without_optimizations(src, None::<PathBuf>)
            .unwrap();
        let text = expanded.iter().map(|e| e.to_string()).collect::<String>();
        // Every call is to a renamed local, so no bare `odd?` is left over.
        assert!(!text.contains("(odd? "), "{text}");
    }
}

#[cfg(test)]
mod builtin_reference_tests {
    use crate::steel_vm::engine::Engine;
    use crate::SteelVal;

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    #[test]
    fn program_uses_its_own_car_defined_after_the_use() {
        let mut engine = Engine::new();
        let src = "(define (f x) (car x)) (define (car x) 'mine) (f (list 1 2))";
        assert_eq!(run(&mut engine, src), "mine");
    }

    #[test]
    fn earlier_program_redefines_car() {
        let mut engine = Engine::new();
        run(&mut engine, "(define (car x) 'mine)");
        assert_eq!(run(&mut engine, "(car (list 1 2))"), "mine");
        assert_eq!(
            run(&mut engine, "((lambda (x) (car x)) (list 1 2))"),
            "mine"
        );
    }

    #[test]
    fn host_registers_a_value_named_car() {
        let mut engine = Engine::new();
        engine.register_value("car", SteelVal::IntV(10));
        assert_eq!(run(&mut engine, "(+ car 1)"), "11");
    }

    #[test]
    fn quoted_builtin_names_stay_symbols() {
        let mut engine = Engine::new();
        assert_eq!(run(&mut engine, "(car '(car +))"), "car");
        assert_eq!(
            run(&mut engine, "(symbol->string (cadr '(car +)))"),
            "\"+\""
        );
    }

    #[test]
    fn required_module_provides_car() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "test/car-module".to_string(),
            "(provide car) (define (car x) 'module-car)".to_string(),
        );
        let src = r#"(require "test/car-module") (car (list 1 2))"#;
        assert_eq!(run(&mut engine, src), "module-car");
    }

    #[test]
    fn builtins_in_a_program_become_primitive_references() {
        let mut engine = Engine::new();
        let expanded = engine
            .emit_fully_expanded_ast_to_string("(define (f x) (+ (car x) 1))", None)
            .unwrap();
        assert!(expanded.contains("#%prim.car"), "{expanded}");
        assert!(expanded.contains("#%prim.+"), "{expanded}");
    }
}

#[cfg(test)]
mod host_function_call_tests {
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    fn engine() -> Engine {
        #[cfg(feature = "jit2")]
        crate::steel_vm::vm::jit::settle_background_compiles(
            crate::steel_vm::vm::jit::jit_background_enabled(),
        );
        let mut engine = Engine::new();
        engine.register_fn("host-inc", |x: isize| x + 1);
        engine
            .compile_and_run_raw_program(
                "(define (call-inc x) (+ 0 (host-inc x)))
                 (define (tail-inc x) (host-inc x))
                 (define (warm n acc)
                   (if (= n 0) acc (warm (- n 1) (+ acc (call-inc n) (tail-inc n)))))
                 (warm 1000 0)",
            )
            .unwrap();
        engine
    }

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    #[test]
    fn compiled_callers_call_the_host_function() {
        let mut engine = engine();
        assert_eq!(run(&mut engine, "(warm 1000 0)"), "1003000");
    }

    #[test]
    fn compiled_callers_see_a_host_function_set_later() {
        let mut engine = engine();
        run(&mut engine, "(set! host-inc (lambda (x) (* x 10)))");
        assert_eq!(
            run(&mut engine, "(list (call-inc 5) (tail-inc 5))"),
            "(50 50)"
        );
        run(&mut engine, "(set! host-inc car)");
        assert_eq!(
            run(
                &mut engine,
                "(list (call-inc (list 7)) (tail-inc (list 8)))"
            ),
            "(7 8)"
        );
    }

    #[test]
    fn host_function_errors_reach_the_handler() {
        let mut engine = engine();
        assert_eq!(
            run(
                &mut engine,
                "(list (with-handler (lambda (e) 'caught) (call-inc \"a\"))
                       (with-handler (lambda (e) 'caught) (tail-inc \"a\"))
                       (call-inc 1))"
            ),
            "(caught caught 2)"
        );
        assert!(engine
            .compile_and_run_raw_program("(tail-inc \"a\")")
            .is_err());
    }
}

#[cfg(test)]
mod typed_host_call_tests {
    use crate::steel_vm::builtin::BuiltInModule;
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    fn engine() -> Engine {
        #[cfg(feature = "jit2")]
        crate::steel_vm::vm::jit::settle_background_compiles(
            crate::steel_vm::vm::jit::jit_background_enabled(),
        );
        let mut engine = Engine::new();
        let mut module = BuiltInModule::new("host/typed");
        module.register_fn("host-inc", |x: isize| x + 1);
        module.register_fn("host-scale", |x: f64, k: isize| x * k as f64);
        module.register_fn("host-len", |s: String| s.len() as isize);
        module.register_fn("host-halve", |x: isize| -> Result<isize, String> {
            if x % 2 == 0 {
                Ok(x / 2)
            } else {
                Err("odd".to_string())
            }
        });
        engine.register_module(module);
        engine.register_steel_module(
            "typed-user".to_string(),
            "(require-builtin host/typed)
             (provide sum-incs narrowed floats halves lengths)
             (define (sum-incs n acc)
               (if (= n 0) acc (sum-incs (- n 1) (+ acc (host-inc n)))))
             ;; A normal return means x converted to an int.
             (define (narrowed x) (host-inc x) (+ x x))
             (define (floats n acc)
               (if (= n 0) acc (floats (- n 1) (+ acc (host-scale 0.5 n)))))
             (define (halves n acc)
               (if (= n 0) acc (halves (- n 2) (+ acc (host-halve n)))))
             (define (lengths xs acc)
               (if (null? xs) acc (lengths (cdr xs) (+ acc (host-len (car xs))))))"
                .to_string(),
        );
        engine
            .compile_and_run_raw_program(
                "(require \"typed-user\")
                 (define (warm k)
                   (when (> k 0)
                     (sum-incs 100 0) (narrowed k) (floats 100 0.0) (halves 100 0)
                     (lengths (list \"a\" 'bc \"def\") 0)
                     (warm (- k 1))))
                 (warm 200)",
            )
            .unwrap();
        engine
    }

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    #[test]
    fn typed_results_and_arguments() {
        let mut engine = engine();
        assert_eq!(
            run(
                &mut engine,
                "(list (sum-incs 1000 0) (narrowed 21) (floats 4 0.0) (halves 10 0)
                       (lengths (list \"ab\" 'cde) 0))"
            ),
            "(501500 42 5.0 15 5)"
        );
    }

    #[test]
    fn failed_host_calls_narrow_nothing() {
        let mut engine = engine();
        assert_eq!(
            run(
                &mut engine,
                "(list (with-handler (lambda (e) 'caught) (narrowed \"a\"))
                       (with-handler (lambda (e) 'caught) (narrowed 1.5))
                       (with-handler (lambda (e) 'caught) (halves 9 0))
                       (with-handler (lambda (e) 'caught) (lengths (list 1) 0))
                       (narrowed 4))"
            ),
            "(caught caught caught caught 8)"
        );
    }
}

#[cfg(test)]
mod prefixed_builtin_tests {
    use crate::steel_vm::engine::Engine;

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    #[test]
    fn prefixed_prelude_name_in_a_later_compile() {
        // `string-length` is steel/lists' `length` here, also in later inputs.
        let mut engine = Engine::new();
        run(&mut engine, "(require-builtin steel/lists as string-)");
        assert_eq!(run(&mut engine, "(string-length (list 1 2 3))"), "3");
    }

    #[test]
    fn modules_that_only_provide_prefixed_builtins() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "reexport-strings".to_string(),
            "(require-builtin steel/strings as s.) (provide s.string-upcase)".to_string(),
        );
        engine.register_steel_module(
            "reexport-lists".to_string(),
            "(require-builtin steel/lists as string-) (provide string-length)".to_string(),
        );
        assert_eq!(
            run(
                &mut engine,
                "(require \"reexport-strings\")
                 (require \"reexport-lists\")
                 (list (s.string-upcase \"hi\") (string-length (list 1 2 3)))"
            ),
            "(\"HI\" 3)"
        );
    }
}

#[cfg(test)]
mod exported_macro_quote_tests {
    use crate::steel_vm::engine::Engine;

    #[test]
    fn quoted_names_in_exported_macros() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "quoting-macros".to_string(),
            "(provide tick long-quote quoted-list quasi nested)
             (define (helper x) x)
             (define counter 10)
             (define-syntax tick (syntax-rules () [(_) 'helper]))
             (define-syntax long-quote (syntax-rules () [(_) (quote helper)]))
             (define-syntax quoted-list (syntax-rules () [(_) (quote (helper counter))]))
             (define-syntax quasi
               (syntax-rules () [(_) `(helper ,counter ,@(list (helper 3)))]))
             (define-syntax nested
               (syntax-rules () [(_) `(helper `(counter ,(counter ,counter)))]))"
                .to_string(),
        );
        let values = engine
            .compile_and_run_raw_program(
                "(require \"quoting-macros\")
                 (list (tick) (long-quote) (quoted-list) (quasi) (nested))",
            )
            .unwrap();
        assert_eq!(
            values.last().unwrap().to_string(),
            "(helper helper (helper counter) (helper 10 3) \
             (helper (quasiquote (counter (unquote (counter 10))))))"
        );
    }
}

#[cfg(test)]
mod set_after_compile_tests {
    use crate::steel_vm::engine::Engine;

    fn engine() -> Engine {
        #[cfg(feature = "jit2")]
        crate::steel_vm::vm::jit::settle_background_compiles(
            crate::steel_vm::vm::jit::jit_background_enabled(),
        );
        Engine::new()
    }

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    const WARM: &str = "(define (warm n) (if (= n 0) 0 (begin (g 1) (warm (- n 1)))))
                        (warm 2000)";

    #[test]
    fn tail_call_to_a_global_set_later() {
        let mut engine = engine();
        run(&mut engine, "(define (f x) (+ x 1))");
        run(&mut engine, "(define (g x) (f x))");
        run(&mut engine, WARM);
        run(&mut engine, "(set! f (lambda (x) 0))");
        assert_eq!(run(&mut engine, "(g 5)"), "0");
    }

    #[test]
    fn call_to_a_global_set_later() {
        let mut engine = engine();
        run(&mut engine, "(define (f x) (+ x 1))");
        run(&mut engine, "(define (g x) (+ 100 (f x)))");
        run(&mut engine, WARM);
        run(&mut engine, "(set! f (lambda (x) 0))");
        assert_eq!(run(&mut engine, "(g 5)"), "100");
    }

    #[test]
    fn call_to_a_variadic_global_set_later() {
        let mut engine = engine();
        run(&mut engine, "(define (f x . rest) (+ x 1))");
        run(&mut engine, "(define (g x) (+ 100 (f x)))");
        run(&mut engine, WARM);
        run(&mut engine, "(set! f (lambda (x . rest) 0))");
        assert_eq!(run(&mut engine, "(g 5)"), "100");
    }

    #[test]
    fn struct_function_set_later() {
        let mut engine = engine();
        run(&mut engine, "(struct point (x y)) (define p (point 1 2))");
        run(
            &mut engine,
            "(define (g x) (+ x (point-x p))) (define (h x) (point-x p))",
        );
        run(&mut engine, WARM);
        run(&mut engine, "(h 1) (h 1)");
        run(&mut engine, "(set! point-x (lambda (p) 40))");
        assert_eq!(run(&mut engine, "(list (g 2) (h 2))"), "(42 40)");
    }

    // Past the speculation limit the caller is compiled without the guard.
    #[test]
    fn global_set_many_times() {
        let mut engine = engine();
        run(&mut engine, "(define (f x) x)");
        run(&mut engine, "(define (g x) (+ 0 (f x)))");
        run(&mut engine, WARM);
        let mut expected = Vec::new();
        let mut src = String::from("(define results '())");
        for i in 0..150 {
            src.push_str(&format!(
                " (set! f (lambda (x) {i})) (warm 3) (set! results (cons (g 1) results))"
            ));
            expected.push(i.to_string());
        }
        run(&mut engine, &src);
        expected.reverse();
        assert_eq!(
            run(&mut engine, "results"),
            format!("({})", expected.join(" "))
        );
    }

    // A module's own calls go to its own globals, which nothing outside it can
    // `set!`. The program's `f` is a separate global.
    #[test]
    fn module_calls_are_not_changed_by_a_programs_set() {
        let mut engine = engine();
        engine.register_steel_module(
            "test/set-module".to_string(),
            "(provide f g) (define (f x) (+ x 1)) (define (g x) (f x))".to_string(),
        );
        run(&mut engine, r#"(require "test/set-module")"#);
        run(&mut engine, WARM);
        // An imported variable can't be set, as in Racket
        assert!(engine.run("(set! f (lambda (x) 0))").is_err());
        assert_eq!(run(&mut engine, "(list (f 1) (g 1))"), "(2 2)");
    }
}

#[cfg(test)]
fn gc_collect(engine: &mut crate::steel_vm::engine::Engine) {
    engine.run("(#%gc-collect)").unwrap();
}

// TODO: We should be able to simplify this a lot, but this is an annoying way to
// make sure that we don't block on blocking FFI calls.
//
// in memory blocking calls are also victim to this, but less so, because you can
// pass immutable references to them, whereas all dylib calls are mutably referenced
// by default.
#[cfg(all(test, feature = "sync", feature = "dylibs"))]
mod ffi_borrowed_custom_value_tests {
    use crate::rvals::SteelVal;
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::ffi::{FFIModule, RegisterFFIFn};
    use crate::steel_vm::tests::gc_collect;
    use abi_stable::std_types::RBox;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::mpsc::channel;
    use std::time::Duration;

    steel_parser::process_state! {
        #[state(Host)]
        static STARTED: AtomicBool = AtomicBool::new(false);
    }
    steel_parser::process_state! {
        #[state(Host)]
        static RELEASE: AtomicBool = AtomicBool::new(false);
    }

    struct Blocker;

    impl crate::rvals::Custom for Blocker {}

    impl Blocker {
        fn wait(&mut self) {
            STARTED.store(true, Ordering::SeqCst);
            while !RELEASE.load(Ordering::SeqCst) {
                std::thread::sleep(Duration::from_millis(1));
            }
        }
    }

    #[test]
    fn collection_finishes_while_dylib_call_holds_its_argument() {
        let (done_tx, done_rx) = channel();

        std::thread::spawn(move || {
            let mut module = FFIModule::new("test/blocker");
            module
                .register_fn("make-blocker", || Blocker)
                .register_fn("blocker-wait!", Blocker::wait);

            let mut engine = Engine::new();
            engine.register_external_module(RBox::new(module)).unwrap();
            engine
                .run("(require-builtin test/blocker) (define blocker (make-blocker))")
                .unwrap();

            let blocker = engine.extract_value("blocker").unwrap();
            let SteelVal::BoxedFunction(wait) = engine.extract_value("blocker-wait!").unwrap()
            else {
                panic!("expected a boxed function");
            };

            let caller = std::thread::spawn(move || wait.func()(&[blocker]).unwrap());
            while !STARTED.load(Ordering::SeqCst) {
                std::thread::yield_now();
            }

            gc_collect(&mut engine);
            done_tx.send(()).unwrap();

            RELEASE.store(true, Ordering::SeqCst);
            caller.join().unwrap();
        });

        let finished = done_rx.recv_timeout(Duration::from_secs(20));
        RELEASE.store(true, Ordering::SeqCst);
        finished.expect("collection blocked on a value borrowed by a dylib call");
    }
}

#[cfg(all(test, feature = "sync", feature = "dylibs"))]
mod ffi_shared_receiver_tests {
    use crate::gc::shared::ShareableMut;
    use crate::rvals::{AsRefMutSteelVal, SteelVal};
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::ffi::{
        AsRefFFIVal, FFIArg, FFIBoxedDynFunction, FFIModule, FFIValue, FFIWrappedModule,
        HostRuntimeFunction, IntoFFIVal, RFn_TO, RegisterFFIFn, SHARED_RECEIVER,
    };
    use crate::steel_vm::tests::gc_collect;
    use abi_stable::sabi_trait::TD_CanDowncast;
    use abi_stable::std_types::{RArc, RBox, RBoxError, RResult, RSliceMut, RString};
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::sync::mpsc::{channel, RecvTimeoutError};
    use std::thread::JoinHandle;
    use std::time::Duration;

    struct Counter(AtomicUsize);

    impl crate::rvals::Custom for Counter {}

    impl Counter {
        fn get(&self) -> usize {
            self.0.load(Ordering::SeqCst)
        }

        fn add(&self, n: usize) -> usize {
            self.0.fetch_add(n, Ordering::SeqCst) + n
        }

        fn reset(&mut self) {
            *self.0.get_mut() = 0;
        }
    }

    fn counter_getter() -> FFIValue {
        let function = |args: RSliceMut<'static, FFIArg<'static>>| -> RResult<FFIValue, RBoxError> {
            let mut args = args.into_iter();
            match <Counter as AsRefFFIVal>::as_ref(args.next().unwrap()) {
                RResult::ROk(counter) => counter.get().into_ffi_val(),
                RResult::RErr(e) => RResult::RErr(e),
            }
        };

        FFIValue::BoxedFunction(RBox::new(FFIBoxedDynFunction {
            name: RString::from("counter-get"),
            arity: SHARED_RECEIVER,
            function: RFn_TO::from_ptr(RArc::new(function), TD_CanDowncast),
        }))
    }

    steel_parser::process_state! {
        #[state(Host)]
        static EXCLUSIVE_STARTED: AtomicBool = AtomicBool::new(false);
    }
    steel_parser::process_state! {
        #[state(Host)]
        static EXCLUSIVE_RELEASE: AtomicBool = AtomicBool::new(false);
    }

    #[derive(Default)]
    struct Blocker {
        started: AtomicBool,
        release: AtomicBool,
    }

    impl crate::rvals::Custom for Blocker {}

    impl Blocker {
        fn wait(&self) {
            self.started.store(true, Ordering::SeqCst);
            while !self.release.load(Ordering::SeqCst) {
                std::thread::sleep(Duration::from_millis(1));
            }
        }

        fn started(&self) -> bool {
            self.started.load(Ordering::SeqCst)
        }

        fn release(&self) {
            self.release.store(true, Ordering::SeqCst);
        }

        fn ping(&self) -> bool {
            true
        }

        fn poke(&mut self) -> bool {
            true
        }

        fn wait_exclusive(&mut self) {
            EXCLUSIVE_STARTED.store(true, Ordering::SeqCst);
            while !EXCLUSIVE_RELEASE.load(Ordering::SeqCst) {
                std::thread::sleep(Duration::from_millis(1));
            }
        }

        fn call_with(&self, function: HostRuntimeFunction) -> bool {
            function.call(RSliceMut::from_mut_slice(&mut [])).is_ok()
        }
    }

    struct HostOnly;

    impl crate::rvals::Custom for HostOnly {}

    fn module() -> RBox<FFIModule> {
        let mut module = FFIModule::new("test/shared");
        module
            .register_fn("make-counter", || Counter(AtomicUsize::new(0)))
            .register_fn("counter-get", Counter::get)
            .register_fn("counter-add!", Counter::add)
            .register_fn("counter-reset!", Counter::reset)
            .register_fn("counter-getter", counter_getter)
            .register_fn("make-blocker", Blocker::default)
            .register_fn("blocker-wait", Blocker::wait)
            .register_fn("blocker-started?", Blocker::started)
            .register_fn("blocker-release!", Blocker::release)
            .register_fn("blocker-ping", Blocker::ping)
            .register_fn("blocker-poke!", Blocker::poke)
            .register_fn("blocker-wait-exclusive!", Blocker::wait_exclusive)
            .register_fn("blocker-call-with", Blocker::call_with);

        RBox::new(module)
    }

    fn engine() -> Engine {
        let mut engine = Engine::new();
        engine.register_external_module(module()).unwrap();
        engine.run("(require-builtin test/shared)").unwrap();
        engine
    }

    fn engine_with_old_module() -> Engine {
        let module = FFIWrappedModule::new(module(), Some(usize::MAX))
            .unwrap()
            .build();

        let mut engine = Engine::new();
        engine.register_module(module);
        engine.run("(require-builtin test/shared)").unwrap();
        engine
    }

    fn boxed(engine: &mut Engine, name: &str) -> SteelVal {
        engine.extract_value(name).unwrap()
    }

    fn call(function: &SteelVal, args: &[SteelVal]) -> crate::rvals::Result<SteelVal> {
        let SteelVal::BoxedFunction(function) = function else {
            panic!("expected a boxed function");
        };
        function.func()(args)
    }

    fn call_on(engine: &mut Engine, name: &str, value: &SteelVal) -> bool {
        call(&boxed(engine, name), &[value.clone()]).is_ok()
    }

    fn spawn_call_on(engine: &mut Engine, name: &str, value: &SteelVal) -> JoinHandle<bool> {
        let function = boxed(engine, name);
        let value = value.clone();
        std::thread::spawn(move || call(&function, &[value]).is_ok())
    }

    fn eval(engine: &mut Engine, expr: &str) -> SteelVal {
        engine.run(expr.to_string()).unwrap().pop().unwrap()
    }

    fn with_timeout<T: Send + 'static>(test: impl FnOnce() -> T + Send + 'static) -> T {
        let (done_tx, done_rx) = channel();
        std::thread::spawn(move || done_tx.send(test()).unwrap());
        match done_rx.recv_timeout(Duration::from_secs(20)) {
            Ok(result) => result,
            Err(RecvTimeoutError::Timeout) => {
                panic!("blocked on a value borrowed over the ffi boundary")
            }
            Err(RecvTimeoutError::Disconnected) => panic!("the test thread panicked"),
        }
    }

    fn wait_until(condition: impl Fn() -> bool) {
        while !condition() {
            // Yielding let this test be more predictable than sleeping for a ms
            // for some reason
            std::thread::yield_now();
        }
    }

    fn count_errors(
        threads: usize,
        iterations: usize,
        f: impl Fn(usize) -> crate::rvals::Result<SteelVal> + Sync,
    ) -> usize {
        std::thread::scope(|scope| {
            let handles: Vec<_> = (0..threads)
                .map(|index| {
                    let f = &f;
                    scope.spawn(move || (0..iterations).filter(|_| f(index).is_err()).count())
                })
                .collect();

            handles.into_iter().map(|x| x.join().unwrap()).sum()
        })
    }

    fn hammer(mut engine: Engine, get: SteelVal) {
        let counter = eval(&mut engine, "(make-counter)");
        let add = boxed(&mut engine, "counter-add!");

        let errors = count_errors(4, 50_000, |_| {
            call(&add, &[counter.clone(), SteelVal::IntV(1)])?;
            call(&get, &[counter.clone()])
        });

        assert_eq!(errors, 0);
        assert_eq!(call(&get, &[counter]).unwrap(), SteelVal::IntV(200_000));
    }

    fn make_blocker(engine: &mut Engine) -> SteelVal {
        engine.run("(define blocker (make-blocker))").unwrap();
        boxed(engine, "blocker")
    }

    fn hold_shared(engine: &mut Engine, blocker: &SteelVal) -> JoinHandle<bool> {
        let holder = spawn_call_on(engine, "blocker-wait", blocker);
        let started = boxed(engine, "blocker-started?");
        wait_until(|| call(&started, &[blocker.clone()]).unwrap() == SteelVal::BoolV(true));
        holder
    }

    fn wait_for_queued_writer(blocker: &SteelVal) {
        let SteelVal::Custom(lock) = blocker else {
            panic!("expected a custom value");
        };
        wait_until(|| lock.try_read().is_err());
    }

    #[test]
    fn threads_share_a_value_through_ref_methods() {
        let mut engine = engine();
        let get = boxed(&mut engine, "counter-get");
        hammer(engine, get);
    }

    #[test]
    fn threads_share_a_value_through_the_old_module_loader() {
        let mut engine = engine_with_old_module();
        let get = boxed(&mut engine, "counter-get");
        hammer(engine, get);
    }

    #[test]
    fn threads_share_a_value_through_a_returned_function() {
        let mut engine = engine();
        let get = eval(&mut engine, "(counter-getter)");
        hammer(engine, get);
    }

    #[test]
    fn the_flag_does_not_show_in_the_arity() {
        let mut engine = engine();
        let get = boxed(&mut engine, "counter-get");
        let returned = eval(&mut engine, "(counter-getter)");

        for function in [get, returned] {
            let SteelVal::BoxedFunction(function) = function else {
                panic!("expected a boxed function");
            };
            assert_eq!(function.get_arity(), Some(0));
        }

        let FFIValue::BoxedFunction(function) = counter_getter() else {
            unreachable!()
        };
        assert_eq!(format!("{:?}", function), "#<counter-get:0>");
    }

    #[test]
    fn a_by_value_argument_still_borrows_exclusively() {
        let mut engine = engine();
        engine.run("(define c (make-counter))").unwrap();

        let error = engine.run("(counter-add! c c)").unwrap_err().to_string();
        assert!(error.contains("borrowed"), "{}", error);

        engine.run("(counter-reset! c)").unwrap();
        assert_eq!(eval(&mut engine, "(counter-get c)"), SteelVal::IntV(0));
    }

    #[test]
    fn readers_and_writers_on_one_value_never_fail() {
        let mut engine = engine();
        let counter = eval(&mut engine, "(make-counter)");
        let get = boxed(&mut engine, "counter-get");
        let add = boxed(&mut engine, "counter-add!");
        let reset = boxed(&mut engine, "counter-reset!");

        let errors = count_errors(5, 20_000, |index| match index {
            0 => call(&reset, &[counter.clone()]),
            1 => call(&add, &[counter.clone(), SteelVal::IntV(1)]),
            _ => call(&get, &[counter.clone()]),
        });

        assert_eq!(errors, 0);
    }

    #[test]
    fn an_exclusive_borrow_waits_for_shared_ones() {
        let result = with_timeout(|| {
            let mut engine = engine();
            let blocker = make_blocker(&mut engine);
            let reader = hold_shared(&mut engine, &blocker);
            let writer = spawn_call_on(&mut engine, "blocker-poke!", &blocker);
            wait_for_queued_writer(&blocker);

            let shared = call_on(&mut engine, "blocker-ping", &blocker);
            gc_collect(&mut engine);
            let early = writer.is_finished();

            call_on(&mut engine, "blocker-release!", &blocker);
            reader.join().unwrap();

            (shared, early, writer.join().unwrap())
        });

        assert_eq!(result, (true, false, true));
    }

    #[test]
    fn a_shared_borrow_waits_for_an_exclusive_one() {
        let result = with_timeout(|| {
            let mut engine = engine();
            let blocker = make_blocker(&mut engine);
            let writer = spawn_call_on(&mut engine, "blocker-wait-exclusive!", &blocker);
            wait_until(|| EXCLUSIVE_STARTED.load(Ordering::SeqCst));
            let reader = spawn_call_on(&mut engine, "blocker-ping", &blocker);

            std::thread::sleep(Duration::from_millis(100));
            gc_collect(&mut engine);
            let early = reader.is_finished();

            EXCLUSIVE_RELEASE.store(true, Ordering::SeqCst);
            writer.join().unwrap();

            (early, reader.join().unwrap())
        });

        assert_eq!(result, (false, true));
    }

    #[test]
    fn a_waiting_writer_does_not_block_shared_borrows() {
        let result = with_timeout(|| {
            let mut engine = engine();
            let blocker = make_blocker(&mut engine);
            let reader = hold_shared(&mut engine, &blocker);
            let writer = {
                let blocker = blocker.clone();
                std::thread::spawn(move || {
                    <HostOnly as AsRefMutSteelVal>::as_mut_ref(&blocker).is_ok()
                })
            };
            wait_for_queued_writer(&blocker);

            let shared = call_on(&mut engine, "blocker-ping", &blocker);
            gc_collect(&mut engine);

            call_on(&mut engine, "blocker-release!", &blocker);
            reader.join().unwrap();

            (shared, writer.join().unwrap())
        });

        assert_eq!(result, (true, false));
    }

    #[test]
    fn a_borrowed_value_can_reenter_through_the_host() {
        let result = with_timeout(|| {
            let mut engine = engine();
            eval(
                &mut engine,
                "(require-builtin steel/ffi)
                 (define b (make-blocker))
                 (list (blocker-call-with b (function->ffi-function (lambda () (blocker-ping b))))
                       (blocker-call-with b (function->ffi-function (lambda () (blocker-poke! b))))
                       (blocker-poke! b))",
            )
            .to_string()
        });

        assert_eq!(result, "(#true #false #true)");
    }
}

#[cfg(test)]
mod source_gc_tests {
    use crate::steel_vm::{builtin::BuiltInModule, engine::Engine, register_fn::RegisterFn};

    #[test]
    fn required_module_survives_sources_gc() {
        let mut engine = Engine::new();
        let mut module = BuiltInModule::new("#%test/builtin");
        module.register_fn("one", || 1);
        engine.register_module(module);
        engine.register_steel_module(
            "reexport".to_string(),
            "(require-builtin #%test/builtin) (provide one)".to_string(),
        );
        let program = format!("(require \"reexport\")\n;{}", "x".repeat(1 << 20));
        for _ in 0..10 {
            engine.compile_and_run_raw_program(program.clone()).unwrap();
        }
    }
}

#[cfg(test)]
mod unified_require_tests {
    use crate::steel_vm::{builtin::BuiltInModule, engine::Engine, register_fn::RegisterFn};

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    fn with_host_module() -> Engine {
        let mut engine = Engine::new();
        let mut module = BuiltInModule::new("host/greet");
        module.register_fn("greet", |name: String| format!("hi {name}"));
        module.register_fn("shout", |name: String| name.to_uppercase());
        engine.register_module(module);
        engine
    }

    #[test]
    fn require_finds_a_rust_module() {
        let mut engine = with_host_module();
        assert_eq!(
            run(&mut engine, "(require \"host/greet\") (greet \"steel\")"),
            "\"hi steel\""
        );
    }

    #[test]
    fn require_specs_work_on_a_rust_module() {
        let mut engine = with_host_module();
        assert_eq!(
            run(
                &mut engine,
                "(require (prefix-in g. \"host/greet\"))
                 (require (only-in \"host/greet\" shout))
                 (require (rename-in \"host/greet\" [greet hello]))
                 (list (g.greet \"a\") (shout \"b\") (hello \"c\"))"
            ),
            "(\"hi a\" \"B\" \"hi c\")"
        );
        // only-in leaves the rest out
        let mut engine = with_host_module();
        assert!(engine
            .compile_and_run_raw_program(
                "(require (only-in \"host/greet\" shout)) (greet \"a\")".to_string()
            )
            .is_err());
    }

    #[test]
    fn require_of_a_rust_module_from_a_module() {
        let mut engine = with_host_module();
        engine.register_steel_module(
            "uses-greet".to_string(),
            "(require \"host/greet\") (provide greet-twice) (define (greet-twice x) (greet (greet x)))"
                .to_string(),
        );
        assert_eq!(
            run(&mut engine, "(require \"uses-greet\") (greet-twice \"x\")"),
            "\"hi hi x\""
        );
    }

    #[test]
    fn require_builtin_falls_back_to_a_steel_module() {
        // No Rust module by this name, so the Steel one stands in
        let mut engine = Engine::new();
        engine.register_steel_module(
            "stand-in/greet".to_string(),
            "(provide greet) (define (greet name) (string-append \"hey \" name))".to_string(),
        );
        assert_eq!(
            run(
                &mut engine,
                "(require-builtin stand-in/greet) (greet \"a\")"
            ),
            "\"hey a\""
        );
        assert_eq!(
            run(
                &mut engine,
                "(require-builtin stand-in/greet as s.) (s.greet \"b\")"
            ),
            "\"hey b\""
        );
    }

    #[test]
    fn require_builtin_prefers_the_rust_module() {
        let mut engine = with_host_module();
        engine.register_steel_module(
            "host/greet".to_string(),
            "(provide greet) (define (greet name) \"steel\")".to_string(),
        );
        assert_eq!(
            run(&mut engine, "(require-builtin host/greet) (greet \"a\")"),
            "\"hi a\""
        );
    }

    #[test]
    fn require_builtin_of_a_missing_module_is_an_error() {
        let mut engine = Engine::new();
        let err = engine
            .compile_and_run_raw_program("(require-builtin no/such-module)".to_string())
            .unwrap_err()
            .to_string();
        assert!(err.contains("no/such-module"), "{err}");
    }
}

#[cfg(test)]
mod globals_since_tests {
    use crate::steel_vm::engine::Engine;

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    #[test]
    fn lists_what_an_eval_string_defined() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(let ([mark (global-mark)])
                   (eval-string \"(define (greet) 'hi) (define answer 42)\")
                   (eval-string \"(define greet 1)\")
                   (globals-since mark))"
            ),
            "(greet answer)"
        );
    }

    #[test]
    fn lists_names_from_macros_and_requires() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "w3/lib".to_string(),
            "(provide lib-fn) (define (lib-fn) 1) (define hidden 2)".to_string(),
        );
        assert_eq!(
            run(
                &mut engine,
                "(let ([mark (global-mark)])
                   (eval-string \"(define-syntax make (syntax-rules () [(_ n) (define n 1)]))
                                  (make from-macro)
                                  (require (prefix-in w3. \\\"w3/lib\\\"))\")
                   (globals-since mark))"
            ),
            "(from-macro w3.lib-fn)"
        );
    }

    #[test]
    fn a_mark_from_an_earlier_input() {
        let mut engine = Engine::new();
        run(&mut engine, "(define old 1)");
        run(&mut engine, "(define mark (global-mark))");
        run(&mut engine, "(define old 2) (define new 3)");
        assert_eq!(run(&mut engine, "(globals-since mark)"), "(new)");
    }

    #[test]
    fn zero_lists_what_readable_globals_does() {
        let mut engine = Engine::new();
        run(&mut engine, "(define (mine) 1)");
        let listed = run(&mut engine, "(globals-since 0)");
        let expected: Vec<String> = engine
            .readable_globals(0)
            .iter()
            .map(|x| x.resolve().to_string())
            .collect();
        assert_eq!(listed, format!("({})", expected.join(" ")));
        assert!(expected.iter().any(|x| x == "mine"));
        assert!(!expected
            .iter()
            .any(|x| x.starts_with('#') || x.starts_with("__module")));
    }

    #[test]
    fn rejects_a_negative_mark() {
        let mut engine = Engine::new();
        let err = engine
            .compile_and_run_raw_program("(globals-since -1)".to_string())
            .unwrap_err()
            .to_string();
        assert!(err.contains("globals-since"), "{err}");
    }
}

#[cfg(test)]
mod module_exports_tests {
    use crate::steel_vm::{builtin::BuiltInModule, engine::Engine, register_fn::RegisterFn};

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    fn error(engine: &mut Engine, src: &str) -> String {
        engine
            .compile_and_run_raw_program(src.to_string())
            .unwrap_err()
            .to_string()
    }

    // The repository's cogs, as a search directory
    fn with_cogs() -> Engine {
        let mut engine = Engine::new();
        engine.add_search_directory(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../cogs"),
        );
        engine
    }

    #[test]
    fn finds_a_module_through_the_search_directories() {
        let mut engine = with_cogs();
        assert_eq!(
            run(
                &mut engine,
                "(require \"sorting/quick-sort.scm\")
                 (list (module->exports \"sorting/quick-sort.scm\")
                       (module->exports \"sorting/quick-sort\"))"
            ),
            "((quicksort) (quicksort))"
        );
    }

    #[test]
    fn a_module_not_loaded_is_an_error() {
        // Found, but nothing required it, and module->exports doesn't load it
        let mut engine = with_cogs();
        let err = error(&mut engine, "(module->exports \"http/chars.scm\")");
        assert!(err.contains("is not loaded"), "{err}");
        assert!(engine
            .compile_and_run_raw_program("(module->exports \"http/chars.scm\")".to_string())
            .is_err());
    }

    #[test]
    fn a_module_that_does_not_exist_is_an_error() {
        let mut engine = Engine::new();
        let err = error(&mut engine, "(module->exports \"no/such/module.scm\")");
        assert!(err.contains("Module not found"), "{err}");
    }

    #[test]
    fn registered_and_rust_modules() {
        let mut engine = Engine::new();
        engine.register_steel_module(
            "w31/lib".to_string(),
            "(provide lib-fn) (define (lib-fn) 1) (define hidden 2)".to_string(),
        );
        let mut module = BuiltInModule::new("w31/host");
        module.register_fn("shout", |x: String| x.to_uppercase());
        module.register_fn("greet", |x: String| x);
        engine.register_module(module);
        assert_eq!(
            run(
                &mut engine,
                "(require \"w31/lib\")
                 (list (module->exports \"w31/lib\") (module->exports \"w31/host\"))"
            ),
            "((lib-fn) (greet shout))"
        );
        // A registered Steel module nothing required isn't loaded either
        engine.register_steel_module(
            "w31/unused".to_string(),
            "(provide x) (define x 1)".to_string(),
        );
        let err = error(&mut engine, "(module->exports \"w31/unused\")");
        assert!(err.contains("is not loaded"), "{err}");
    }
}

#[cfg(test)]
mod futures_tests {
    use crate::steel_vm::engine::Engine;
    use crate::steel_vm::register_fn::RegisterFn;

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    fn error(engine: &mut Engine, src: &str) -> String {
        engine
            .compile_and_run_raw_program(src.to_string())
            .unwrap_err()
            .to_string()
    }

    #[test]
    fn future_poll_tells_pending_from_false() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define pending (list 'pending))
                 (define waiting (make-completer))
                 (list (future-poll (ready-future #f) pending)
                       (eq? (future-poll (completer-future waiting) pending) pending)
                       (future-ready? (ready-future #f))
                       (poll! (ready-future #f)))"
            ),
            "(#false #true #true #false)"
        );
    }

    #[test]
    fn block_on_times_out_then_gets_the_value() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define c (make-completer))
                 (define f (completer-future c))
                 (define first (block-on f 20 'timed-out))
                 (complete! c 'done)
                 (list first (block-on f) (block-on f 20 'timed-out) (eq? f (completer-future c)))"
            ),
            "(timed-out done done #true)"
        );
    }

    #[test]
    fn block_on_is_woken_by_another_thread() {
        let mut engine = Engine::new();
        let start = std::time::Instant::now();
        assert_eq!(
            run(
                &mut engine,
                "(require-builtin steel/time)
                 (define c (make-completer))
                 (spawn-native-thread (lambda () (time/sleep-ms 50) (complete! c 'from-thread)))
                 (block-on (completer-future c) 5000 'timed-out)"
            ),
            "from-thread"
        );
        assert!(start.elapsed() < std::time::Duration::from_secs(4));
    }

    #[test]
    fn completing_twice_and_failing() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define c (make-completer))
                 (list (completer? c) (completer-done? c) (complete! c 1) (complete! c 2)
                       (completer-done? c) (block-on (completer-future c)))"
            ),
            "(#true #false #true #false #true 1)"
        );
        let err = error(
            &mut engine,
            "(define e (make-completer))
             (complete-with-error! e \"it broke\")
             (block-on (completer-future e))",
        );
        assert!(err.contains("it broke"), "{err}");
        let err = error(&mut engine, "(block-on (failed-future \"no luck\"))");
        assert!(err.contains("no luck"), "{err}");
    }

    #[test]
    fn a_dropped_completer_fails_its_future() {
        let mut engine = Engine::new();
        let err = error(
            &mut engine,
            "(define f ((lambda () (completer-future (make-completer)))))
             (block-on f 2000 'timed-out)",
        );
        assert!(err.contains("dropped before completing"), "{err}");
    }

    #[test]
    fn forwarding_to_a_channel() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define ch (channels/new))
                 (define tx (channels-sender ch))
                 (define rx (channels-receiver ch))
                 (define late (make-completer))
                 (future-forward! (completer-future late) tx 'late)
                 (future-forward! (ready-future 1) tx 'first)
                 (future-forward! (failed-future \"bad\") tx 'failed)
                 (define got (list (channel/recv rx) (channel/recv rx)))
                 (complete! late 'finally)
                 (define last (channel/recv rx))
                 (future-forward! (ready-future 2) tx)
                 (list (map car got)
                       (Ok->value (cdr (car (filter (lambda (x) (equal? (car x) 'first)) got))))
                       (Err? (cdr (car (filter (lambda (x) (equal? (car x) 'failed)) got))))
                       last
                       (channel/recv rx))"
            )
            .replace("(failed first)", "(first failed)"),
            "((first failed) 1 #true (late . (Ok finally)) (Ok 2))"
        );
        let err = error(&mut engine, "(future-forward! (ready-future 1) 10)");
        assert!(err.contains("sending end of a channel"), "{err}");
    }

    #[test]
    fn spawn_future_runs_on_a_thread() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(require \"steel/async\")
                 (block-on (spawn-future (lambda () (+ 1 2))))"
            ),
            "3"
        );
        let err = error(
            &mut engine,
            "(block-on (spawn-future (lambda () (error \"thread failed\"))))",
        );
        assert!(err.contains("thread failed"), "{err}");
    }

    #[test]
    fn a_waiting_value_survives_a_collection() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define c (make-completer))
                 (define f (completer-future c))
                 (complete! c (let ([b (box (list 1 2))]) (set-box! b (list 3 4)) b))
                 (set! c #f)
                 (#%gc-collect)
                 (unbox (block-on f))"
            ),
            "(3 4)"
        );
    }

    // A future that holds up the executor thread while it's polled
    fn register_stall(engine: &mut Engine) {
        use crate::gc::Gc;
        use crate::rvals::{FutureResult, SteelVal};
        engine.register_fn("stall-executor", || {
            SteelVal::FutureV(Gc::new(FutureResult::new(Box::pin(async {
                std::thread::sleep(std::time::Duration::from_millis(300));
                Ok(SteelVal::Void)
            }))))
        });
    }

    #[test]
    fn a_forwarded_value_survives_a_collection_before_it_is_sent() {
        let mut engine = Engine::new();
        register_stall(&mut engine);
        // Once the completer is dropped, its value is held only by the forwarded future, which
        // the executor can't send yet
        assert_eq!(
            run(
                &mut engine,
                "(define ch (channels/new))
                 (define tx (channels-sender ch))
                 (define rx (channels-receiver ch))
                 (future-forward! (stall-executor) tx 'stall)
                 (define c (make-completer))
                 (future-forward! (completer-future c) tx 'value)
                 (complete! c (let ([b (box (list 1 2))]) (set-box! b (list 3 4)) b))
                 (set! c #f)
                 (#%gc-collect)
                 (define got (list (channel/recv rx) (channel/recv rx)))
                 (unbox (Ok->value (cdr (car (filter (lambda (x) (equal? (car x) 'value)) got)))))"
            ),
            "(3 4)"
        );
    }

    #[test]
    fn a_panicking_future_is_forwarded_as_an_error() {
        use crate::gc::Gc;
        use crate::rvals::{FutureResult, SteelVal};
        let mut engine = Engine::new();
        engine.register_fn("panicking-future", || {
            SteelVal::FutureV(Gc::new(FutureResult::new(Box::pin(async {
                panic!("a future panicking on purpose")
            }))))
        });
        assert_eq!(
            run(
                &mut engine,
                "(define ch (channels/new))
                 (define tx (channels-sender ch))
                 (define rx (channels-receiver ch))
                 (future-forward! (panicking-future) tx 'panicked)
                 (define first (channel/recv rx))
                 ;; The executor is still running
                 (future-forward! (ready-future 1) tx 'after)
                 (list (car first) (Err? (cdr first)) (channel/recv rx))"
            ),
            "(panicked #true (after . (Ok 1)))"
        );
    }
}

#[cfg(test)]
mod custom_port_tests {
    use crate::steel_vm::engine::Engine;

    fn run(engine: &mut Engine, src: &str) -> String {
        let values = engine.compile_and_run_raw_program(src.to_string()).unwrap();
        values.last().unwrap().to_string()
    }

    fn error(engine: &mut Engine, src: &str) -> String {
        engine
            .compile_and_run_raw_program(src.to_string())
            .unwrap_err()
            .to_string()
    }

    // An input port giving out `chunks` (byte vectors) one per read-in
    const CHUNKED: &str = "
        (define closes 0)
        (define (chunked-port chunks)
          (make-input-port 'chunks
                           (lambda (buffer)
                             (if (null? chunks)
                                 (eof-object)
                                 (let ([next (car chunks)])
                                   (set! chunks (cdr chunks))
                                   (bytes-copy! buffer 0 next)
                                   (bytes-length next))))
                           #f
                           (lambda () (set! closes (+ closes 1)))))";

    #[test]
    fn reading_across_chunks() {
        let mut engine = Engine::new();
        run(&mut engine, CHUNKED);
        // "αβ" split in the middle of β
        assert_eq!(
            run(
                &mut engine,
                "(define in (chunked-port (list (string->bytes \"hel\") (string->bytes \"lo\\nwo\")
                                                (string->bytes \"rld\\nα\") (bytes #xce) (bytes #xb2))))
                 (list (peek-char in) (read-line in) (read-char in) (read-line in)
                       (read-port-to-string in) (eof-object? (read-char in)))"
            ),
            "(#\\h \"hello\" #\\w \"orld\" \"αβ\" #true)"
        );
        assert_eq!(
            run(
                &mut engine,
                "(define in2 (chunked-port (list (string->bytes \"(a b) 4\") (string->bytes \"2 x\"))))
                 (list (read in2) (read in2) (read-bytes 2 in2) (eof-object? (read-byte in2)))"
            ),
            "((a b) 42 #u8(#x20 #x78) #true)"
        );
    }

    #[test]
    fn closing_calls_close_once() {
        let mut engine = Engine::new();
        run(&mut engine, CHUNKED);
        assert_eq!(
            run(
                &mut engine,
                "(define in (chunked-port '()))
                 (close-port in)
                 (close-input-port in)
                 (list closes (input-port? in) in)"
            ),
            "(1 #false #<input-port:chunks>)"
        );
    }

    #[test]
    fn bad_read_in_results_and_peek() {
        let mut engine = Engine::new();
        let err = error(
            &mut engine,
            "(read-char (make-input-port 'bad (lambda (buffer) 0) #f #f))",
        );
        assert!(
            err.contains("read-in: expected the number of bytes"),
            "{err}"
        );
        let err = error(
            &mut engine,
            "(read-char (make-input-port 'bad (lambda (buffer) 99999) #f #f))",
        );
        assert!(err.contains("more than the 4096 bytes"), "{err}");
        let err = error(
            &mut engine,
            "(make-input-port 'bad (lambda (buffer) 0) (lambda (b s e) 0) #f)",
        );
        assert!(err.contains("peek must be #f"), "{err}");
    }

    // An output port collecting what write-out gets, as a string, taking at most `most` bytes
    // per call
    const COLLECTING: &str = "
        (define seen \"\")
        (define flushes 0)
        (define closes 0)
        (define (collecting-port most)
          (make-output-port 'log
                            #f
                            (lambda (bytes start end non-block? enable-break?)
                              (if (= start end)
                                  (set! flushes (+ flushes 1))
                                  (let ([taken (min most (- end start))])
                                    (set! seen (string-append seen (bytes->string/utf-8 bytes #f start (+ start taken))))
                                    taken)))
                            (lambda () (set! closes (+ closes 1)))))";

    #[test]
    fn writing_to_an_output_port() {
        let mut engine = Engine::new();
        run(&mut engine, COLLECTING);
        assert_eq!(
            run(
                &mut engine,
                "(define out (collecting-port 1000))
                 (display '(1 \"two\" #\\3) out)
                 (write \"q\" out)
                 (newline out)
                 (write-char #\\λ out)
                 (write-string \"str\" out)
                 (write-bytes (bytes 65 66) out)
                 (write-byte 67 out)
                 (parameterize ([current-output-port out]) (displayln \"via parameter\"))
                 (flush-output-port out)
                 (close-port out)
                 (close-output-port out)
                 (list seen flushes closes (output-port? out) out)"
            ),
            "(\"(1 two 3)\\\"q\\\"\\nλstrABCvia parameter\\n\" 1 1 #false #<output-port:log>)"
        );
    }

    #[test]
    fn read_bytes_waits_for_the_amount() {
        let mut engine = Engine::new();
        run(&mut engine, CHUNKED);
        assert_eq!(
            run(
                &mut engine,
                "(define in (chunked-port (list (string->bytes \"ab\") (string->bytes \"cd\") (string->bytes \"ef\"))))
                 (define buf (make-bytes 3 0))
                 (list (read-bytes 3 in) (read-bytes! buf in) buf (read-bytes 5 in) (eof-object? (read-bytes 1 in)))"
            ),
            "(#u8(#x61 #x62 #x63) 3 #u8(#x64 #x65 #x66) #<eof> #true)"
                .replace("#<eof>", &run(&mut engine, "(eof-object)"))
        );
    }

    #[test]
    fn a_close_that_raises_still_closes_the_port() {
        let mut engine = Engine::new();
        run(&mut engine, COLLECTING);
        assert_eq!(
            run(
                &mut engine,
                "(define calls 0)
                 (define out (make-output-port 'raising #f (lambda (b s e n? e?) #t)
                                               (lambda () (set! calls (+ calls 1)) (error \"close failed\"))))
                 (define raised (with-handler (lambda (err) (string-contains? (error-object-message err) \"close failed\")) (close-port out)))
                 (close-port out)
                 (list raised calls (output-port? out))"
            ),
            "(#true 1 #false)"
        );
    }

    #[test]
    fn closing_or_flushing_the_wrong_way_does_nothing() {
        let mut engine = Engine::new();
        run(&mut engine, COLLECTING);
        run(&mut engine, CHUNKED);
        let err = error(
            &mut engine,
            "(define out (collecting-port 1000)) (close-input-port out)",
        );
        assert!(err.contains("expected an input port"), "{err}");
        let err = error(&mut engine, "(close-output-port (chunked-port '()))");
        assert!(err.contains("expected an output port"), "{err}");
        let err = error(&mut engine, "(flush-output-port (chunked-port '()))");
        assert!(err.contains("expected an open output port"), "{err}");
        assert_eq!(
            run(
                &mut engine,
                "(close-output-port out)
                 (list closes (output-port? out))"
            ),
            "(1 #false)"
        );
    }

    #[test]
    fn write_out_taking_a_byte_at_a_time() {
        let mut engine = Engine::new();
        run(&mut engine, COLLECTING);
        assert_eq!(
            run(
                &mut engine,
                "(define out (collecting-port 1))
                 (write-string \"abc\" out)
                 seen"
            ),
            "\"abc\""
        );
        let err = error(
            &mut engine,
            "(write-string \"x\" (make-output-port 'bad #f (lambda (b s e n? e?) 0) #f))",
        );
        assert!(
            err.contains("write-out: expected the number of bytes"),
            "{err}"
        );
    }

    #[test]
    fn procedures_survive_a_collection() {
        let mut engine = Engine::new();
        assert_eq!(
            run(
                &mut engine,
                "(define in
                   (let ([source (box (list (string->bytes \"kept\")))])
                     (make-input-port 'boxed
                                      (lambda (buffer)
                                        (if (null? (unbox source))
                                            (eof-object)
                                            (let ([next (car (unbox source))])
                                              (set-box! source (cdr (unbox source)))
                                              (bytes-copy! buffer 0 next)
                                              (bytes-length next))))
                                      #f
                                      #f)))
                 (#%gc-collect)
                 (read-port-to-string in)"
            ),
            "\"kept\""
        );
    }
}
