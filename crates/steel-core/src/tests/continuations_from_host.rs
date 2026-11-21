use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

fn int(engine: &Engine, name: &str) -> isize {
    match engine.extract_value(name).expect("the global is there") {
        SteelVal::IntV(n) => n,
        other => panic!("{name} is {other}"),
    }
}

fn call(engine: &mut Engine, name: &str, arguments: Vec<SteelVal>) -> SteelVal {
    let function = engine.extract_value(name).expect("the global is there");
    engine
        .call_function_with_args(function, arguments)
        .unwrap_or_else(|e| panic!("calling {name}: {e}"))
}

fn refused(engine: &mut Engine, name: &str, arguments: Vec<SteelVal>) -> String {
    let function = engine.extract_value(name).expect("the global is there");
    engine
        .call_function_with_args(function, arguments)
        .expect_err("the call is refused")
        .to_string()
}

/// Both what `call/cc` hands out and the bare continuation under it.
const CAPTURES: [&str; 2] = ["call/cc", "#%prim.call/cc"];

#[test]
fn one_kept_from_a_top_level_form_runs_the_rest_of_the_form() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                r#"
                (define kept #f)
                (define times 0)
                (define result (+ 1 ({capture} (lambda (k) (set! kept k) 1))))
                (set! times (+ times 1))
                "#
            ))
            .expect("the program runs");
        assert_eq!(int(&engine, "result"), 2);
        assert_eq!(int(&engine, "times"), 1);

        call(&mut engine, "kept", vec![SteelVal::IntV(10)]);
        assert_eq!(int(&engine, "result"), 11, "{capture}");

        call(&mut engine, "kept", vec![SteelVal::IntV(20)]);
        assert_eq!(int(&engine, "result"), 21, "{capture}");

        // The engine is as usable as before
        engine.run("(define after (+ result 1))").expect("it runs");
        assert_eq!(int(&engine, "after"), 22);
    }
}

#[test]
fn the_host_gets_what_the_form_came_to() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                r#"
                (define kept #f)
                (* 2 (+ 1 ({capture} (lambda (k) (set! kept k) 1))))
                "#
            ))
            .expect("the program runs");

        let result = call(&mut engine, "kept", vec![SteelVal::IntV(10)]);
        assert_eq!(result, SteelVal::IntV(22), "{capture}");
    }
}

#[test]
fn one_kept_from_an_earlier_call_runs_the_rest_of_that_call() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                r#"
                (define kept #f)
                (define seen '())
                (define (keep-one start)
                  (let ([v (+ start ({capture} (lambda (k) (set! kept k) 1)))])
                    (set! seen (cons v seen))
                    (* 2 v)))
                (define (seen-so-far) (length seen))
                "#
            ))
            .expect("the program runs");

        assert_eq!(
            call(&mut engine, "keep-one", vec![SteelVal::IntV(100)]),
            SteelVal::IntV(202)
        );
        assert_eq!(
            call(&mut engine, "kept", vec![SteelVal::IntV(5)]),
            SteelVal::IntV(210),
            "{capture}"
        );
        assert_eq!(
            call(&mut engine, "kept", vec![SteelVal::IntV(6)]),
            SteelVal::IntV(212),
            "{capture}"
        );
        assert_eq!(call(&mut engine, "seen-so-far", vec![]), SteelVal::IntV(3));

        // And the function still works from the start
        assert_eq!(
            call(&mut engine, "keep-one", vec![SteelVal::IntV(1)]),
            SteelVal::IntV(4)
        );
    }
}

#[test]
fn a_generator_can_be_driven_from_the_host() {
    let mut engine = Engine::new();
    engine
        .run(
            r#"
            (define resume #f)
            (define (count-up limit)
              (let loop ([i 0])
                (if (= i limit)
                    'done
                    (begin
                      (call/cc (lambda (k) (set! resume (lambda () (k #t))) i))
                      (loop (+ i 1))))))
            (define (next) (resume))
            "#,
        )
        .expect("the program runs");

    // The first call runs to the end, leaving each step's continuation
    // behind it. Each resume after that runs from the last step again.
    assert_eq!(
        call(&mut engine, "count-up", vec![SteelVal::IntV(3)]).to_string(),
        "done"
    );
    for _ in 0..5 {
        assert_eq!(call(&mut engine, "next", vec![]).to_string(), "done");
    }
}

#[test]
fn an_error_in_what_is_left_comes_back_to_the_host() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                r#"
                (define kept #f)
                (define (keep-one)
                  (car ({capture} (lambda (k) (set! kept k) (list 1)))))
                (define (handled)
                  (with-handler (lambda (e) 'handled)
                                (car ({capture} (lambda (k) (set! kept k) (list 1))))))
                "#
            ))
            .expect("the program runs");

        assert_eq!(call(&mut engine, "keep-one", vec![]), SteelVal::IntV(1));
        let message = refused(&mut engine, "kept", vec![SteelVal::IntV(5)]);
        assert!(message.contains("car"), "{capture}: {message}");

        // A handler that was around the capture is around it again
        assert_eq!(call(&mut engine, "handled", vec![]), SteelVal::IntV(1));
        assert_eq!(
            call(&mut engine, "kept", vec![SteelVal::IntV(5)]).to_string(),
            "handled",
            "{capture}"
        );

        assert_eq!(call(&mut engine, "keep-one", vec![]), SteelVal::IntV(1));
    }
}

#[test]
fn one_from_a_callback_of_a_builtin_is_refused() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                r#"
                (define kept #f)
                (define (keep-one)
                  (#%prim.transduce (list 1 2 3)
                                    (mapping (lambda (x) ({capture} (lambda (k) (set! kept k) x))))
                                    (into-list)))
                (keep-one)
                "#
            ))
            .expect("the program runs");

        let message = refused(&mut engine, "kept", vec![SteelVal::IntV(5)]);
        assert!(
            message.contains("native code that has returned"),
            "{capture}: {message}"
        );

        // Kept during a call from the host this time
        call(&mut engine, "keep-one", vec![]);
        let message = refused(&mut engine, "kept", vec![SteelVal::IntV(5)]);
        assert!(
            message.contains("native code that has returned"),
            "{capture}: {message}"
        );

        assert_eq!(call(&mut engine, "keep-one", vec![]).to_string(), "(1 2 3)");
    }
}

#[test]
fn the_wrong_number_of_arguments_is_refused() {
    let mut engine = Engine::new();
    engine
        .run(
            r#"
            (define kept #f)
            (define result (+ 1 (#%prim.call/cc (lambda (k) (set! kept k) 1))))
            "#,
        )
        .expect("the program runs");

    refused(&mut engine, "kept", vec![]);
    refused(
        &mut engine,
        "kept",
        vec![SteelVal::IntV(1), SteelVal::IntV(2)],
    );
    assert_eq!(int(&engine, "result"), 2);

    call(&mut engine, "kept", vec![SteelVal::IntV(10)]);
    assert_eq!(int(&engine, "result"), 11);
}

fn run_other_forms(engine: &mut Engine) {
    for i in 0..40 {
        engine
            .run(format!(
                "(define (other-{i} a b c)
                   (let loop ([i 0] [acc '()])
                     (if (= i 10) (list a b c acc) (loop (+ i 1) (cons (* i a) acc)))))
                 (other-{i} 1 2 3)"
            ))
            .expect("the program runs");
    }
}

const KEPT_UNDER_A_FRAME: &str = r#"
    (define kept #f)
    (define (id x) x)
    (define (capture-here) (id (#%prim.call/cc (lambda (k) (set! kept k) 1))))
    (define result (+ 1 (id (capture-here))))
"#;

#[test]
fn one_kept_past_many_other_forms_still_has_its_own_form_to_run() {
    for capture in CAPTURES {
        let mut engine = Engine::new();
        engine
            .run(format!(
                "(define kept #f)
                 (define result (+ 1 ({capture} (lambda (k) (set! kept k) 1))))"
            ))
            .expect("the program runs");
        run_other_forms(&mut engine);

        call(&mut engine, "kept", vec![SteelVal::IntV(10)]);
        assert_eq!(int(&engine, "result"), 11, "{capture}");
    }

    let mut engine = Engine::new();
    engine.run(KEPT_UNDER_A_FRAME).expect("the program runs");
    run_other_forms(&mut engine);

    call(&mut engine, "kept", vec![SteelVal::IntV(10)]);
    assert_eq!(int(&engine, "result"), 11);
}

#[test]
fn one_kept_past_many_other_forms_can_be_called_from_a_later_form() {
    let mut engine = Engine::new();
    engine.run(KEPT_UNDER_A_FRAME).expect("the program runs");
    run_other_forms(&mut engine);

    engine.run("(kept 10)").expect("the program runs");
    assert_eq!(int(&engine, "result"), 11);
}

#[test]
fn a_call_refused_for_its_arity_leaves_nothing_behind() {
    let mut engine = Engine::new();
    engine
        .run("(define (two a b) (+ a b)) (define (none) 5)")
        .expect("the program runs");

    for _ in 0..100 {
        refused(&mut engine, "two", vec![SteelVal::IntV(1)]);
    }

    assert_eq!(engine.virtual_machine.stack.len(), 0);
    assert_eq!(engine.virtual_machine.stack_frames.len(), 0);
    assert_eq!(call(&mut engine, "none", vec![]), SteelVal::IntV(5));
}

// What the kernel does with a transformer that asks the compiler something (`spec_requests`):
// it escapes to the host with a continuation that resumes it, and the host answers and resumes
// it from a later call. Answering can run another such computation that waits too.
#[test]
fn computations_wait_for_the_host_one_inside_another() {
    let mut engine = Engine::new();
    engine
        .run(
            r#"
            (define host #f)
            (define (ask x)
              (#%prim.call/cc (lambda (resume) (host (list 'asked x resume)))))
            (define (run f x)
              (#%prim.call/cc (lambda (h) (set! host h) (f x))))
            (define (resume k v)
              (#%prim.call/cc (lambda (h) (set! host h) (k v))))
            (define steps 0)
            (define (outer x)
              (set! steps (+ steps 1))
              (list (ask x) (ask (+ x 1))))
            (define (inner x) (* 10 (ask x)))
            "#,
        )
        .expect("the program runs");

    fn asked(value: &SteelVal) -> Option<(SteelVal, SteelVal)> {
        let SteelVal::ListV(items) = value else {
            return None;
        };
        let items: Vec<_> = items.iter().cloned().collect();
        (items.len() == 3 && items[0] == SteelVal::SymbolV("asked".into()))
            .then(|| (items[1].clone(), items[2].clone()))
    }

    // Answers what `f` asks with `answer`, until it's done
    fn drive(
        engine: &mut Engine,
        f: &str,
        x: isize,
        answer: &mut dyn FnMut(&mut Engine, SteelVal) -> SteelVal,
    ) -> SteelVal {
        let f = engine.extract_value(f).unwrap();
        let mut result = call(engine, "run", vec![f, SteelVal::IntV(x)]);
        while let Some((question, k)) = asked(&result) {
            // Other code runs in the engine before it's resumed
            engine
                .run("(define (deep n) (if (= n 0) '() (cons n (deep (- n 1))))) (deep 300)")
                .expect("the other code runs");
            let value = answer(engine, question);
            result = call(engine, "resume", vec![k, value]);
        }
        result
    }

    let result = drive(&mut engine, "outer", 1, &mut |engine, question| {
        drive(engine, "inner", 0, &mut |_, _| question.clone())
    });
    assert_eq!(result.to_string(), "(10 20)");
    // It ran once, waiting where it asked
    assert_eq!(int(&engine, "steps"), 1);
}
