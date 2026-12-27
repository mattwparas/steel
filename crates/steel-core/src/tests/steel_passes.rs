//! Compiler passes written in Steel (compiler/passes/steel_passes.rs)

use crate::compiler::passes::steel_passes::PassMode;
use crate::steel_vm::engine::Engine;
use crate::SteelVal;

// Replaces the string "quiet" with "LOUD": a pass whose work shows
const SHOUT: &str = r##"
(require "#%private/steel/passes")

(define (shout stx)
  (match-syntax stx
    [(list 'quote _) stx]
    [(list parts ...) (rebuild stx (map shout parts))]
    [_ (if (equal? (syntax->datum stx) "quiet") (datum->syntax stx "LOUD") stx)]))

(register-pass! 'shout 'after-inlining 'steel (lambda (exprs context) (map shout exprs)))
"##;

fn run(engine: &mut Engine, program: &str) -> Result<SteelVal, String> {
    engine
        .run(program.to_owned())
        .map(|values| values.last().cloned().unwrap_or(SteelVal::Void))
        .map_err(|err| err.to_string())
}

fn string(value: Result<SteelVal, String>) -> String {
    match value {
        Ok(SteelVal::StringV(s)) => s.as_str().to_owned(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_pass_changes_the_program() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/shout", SHOUT);
    assert_eq!(string(run(&mut engine, r##""quiet""##)), "LOUD");
    // Quoted data isn't code
    assert_eq!(
        run(&mut engine, r##"(quote "quiet")"##)
            .unwrap()
            .to_string(),
        "\"quiet\""
    );
}

#[test]
fn settings_turn_passes_off() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/shout", SHOUT);
    engine.set_compiler_pass_mode("shout", PassMode::Off);
    assert_eq!(string(run(&mut engine, r##""quiet""##)), "quiet");

    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/shout", SHOUT);
    engine.set_compiler_pass_mode("*", PassMode::Off);
    assert_eq!(string(run(&mut engine, r##""quiet""##)), "quiet");
}

#[test]
fn a_failing_pass_keeps_its_input() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module(
        "test/broken",
        r##"
        (require "#%private/steel/passes")
        (register-pass! 'raises 'after-constant-folding 'steel (lambda (exprs context) (car '())))
        (register-pass! 'not-a-program 'after-inlining 'steel (lambda (exprs context) 10))
        (register-pass! 'bad-form 'before-code-generation 'steel
          (lambda (exprs context) (list (datum->syntax (car exprs) '(if 1 2)))))
        "##,
    );
    assert_eq!(run(&mut engine, "(+ 1 2)").unwrap(), SteelVal::IntV(3));
}

#[test]
fn passes_that_fail_to_load_stay_off() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/unloadable", "(this is not (defined");
    assert_eq!(run(&mut engine, "(+ 1 2)").unwrap(), SteelVal::IntV(3));
}

#[test]
fn passes_know_where_they_run() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module(
        "test/where",
        r##"
        (require "#%private/steel/passes")
        (define (where stx point)
          (match-syntax stx
            [(list 'quote _) stx]
            [(list parts ...) (rebuild stx (map (lambda (part) (where part point)) parts))]
            [_ (if (equal? (syntax->datum stx) "where") (datum->syntax stx point) stx)]))
        (register-pass! 'where 'after-analysis-passes 'steel
          (lambda (exprs context)
            (define point (symbol->string (hash-ref context 'point)))
            (map (lambda (expr) (where expr point)) exprs)))
        "##,
    );
    assert_eq!(
        string(run(&mut engine, r##""where""##)),
        "after-analysis-passes"
    );
}

#[test]
fn compare_mode() {
    // identity's Rust and Steel versions agree
    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("identity", PassMode::Compare);
    engine.set_compiler_pass_compare_fails(true);
    assert_eq!(run(&mut engine, "(+ 1 2)").unwrap(), SteelVal::IntV(3));

    // A Steel identity that doesn't
    let wrong_identity = SHOUT.replace(
        "(register-pass! 'shout 'after-inlining 'steel",
        "(register-pass! 'identity 'before-code-generation 'off",
    );

    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/wrong-identity", &wrong_identity);
    engine.set_compiler_pass_mode("identity", PassMode::Compare);
    engine.set_compiler_pass_compare_fails(true);
    let err = run(&mut engine, r##""quiet""##).unwrap_err();
    assert!(err.contains("differs from its Rust version"), "{err}");

    // Reported, not fatal, and the Rust result is what runs
    let mut engine = Engine::new();
    engine.add_compiler_pass_module("test/wrong-identity", &wrong_identity);
    engine.set_compiler_pass_mode("identity", PassMode::Compare);
    engine.set_compiler_pass_compare_fails(false);
    assert_eq!(string(run(&mut engine, r##""quiet""##)), "quiet");
}

// Applied lambdas (rest arguments too), empty lets, and both nested
const PORTED: &str = r##"
(define (g a) ((lambda (x y . z) (list x y z)) a 2 3 4))
(define (h a) (let () ((lambda () ((lambda (b) (+ a b)) 1)))))
(define (k) ((lambda (x . rest) rest) 1))
(list (g 1) (h 2) (k) ((lambda (a) a) 5) '((lambda (q) q) 6))
"##;

const PORTED_RESULT: &str = "((1 2 (3 4)) 3 () 5 ((lambda (q) q) 6))";

#[test]
fn ported_passes_match_their_rust_versions() {
    for pass in ["anonymous-lets", "empty-lets"] {
        let mut engine = Engine::new();
        engine.set_compiler_pass_mode(pass, PassMode::Compare);
        engine.set_compiler_pass_compare_fails(true);
        assert_eq!(run(&mut engine, PORTED).unwrap().to_string(), PORTED_RESULT);
    }
}

#[test]
fn ported_passes_in_steel() {
    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("anonymous-lets", PassMode::Steel);
    engine.set_compiler_pass_mode("empty-lets", PassMode::Steel);
    assert_eq!(run(&mut engine, PORTED).unwrap().to_string(), PORTED_RESULT);

    // And with every Rust version off
    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("anonymous-lets", PassMode::Off);
    engine.set_compiler_pass_mode("empty-lets", PassMode::Off);
    assert_eq!(run(&mut engine, PORTED).unwrap().to_string(), PORTED_RESULT);
}

#[test]
fn fold_primitives() {
    // The Rust constant folding gets to these first, so try the pass on syntax
    // of its own
    let mut engine = Engine::new();
    engine.add_compiler_pass_module(
        "test/fold",
        r##"
        (require "#%private/steel/passes")
        (define (fold stx datum) (syntax->datum (fold-primitives (datum->syntax stx datum))))
        (define (probe stx)
          (match-syntax stx
            [(list 'quote _) stx]
            [(list parts ...) (rebuild stx (map probe parts))]
            [_ (if (equal? (syntax->datum stx) "probe")
                   (datum->syntax stx
                                  (list 'quote (list (fold stx '(#%prim.* 6 (#%prim.+ 3 4)))
                                        (fold stx '(#%prim./ 1 0))
                                        (fold stx '(#%prim.string-append "a" "b"))
                                        (fold stx '(#%prim.+ x 1)))))
                   stx)]))
        (register-pass! 'probe 'before-code-generation 'steel (lambda (exprs context) (map probe exprs)))
        "##,
    );
    assert_eq!(
        run(&mut engine, r##""probe""##).unwrap().to_string(),
        r##"(42 (#%prim./ 1 0) (#%prim.string-append "a" "b") (#%prim.+ x 1))"##
    );
}

#[test]
fn analysis_queries() {
    let mut engine = Engine::new();
    engine.add_compiler_pass_module(
        "test/facts",
        r##"
        (require "#%private/steel/passes")
        ;; Only while a pass runs
        (define outside (with-handler (lambda (err) 'refused) (binding-info 1)))
        (define facts '())
        (define (look stx)
          (match-syntax stx
            [(list 'define name (and function (list 'lambda (list a b) (list _ x y))))
             #:when (string-contains? (symbol->string (syntax-e name)) "probe-target")
             (let ([info (function-info function)])
               (set! facts
                     (list (binding-uses a)
                           (binding-uses b)
                           (same-binding? x y)
                           (same-binding? x b)
                           (length (hash-ref info 'arguments))
                           (hash-ref info 'rest)
                           (hash-ref (binding-info x) 'kind)
                           (equal? (syntax-id a) (binding-id x))
                           outside)))]
            [(list parts ...) (for-each look parts)]
            [_ void]))
        (define (answer stx)
          (match-syntax stx
            [(list 'quote _) stx]
            [(list parts ...) (rebuild stx (map answer parts))]
            [_ (if (equal? (syntax->datum stx) "facts") (datum->syntax stx (list 'quote facts)) stx)]))
        (register-pass! 'look 'after-analysis-passes 'steel
          (lambda (exprs context) (for-each look exprs) exprs))
        (register-pass! 'answer 'before-code-generation 'steel
          (lambda (exprs context) (map answer exprs)))
        "##,
    );
    assert_eq!(
        run(
            &mut engine,
            r##"(define (probe-target a b) (+ a a)) "facts""##
        )
        .unwrap()
        .to_string(),
        "(2 0 #true #false 2 #false local #true refused)"
    );
}

const ORS: &str = r##"
(struct point (x y))
(define (f a b) (or a b))
(define (g l) (or (null? l) (car l)))
(define (h p q) (or (point? p) (pair? q) (car q)))
(define (k x) (or (car x) 5))
(define (m null?) (or (null? 1) 2))
(list (f #f 2) (g '()) (g '(7)) (h (point 1 2) 3) (k '(9)) (m (lambda (x) 0)))
"##;

#[test]
fn or_bindings_match_the_rust_version() {
    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("or-bindings", PassMode::Compare);
    engine.set_compiler_pass_compare_fails(true);
    assert_eq!(
        run(&mut engine, ORS).unwrap().to_string(),
        "(2 #true 7 #true 9 0)"
    );

    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("or-bindings", PassMode::Steel);
    assert_eq!(
        run(&mut engine, ORS).unwrap().to_string(),
        "(2 #true 7 #true 9 0)"
    );
}

// Every part of a test runs at most once and in order, whatever it is made of
#[test]
fn tests_made_of_and_and_or_run_their_parts_in_order() {
    let mut engine = Engine::new();
    let program = r##"
    (define seen '())
    (define (part name value) (set! seen (cons name seen)) value)
    (define (both a b c) (if (and (part 'a a) (part 'b b) (part 'c c)) 'yes 'no))
    (define (either a b c) (if (or (part 'a a) (part 'b b) (part 'c c)) 'yes 'no))
    (define (mixed a b c) (if (and (or (part 'a a) (part 'b b)) (not (part 'c c))) (list a b) 'no))
    (define (unless-both a b) (if (not (and (part 'a a) (part 'b b))) 'yes 'no))
    (define (run f . args)
      (set! seen '())
      (let ([result (apply f args)]) (cons result (reverse seen))))
    (list (run both 1 2 3) (run both 1 #f 3) (run both #f 2 3)
          (run either #f #f #f) (run either #f 0 #f) (run either '() #f #f)
          (run mixed #f 2 #f) (run mixed 1 2 3) (run mixed #f #f 3)
          (run unless-both 1 #f) (run unless-both 1 2))
    "##;
    assert_eq!(
        run(&mut engine, program).unwrap().to_string(),
        "((yes a b c) (no a b) (no a) (no a b c) (yes a b) (yes a) ((#false 2) a b c) (no a c) (no a b) (yes a b) (no a b))"
    );
}

const STATES: &str = r##"
(provide count-words even-steps? collatz-steps pair-up)
;; Three local functions that hand over to each other
(define (count-words chars)
  (letrec ([in-word (lambda (l words)
                      (cond [(null? l) words]
                            [(char=? (car l) #\space) (in-space (cdr l) words)]
                            [else (in-word (cdr l) words)]))]
           [in-space (lambda (l words)
                       (cond [(null? l) words]
                             [(char=? (car l) #\space) (in-space (cdr l) words)]
                             [(char-numeric? (car l)) (in-number (cdr l) words)]
                             [else (in-word (cdr l) (+ words 1))]))]
           [in-number (lambda (l words)
                        (cond [(null? l) words]
                              [(char-numeric? (car l)) (in-number (cdr l) words)]
                              [else (in-space l words)]))])
    (in-space chars 0)))
;; Two of the module's own, with different numbers of arguments
(define (even-steps? n) (if (= n 0) #t (odd-steps? (- n 1) 'unused)))
(define (odd-steps? n ignored) (if (= n 0) #f (even-steps? (- n 1))))
;; Members called where the call is not the last thing done
(define (halve n steps) (if (= n 1) steps (if (even? n) (halve (quotient n 2) (+ steps 1)) (triple n steps))))
(define (triple n steps) (halve (+ (* 3 n) 1) (+ steps 1)))
(define (collatz-steps n) (+ 0 (halve n 0)))
;; A member used as a value
(define (pair-up l) (map (lambda (n) (list n (even-steps? n))) l))
"##;

#[test]
fn functions_that_tail_call_each_other_are_merged() {
    if !crate::config::config().merge_tail_groups {
        return;
    }
    let mut engine = Engine::new();
    engine.register_steel_module("tail-groups/states".to_string(), STATES.to_string());
    let program = r##"
    (require "tail-groups/states")
    (list (count-words (string->list "one two 33 four  5six"))
          (even-steps? 1000001)
          (collatz-steps 27)
          (pair-up '(0 1 2))
          (map even-steps? '(3 4)))
    "##;
    assert_eq!(
        run(&mut engine, program).unwrap().to_string(),
        "(4 #false 111 ((0 #true) (1 #false) (2 #true)) (#false #true))"
    );

    // The module's functions were merged, and not only run
    let mut engine = Engine::new();
    engine.register_steel_module("tail-groups/states".to_string(), STATES.to_string());
    let lowered = engine
        .emit_expanded_ast("(require \"tail-groups/states\") (even-steps? 2)", None)
        .unwrap();
    let text: String = lowered.iter().map(|e| e.to_string()).collect();
    // The inliner makes one loop of the even and odd pair before this
    for group in ["halve##tail-group", "in-word"] {
        assert!(
            text.split("(define ").any(|d| d.contains(group) && d.contains("##tail-group-member")),
            "no group for {group}: {:?}",
            text.split("(define ")
                .filter(|d| d.contains("##tail-group-member"))
                .map(|d| d.split_whitespace().next().unwrap_or(""))
                .collect::<Vec<_>>()
        );
    }
}

// `case` calls a primitive by the standard library's name for it. Compiled
// code calls that directly, and has to answer as the interpreter does.
#[test]
fn case_answers_the_same_once_compiled() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "case-check/kinds".to_string(),
        r##"
        (provide kinds)
        (define (kind x)
          (list (case x
                  [(#\a #\e #\i #\o #\u) 'vowel]
                  [(1 2 3) 'small]
                  [(alpha beta) 'greek]
                  [else 'other])))
        (define (kinds l) (map kind l))
        "##
        .to_string(),
    );
    let program = r##"
    (require "case-check/kinds")
    (define inputs (list #\a #\z 2 9 'beta 'gamma "a" '()))
    (define before (kinds inputs))
    (#%jit-drain)
    (list before (equal? before (kinds inputs)))
    "##;
    assert_eq!(
        run(&mut engine, program).unwrap().to_string(),
        "(((vowel) (other) (small) (other) (greek) (other) (other) (other)) #true)"
    );
}

// A closure of a function made before is built on a short path, from the
// enclosing function's arguments and from what that function captured. It has
// to hold the same values whatever their kind.
#[test]
fn closures_hold_what_they_capture() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "closure-check/holders".to_string(),
        r##"
        (provide held)
        (define (holder a b c)
          (lambda (d)
            (lambda () (list a b c d))))
        (define (held values)
          (map (lambda (v) (((holder v (list v) "s") v)))
               values))
        "##
        .to_string(),
    );
    let program = r##"
    (require "closure-check/holders")
    (define inputs (list 1 2.5 #\a #true 1/3 'sym "str" (list 1 2) (vector 1) void car))
    (define before (held inputs))
    (#%jit-drain)
    (define after (held inputs))
    (list (length after) (equal? before after) (car after) (list-ref after 4))
    "##;
    assert_eq!(
        run(&mut engine, program).unwrap().to_string(),
        "(11 #true (1 (1) \"s\" 1) (1/3 (1/3) \"s\" 1/3))"
    );
}

// A mutable struct is made in a cell an earlier one gave up, and its fields
// are stored a word at a time. Whatever their kind, they read back the same,
// from a cell that held something else before.
#[test]
fn mutable_structs_hold_what_they_are_given() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "struct-check/cells".to_string(),
        r##"
        (provide read-back)
        (struct cell (first second) #:mutable)
        (define (fields c) (list (cell-first c) (cell-second c)))
        (define (once v)
          (let ([made (cell v (list v))])
            (let ([read (fields made)])
              (set-cell-first! made "replaced")
              (set-cell-second! made v)
              (append read (fields made)))))
        ;; The cell made for one value is given up before the next is made.
        (define (read-back values)
          (map (lambda (v) (once v)) values))
        "##
        .to_string(),
    );
    let program = r##"
    (require "struct-check/cells")
    (define inputs (list 1 2.5 #\a #true 1/3 'sym "str" (list 1 2) (vector 1) void car))
    (define before (read-back inputs))
    (#%jit-drain)
    (define after (read-back inputs))
    (list (length after) (equal? before after) (car after) (list-ref after 4) (list-ref after 3))
    "##;
    assert_eq!(
        run(&mut engine, program).unwrap().to_string(),
        "(11 #true (1 (1) \"replaced\" 1) (1/3 (1/3) \"replaced\" 1/3) (#true (#true) \"replaced\" #true))"
    );
}

#[test]
fn unused_lets() {
    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("unused-lets", PassMode::Steel);
    let program = r##"
    (define counter 0)
    (define (bump!) (set! counter (+ counter 1)) counter)
    (define (f x)
      (let ([a 1] [b (lambda (y) y)] [c x] [d (bump!)] [e 'q])
        (+ x 1)))
    (define (g x) (let ([unused (lambda () x)]) (let () (define y x) y)))
    (list (f 1) (f 2) counter (g 3))
    "##;
    assert_eq!(run(&mut engine, program).unwrap().to_string(), "(2 3 2 3)");
}

// Keyword, optional and rest arguments, apply on a known list, and loops
// over lists that read (car l) after passing (cdr l)
const REST_AND_LOOPS: &str = r##"
(define (kw a #:b [b 2] #:c [c 3]) (list a b c))
(define (opt a [b 10] [c (+ a 1)]) (list a b c))
(define (rest a . xs) (cons a xs))
(define counter 0)
(define (bump!) (set! counter (+ counter 1)) counter)
(define (use-kw x) (kw x #:c (bump!)))
(define (use-opt x) (opt x (bump!)))
(define (use-rest x) (rest x 1 (bump!)))
(define (sum l acc) (if (null? l) acc (sum (cdr l) (+ acc (car l)))))
(define (pairs l) (if (null? l) '() (let ([rest (cdr l)] [x (* 2 (car l))]) (cons x (pairs rest)))))
(define (app) (apply (lambda (a b) (+ a b)) (list 1 2)))
;; A global argument can't move (lower-rest binds it to a name first)
(define fill 9)
(define (use-global) (opt 1 fill))
;; apply with arguments before the list
(define (wrap a . r) (apply list a r))
(define (wrap-lambda a . r) (apply (lambda (x y z) (list z y x)) a r))
(define (use-wrap x) (wrap (bump!) x 5))
;; Reads of a rest list, some resolved, the list itself still used
(define (parts a . r) (list (null? r) (pair? (cdr r)) (car (cdr r)) (length (cdr r)) r))
(define (pick a . r) (if (null? r) a (+ a (car r) (length r))))
(define (mut a . r) (set! r (cons a r)) (length r))
(list (use-kw 1) (use-opt 2) (use-rest 3) (kw 1 #:b 5) (opt 7) (sum '(1 2 3) 0) (pairs '(1 2 3)) (app) counter (use-global)
      (wrap 1 2 3) (wrap-lambda 1 2 3) (use-wrap 6) (parts 1 2 3) (pick 1) (pick 1 2) (mut 1 2))
"##;

const REST_AND_LOOPS_RESULT: &str =
    "((1 2 1) (2 2 3) (3 1 3) (1 5 3) (7 10 8) 6 (2 4 6) 3 3 (1 9 2) (1 2 3) (3 2 1) (4 6 5) (#false #true 3 1 (2 3)) 1 4 2)";

fn rest_and_loops_module(engine: &mut Engine) {
    let result_form = "(list (use-kw";
    assert_eq!(REST_AND_LOOPS.matches(result_form).count(), 1);
    let source = REST_AND_LOOPS.replacen(
        result_form,
        "(provide result) (define result (list (use-kw",
        1,
    ) + ")";
    engine.register_steel_module("test/rest-and-loops".to_string(), source);
}

#[test]
fn lower_rest_and_hoist_car_match_their_rust_versions() {
    for pass in ["lower-rest", "hoist-car"] {
        let mut engine = Engine::new();
        engine.set_compiler_pass_mode(pass, PassMode::Compare);
        engine.set_compiler_pass_compare_fails(true);
        assert_eq!(
            run(&mut engine, REST_AND_LOOPS).unwrap().to_string(),
            REST_AND_LOOPS_RESULT,
            "{pass}"
        );
        rest_and_loops_module(&mut engine);
        assert_eq!(
            run(&mut engine, r#"(require "test/rest-and-loops") result"#)
                .unwrap()
                .to_string(),
            REST_AND_LOOPS_RESULT,
            "{pass} in a module"
        );
    }

    let mut engine = Engine::new();
    engine.set_compiler_pass_mode("lower-rest", PassMode::Steel);
    engine.set_compiler_pass_mode("hoist-car", PassMode::Steel);
    assert_eq!(
        run(&mut engine, REST_AND_LOOPS).unwrap().to_string(),
        REST_AND_LOOPS_RESULT
    );
}

// (apply f x ... rest) on an inlined rest argument becomes a plain call
#[test]
fn apply_with_leading_arguments_is_lowered() {
    for mode in [PassMode::Steel, PassMode::Rust] {
        let mut engine = Engine::new();
        engine.set_compiler_pass_mode("lower-rest", mode);
        engine.add_compiler_pass_module(
            "test/leftovers",
            r##"
            (require "#%private/steel/passes")
            (define found '())
            (define (mentions? stx name)
              (match-syntax stx
                [(list parts ...) (let loop ([parts parts]) (and (pair? parts) (or (mentions? (car parts) name) (loop (cdr parts)))))]
                [_ (equal? (syntax->datum stx) name)]))
            (define (look stx)
              (match-syntax stx
                [(list 'define name body)
                 #:when (string-contains? (symbol->string (syntax-e name)) "caller")
                 (set! found (cons (list (mentions? body '#%prim.apply)
                                         (mentions? body '#%prim.#%const-list))
                                   found))]
                [(list parts ...) (for-each look parts)]
                [_ void]))
            (define (answer stx)
              (match-syntax stx
                [(list 'quote _) stx]
                [(list parts ...) (rebuild stx (map answer parts))]
                [_ (if (equal? (syntax->datum stx) "leftovers")
                       (datum->syntax stx (list 'quote (reverse found)))
                       stx)]))
            (register-pass! 'look 'before-code-generation 'steel
              (lambda (exprs context) (for-each look exprs) (map answer exprs)))
            "##,
        );
        engine.register_steel_module(
            "test/wrappers".to_string(),
            r##"
            (provide results)
            (define (wrap a . r) (apply vector a r))
            (define (wrap-lambda a . r) (apply (lambda (x y z) (+ x y z)) a r))
            (define (caller-1 x) (wrap x 1 2))
            (define (caller-2 x) (wrap-lambda x 1 2))
            ;; Reads of the list resolve, and the list goes
            (define (pick a . r) (if (null? r) a (+ a (car (cdr r)) (length r))))
            (define (caller-3 x) (+ (pick x) (pick x 5 6)))
            ;; Constant folding resolves (length r) first, leaving the list unread
            (define (count a . r) (+ a (length r)))
            (define (caller-4 x) (count x 7 8))
            ;; The list isn't a rest argument, so the apply stays
            (define (caller-5 f r) (apply f 1 r))
            (define results
              (list (caller-1 0) (caller-2 3) (caller-3 4) (caller-4 1) (caller-5 list '(2))))
            "##
            .to_string(),
        );
        assert_eq!(
            run(&mut engine, r##"(require "test/wrappers") "leftovers""##)
                .unwrap()
                .to_string(),
            "((#false #false) (#false #false) (#false #false) (#false #false) (#true #false))",
            "{mode:?}"
        );
        assert_eq!(
            run(&mut engine, "results").unwrap().to_string(),
            "(#(0 1 2) 6 16 3 (1 2))",
            "{mode:?}"
        );
    }
}

#[test]
fn passes_in_a_row_share_a_round_trip() {
    // The second sees what the first returned, and can still ask about it
    let mut engine = Engine::new();
    engine.add_compiler_pass_module(
        "test/chain",
        r##"
        (require "#%private/steel/passes")
        (define (swap from to)
          (define (walk stx)
            (match-syntax stx
              [(list 'quote _) stx]
              [(list parts ...) (rebuild stx (map walk parts))]
              [_ (if (equal? (syntax->datum stx) from) (datum->syntax stx to) stx)]))
          (lambda (exprs context) (map walk exprs)))
        (define (asks exprs context)
          (map (lambda (stx) (if (equal? (syntax->datum stx) "two")
                                 (datum->syntax stx (if (bound-name? 'chain-target) "three" "unknown"))
                                 stx))
               exprs))
        (register-pass! 'first 'after-inlining 'steel (swap "one" "two"))
        (register-pass! 'second 'after-inlining 'steel asks)
        "##,
    );
    assert_eq!(
        string(run(&mut engine, r##"(define chain-target 1) "one""##)),
        "three"
    );
}
