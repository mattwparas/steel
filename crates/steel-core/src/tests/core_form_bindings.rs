//! Core forms are recognised by what their head is bound to, not by how it's spelled, as in
//! Racket. The expected values are Racket's (Steel's own aliases, `fn`, `defn` and `λ`, behave as
//! bindings of `lambda` and `define` would).
//!
//! A case marked `Later` doesn't give Racket's answer yet. The test checks it still differs, so
//! one that starts working has to be marked `Now`.

use crate::steel_vm::engine::Engine;

#[derive(Clone, Copy, PartialEq, Debug)]
#[allow(dead_code)]
enum Works {
    Now,
    Later,
}

use Works::*;

// Replaces `define` from here on, like Racket's `(define-syntax define ...)` over `base:define`
macro_rules! wrapping_define {
    () => {
        "(define-syntax define (syntax-rules () \
           [(_ n v) (#%define n (list 'wrapped v))] \
           [(_ . rest) (#%define . rest)])) "
    };
}

const CASES: &[(&str, &str, Works)] = &[
    // Core forms and Steel's aliases keep working
    ("(if #t 1 2)", "1", Now),
    ("((lambda (x) x) 1)", "1", Now),
    ("((fn (x) x) 2)", "2", Now),
    ("((λ (x) x) 3)", "3", Now),
    ("(defn (f x) (+ x 1)) (f 4)", "5", Now),
    ("(define (g x) (+ x 2)) (g 4)", "6", Now),
    ("(let ([x 1]) (set! x 2) x)", "2", Now),
    ("(begin 1 2)", "2", Now),
    // Quoted, they're just symbols
    (
        "(list 'if 'define 'lambda 'begin 'quote 'set! 'let 'define-syntax 'syntax-rules 'require)",
        "(if define lambda begin quote set! let define-syntax syntax-rules require)",
        Now,
    ),
    ("(list 'fn 'defn 'λ)", "(fn defn λ)", Now),
    // `...` in a template
    (
        "(define-syntax lst (syntax-rules () [(_ a ...) (list a ...)])) (lst 1 2 3)",
        "(1 2 3)",
        Now,
    ),
    // Core names can be bound like any other name
    ("(let ([if (lambda (a b c) 'shadowed)]) (if 1 2 3))", "shadowed", Now),
    ("((lambda (begin) begin) 5)", "5", Now),
    (
        "(let ([define 1] [lambda 2] [set! 3] [quote 4] [let 5]) (list define lambda set! quote let))",
        "(1 2 3 4 5)",
        Now,
    ),
    ("(define (f begin) (begin)) (f (lambda () 7))", "7", Now),
    // So can Steel's aliases
    ("(let ([fn 3]) fn)", "3", Now),
    ("(define (f defn) defn) (f 4)", "4", Now),
    ("(let ([λ 2]) λ)", "2", Now),
    ("(define (f lambda) (lambda 1)) (f (fn (x) (+ x 1)))", "2", Now),
    ("((lambda (lambda) (lambda 1)) (fn (x) (+ x 1)))", "2", Now),
    ("(define (g set!) (set! 5)) (g (fn (x) (* x 2)))", "10", Now),
    ("(let ([quote list]) (quote 1 2))", "(1 2)", Now),
    ("(struct p (define)) (p-define (p 1))", "1", Now),
    ("(define fn 5) (+ fn 1)", "6", Now),
    // A macro's template means the core form, whatever the use site binds
    (
        "(define-syntax my-if (syntax-rules () [(_ c a b) (if c a b)])) (let ([if 0]) (my-if #t 1 2))",
        "1",
        Now,
    ),
    (
        "(define-syntax my-begin (syntax-rules () [(_ a b) (begin a b)])) (let ([begin list]) (my-begin 1 2))",
        "2",
        Now,
    ),
    (
        "(define-syntax twice (syntax-rules () [(_ e) (begin e e)])) (let ([begin 0]) (twice 3))",
        "3",
        Now,
    ),
    // `...` is a name too. A variable of that name doesn't change what it means in
    // syntax-rules, since that's decided at phase 1, and listing it as a literal doesn't either.
    ("(let ([... 4]) (+ ... 1))", "5", Now),
    ("(define (f . ...) ...) (f 1 2)", "(1 2)", Now),
    ("'(a ... b)", "(a ... b)", Now),
    (
        "(let ([... 1]) (define-syntax m (syntax-rules () [(_ x ...) 'many] [(_ . r) 'other])) (m 7 8 9))",
        "many",
        Now,
    ),
    (
        "(define-syntax m (syntax-rules (...) [(_ a ...) 'many] [(_ a b) 'two])) (m 1 2)",
        "many",
        Now,
    ),
    // `(... ...)` writes the name itself, so a macro can define one that uses it
    (
        "(define-syntax def (syntax-rules () [(_ n) (define-syntax n (syntax-rules () [(_ y (... ...)) (list y (... ...))]))])) (def l2) (l2 4 5 6)",
        "(4 5 6)",
        Now,
    ),
    (
        "(define-syntax m (syntax-rules ::: () [(_ x :::) '(x ::: ...)])) (m 1 2)",
        "(1 2 ...)",
        Now,
    ),
    // A macro named like a core form replaces it in the top-level forms after it
    (
        concat!("(define x 1) ", wrapping_define!(), "(define y 2) (list x y)"),
        "(1 (wrapped 2))",
        Now,
    ),
    // A body expands after the definitions around it
    (
        concat!("(define (f) (define y 2) y) ", wrapping_define!(), "(f)"),
        "(wrapped 2)",
        Now,
    ),
    // A template's `define` is the one where the macro is used
    (
        concat!(
            "(define-syntax mk (syntax-rules () [(_ n) (define n 'tmpl)])) (mk a) ",
            wrapping_define!(),
            "(mk b) (list a b)"
        ),
        "(tmpl (wrapped tmpl))",
        Now,
    ),
    // The prelude's templates keep the prelude's `define`
    (
        concat!(wrapping_define!(), "(define-values (a b) (values 1 2)) (list a b)"),
        "(1 2)",
        Now,
    ),
    (
        "(let () (define-syntax define (syntax-rules () [(_ n v) (#%define n (list 'local v))])) \
           (define q 1) q)",
        "(local 1)",
        Now,
    ),
    (
        "(define-syntax if (syntax-rules () [(_ c t e) 'mine])) (if #t 1 2)",
        "mine",
        Now,
    ),
];

// The last value the program gives, or its error
fn outcome(program: &str) -> String {
    let mut engine = Engine::new();
    match engine.run(program.to_owned()) {
        Ok(values) => values
            .last()
            .map(|x| x.to_string())
            .unwrap_or_else(|| "<no value>".to_owned()),
        Err(e) => format!("error: {e}"),
    }
}

#[test]
fn core_forms_are_bindings() {
    let mut wrong = Vec::new();
    for (program, expected, works) in CASES {
        let got = outcome(program);
        match works {
            Now if got != *expected => {
                wrong.push(format!("{program}\n  expected {expected}\n  got {got}"))
            }
            Later if got == *expected => wrong.push(format!(
                "{program}\n  gives Racket's answer now: mark it `Now`"
            )),
            _ => {}
        }
    }
    assert!(wrong.is_empty(), "\n{}", wrong.join("\n"));
}

// A module's `define` replaces the prelude's in its own forms after it, and not in the code that
// requires it
#[test]
fn define_replaced_in_a_module() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "define-replaced".to_owned(),
        concat!(
            "(provide run) (define (f) (define y 2) y) (define x 1) ",
            wrapping_define!(),
            "(define z 3) (#%define (run) (list (f) x z))"
        )
        .to_owned(),
    );
    let got = engine
        .run(r#"(require "define-replaced") (define w 4) (list (run) w)"#)
        .map(|values| values.last().map(|x| x.to_string()));
    assert_eq!(
        got.map_err(|e| e.to_string()),
        Ok(Some("(((wrapped 2) 1 (wrapped 3)) 4)".to_owned()))
    );
}
