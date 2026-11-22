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
