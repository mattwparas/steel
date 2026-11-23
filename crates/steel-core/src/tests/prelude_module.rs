//! The prelude behaving as an ordinary module that code imports, as `racket/base` does in
//! Racket (STEEL_PRELUDE_MODULE_PLAN.md). The expected values are Racket's, with
//! `#%private/steel/stdlib` standing in for `racket/base`. An expected value starting with
//! `error` matches any error.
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

struct Case {
    // Modules registered before the program runs
    modules: &'static [(&'static str, &'static str)],
    program: &'static str,
    expected: &'static str,
    works: Works,
}

const fn case(program: &'static str, expected: &'static str, works: Works) -> Case {
    Case {
        modules: &[],
        program,
        expected,
        works,
    }
}

const CASES: &[Case] = &[
    // A prelude template's helpers are the prelude's, not ones named the same where it's used
    case("(define (*reset t) 'bad) (reset 5)", "5", Now),
    Case {
        modules: &[(
            "capture",
            "(provide run) (define (*reset t) 'bad) (define (run) (reset 5))",
        )],
        program: r##"(require "capture") (run)"##,
        expected: "5",
        works: Now,
    },
    // The prelude's names can be imported under other names, its macros included
    case(
        r##"(require (only-in "#%private/steel/stdlib" [map smap])) (smap (lambda (x) (+ x 1)) '(1 2))"##,
        "(2 3)",
        Now,
    ),
    case(
        r##"(require (only-in "#%private/steel/stdlib" [define base:define])) (base:define x 1) x"##,
        "1",
        Now,
    ),
    case(
        r##"(require (only-in "#%private/steel/stdlib" [when base:when])) (base:when #t 7)"##,
        "7",
        Now,
    ),
    Case {
        modules: &[(
            "renamed-define",
            r##"(require (only-in "#%private/steel/stdlib" [define base:define]))
               (provide x) (base:define x 1)"##,
        )],
        program: r##"(require "renamed-define") x"##,
        expected: "1",
        works: Now,
    },
    // A replaced `define` that forwards to the prelude's keeps curried definitions
    case(
        r##"(require (only-in "#%private/steel/stdlib" [define base:define]))
           (define-syntax define (syntax-rules () [(_ . r) (base:define . r)]))
           (define ((curry a) b) (+ a b))
           ((curry 1) 2)"##,
        "3",
        Now,
    ),
    // A macro named `let` replaces the core form, for code but not for the prelude's templates
    case(
        r##"(define-syntax let (syntax-rules () [(_ . r) 'toplet]))
           (define (f) (let ([x 1]) x))
           (list (let () 3) (f) (or #f 2) (let* ([a 1]) a))"##,
        "(toplet toplet 2 1)",
        Now,
    ),
    Case {
        modules: &[(
            "named-let",
            "(provide let) (define-syntax let (syntax-rules () [(_ . r) 'module-let]))",
        )],
        program: r##"(require "named-let") (list (let () 3) (or #f 9))"##,
        expected: "(module-let 9)",
        works: Now,
    },
    case(
        "(list (let loop ([i 0]) (if (= i 3) i (loop (+ i 1)))) ((lambda (let) (let 1)) list))",
        "(3 (1))",
        Now,
    ),
    // Keyword arguments, through the prelude's `define` renamed and through one that forwards
    // to it
    case(
        r##"(require (only-in "#%private/steel/stdlib" [define base:define]))
           (base:define (g a #:x [x 10]) (list a x))
           (list (g 1) (g 1 #:x 2))"##,
        "((1 10) (1 2))",
        Now,
    ),
    case(
        r##"(require (only-in "#%private/steel/stdlib" [define base:define]))
           (define-syntax define (syntax-rules () [(_ . r) (base:define . r)]))
           (define (h a #:x [x 10]) (list a x))
           (list (h 1) (h 1 #:x 2))"##,
        "((1 10) (1 2))",
        Now,
    ),
    // An imported variable can't be set, as in Racket; one defined here or bound locally can
    case("(set! map 1)", "error", Now),
    Case {
        modules: &[("set-v", "(provide v) (define v 1)")],
        program: r##"(require "set-v") (set! v 2)"##,
        expected: "error",
        works: Now,
    },
    Case {
        modules: &[(
            "sets-own",
            "(provide get) (define (map f l) 'mine) (set! map 2) (define (get) map)",
        )],
        program: r##"(require "sets-own") (get)"##,
        expected: "2",
        works: Now,
    },
    case("(define (map f l) 'mine) (set! map 3) map", "3", Now),
    case("(let ([map 1]) (set! map 4) map)", "4", Now),
    // What the prelude doesn't provide isn't visible
    case("#%for-each", "error", Now),
    // Shadowing a prelude name doesn't change what the prelude does
    case(
        "(define (map f l) 'mine) (list (map car '()) (sort '(3 1 2) <))",
        "(mine (1 2 3))",
        Now,
    ),
    Case {
        modules: &[(
            "own-map",
            "(provide mod-map) (define (map f l) 'mine) (define (mod-map) (map car '()))",
        )],
        program: r##"(require "own-map") (list (mod-map) (map (lambda (x) x) '(1)))"##,
        expected: "(mine (1))",
        works: Now,
    },
    // An ordinary module's macro already keeps its own helpers
    Case {
        modules: &[(
            "own-helper",
            "(provide twice) (define (helper x) (* 2 x)) \
             (define-syntax twice (syntax-rules () [(_ e) (helper e)]))",
        )],
        program: r##"(require "own-helper") (define (helper x) 'captured) (twice 3)"##,
        expected: "6",
        works: Now,
    },
    // Rename pairs that name core forms are data, not code
    Case {
        modules: &[(
            "named-if",
            "(provide if) (define-syntax if (syntax-rules () [(_ c t e) 'mine]))",
        )],
        program: r##"(require (only-in "named-if" [if my-if])) (list (my-if #t 1 2) (if #t 1 2))"##,
        expected: "(mine 1)",
        works: Now,
    },
    // An import named like a prelude macro replaces it in a module
    Case {
        modules: &[
            (
                "named-thing",
                "(provide thing) (define-syntax thing (syntax-rules () [(_ n) (#%define n 'thing)]))",
            ),
            (
                "uses-thing",
                r##"(require (only-in "named-thing" [thing define] [thing when]))
                    (provide z w) (define z) (when w)"##,
            ),
        ],
        program: r##"(require "uses-thing") (list z w)"##,
        expected: "(thing thing)",
        works: Now,
    },
    // At the top level too, the forms after a require are expanded with what it imports
    Case {
        modules: &[(
            "named-thing",
            "(provide thing) (define-syntax thing (syntax-rules () [(_ n) (#%define n 'thing)]))",
        )],
        program: r##"(require (only-in "named-thing" [thing define])) (define z) z"##,
        expected: "thing",
        works: Now,
    },
    Case {
        modules: &[(
            "named-thing",
            "(provide thing) (define-syntax thing (syntax-rules () [(_ n) (#%define n 'thing)]))",
        )],
        program: r##"(require (only-in "named-thing" [thing when])) (when z) z"##,
        expected: "thing",
        works: Now,
    },
];

// The last value the program gives, or its error
fn outcome(case: &Case) -> String {
    let mut engine = Engine::new();
    for (name, text) in case.modules {
        engine.register_steel_module(name.to_string(), text.to_string());
    }
    match engine.run(case.program.to_owned()) {
        Ok(values) => values
            .last()
            .map(|x| x.to_string())
            .unwrap_or_else(|| "<no value>".to_owned()),
        Err(e) => format!("error: {e}"),
    }
}

fn matches(got: &str, expected: &str) -> bool {
    if expected == "error" {
        got.starts_with("error")
    } else {
        got == expected
    }
}

#[test]
fn prelude_behaves_as_a_module() {
    let mut wrong = Vec::new();
    for case in CASES {
        let got = outcome(case);
        let ok = matches(&got, case.expected);
        match case.works {
            Now if !ok => wrong.push(format!(
                "{}\n  expected {}\n  got {got}",
                case.program, case.expected
            )),
            Later if ok => wrong.push(format!(
                "{}\n  gives Racket's answer now: mark it `Now`",
                case.program
            )),
            _ => {}
        }
    }
    assert!(wrong.is_empty(), "\n{}", wrong.join("\n"));
}
