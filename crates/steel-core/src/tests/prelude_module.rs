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
    // `let` is the prelude's binding (STEEL_LET_MACRO_PLAN.md): it can be renamed, and a `let`
    // that forwards to it gets plain and named lets
    case(
        r##"(require (only-in "#%private/steel/stdlib" [let base:let]))
           (list (base:let ([x 1] [y 2]) (list x y))
                 (base:let loop ([i 0]) (if (= i 3) i (loop (+ i 1)))))"##,
        "((1 2) 3)",
        Now,
    ),
    case(
        r##"(require (only-in "#%private/steel/stdlib" [let base:let]))
           (define-syntax let (syntax-rules () [(_ . r) (base:let . r)]))
           (list (let ([x 1]) x) (let loop ([i 0]) (if (= i 2) 'done (loop (+ i 1)))))"##,
        "(1 done)",
        Now,
    ),
    // A module's template that writes the renamed `let` works where the macro is used
    Case {
        modules: &[(
            "renamed-let",
            r##"(require (only-in "#%private/steel/stdlib" [let base:let]))
               (provide m n)
               (define-syntax m (syntax-rules () [(_ v) (base:let ([x v]) (list x x))]))
               (define-syntax n
                 (syntax-rules () [(_ v) (base:let loop ([i v]) (if (= i 0) 'done (loop (- i 1))))]))"##,
        )],
        program: r##"(require "renamed-let") (list (m 1) (n 3))"##,
        expected: "((1 1) done)",
        works: Now,
    },
    Case {
        modules: &[(
            "renamed-define-template",
            r##"(require (only-in "#%private/steel/stdlib" [define base:define]))
               (provide f)
               (define-syntax f
                 (syntax-rules ()
                   [(_ v) ((lambda () (base:define (loop i) (if (= i 0) 'done (loop (- i 1)))) (loop v)))]))"##,
        )],
        program: r##"(require "renamed-define-template") (f 3)"##,
        expected: "done",
        works: Now,
    },
    Case {
        modules: &[(
            "prefixed-let",
            r##"(require (prefix-in s: "#%private/steel/stdlib"))
               (provide m)
               (define-syntax m (syntax-rules () [(_ v) (s:let ([x v]) (list x x))]))"##,
        )],
        program: r##"(require "prefixed-let") (m 2)"##,
        expected: "(2 2)",
        works: Now,
    },
    case(
        r##"(require (only-in "#%private/steel/stdlib" [let base:let])) (base:let ([x 1]))"##,
        "error",
        Now,
    ),
    // The renamed `let`'s rules introduce no binders, which phase 1 code can capture
    case(
        r##"(require (for-syntax (only-in "#%private/steel/stdlib" [let base:let])))
           (define-syntax (m stx)
             (let ([tmp 'user-tmp])
               (base:let loop ([a 1] [b 2]) (datum->syntax stx (list 'quote (list a b tmp))))))
           (m)"##,
        "(1 2 user-tmp)",
        Now,
    ),
    // In transformer code, binders a template introduces don't capture the code's names: under
    // a named let or an internal define, made by another macro, or one per recursion step
    Case {
        modules: &[(
            "phase1-binders",
            "(provide nlet def via-let via-def temps)
             (define-syntax nlet (syntax-rules () [(_ e) (let loop ([acc 0]) (list acc e))]))
             (define-syntax def (syntax-rules () [(_ e) ((lambda () (define acc 0) (list acc e)))]))
             (define-syntax my-let (syntax-rules () [(_ x v b) (let ([x v]) b)]))
             (define-syntax my-def (syntax-rules () [(_ x v) (define x v)]))
             (define-syntax via-let (syntax-rules () [(_ e) (my-let acc 0 (list acc e))]))
             (define-syntax via-def
               (syntax-rules () [(_ e) ((lambda () (my-def acc 0) (list acc e)))]))
             (define-syntax temps
               (syntax-rules ()
                 [(_ () (t ...) (v ...) e) ((lambda (t ...) (list t ... e)) v ...)]
                 [(_ (x . xs) (t ...) (v ...) e) (temps xs (t ... acc) (v ... x) e)]))",
        )],
        program: r##"(require (for-syntax "phase1-binders"))
                     (define-syntax (m stx)
                       (let ([acc 'u])
                         (datum->syntax stx
                           (list 'quote
                             (list (nlet acc) (def acc) (via-let acc) (via-def acc)
                                   (temps (1 2) () () acc))))))
                     (m)"##,
        expected: "((0 u) (0 u) (0 u) (0 u) (1 2 u))",
        works: Now,
    },
    // A renamed `let` or `define` required for syntax works in phase 1 code
    case(
        r##"(require (for-syntax (only-in "#%private/steel/stdlib" [let base:let] [define base:define])))
           (begin-for-syntax
             (base:define (f n) (base:let loop ([i n] [acc 0]) (if (= i 0) acc (loop (- i 1) (+ acc i))))))
           (define-syntax (m stx) (datum->syntax stx (base:let ([x (f 4)]) x)))
           (m)"##,
        "10",
        Now,
    ),
    // A name spelled like a core form is a variable where something binds it: a named let's
    // name, or a body's define
    case("(let let ([x 3]) (if (= x 0) 'done (let (- x 1))))", "done", Now),
    case(
        "(define (f) (define (if a b) (list a b)) (define (let a b) (list b a)) (list (if 1 2) (let 1 2))) (f)",
        "((1 2) (2 1))",
        Now,
    ),
    // A top-level define of one hides the form in all the code, earlier code included, and
    // templates the program writes. The prelude's templates keep the core forms.
    case(
        "(define (g) (let 1 2)) (define (let a b) (+ a b)) (list (g) (let 3 4) (or #f 5) (let* ([z 1]) z))",
        "(3 7 5 1)",
        Now,
    ),
    case(
        "(define (if a b c) (list a b c)) (define-syntax m (syntax-rules () [(_ x) (if x 1 2)])) (list (if 1 2 3) (m 0) (and 1 2) (cond [#f 1] [else 3]))",
        "((1 2 3) (0 1 2) 2 3)",
        Now,
    ),
    // Except in the heads of the top-level forms before it, which are expanded in order
    case(
        "(define (let a b) (+ a b)) (define (define x) (* x 10)) (list (let 1 2) (define 5))",
        "(3 50)",
        Now,
    ),
    case("(displayln (let 1 2)) (define (let a b) (+ a b))", "error", Now),
    // A named let's arguments are evaluated outside it, and its body sees only what it binds
    case("(let loop ([loop 5]) loop)", "5", Now),
    case(
        r##"(require (only-in "#%private/steel/stdlib" [let base:let]))
           (base:let loop ([loop 5]) loop)"##,
        "5",
        Now,
    ),
    case(
        "(define %named-let-arg0 'outer) (let loop ([x 1]) %named-let-arg0)",
        "outer",
        Now,
    ),
    // A template's `let` means the `let` where the macro is defined, even one that doesn't bind
    case(
        r##"(define-syntax let (syntax-rules () [(_ ((n e)) b) (list 'n e b)]))
           (define-syntax m (syntax-rules () [(_ v) (let ((x v)) x)]))
           (define x 'outer-x)
           (m 1)"##,
        "(x 1 outer-x)",
        Now,
    ),
    case(
        r##"(define loop 'outer) (let loop ([x loop]) x)"##,
        "outer",
        Now,
    ),
    // Leaving `let` out of a require doesn't take away the language's `let`: in Racket,
    // `#lang racket/base (require (except-in racket/base let)) (let () 1)` gives 1
    case(
        r##"(require (except-in "#%private/steel/stdlib" let)) (let () 1)"##,
        "1",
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
    // A macro one module's template defines in another keeps the first module's `let` and
    // `if`, though the second defines its own
    Case {
        modules: &[
            (
                "def-macros",
                "(provide def-m)
                 (define-syntax def-m
                   (syntax-rules ()
                     [(_ name) (define-syntax name
                                 (syntax-rules ()
                                   [(_ v) (let loop ([i v]) (if (= i 0) 'done (loop (- i 1))))]))]))",
            ),
            (
                "own-let",
                r##"(require "def-macros") (provide mm in-b)
                    (define-syntax let (syntax-rules () [(_ . r) 'b-let]))
                    (define-syntax if (syntax-rules () [(_ . r) 'b-if]))
                    (def-m mm)
                    (define (in-b) (list (mm 2) (let () 0)))"##,
            ),
        ],
        program: r##"(require "own-let") (list (in-b) (mm 5))"##,
        expected: "((done b-let) done)",
        works: Now,
    },
    // A macro provided as `let` or `define` is that macro where it's imported, in templates
    // too, even with the two swapped
    Case {
        modules: &[(
            "swapped",
            "(provide (rename-out [define let] [let define] [when if]))",
        )],
        program: r##"(require "swapped")
                     (let y 5)
                     (define-syntax m (syntax-rules () [(_ n v) (let n v)]))
                     (define-syntax k (syntax-rules () [(_ v) (define ([q v]) (list q))]))
                     (m w 4)
                     (list y (define ([z 1]) z) w (k 2) (if #t 'when))"##,
        expected: "(5 1 4 (2) when)",
        works: Now,
    },
    Case {
        modules: &[
            ("as-let", "(provide (rename-out [define let]))"),
            (
                "uses-as-let",
                r##"(require "as-let") (provide m)
                    (define-syntax m (syntax-rules () [(_ n v) (let n (+ v 0))]))"##,
            ),
        ],
        program: r##"(require "uses-as-let") (m w 4) w"##,
        expected: "4",
        works: Now,
    },
    // A require of the prelude that renames its names shadows the prelude's own
    Case {
        modules: &[(
            "renames-prelude",
            r##"(require (only-in "#%private/steel/stdlib" [define let])) (provide m)
                (define-syntax m (syntax-rules () [(_ n v) (let n v)]))"##,
        )],
        program: r##"(require "renames-prelude") (m w 4) w"##,
        expected: "4",
        works: Now,
    },
    // An imported variable hides the prelude's macro of its name, in the code and in its
    // templates, as a Racket module's imports shadow its language
    Case {
        modules: &[(
            "my-fns",
            "(provide syntax-error when)
             (define (syntax-error msg . xs) (list 'se msg))
             (define (when x . xs) (list 'my-when x))",
        )],
        program: r##"(require "my-fns")
                     (define-syntax m (syntax-rules () [(_ x) (when x 1)]))
                     (list (syntax-error "hi" 1) (when 1 2) (m 5))"##,
        expected: r#"((se "hi") (my-when 1) (my-when 5))"#,
        works: Now,
    },
    Case {
        modules: &[
            (
                "my-fns",
                "(provide when) (define (when x . xs) (list 'my-when x))",
            ),
            (
                "uses-fns",
                r##"(require "my-fns") (provide go m)
                    (define (go) (when 1 2))
                    (define-syntax m (syntax-rules () [(_ x) (when x 1)]))"##,
            ),
        ],
        // The prelude's `when` where the code doesn't import another
        program: r##"(require "uses-fns") (list (go) (m 7) (when 1 2))"##,
        expected: "((my-when 1) (my-when 7) 2)",
        works: Now,
    },
    Case {
        modules: &[(
            "my-fns",
            "(provide when) (define (when x . xs) (list 'my-when x))",
        )],
        program: r##"(require (prefix-in f: "my-fns")) (list (f:when 1 2) (when 1 2))"##,
        expected: "((my-when 1) 2)",
        works: Now,
    },
    // A module's define of a core form's name hides the form in the module, and in the code
    // that imports it
    Case {
        modules: &[(
            "own-forms",
            r##"(provide run let)
                (define (g) (let 1 2))
                (define (let a b) (+ a b))
                (define (if a b c) (list a b c))
                (define (run)
                  (list (g) (let 3 4) (or #f 5) (if 1 2 3) (and 1 2) (when 1 9) (define 5)))
                (define (define x) (* x 10))"##,
        )],
        program: r##"(require "own-forms") (list (run) (let 10 20) (if #f 1 2))"##,
        expected: "((3 7 5 (1 2 3) 2 9 50) 30 2)",
        works: Now,
    },
    // Two explicit imports of a name from modules of the language disagree, in one require or
    // two. Racket: identifier already required.
    Case {
        modules: &[],
        program: r##"(require (only-in "#%private/steel/stdlib" [let parameterize]))
                     (require (only-in "#%private/steel/control" parameterize))
                     (parameterize ([x 1]) x)"##,
        expected: "error",
        works: Now,
    },
    // A template in a module required for syntax calls the module's function named `let`,
    // which isn't a named let
    Case {
        modules: &[(
            "fn-let",
            r##"(provide m)
                (define (let a b) (list 'fnlet a b))
                (define-syntax m (syntax-rules () [(_) (let car 1)]))"##,
        )],
        program: r##"(require (for-syntax "fn-let"))
                     (define-syntax (t stx)
                       (let ([r (m)])
                         (datum->syntax stx (list 'quote (list (car r) (procedure? (cadr r)) (caddr r))))))
                     (t)"##,
        expected: "(fnlet #true 1)",
        works: Now,
    },
];

// The message an error gives, or the value
fn message(modules: &[(&str, &str)], program: &str) -> String {
    let mut engine = Engine::new();
    for (name, text) in modules {
        engine.register_steel_module(name.to_string(), text.to_string());
    }
    match engine.run(program.to_owned()) {
        Ok(values) => values.last().map(|x| x.to_string()).unwrap_or_default(),
        Err(e) => e.to_string(),
    }
}

// A module that passes on `let` passes on the language's, which checks its names
#[test]
fn reexported_let_is_the_checked_one() {
    let modules = [
        ("passes-let", "(provide let)"),
        ("renames-let", "(provide (rename-out [let rlet]))"),
    ];
    for program in [
        r##"(require (only-in "passes-let" [let llet])) (llet ([1 2]) 3)"##,
        r##"(require "renames-let") (rlet ([1 2]) 3)"##,
    ] {
        let got = message(&modules, program);
        assert!(
            got.contains("let: a binding's name has to be an identifier: 1"),
            "{program}\n  got {got}"
        );
    }
}

// As in Racket, comparing something that isn't an identifier is an error, not #f
#[test]
fn identifier_comparisons_take_identifiers() {
    for program in [
        "(free-identifier=? #'a #'#:k)",
        "(bound-identifier=? #'(a) #'a)",
        "(define-syntax (m stx) (syntax-case stx () [(_ k) (if (free-identifier=? #'k #'else) #''y #''n)])) (m 1)",
    ] {
        let got = message(&[], program);
        assert!(
            got.contains("contract violation, expected: identifier?"),
            "{program}\n  got {got}"
        );
    }
    assert_eq!(message(&[], "(free-identifier=? #'a #'a)"), "#true");
}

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

// A renamed `let` goes through the stdlib's rules, which explain a use they don't take with
// `syntax-error`, pointing at the part that's wrong
#[test]
fn let_rules_explain_bad_uses() {
    let cases = [
        ("(base:let)", "let: expected bindings, or a name and bindings", "base:let"),
        ("(base:let ())", "let: expected a body after the bindings: ()", "base:let"),
        ("(base:let . 3)", "let: expected bindings, or a name and bindings: 3", "3"),
        ("(base:let loop . 3)", "let: expected bindings after the name: loop", "loop"),
        ("(base:let ([x 1]) x . 3)", "let: the body has to be a list of forms: (x . 3)", "base:let"),
        ("(base:let (f y) ([x 1]) x)", "let: a binding has to be [name expression]: f", "f"),
        ("(base:let #(1 2) x)", "let: expected bindings, or a name and bindings: #(1 2)", "#(1 2)"),
        ("(base:let ([x 1]))", "let: expected a body after the bindings: ((x 1))", "([x 1])"),
        ("(base:let ([x]) x)", "let: a binding has to be [name expression]: (x)", "[x]"),
        ("(base:let (x) x)", "let: a binding has to be [name expression]: x", "x"),
        ("(base:let loop)", "let: expected bindings after the name: loop", "loop"),
        ("(base:let loop x 1)", "let: expected a list of bindings: x", "x"),
        ("(base:let ([x 1] . 3) x)", "let: expected a list of bindings: ((x 1) . 3)", "([x 1] . 3)"),
        ("(define (f) (+ 1 (base:let ())))", "let: expected a body after the bindings: ()", "base:let"),
    ];
    // A name that isn't an identifier, which only the language's `let` checks: the stdlib's
    // leaves it to `lambda`
    let checked = [
        ("(base:let ([1 2]) 3)", "let: a binding's name has to be an identifier: 1", "1"),
        ("(base:let ([x 1] [\"s\" 2]) x)", "let: a binding's name has to be an identifier: \"s\"", "\"s\""),
        ("(base:let ([#:k 1]) 3)", "let: a binding's name has to be an identifier: #:k", "#:k"),
        ("(base:let ([(a) 2]) 3)", "let: a binding's name has to be an identifier: (a)", "(a)"),
        ("(base:let loop ([x 1] [2 3]) x)", "let: a binding's name has to be an identifier: 2", "2"),
        ("(base:let 5 ([x 1]) x)", "let: expected bindings, or a name and bindings: 5", "5"),
        ("(base:let \"nm\" ([x 1]) x)", "let: expected bindings, or a name and bindings: \"nm\"", "\"nm\""),
    ];
    let mut wrong = Vec::new();
    // The stdlib's rules, and the language's `let`, which leaves the shapes to them
    let runs = ["#%private/steel/stdlib", "#%private/steel/let"]
        .into_iter()
        .flat_map(|module| cases.iter().map(move |case| (module, case)))
        .chain(checked.iter().map(|case| ("#%private/steel/let", case)));
    for (module, (program, message, at)) in runs {
        let text = format!("(require (only-in \"{module}\" [let base:let]))\n{program}");
        let mut engine = Engine::new();
        let got = match engine.run(text.clone()) {
            Ok(_) => "<no error>".to_owned(),
            Err(e) => {
                let pointed = e
                    .span()
                    .map(|span| text[span.start as usize..span.end as usize].to_owned());
                format!("{} at {:?}", e, pointed)
            }
        };
        if !got.contains(message) || !got.ends_with(&format!("at Some({at:?})")) {
            wrong.push(format!("{module}: {program}\n  expected {message} at {at}\n  got {got}"));
        }
    }
    assert!(wrong.is_empty(), "\n{}", wrong.join("\n"));
}

// R7RS's syntax-error, for a macro of the program's own. A list the template builds isn't
// where the use wrote it, so the error points at the use.
#[test]
fn syntax_error_points_at_the_use() {
    let text = r#"(define-syntax m (syntax-rules () [(_ a b) (syntax-error "m: one form, got" (a b))]))
(m 1 2)"#;
    let err = Engine::new().run(text).unwrap_err();
    let span = err.span().unwrap();
    assert!(err.to_string().contains("m: one form, got (1 2)"), "{err}");
    assert_eq!(&text[span.start as usize..span.end as usize], "m");

    let got = Engine::new()
        .run(r#"(define-syntax n (syntax-rules () [(_) (syntax-error 42 "s\n")])) (n)"#)
        .unwrap_err()
        .to_string();
    assert!(got.contains(r#"bad syntax 42 "s\n""#), "{got}");
}

#[test]
fn syntax_error_in_a_program_macro() {
    let mut engine = Engine::new();
    let got = engine
        .run(
            r#"(define-syntax two (syntax-rules () [(_ a b) (list a b)] [(_ . more) (syntax-error "two takes two forms:" more)]))
               (two 1 2 3)"#,
        )
        .unwrap_err()
        .to_string();
    assert!(got.contains("two takes two forms: (1 2 3)"), "{got}");
}

// The error of a program, and the text where it points
fn error_at(modules: &[(&str, &str)], program: &str) -> (String, String) {
    let mut engine = Engine::new();
    for (name, text) in modules {
        engine.register_steel_module(name.to_string(), text.to_string());
    }
    let err = engine.run(program.to_owned()).unwrap_err();
    let at = err
        .span()
        .map(|span| program[span.start as usize..span.end as usize].to_owned())
        .unwrap_or_default();
    (err.to_string(), at)
}

// Errors in a transformer's code point at the form, as Racket's do, not at the define-syntax
#[test]
fn transformer_code_errors_point_at_the_form() {
    for (program, message, at) in [
        ("(define-syntax (f stx) (displayln 1) (if) #'1)", "if expects a test condition", "if"),
        // The core form's message, or the checked let's
        ("(define-syntax (f stx) (let ([(x) 1]) x) #'1)", "has to be an identifier", "(x)"),
        (
            "(define-syntax (f stx) (let ([x 1] [x 2]) x) #'1)",
            "let: duplicate identifier: x",
            "x",
        ),
    ] {
        let (got, got_at) = error_at(&[], program);
        assert!(got.contains(message), "{program}\n  got {got}");
        assert_eq!(got_at, at, "{program}\n  got {got}");
    }
}

// A let binding a name twice says so, at the second, as Racket's does
#[test]
fn let_reports_names_bound_twice() {
    for program in [
        "(let ([a 1] [b 2] [a 3]) a)",
        "(let loop ([a 1] [b 2] [a 3]) a)",
        r##"(require (prefix-in base: "#%private/steel/let")) (base:let ([a 1] [b 2] [a 3]) a)"##,
        r##"(require (prefix-in base: "#%private/steel/let")) (base:let loop ([a 1] [b 2] [a 3]) a)"##,
    ] {
        let (got, at) = error_at(&[], program);
        assert!(got.contains("let: duplicate identifier: a"), "{program}\n  got {got}");
        assert_eq!(at, "a", "{program}");
        let second = program.rfind("[a 3]").unwrap() + 1;
        let err = Engine::new().run(program.to_owned()).unwrap_err();
        assert_eq!(err.span().unwrap().start as usize, second, "{program}");
    }
    // Names a macro introduces are other names
    let got = message(
        &[],
        "(define-syntax m (syntax-rules () [(_ v) (let ([x 1] [v 2]) x)])) (m x)",
    );
    assert_eq!(got, "1");
}

// At phase 1, a module's for-syntax imports and its own phase 1 definitions shadow its
// language, as at phase 0
#[test]
fn phase1_bindings_shadow_the_language() {
    let modules = [(
        "own-forms",
        r#"(provide let let* match lambda)
           (define-syntax let (syntax-rules () [(_ x) (quote (my-let x))]))
           (define-syntax let* (syntax-rules () [(_ x) (quote (my-let* x))]))
           (define-syntax match (syntax-rules () [(_ x) (quote (my-match x))]))
           (define-syntax lambda (syntax-rules () [(_ x) (quote (my-lambda x))]))"#,
    )];
    for (program, expected) in [
        (
            r#"(require (for-syntax "own-forms"))
               (define-syntax (f stx)
                 (datum->syntax stx (list 'quote (list (let 1) (let* 2) (match 3) (lambda 4)))))
               (f)"#,
            "((my-let 1) (my-let* 2) (my-match 3) (my-lambda 4))",
        ),
        (
            r#"(begin-for-syntax
                 (define (let x) (list 'my-let x))
                 (define (match x) (list 'my-match x))
                 (define (g) (let 5)))
               (define-syntax (f stx) (datum->syntax stx (list 'quote (list (let 1) (match 2) (g)))))
               (f)"#,
            "((my-let 1) (my-match 2) (my-let 5))",
        ),
        (
            r#"(define-syntax (f stx)
                 (define (lambda x) (list 'local x))
                 (datum->syntax stx (list 'quote (lambda 2))))
               (f)"#,
            "(local 2)",
        ),
        (
            r#"(define-syntax (f stx) (datum->syntax stx (list 'quote ((let ([let list]) let) 1))))
               (f)"#,
            "(1)",
        ),
        (
            r#"(define-syntax (f stx) (datum->syntax stx (list 'quote ((lambda (let) (let 1)) list))))
               (f)"#,
            "(1)",
        ),
    ] {
        assert_eq!(message(&modules, program), expected, "{program}");
    }
}

// A module's define-for-syntax is phase 1 code for its macros, as a begin-for-syntax is
#[test]
fn define_for_syntax_in_a_module() {
    let modules = [(
        "doubling",
        r#"(provide doubled)
           (define-for-syntax (twice x) (* 2 x))
           (define-syntax (doubled stx)
             (syntax-case stx () [(_ n) (datum->syntax stx (twice (syntax->datum #'n)))]))"#,
    )];
    assert_eq!(message(&modules, r#"(require "doubling") (doubled 21)"#), "42");
}

// define-values takes as many values as it has names
#[test]
fn define_values_counts_values() {
    assert_eq!(
        message(&[], "(define-values (a b) (values 1 2)) (list a b)"),
        "(1 2)"
    );
    for (program, expected, received) in [
        ("(define-values (a b) (values 1 2 3))", 2, 3),
        ("(define-values (a b) (values 1))", 2, 1),
        ("(define-values () (values 1))", 0, 1),
    ] {
        let got = message(&[], program);
        assert!(
            got.contains("define-values: result arity mismatch")
                && got.contains(&format!("expected: {expected} received: {received}")),
            "{program}\n  got {got}"
        );
    }
}

// A call of a local function with the wrong number of arguments fails with its own arity,
// at the call, whatever lifting it out would add to its parameters
#[test]
fn local_function_arity_errors_are_its_own() {
    let program = "(define (g k)\n  (define (loop i) (if (< i k) (loop) 1))\n  (loop 0))\n(g 3)";
    let (got, at) = error_at(&[], program);
    assert!(got.contains("expected 1 arguments, found 0"), "{got}");
    assert_eq!(at, "loop");
    assert_eq!(
        message(
            &[],
            "(define (g k) (define (h a . r) (+ a k (length r))) (list (h 1) (h 1 2 3))) (g 3)"
        ),
        "(4 6)"
    );
    // A wrong call of one group function under a local that rebinds another is still seen
    let program = "(define (h k)\n  (define (f x) (+ x k))\n  (define (g y) ((lambda (g) (f 1 2 3)) 0))\n  (g 0))\n(h 1)";
    let (got, at) = error_at(&[], program);
    assert!(got.contains("expected 1 arguments, found 3"), "{got}");
    assert_eq!(at, "f");
    // A local of the same name taking other arguments is another function
    assert_eq!(
        message(
            &[],
            "(define (g k) (define (f x) (if (> x 10) x (f (+ x k)))) (+ (f 1) ((lambda (f) (f 1 2)) (lambda (a b) (+ a b))))) (g 3)"
        ),
        "16"
    );
}

// A syntax-rules literal named like a core form is that binding: a local of its name isn't it
#[test]
fn core_form_literals_compare_bindings() {
    let program = r#"
        (define-syntax is-if (syntax-rules (if) [(_ if) 'yes] [(_ x) 'no]))
        (define-syntax is-let (syntax-rules (let) [(_ let) 'yes] [(_ x) 'no]))
        (define-syntax is-lambda (syntax-rules (lambda) [(_ lambda) 'yes] [(_ x) 'no]))
        (define-syntax is-define (syntax-rules (define) [(_ define) 'yes] [(_ x) 'no]))
        (list (is-if if) (let ([if 5]) (is-if if))
              (is-let let) (let ([let 5]) (is-let let))
              (is-lambda lambda) ((lambda (lambda) (is-lambda lambda)) 1)
              (is-lambda fn)
              (is-define define) (let ([define 1]) (is-define define)))"#;
    assert_eq!(message(&[], program), "(yes no yes no yes no yes yes no)");
}

// A phase 1 local named like a core form doesn't capture the forms around it: the ones the
// reader or a macro wrote are still the forms, as in Racket
#[test]
fn phase1_locals_named_like_forms() {
    for (program, expected) in [
        (
            r#"(define-syntax (f stx)
                 (define (lambda x) (list 'local x))
                 (datum->syntax stx (list 'quote (list ((λ (let) (let 1)) list) (lambda 2) (let ([z 3]) z)))))
               (f)"#,
            "((1) (local 2) 3)",
        ),
        (
            r#"(begin-for-syntax
                 (define (g)
                   (define (lambda x) (list 'local x))
                   (list ((λ (y) y) 1) (lambda 2) (let ([z 3]) z))))
               (define-syntax (f stx) (datum->syntax stx (list 'quote (g))))
               (f)"#,
            "(1 (local 2) 3)",
        ),
        (
            r#"(define-syntax (f stx)
                 (define (if a b c) (list 'local-if a b c))
                 (datum->syntax stx (list 'quote (list (if 1 2 3) (when #t 4)))))
               (f)"#,
            "((local-if 1 2 3) 4)",
        ),
        (
            r#"(define-syntax (f stx)
                 (define (lambda x) (list 'local x))
                 (syntax-case stx ()
                   [(_ e) #'((lambda (q) q) e)]))
               (f 5)"#,
            "5",
        ),
        // Every spelling of a form: `fn` and `defn` are locals here too
        (
            r#"(define-syntax (f stx)
                 (define (call fn) (fn 3))
                 (define (twice defn) (defn (defn 4)))
                 (datum->syntax stx (list 'quote (list (call list) (twice list)))))
               (f)"#,
            "((3) ((4)))",
        ),
        // A local `if` in one function isn't the `if` of another
        (
            r#"(begin-for-syntax
                 (define (h if) (if 1))
                 (define (k) (list (h list) (if #t 2 3))))
               (define-syntax (f stx) (datum->syntax stx (list 'quote (k))))
               (f)"#,
            "((1) 2)",
        ),
    ] {
        assert_eq!(message(&[], program), expected, "{program}");
    }
}

// A template that binds a name and also refers to its module's variable of that name keeps
// the two apart in phase 1 code, as in Racket
#[test]
fn phase1_template_binders_are_scoped() {
    let modules = [(
        "tmp-macro",
        r#"(provide m)
           (define tmp 10)
           (define-syntax m (syntax-rules () [(_ e) (list (let ([tmp 1]) (+ e tmp)) tmp)]))"#,
    )];
    let program = r#"(require (for-syntax "tmp-macro"))
        (define-syntax (f stx) (datum->syntax stx (list 'quote (m 5))))
        (f)"#;
    assert_eq!(message(&modules, program), "(6 10)");

    // Each binding form's own scope: a body's defines, a let*'s names one at a time, a
    // default seeing only the parameters before it, a quasiquote's data, a local named lambda
    let modules = [(
        "scoped-macros",
        r#"(provide m1 m2 m3 q1 q2)
           (define tmp 10)
           (define-syntax m1 (syntax-rules () [(_) (let ([a 1]) (define tmp 2) (+ a tmp))]))
           (define-syntax m2 (syntax-rules () [(_) (let* ([tmp (+ tmp 1)]) tmp)]))
           (define-syntax m3
             (syntax-rules () [(_) (let () (define (f [a tmp] [tmp 2]) (list a tmp)) (f))]))
           (define-syntax q1 (syntax-rules () [(_) (let ([tmp 1]) `(,tmp (let ([tmp 2]) tmp)))]))
           (define-syntax q2
             (syntax-rules () [(_) (let () (define (g lambda) (lambda tmp)) (g (lambda (x) x)))]))"#,
    )];
    let program = r#"(require (for-syntax "scoped-macros"))
        (begin-for-syntax
          (define (g) (let () (define (fn x) (list 'local x)) (fn 3))))
        (define-syntax (f stx)
          (datum->syntax stx (list 'quote (list (g) (m1) (m2) (m3) (q1) (q2)))))
        (f)"#;
    assert_eq!(
        message(&modules, program),
        "((local 3) 3 11 (10 2) (1 (let ((tmp 2)) tmp)) 10)"
    );
    // A local named quote or syntax is called, a letrec's values don't see its body's defines,
    // a curried define's parameters and case-lambda's clauses are scopes
    let modules = [(
        "more-scoped-macros",
        r#"(provide n1 n2 n3)
           (define tmp 10)
           (define-syntax n1
             (syntax-rules () [(_) (let ([tmp 1]) (letrec ([a tmp]) (define tmp 2) a))]))
           (define-syntax n2
             (syntax-rules () [(_) (let () (define ((mk tmp) x) (+ tmp x)) (list ((mk 1) 2) tmp))]))
           (define-syntax n3
             (syntax-rules ()
               [(_) (let ([f (case-lambda [(tmp) (+ tmp 1)] [(a b) (+ a b tmp)])])
                      (list (f 1) (f 1 2)))]))"#,
    )];
    let program = r#"(require (for-syntax "more-scoped-macros"))
        (begin-for-syntax (define (h quote) (quote 1)) (define (h2 syntax) (syntax 2)))
        (define-syntax (f stx)
          (datum->syntax stx (list 'quote (list (h list) (h2 list) (n1) (n2) (n3)))))
        (f)"#;
    assert_eq!(message(&modules, program), "((1) (2) 1 (3 10) (2 13))");
}

// A local renamed at phase 1 is renamed in a quasisyntax's holes too, and a call of a local
// named `defn` in a body defines nothing
#[test]
fn phase1_renames_reach_holes_and_skip_local_calls() {
    let program = r#"(define-syntax (m stx) (define (g if) #`(quote #,(if 1))) (g list))
        (begin-for-syntax (define (f2 defn tmp) (defn tmp) tmp))
        (define-syntax (n stx) (datum->syntax stx (f2 (lambda (x) x) 7)))
        (list (m) (n))"#;
    assert_eq!(message(&[], program), "((1) 7)");
}

// A letrec's body is a definition context of its own, as in Racket
#[test]
fn letrec_body_defines_are_its_own() {
    assert_eq!(
        message(&[], "(let ([tmp 1]) (letrec ([a tmp]) (define tmp 2) a))"),
        "1"
    );
}
