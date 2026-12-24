use crate::compiler::passes::contracts::{ContractFacts, ProvenCalls};
use crate::config::ContractChecking;
use crate::steel_vm::engine::Engine;
use crate::SteelVal;

const MODULE: &str = r#"
(provide (contract/out add (->/c fixnum? fixnum? fixnum?))
         (contract/out bad-result (->/c fixnum? string?))
         (contract/out pair-up (->/c any/c list? any/c))
         (contract/out positive (->/c (>/c 0) fixnum?))
         (contract/out total (->/c (listof fixnum?) fixnum?)))

(define (add a b) (+ a b))
(define (bad-result a) a)
(define (pair-up a b) (cons a b))
(define (positive a) a)
(define (total xs) (apply + xs))
"#;

fn engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("checked".to_owned(), MODULE.to_owned());
    engine
}

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine.run(program.to_owned()).unwrap().pop().unwrap()
}

// `call` raises, and what it raises is a contract violation. A call can
// raise for a reason of its own, so that it raised is not enough.
fn assert_breaks_a_contract(engine: &mut Engine, call: &str) {
    let error = engine.run(call.to_owned()).expect_err(call);
    assert_eq!(
        error.kind(),
        crate::rerrs::ErrorKind::ContractViolation,
        "{call}: {error}"
    );
}

fn error_message(engine: &mut Engine, call: &str) -> String {
    let program = format!(
        r#"(require "checked")
           (with-handler (lambda (e) (error-object-message e)) {call})"#
    );
    match run(engine, &program) {
        SteelVal::StringV(s) => s.as_str().to_owned(),
        other => panic!("{call} returned {other} without raising"),
    }
}

#[test]
fn contracts_at_module_boundaries_still_check() {
    let mut engine = engine();
    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (list (add 1 2) (pair-up 'a '(b)) (positive 3))"#
        )
        .to_string(),
        "(3 (a b) 3)"
    );

    let domain = error_message(&mut engine, r#"(add 1 "x")"#);
    assert!(
        domain.contains("argument 2 is") && domain.contains("blaming the caller of add"),
        "{domain}"
    );
    let range = error_message(&mut engine, "(bad-result 1)");
    assert!(
        range.contains("the result is") && range.contains("string?"),
        "{range}"
    );
    let list = error_message(&mut engine, "(pair-up 'a 5)");
    assert!(list.contains("list?"), "{list}");
    let refined = error_message(&mut engine, "(positive -1)");
    assert!(refined.contains("(>/c 0)"), "{refined}");
}

#[test]
fn each_contracted_function_keeps_its_own_contract() {
    let mut engine = engine();
    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (map (lambda (f) (contract->string (get-contract-struct f)))
                    (list add bad-result pair-up positive))"#
        )
        .to_string(),
        r#"("(-> fixnum? fixnum? fixnum?)" "(-> fixnum? string?)" "(-> any/c list? any/c)" "(-> (>/c 0) fixnum?)")"#
    );
}

const CALLER: &str = r#"
(require "checked")
(provide use use-refined use-total literal wrong-literal)
(define (use x) (add x 1))
(define (use-refined x) (positive x))
(define (use-total xs) (total xs))
(define (literal) (positive 10))
(define (wrong-literal) (positive -10))
"#;

// The definition of `name` in a fully expanded program
fn definition(program: &str, name: &str) -> String {
    let start = program
        .find(&format!("__%#__{name}\n"))
        .unwrap_or_else(|| panic!("no definition of {name} in {program}"));
    let end = program[start..]
        .find("(define")
        .map_or(program.len(), |i| start + i);
    program[start..end].to_owned()
}

// A contract of builtin predicates and comparisons is checked by a function
// another module can inline, so its calls have no `bind/c` closure left. A
// call with literal arguments is checked when it is compiled.
#[test]
fn type_contracts_are_inlined_into_callers() {
    let mut engine = engine();
    engine.register_steel_module("caller".to_owned(), CALLER.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();
    let use_body = definition(&program, "use");
    assert!(use_body.contains("#%prim.fixnum?"), "{use_body}");
    let refined_body = definition(&program, "use-refined");
    assert!(refined_body.contains("#%prim.>"), "{refined_body}");
    // `listof` is a call of the function that tests a list
    let total_body = definition(&program, "use-total");
    assert!(total_body.contains("#%prim.list?"), "{total_body}");
    assert!(program.contains("add##contracted"), "{program}");
    assert!(program.contains("positive##contracted"), "{program}");
    assert!(program.contains("total##contract-slow"), "{program}");

    // The argument check is gone, and the call is left or is known to fail
    let literal = definition(&program, "literal");
    assert!(
        !literal.contains("#%prim.>") && literal.contains("contract-output"),
        "{literal}"
    );
    let wrong = definition(&program, "wrong-literal");
    assert!(
        !wrong.contains("#%prim.>")
            && !wrong.contains("contract-output")
            && wrong.contains("positive##contract-slow"),
        "{wrong}"
    );
}

const BLAMED: &str = r#"
(require "checked")
(provide inlined refined result applied)
(define (inlined x) (list 1 (add x "y")))
(define (refined x) (list 1 (positive x)))
(define (result x) (list 1 (bad-result x)))
(define (applied x) (list 1 (apply add (list x "y"))))
"#;

// A violation points at the call that broke the contract when the compiler
// wrote the checks for that call. One it didn't, like a call through
// `apply`, points at the contract.
#[test]
fn violations_point_at_the_call() {
    let mut engine = engine();
    engine.register_steel_module("blamed".to_owned(), BLAMED.to_owned());
    assert_calls_blamed(
        &mut engine,
        &[
            ("(inlined 1)", "add"),
            ("(refined -1)", "positive"),
            ("(result 1)", "bad-result"),
            ("(applied 1)", "(->/c fixnum? fixnum? fixnum?)"),
        ],
    );
}

// A call the compiler wrote the checks for blames the module it is in
#[test]
fn violations_name_the_module_of_the_call() {
    let mut engine = engine();
    engine.register_steel_module("blamed".to_owned(), BLAMED.to_owned());
    engine.run(r#"(require "blamed")"#.to_owned()).unwrap();
    let known = error_message_of(&mut engine, "(inlined 1)");
    assert!(known.contains("blaming the caller of add in blamed"), "{known}");
    // A function used as a value blames the module that used it
    let applied = error_message_of(&mut engine, "(applied 1)");
    assert!(applied.ends_with("blaming the caller of add in blamed"), "{applied}");
    // Code that is in no module has no name to give
    engine.run(r#"(require "checked")"#.to_owned()).unwrap();
    let unnamed = error_message_of(&mut engine, r#"(apply add (list 1 "y"))"#);
    assert!(unnamed.ends_with("blaming the caller of add"), "{unnamed}");
}

const NON_EMPTY: &str = r#"
(provide (contract/out total (->/c (non-empty-listof fixnum?) fixnum?)))
(define (total xs) (apply + xs))
"#;

const NOT_WRITTEN_OUT: &str = r#"
(require "non-empty")
(require "checked")
(provide listed extra early late)
(define (listed x) (list 1 (total x)))
(define (extra x) (list 1 (summed 1 x)))
(define (early x) (list 1 (local-total x)))
(define/contract (local-total xs)
  (->/c (non-empty-listof fixnum?) fixnum?)
  (apply + xs))
(define (late x) (list 1 (local-total x)))
"#;

// A contract the compiler can't write out is checked by the function
// `bind/c` made. A call of it by name goes to a copy that reports where the
// call is. The copy is made before the code around the call runs, so a call
// written before the function has its contract points at the contract.
#[test]
fn calls_of_contracts_not_written_out_point_at_the_call() {
    let mut engine = dependent_engine();
    engine.register_steel_module("non-empty".to_owned(), NON_EMPTY.to_owned());
    engine.register_steel_module("blamed".to_owned(), NOT_WRITTEN_OUT.to_owned());
    assert_eq!(
        run(
            &mut engine,
            r#"(require "blamed")
               (list (listed '(1 2)) (extra 2) (early '(3)) (late '(4)))"#
        )
        .to_string(),
        "((1 3) (1 3) (1 3) (1 4))"
    );
    assert_calls_blamed(
        &mut engine,
        &[
            ("(listed 1)", "total"),
            ("(extra 'x)", "summed"),
            ("(late 1)", "local-total"),
            ("(early 1)", "(->/c (non-empty-listof fixnum?) fixnum?)"),
        ],
    );
    let known = error_message_of(&mut engine, "(listed 1)");
    assert!(known.ends_with("blaming the caller of total in blamed"), "{known}");
}

// Each call raises, with the error pointing at the text given
fn assert_calls_blamed(engine: &mut Engine, calls: &[(&str, &str)]) {
    for (call, blamed) in calls {
        let error = engine
            .run(format!("(require \"blamed\") {call}"))
            .expect_err(call);
        assert_eq!(error.kind(), crate::rerrs::ErrorKind::ContractViolation, "{call}");
        let span = error
            .span()
            .unwrap_or_else(|| panic!("{call} raised without a span"));
        let source = span
            .source_id
            .and_then(|id| engine.get_source(&id))
            .unwrap_or_else(|| panic!("{call} raised without a source"));
        assert_eq!(
            source.get(span.start as usize..span.end as usize),
            Some(*blamed),
            "{call}: {error:?}"
        );
    }
}

const DEPENDENT_MODULE: &str = r#"
(provide (contract/out vector-at (->i ([v vector?] [i (v) (</c (vector-length v))]) [result any/c]))
         (contract/out below (->i ([x (limit) (</c limit)] [limit number?]) any))
         (contract/out ordered (->i ([low number?] [high number?])
                                    #:pre (low high) (<= low high)
                                    [result (low) (>=/c low)]
                                    #:post (result high) (<= result high)))
         (contract/out keyed (->i ([x number?] #:low [low number?]) [result (low) (>=/c low)]))
         (contract/out limited (->/c (>/c (limit)) any/c))
         (contract/out summed (->i ([n int?]) #:rest [xs (n) (listof int?)] any))
         (contract/out padded (->i ([s string?])
                                   ([width (s) (>=/c (string-length s))] #:fill [fill char?])
                                   any))
         (contract/out in-order (->i ([low number?] [high number?]) #:pre (low high) (<= low high) any))
         (contract/out limited-to-positive (->/c (>/c 0) any/c))
         (contract/out sized (->i ([s string?]) [result (s) (>/c (string-length s))]))
         (contract/out wide (->i ([a number?] [b number?] [c number?] #:d [d number?]) any))
         limits-made
         through-define)

(define made 0)
(define (limit)
  (set! made (+ made 1))
  0)
(define (limited x) x)
(define (padded s [width 5] #:fill [fill #\space]) (list s width fill))
(define (in-order low high) (- high low))
(define (summed n . xs) (apply + n xs))
(define (limited-to-positive x) (quotient x 2))
(define (limits-made) made)
(define (sized s) (string-length s))
(define (wide a b c #:d d) (list a b c d))

(define (vector-at v i) (vector-ref v i))
(define (below x limit) (- limit x))
(define (ordered low high)
  (cond
    [(= low 0) (- low 1)]
    [(= low 1) (+ high 1)]
    [else low]))
(define (keyed x #:low low) (max x low))

(define/contract (through-define low high)
  (->i ([low int?] [high (low) (>=/c low)]) [result (low high) (>=/c (- high low))])
  (- high low 1))
"#;

fn dependent_engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("checked".to_owned(), DEPENDENT_MODULE.to_owned());
    engine
}

#[test]
fn dependent_contracts_check_at_module_boundaries() {
    let mut engine = dependent_engine();
    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (list (vector-at (vector 'a 'b) 1) (below 1 3) (ordered 2 5) (keyed 1 #:low 4))"#
        )
        .to_string(),
        "(b 2 2 4)"
    );

    // Optional arguments that are left out are not checked or passed on
    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (list (padded "ab") (padded "ab" 7) (padded "ab" #:fill #\x) (padded #:fill #\x "ab" 7))"#
        )
        .to_string(),
        r#"(("ab" 5 #\space) ("ab" 7 #\space) ("ab" 5 #\x) ("ab" 7 #\x))"#
    );
    // A call without a required keyword breaks the contract
    let missing = engine
        .run(r#"(require "checked") (keyed 1)"#.to_owned())
        .unwrap_err();
    assert!(missing.to_string().contains("the argument #:low is missing"), "{missing}");

    for (call, expected) in [
        ("(vector-at (vector 'a 'b) 2)", "argument 2 is"),
        ("(vector-at (vector 'a 'b) 2)", "blaming the caller of vector-at"),
        ("(vector-at '(a b) 0)", "argument 1 is"),
        ("(below 3 3)", "argument 1 is"),
        ("(below 3 'three)", "argument 2 is"),
        ("(ordered 5 2)", "#:pre condition"),
        ("(ordered 0 2)", "the result is"),
        ("(ordered 0 2)", "blaming ordered"),
        ("(ordered 1 2)", "#:post condition"),
        ("(keyed 1 #:low 'four)", "argument #:low is"),
        ("(padded \"ab\" 1)", "argument 2 is"),
        ("(padded \"ab\" #:fill 5)", "argument #:fill is"),
        ("(through-define 3 2)", "argument 2 is"),
        ("(through-define 1 2)", "the result is"),
    ] {
        let message = error_message(&mut engine, call);
        assert!(message.contains(expected), "{call}: {message}");
    }

    // A contract that depends on nothing is made once, however it is checked
    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (list (limited 1) (limited 2) (limited 3) (limits-made))"#
        )
        .to_string(),
        "(1 2 3 1)"
    );

    assert_eq!(
        run(
            &mut engine,
            r#"(require "checked")
               (contract->string (get-contract-struct vector-at))"#
        )
        .to_string(),
        r#""(->i ((v vector?) (i (v) (</c (vector-length v)))) (result any/c))""#
    );
}

const DEPENDENT_CALLER: &str = r#"
(require "checked")
(provide use-at use-ordered use-keyed use-summed)
(define (use-at v i) (vector-at v i))
(define (use-ordered low high) (ordered low high))
(define (use-keyed x) (keyed x #:low 1))
(define (use-summed x) (summed x 1 2))
"#;

// An `->i` contract whose arguments are all required and given by position is
// checked by a function another module can inline, as the plain checks it
// stands for.
#[test]
fn dependent_contracts_are_inlined_into_callers() {
    let mut engine = dependent_engine();
    engine.register_steel_module("caller".to_owned(), DEPENDENT_CALLER.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();

    let at = definition(&program, "use-at");
    assert!(
        at.contains("#%prim.vector?") && at.contains("#%prim.vector-length") && at.contains("#%prim.<"),
        "{at}"
    );
    let ordered = definition(&program, "ordered##contracted");
    assert!(
        ordered.contains("#%prim.<=") && ordered.contains("#%dependent-result-violation"),
        "{ordered}"
    );
    // One with keyword or optional arguments is checked the same way, and
    // one with `#:rest` is left to `bind/c`
    let keyed = definition(&program, "keyed##contracted");
    assert!(keyed.contains("#%prim.number?"), "{keyed}");
    let summed = definition(&program, "use-summed");
    assert!(!summed.contains("#%prim."), "{summed}");
    assert!(program.contains("vector-at##contracted"), "{program}");
    assert!(program.contains("padded##contracted"), "{program}");
    assert!(!program.contains("summed##contract-slow"), "{program}");
}

const DEPENDENT_BLAMED: &str = r#"
(require "checked")
(provide argument condition result)
(define (argument v) (list 1 (vector-at v 9)))
(define (condition x) (list 1 (ordered x 0)))
(define (result x) (list 1 (ordered 0 x)))
"#;

#[test]
fn dependent_violations_point_at_the_call() {
    let mut engine = dependent_engine();
    engine.register_steel_module("blamed".to_owned(), DEPENDENT_BLAMED.to_owned());
    assert_calls_blamed(
        &mut engine,
        &[
            ("(argument (vector 1))", "vector-at"),
            ("(condition 5)", "ordered"),
            ("(result 5)", "ordered"),
        ],
    );
}

// What compiling a module that calls the contracted functions raises, with
// calls that are known to break a contract made errors
fn checked_compile_error(module: &str) -> Option<String> {
    let mut engine = dependent_engine();
    engine.check_contracts_when_compiling(ContractChecking::Error);
    engine.register_steel_module("caller".to_owned(), module.to_owned());
    let error = engine.run(r#"(require "caller")"#.to_owned()).err()?;
    let span = error.span().expect("the error has a span");
    let source = span
        .source_id
        .and_then(|id| engine.get_source(&id))
        .expect("the error has a source");
    Some(format!(
        "{} at {}",
        error,
        source.get(span.start as usize..span.end as usize).unwrap()
    ))
}

#[test]
fn calls_known_to_break_a_contract_can_be_compile_errors() {
    // None of these run: the functions are only defined
    for (module, function) in [
        ("(define (f) (limited-to-positive -4))", "limited-to-positive"),
        ("(define (f x) (if x (below 3 3) 0))", "below"),
        ("(define (f) (in-order 5 2))", "in-order"),
    ] {
        let error = checked_compile_error(&format!("(require \"checked\") (provide f) {module}"))
            .unwrap_or_else(|| panic!("{module} compiled"));
        assert!(
            error.contains(&format!("always breaks the contract of {function}"))
                && error.ends_with(&format!(" at {function}")),
            "{module}: {error}"
        );
    }

    // Calls that can pass, or that only run time can decide, still compile
    for module in [
        "(define (f) (limited-to-positive 4))",
        "(define (f x) (limited-to-positive x))",
        "(define (f v) (vector-at v 5))",
        "(define (f) (vector-at (vector 1 2) 1))",
        "(define (f x) (if (> x 0) (limited-to-positive x) 0))",
        "(define (f x) (keyed x #:low 1))",
    ] {
        let error = checked_compile_error(&format!("(require \"checked\") (provide f) {module}"));
        assert_eq!(error, None, "{module}");
    }
}

// Without the setting, the same call is an error only when it runs
#[test]
fn calls_known_to_break_a_contract_compile_by_default() {
    let mut engine = dependent_engine();
    engine.register_steel_module(
        "caller".to_owned(),
        r#"(require "checked") (provide f) (define (f) (limited-to-positive -4))"#.to_owned(),
    );
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    assert_breaks_a_contract(&mut engine, "(f)");
}

const DEFINED: &str = r#"
(provide half count-down sum-down reassigned literal wrong-literal guarded mistyped fresh unknown)

(define/contract (half x)
  (->/c (>/c 0) fixnum?)
  (quotient x 2))

(define/contract (add a b)
  (->/c fixnum? fixnum? any/c)
  (+ a b))

(define/contract (at v i)
  (->i ([v vector?] [i (v) (</c (vector-length v))]) any)
  (vector-ref v i))

;; The contract is checked when something else calls the function, and not
;; when it calls itself
(define/contract (count-down n)
  (->/c (>=/c 0) any/c)
  (if (<= n 0)
      (list 'done n)
      (count-down (- n 2))))

(define/contract (sum-down n)
  (->/c (>=/c 0) any/c)
  (if (<= n 0)
      n
      (+ 1 (sum-down (- n 2)))))

(define/contract (reassigned x)
  (->/c fixnum? any/c)
  x)
(set! reassigned (lambda (x) (list 'replaced x)))

(define (literal) (half 10))
(define (wrong-literal) (half -10))
(define (guarded x) (if (fixnum? x) (add x 2) 0))
(define (mistyped s) (if (string? s) (add s 1) 0))
(define (fresh) (at (vector 1 2 3) 1))
(define (unknown x) (add x 2))
"#;

fn defined_engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("defined".to_owned(), DEFINED.to_owned());
    engine
}

// A function defined with `define/contract` is checked by a function the
// rest of its module can inline, like one provided with `contract/out`.
#[test]
fn defined_contracts_are_inlined_into_callers() {
    let mut engine = defined_engine();
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "defined")"#, None)
        .unwrap();

    let literal = definition(&program, "literal");
    assert!(
        !literal.contains("#%prim.") && !literal.contains("contract-slow"),
        "{literal}"
    );
    let wrong = definition(&program, "wrong-literal");
    assert!(
        !wrong.contains("#%prim.") && wrong.contains("half##contract-slow"),
        "{wrong}"
    );
    assert!(program.contains("half##contract-raw"), "{program}");
    assert!(!program.contains("reassigned##contract-raw"), "{program}");
}

// A check the types of the arguments settle is decided when it is compiled
#[test]
fn checks_the_types_settle_are_decided() {
    let mut engine = defined_engine();
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "defined")"#, None)
        .unwrap();

    // The test the caller made is the only one left
    let guarded = definition(&program, "guarded");
    assert_eq!(guarded.matches("#%prim.fixnum?").count(), 1, "{guarded}");
    assert!(!guarded.contains("contract-slow"), "{guarded}");

    // A string is never a fixnum, so only the report is left
    let mistyped = definition(&program, "mistyped");
    assert!(
        !mistyped.contains("#%prim.fixnum?") && mistyped.contains("add##contract-slow"),
        "{mistyped}"
    );

    let fresh = definition(&program, "fresh");
    assert!(
        !fresh.contains("#%prim.vector?") && fresh.contains("#%prim.vector-length"),
        "{fresh}"
    );

    // Nothing is known about this argument, so its check stays
    let unknown = definition(&program, "unknown");
    assert!(unknown.contains("#%prim.fixnum?"), "{unknown}");
}

#[test]
fn defined_contracts_still_check() {
    let mut engine = defined_engine();
    assert_eq!(
        run(
            &mut engine,
            r#"(require "defined")
               (list (half 10) (literal) (guarded 3) (guarded "x") (fresh) (unknown 1)
                     (count-down 3) (sum-down 3) (reassigned "anything")
                     (contract->string (get-contract-struct half)))"#
        )
        .to_string(),
        r#"(5 5 5 0 2 3 (done -1) 1 (replaced "anything") "(-> (>/c 0) fixnum?)")"#
    );

    for (call, expected) in [
        ("(half -10)", "argument 1 is"),
        ("(half -10)", "blaming the caller of half"),
        ("(wrong-literal)", "argument 1 is"),
        ("(mistyped \"s\")", "argument 1 is"),
        ("(unknown 'x)", "argument 1 is"),
        ("(count-down -3)", "argument 1 is"),
        ("(sum-down -3)", "argument 1 is"),
    ] {
        let program = format!(
            r#"(require "defined")
               (with-handler (lambda (e) (error-object-message e)) {call})"#
        );
        let message = run(&mut engine, &program).to_string();
        assert!(message.contains(expected), "{call}: {message}");
    }
}

// The types settle some violations that literal arguments alone don't
const INLINED_CALLER: &str = r#"
(require "through")
(provide caller)
(define (caller) (through "s"))
"#;

#[test]
fn violations_the_types_settle_can_be_compile_errors() {
    // The call of `add` breaks its contract only where `through` is inlined
    // into `caller`, so the pass that checks calls where they are written
    // finds nothing
    let mut engine = engine();
    engine.check_contracts_when_compiling(ContractChecking::Error);
    engine.register_steel_module(
        "through".to_owned(),
        r#"(require "checked")
           (provide through)
           (define (through x) (add x 1))"#
            .to_owned(),
    );
    engine.register_steel_module("caller".to_owned(), INLINED_CALLER.to_owned());
    let error = engine
        .run(r#"(require "caller")"#.to_owned())
        .expect_err("the call always breaks a contract");
    assert!(
        error.to_string().contains("always breaks the contract of add"),
        "{error}"
    );
}

// The same goes for one defined outside a module, for the builtin predicates.
// The contract module's own functions, like `>/c`, are only known by name
// there, and a name can have been defined again since.
#[test]
fn contracts_defined_at_the_top_level_are_checked_directly() {
    let mut engine = Engine::new();
    let program = engine
        .emit_fully_expanded_ast_to_string(
            "(define/contract (top x) (->/c fixnum? fixnum?) (quotient x 2))",
            None,
        )
        .unwrap();
    assert!(program.contains("top##contract-raw"), "{program}");

    let mut engine = Engine::new();
    let result = engine
        .run(
            r#"(define/contract (top x) (->/c fixnum? fixnum?) (quotient x 2))
               (list (top 10) (with-handler (lambda (e) (error-object-message e)) (top "ten")))"#
                .to_owned(),
        )
        .unwrap()
        .pop()
        .unwrap()
        .to_string();
    assert!(
        result.starts_with("(5 ") && result.contains("argument 1 is"),
        "{result}"
    );
}

// A module that calls the functions of DEPENDENT_MODULE and provides `f`,
// compiled with `checking`, and what the engine was left with
fn dependent_caller(module: &str, checking: ContractChecking) -> (Engine, crate::rvals::Result<()>) {
    let mut engine = dependent_engine();
    engine.check_contracts_when_compiling(checking);
    engine.register_steel_module(
        "caller".to_owned(),
        format!("(require \"checked\") (provide f) {module}"),
    );
    let compiled = engine.run(r#"(require "caller")"#.to_owned()).map(|_| ());
    (engine, compiled)
}

// These calls are checked where they are written: no inlining gets the checks
// of a keyword argument, an optional one, or a contract this long into `f`
#[test]
fn calls_are_checked_against_the_contract_where_they_are() {
    for (module, reason) in [
        (
            "(define (f) (ordered 5 2))",
            "contract of ordered: its #:pre condition (<= low high) is false",
        ),
        (
            r#"(define (f) (keyed "x" #:low 1))"#,
            r#"contract of keyed: argument 1 is "x", which number? refuses"#,
        ),
        (
            "(define (f) (keyed 1 #:low 'a))",
            "contract of keyed: argument #:low is a, which number? refuses",
        ),
        (
            r#"(define (f) (padded "abc" 1))"#,
            "contract of padded: argument 2 is 1, which (>=/c (string-length s)) refuses",
        ),
        (
            "(define (f x) (keyed (symbol->string x) #:low 1))",
            "contract of keyed: argument 1 is of type string, which number? refuses",
        ),
    ] {
        let (_, compiled) = dependent_caller(module, ContractChecking::Error);
        let error = compiled.expect_err(module).to_string();
        assert!(error.contains(reason), "{module}: {error}");
    }

    // Calls that pass, or that only run time can decide, compile
    for module in [
        "(define (f) (ordered 2 5))",
        "(define (f x) (keyed x #:low 1))",
        r#"(define (f) (padded "abc" 3 #:fill #\x))"#,
        r#"(define (f) (padded "abc"))"#,
        "(define (f x) (keyed (string->number x) #:low 1))",
    ] {
        let (_, compiled) = dependent_caller(module, ContractChecking::Error);
        assert!(compiled.is_ok(), "{module}: {compiled:?}");
    }
}

#[test]
fn every_call_that_breaks_a_contract_is_reported() {
    let module = r#"(define (f x) (if x (keyed "x" #:low 1) (keyed 3 #:low 1)))
                    (define (unused) (ordered 5 2))"#;

    let (_, compiled) = dependent_caller(module, ContractChecking::Error);
    let error = compiled.expect_err("two calls break a contract").to_string();
    assert!(
        error.contains("contract of keyed")
            && error.contains("(and 1 other call breaks a contract)"),
        "{error}"
    );

    // A warning leaves the module compiled, and the calls to fail when they run
    let (mut engine, compiled) = dependent_caller(module, ContractChecking::Warn);
    compiled.unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains("contract of keyed"), "{warnings:?}");
    assert!(warnings[1].contains("contract of ordered"), "{warnings:?}");
    assert!(engine.take_contract_warnings().is_empty());
    assert_breaks_a_contract(&mut engine, "(f #t)");
    assert_eq!(run(&mut engine, "(f #f)").to_string(), "3");
}

const PROVEN: &str = r#"
(require "checked")
(provide all-given result-checked typed)
(define (all-given) (padded "abc" 3 #:fill #\x))
(define (result-checked) (keyed 2 #:low 1))
(define (typed x) (padded (symbol->string x)))
"#;

fn proven_engine(proven: ProvenCalls) -> Engine {
    let mut engine = dependent_engine();
    engine.virtual_machine.compiler.write().proven_calls = proven;
    engine.register_steel_module("proven".to_owned(), PROVEN.to_owned());
    engine
}

fn proven_program(proven: ProvenCalls) -> String {
    proven_engine(proven)
        .emit_fully_expanded_ast_to_string(r#"(require "proven")"#, None)
        .unwrap()
}

fn proven_results(proven: ProvenCalls) -> String {
    run(
        &mut proven_engine(proven),
        r#"(require "proven") (list (all-given) (result-checked) (typed 'ab))"#,
    )
    .to_string()
}

const PROVEN_RESULTS: &str = r#"(("abc" 3 #\x) 2 ("ab" 5 #\space))"#;

// A call whose arguments are known to pass calls the function without the
// checks of its arguments. The result is still checked.
#[test]
fn calls_known_to_pass_skip_the_checks_of_their_arguments() {
    let program = proven_program(ProvenCalls::Unchecked);
    for name in ["all-given", "result-checked", "typed"] {
        let body = definition(&program, name);
        assert!(
            !body.contains("##contracted")
                && !body.contains("##contract-at")
                && !body.contains("unsupplied"),
            "{name}: {body}"
        );
    }
    let all_given = definition(&program, "all-given");
    assert!(!all_given.contains("contract-slow"), "{all_given}");
    let checked = definition(&program, "result-checked");
    assert!(checked.contains("#%dependent-result-violation"), "{checked}");

    assert_eq!(proven_results(ProvenCalls::Unchecked), PROVEN_RESULTS);
}

// With the checks left in, a call the types settled checks its argument.
// When the proofs are being verified, the check failing is reported as the
// compiler's mistake. Folding still takes out the checks of constants: it
// runs them.
#[test]
fn proofs_can_be_left_in_to_verify_them() {
    let checked = definition(&proven_program(ProvenCalls::Checked), "typed");
    assert!(
        checked.contains("##contract-at") && !checked.contains("#%contract-proof-failed"),
        "{checked}"
    );
    assert_eq!(proven_results(ProvenCalls::Checked), PROVEN_RESULTS);

    let verified = definition(&proven_program(ProvenCalls::Verified), "typed");
    assert!(
        verified.contains("#%prim.string?") && verified.contains("#%contract-proof-failed"),
        "{verified}"
    );
    assert_eq!(proven_results(ProvenCalls::Verified), PROVEN_RESULTS);
}

// The result of a call is checked when the call is known to pass its
// argument checks
#[test]
fn results_are_checked_for_calls_known_to_pass() {
    const CALLER: &str =
        r#"(require "checked") (provide f) (define (f x) (sized (symbol->string x)))"#;
    let mut engine = dependent_engine();
    engine.register_steel_module("caller".to_owned(), CALLER.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();
    let body = definition(&program, "f");
    assert!(!body.contains("#%prim.string?"), "{body}");

    let mut engine = dependent_engine();
    engine.register_steel_module("caller".to_owned(), CALLER.to_owned());
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    let error = error_message(&mut engine, "(f 'ab)");
    assert!(error.contains("the result is 2") && error.contains("blaming sized"), "{error}");
}

const SIZED_MODULE: &str = r#"
(provide (contract/out at (->i ([v vector?] [i (v) (</c (vector-length v))]) any))
         (contract/out nth (->i ([l list?] [i (l) (</c (length l))]) any))
         (contract/out pop-at (->i ([v vector?] [i (v) (</c (vector-length v))]) any)))

(define (at v i) (vector-ref v i))
(define (nth l i) (list-ref l i))
(define (pop-at v i)
  (let ([found (vector-ref v i)])
    (mutable-vector-pop! v)
    found))
"#;

fn sized_engine(module: &str) -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("sized".to_owned(), SIZED_MODULE.to_owned());
    engine.register_steel_module(
        "caller".to_owned(),
        format!("(require \"sized\") (provide f) {module}"),
    );
    engine
}

fn sized_compile_error(module: &str) -> Option<String> {
    let mut engine = sized_engine(module);
    engine.check_contracts_when_compiling(ContractChecking::Error);
    let error = engine.run(r#"(require "caller")"#.to_owned()).err()?;
    Some(error.to_string())
}

// A call that makes a vector or a list fixes how long it is, and a contract
// that compares with the length is decided from that
#[test]
fn lengths_from_the_calls_that_make_values_decide_checks() {
    for (module, reason) in [
        (
            "(define (f) (at (vector 1 2 3) 7))",
            "argument 2 is 7, which (</c (vector-length v)) refuses, and argument 1 is a vector of length 3",
        ),
        (
            "(define (f) (let ([v (make-vector 4 0)]) (vector-set! v 0 1) (at v 9)))",
            "and argument 1 is a vector of length 4",
        ),
        (
            "(define (f) (let ([l (list 1 2)]) (nth l 2)))",
            "and argument 1 is a list of length 2",
        ),
        (
            "(define table (list 1 2 3)) (define (f) (nth table 3))",
            "and argument 1 is a list of length 3",
        ),
        (
            "(define (f) (at (immutable-vector 1 2) 2))",
            "and argument 1 is a vector of length 2",
        ),
    ] {
        let error = sized_compile_error(module).unwrap_or_else(|| panic!("{module} compiled"));
        assert!(
            error.contains("always breaks the contract of") && error.contains(reason),
            "{module}: {error}"
        );
    }

    for module in [
        "(define (f) (at (vector 1 2 3) 2))",
        "(define (f) (let ([l (list 1 2)]) (nth l 1)))",
        "(define (f n) (at (make-vector n 0) 2))",
    ] {
        assert_eq!(sized_compile_error(module), None, "{module}");
    }
}

// A vector can be made longer or shorter, so its length is only taken as
// known where nothing can have done that yet
#[test]
fn a_vector_that_can_have_been_resized_has_no_known_length() {
    // Longer by the time of the call
    let grown = "(define (f) (let ([v (vector 1 2 3)]) (vector-push! v 4) (at v 3)))";
    assert_eq!(sized_compile_error(grown), None);
    let mut engine = sized_engine(grown);
    assert_eq!(run(&mut engine, r#"(require "caller") (f)"#).to_string(), "4");

    // Longer through another vector it was stored in
    let stored = r#"(define holder (vector #f))
                    (define (f)
                      (let ([v (vector 1 2 3)])
                        (vector-set! holder 0 v)
                        (vector-push! (vector-ref holder 0) 4)
                        (at v 3)))"#;
    assert_eq!(sized_compile_error(stored), None);
    let mut engine = sized_engine(stored);
    assert_eq!(run(&mut engine, r#"(require "caller") (f)"#).to_string(), "4");

    // The same call run twice: the second finds the vector shorter
    let twice = r#"(define (f)
                     (let ([v (vector 1 2 3)])
                       (define (last) (pop-at v 2))
                       (last)
                       (last)))"#;
    assert_eq!(sized_compile_error(twice), None);
    let mut engine = sized_engine(twice);
    engine.virtual_machine.compiler.write().proven_calls = ProvenCalls::Verified;
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    let error = error_message_of(&mut engine, "(f)");
    assert!(error.contains("pop-at") && !error.contains("the compiler"), "{error}");
}

fn error_message_of(engine: &mut Engine, call: &str) -> String {
    let program = format!("(with-handler (lambda (e) (error-object-message e)) {call})");
    match run(engine, &program) {
        SteelVal::StringV(s) => s.as_str().to_owned(),
        other => panic!("{call} returned {other} without raising"),
    }
}

// A check a length settled is still made, until these proofs are relied
// on. Verifying them leaves it in and reports it failing as a mistake.
#[test]
fn checks_settled_by_a_length_are_left_in() {
    let module = "(define (f) (at (vector 1 2 3) 2))";
    for (proven, verified) in [(ProvenCalls::Unchecked, false), (ProvenCalls::Verified, true)] {
        let mut engine = sized_engine(module);
        engine.virtual_machine.compiler.write().proven_calls = proven;
        let program = engine
            .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
            .unwrap();
        let body = definition(&program, "f");
        assert!(body.contains("#%prim.vector-length"), "{body}");
        assert_eq!(body.contains("#%contract-proof-failed"), verified, "{body}");

        let mut engine = sized_engine(module);
        engine.virtual_machine.compiler.write().proven_calls = proven;
        assert_eq!(run(&mut engine, r#"(require "caller") (f)"#).to_string(), "3");
    }
}

const WRITTEN_OUT: &str = r#"
(require "checked")
(provide partial proven-result three-left four-left)
(define (partial x) (list 1 (keyed x #:low 1)))
(define (proven-result x) (list 1 (sized (symbol->string x))))
(define (three-left a b d) (list 0 (wide a b 1 #:d d)))
(define (four-left a b c d) (wide a b c #:d d))
"#;

// A call with some checks decided makes the others where it is, and then
// calls the function without its contract
#[test]
fn a_call_makes_only_the_checks_left_undecided() {
    let mut engine = dependent_engine();
    engine.register_steel_module("blamed".to_owned(), WRITTEN_OUT.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "blamed")"#, None)
        .unwrap();

    let partial = definition(&program, "partial");
    assert!(
        !partial.contains("##contracted") && !partial.contains("##contract-at"),
        "{partial}"
    );
    assert_eq!(partial.matches("#%prim.number?").count(), 1, "{partial}");
    assert!(partial.contains("keyed##contract-slow"), "{partial}");

    // Only so many are written out at a call
    let three_left = definition(&program, "three-left");
    assert!(
        !three_left.contains("##contracted") && !three_left.contains("##contract-at"),
        "{three_left}"
    );
    let four_left = definition(&program, "four-left");
    assert!(four_left.contains("wide##contract-at"), "{four_left}");

    let mut engine = dependent_engine();
    engine.register_steel_module("blamed".to_owned(), WRITTEN_OUT.to_owned());
    assert_eq!(
        run(
            &mut engine,
            r#"(require "blamed") (list (partial 3) (three-left 1 2 4) (four-left 1 2 3 4))"#
        )
        .to_string(),
        "((1 3) (0 (1 2 1 4)) (1 2 3 4))"
    );

    // A check that fails there is reported as it was, at the call
    let refused = error_message_of(&mut engine, r#"(partial "a")"#);
    assert!(
        refused.contains("number?") && refused.contains("blaming"),
        "{refused}"
    );
    assert_calls_blamed(
        &mut engine,
        &[
            (r#"(partial "a")"#, "keyed"),
            ("(proven-result 'ab)", "sized"),
            (r#"(three-left 1 "b" 4)"#, "wide"),
        ],
    );
}

const TAIL_CALLS: &str = r#"
(require "checked")
(provide argument refined result listed)
(define (argument x) (add x "y"))
(define (refined x) (positive x))
(define (result x) (bad-result x))
(define (listed x) (total x))
"#;

const DEPENDENT_TAIL_CALLS: &str = r#"
(require "checked")
(provide argument condition result keyword)
(define (argument v) (vector-at v 9))
(define (condition x) (ordered x 0))
(define (result x) (ordered 0 x))
(define (keyword x) (keyed x #:low 1))
"#;

// A call in tail position leaves nothing behind to say where it was made.
// The checks the compiler writes for a call are given where it is, so the
// report does not have to find it. A contract that isn't written out, like
// one with `listof`, is given it the same way.
#[test]
fn violations_point_at_calls_in_tail_position() {
    let mut engine = engine();
    engine.register_steel_module("blamed".to_owned(), TAIL_CALLS.to_owned());
    assert_calls_blamed(
        &mut engine,
        &[
            ("(argument 1)", "add"),
            ("(refined -1)", "positive"),
            ("(result 1)", "bad-result"),
            ("(listed 1)", "total"),
        ],
    );

    let mut engine = dependent_engine();
    engine.register_steel_module("blamed".to_owned(), DEPENDENT_TAIL_CALLS.to_owned());
    assert_calls_blamed(
        &mut engine,
        &[
            ("(argument (vector 1))", "vector-at"),
            ("(condition 5)", "ordered"),
            ("(result 5)", "ordered"),
            (r#"(keyword "a")"#, "keyed"),
        ],
    );
}

const REASSIGNED: &str = r#"
(provide old-count)
(define (count-down n)
  (if (= n 0) 'done (count-down (- n 1))))
(define old-count count-down)
(set! count-down (lambda (n) (list 'replaced n)))
"#;

// A function that calls itself in tail position calls whatever its name
// holds by then, like any other call of it
#[test]
fn a_tail_call_of_itself_finds_the_function_assigned_since() {
    let mut engine = Engine::new();
    engine.register_steel_module("reassigned".to_owned(), REASSIGNED.to_owned());
    engine.run(r#"(require "reassigned")"#.to_owned()).unwrap();
    assert_eq!(run(&mut engine, "(old-count 3)").to_string(), "(replaced 2)");

    // Outside a module too
    let program = r#"
        (define (loop n) (if (= n 0) 'done (loop (- n 1))))
        (define old loop)
        (set! loop (lambda (n) (list 'replaced n)))
        (old 3)"#;
    assert_eq!(run(&mut Engine::new(), program).to_string(), "(replaced 2)");
}

const FACTS: &str = r#"
(provide (contract/out count-of (->/c list? fixnum?))
         (contract/out name-of (->/c fixnum? string?))
         (contract/out shout (->/c string? string?))
         (contract/out total-of (->/c list? int?))
         (contract/out half-of (->/c int? int?)))
(define (total-of xs) (apply + xs))
(define (half-of n) (quotient n 2))
(define (count-of xs) (length xs))
(define (name-of n) (number->string n))
(define (shout s) (string-append s "!"))
"#;

const FACTS_CALLER: &str = r#"
(require "facts")
(provide chained halved wrong-result wrong-after described walked)
(define (chained xs) (shout (name-of (count-of xs))))
(define (halved xs) (half-of (total-of xs)))
(define (wrong-result xs) (shout (count-of xs)))
(define (wrong-after n) (name-of n) (count-of n))

(define/contract (described xs)
  (->/c list? fixnum?)
  (count-of xs))

(define/contract (walked xs)
  (->/c list? fixnum?)
  (if (null? xs)
      (count-of xs)
      (walked (car xs))))
"#;

fn facts_engine(facts: ContractFacts, proven: ProvenCalls) -> Engine {
    let mut engine = Engine::new();
    {
        let mut compiler = engine.virtual_machine.compiler.write();
        compiler.contract_facts = facts;
        compiler.proven_calls = proven;
    }
    engine.register_steel_module("facts".to_owned(), FACTS.to_owned());
    engine.register_steel_module("caller".to_owned(), FACTS_CALLER.to_owned());
    engine
}

// A call that returned had arguments its contract accepts, and gave back a
// result it accepts. That finds a later call that can only fail.
#[test]
fn what_a_contract_says_of_a_call_finds_violations_after_it() {
    let mut engine = facts_engine(ContractFacts::FindViolations, ProvenCalls::Unchecked);
    engine.check_contracts_when_compiling(ContractChecking::Warn);
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains("contract of shout"), "{warnings:?}");
    assert!(warnings[1].contains("contract of count-of"), "{warnings:?}");
    assert_eq!(run(&mut engine, "(chained (list 1 2))").to_string(), r#""2!""#);
    assert_breaks_a_contract(&mut engine, "(wrong-result (list 1))");
}

// How many checks of an argument `body` still makes, as tests of its own or
// as calls of the functions that make them
fn checks_left(body: &str) -> usize {
    [
        "#%prim.list?",
        "#%prim.fixnum?",
        "#%prim.string?",
        "#%prim.int?",
        "##contract-at",
    ]
        .iter()
        .map(|x| body.matches(x).count())
        .sum()
}

// What contracts say decides checks only when it is set to. Then a check of
// what an earlier contract already checked is not made again, and neither
// is one inside a contracted function of what its own contract checked. A
// function that calls itself does so without its contract, so nothing is
// taken as known inside it.
#[test]
fn what_contracts_say_decides_checks_when_set_to() {
    let program = |facts| {
        facts_engine(facts, ProvenCalls::Unchecked)
            .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
            .unwrap()
    };
    let found = program(ContractFacts::FindViolations);
    let decided = program(ContractFacts::DecideChecks);
    // `int?` takes more than fixnums, and what it accepts is known as that
    for name in ["chained", "halved", "described##contract-raw"] {
        let (found, decided) = (definition(&found, name), definition(&decided, name));
        assert!(
            checks_left(&decided) < checks_left(&found),
            "{name}: {decided} against {found}"
        );
    }
    let walked = "walked##contract-raw";
    assert_eq!(
        checks_left(&definition(&decided, walked)),
        checks_left(&definition(&found, walked)),
        "{decided}"
    );

    for facts in [ContractFacts::FindViolations, ContractFacts::DecideChecks] {
        for proven in [ProvenCalls::Unchecked, ProvenCalls::Verified] {
            let mut engine = facts_engine(facts, proven);
            let results = run(
                &mut engine,
                r#"(require "caller")
                   (list (chained (list 1 2)) (described (list 1)) (walked (list (list)))
                         (halved (list 4.0 6)))"#,
            );
            assert_eq!(results.to_string(), r#"("2!" 1 0 5.0)"#, "{facts:?} {proven:?}");
            assert_breaks_a_contract(&mut engine, "(wrong-result (list 1))");
        }
    }
}

// A handler can tell a broken contract from any other error
#[test]
fn a_handler_can_tell_a_contract_violation() {
    let mut engine = engine();
    let kinds = run(
        &mut engine,
        r#"(require "checked")
           (define (caught thunk)
             (with-handler (lambda (e) (list (contract-violation? e) (error-object-kind e)))
                           (thunk)))
           (list (caught (lambda () (add 1 "x")))
                 (caught (lambda () (bad-result 1)))
                 (caught (lambda () (car 5)))
                 (caught (lambda () (error "plain")))
                 (contract-violation? "not an error"))"#,
    );
    assert_eq!(
        kinds.to_string(),
        "((#true contract-violation) (#true contract-violation) (#false type-mismatch) \
         (#false generic) #false)"
    );
}

const PREDICATES: &str = r#"
(provide (contract/out pairs (->/c even-length? any/c))
         (contract/out summed (->/c (listof fixnum?) fixnum?))
         (contract/out names (->/c (listof short-name?) any/c))
         (contract/out counted (->/c counting? any/c))
         (contract/out far (->/c walks-far? any/c))
         calls)
(define (even-length? xs) (and (list? xs) (even? (length xs))))
(define (short-name? s) (and (string? s) (< (string-length s) 4)))
(define (walks-far? n) (if (= n 0) #t (walks-far? (- n 1))))
(define count 0)
(define (counting? x)
  (set! count (+ count 1))
  #t)
(define (calls) count)
(define (pairs xs) xs)
(define (summed xs) (apply + xs))
(define (names xs) xs)
(define (counted x) x)
(define (far n) n)
"#;

const PREDICATE_CALLER: &str = r#"
(require "predicates")
(provide fine near odd-pairs mixed long-name unknown)
(define (near) (far 3))
(define (fine) (list (pairs '(1 2)) (summed (list 1 2 3)) (names '("ab")) (counted 1) (far 100000)))
(define (odd-pairs) (pairs '(1 2 3)))
(define (mixed) (summed (list 1 2 "x")))
(define (long-name) (names '("ab" "toolong")))
(define (unknown xs) (summed xs))
"#;

fn predicate_engine(proven: ProvenCalls) -> Engine {
    let mut engine = Engine::new();
    engine.virtual_machine.compiler.write().proven_calls = proven;
    engine.register_steel_module("predicates".to_owned(), PREDICATES.to_owned());
    engine.register_steel_module("caller".to_owned(), PREDICATE_CALLER.to_owned());
    engine
}

// A contract can be a pure function of its module, or `listof` one. Its
// check is a call of that function, which the compiler runs when the
// argument is a constant. A function that changes something is not pure, so
// its contract is left as it was and it is called once for each check. A
// function that would run for too long is left for the program to run.
#[test]
fn a_pure_function_of_the_module_is_run_to_check_a_constant() {
    let mut engine = predicate_engine(ProvenCalls::Unchecked);
    engine.check_contracts_when_compiling(ContractChecking::Warn);
    engine.run(r#"(require "caller") (require "predicates")"#.to_owned()).unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 3, "{warnings:?}");
    assert!(warnings[0].contains("(1 2 3), which even-length? refuses"), "{warnings:?}");
    assert!(warnings[1].contains("which (listof fixnum?) refuses"), "{warnings:?}");
    assert!(warnings[2].contains("which (listof short-name?) refuses"), "{warnings:?}");

    assert_eq!(
        run(&mut engine, "(list (fine) (calls) (unknown (list 4 5)))").to_string(),
        r#"(((1 2) 6 ("ab") 1 100000) 1 9)"#
    );
    for call in ["(odd-pairs)", "(mixed)", "(long-name)", "(unknown (list 1 'x))"] {
        let error = engine.run(call.to_owned()).expect_err(call);
        assert_eq!(error.kind(), crate::rerrs::ErrorKind::ContractViolation, "{call}");
    }
}

// What running a function of the program proves is not relied on yet: the
// check stays, and verifying the proofs confirms it. `walks-far?` calls
// itself, so inlining and folding do not settle it on their own.
#[test]
fn checks_settled_by_running_a_function_are_left_in() {
    for (proven, verified) in [(ProvenCalls::Unchecked, false), (ProvenCalls::Verified, true)] {
        let program = predicate_engine(proven)
            .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
            .unwrap();
        assert!(program.contains("pairs##contract-slow"), "{program}");
        assert!(!program.contains("counted##contract-slow"), "{program}");
        let near = definition(&program, "near");
        assert!(near.contains("walks-far?"), "{near}");
        assert_eq!(near.contains("#%contract-proof-failed"), verified, "{near}");

        let mut engine = predicate_engine(proven);
        assert_eq!(
            run(&mut engine, r#"(require "caller") (list (near) (fine))"#).to_string(),
            r#"(3 ((1 2) 6 ("ab") 1 100000))"#
        );
    }
}

const FUNCTION_ARGUMENTS: &str = r#"
(provide (contract/out apply-to (->/c (->/c fixnum? fixnum?) fixnum? fixnum?))
         (contract/out call-badly (->/c (->/c fixnum? fixnum?) fixnum?))
         (contract/out both (->/c (->/c fixnum? fixnum?) (->/c string? fixnum?) string? fixnum?))
         (contract/out described (->/c (->/c fixnum? string?) string?))
         (contract/out nested (->/c (->/c (->/c fixnum? fixnum?) fixnum?) fixnum?)))
(define (apply-to f x) (f x))
(define (call-badly f) (f "bad"))
(define (both f g s) (f (g s)))
(define (described f) (contract->string (get-contract-struct f)))
(define (nested h) (h (lambda (x) (+ x 1))))
"#;

const FUNCTION_ARGUMENT_CALLER: &str = r#"
(require "functions")
(provide fine given misused calls counting contract-of-name contract-of-variable)
(define (contract-of-name) (described number->string))
(define (contract-of-variable f) (described f))
(define (inc x) (+ x 1))
(define count 0)
(define (counting n)
  (set! count (+ count 1))
  "not a fixnum")
(define (calls) count)
(define (fine)
  (list (apply-to inc 1) (both inc string-length "abc") (nested (lambda (g) (g 1)))))
(define (given f) (list 1 (apply-to f 1)))
(define (misused) (list 1 (call-badly inc)))
"#;

// An argument that is a function with a contract of its own is passed on
// inside a function the compiler writes, which makes the checks around
// each call of it. A check that fails is reported as the contract module
// would have: the function is blamed for how it calls its argument, and the
// caller for what the argument returns. The argument is called once. What
// the function is handed carries the argument's contract.
#[test]
fn a_function_argument_is_checked_by_code_the_compiler_writes() {
    let mut engine = Engine::new();
    engine.register_steel_module("functions".to_owned(), FUNCTION_ARGUMENTS.to_owned());
    engine.register_steel_module("blamed".to_owned(), FUNCTION_ARGUMENT_CALLER.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "blamed")"#, None)
        .unwrap();
    for written in ["apply-to", "call-badly", "both"] {
        assert!(program.contains(&format!("{written}##contract-slow")), "{written}: {program}");
    }
    // A function that takes a function with a contract is left as it was
    assert!(!program.contains("nested##contract-slow"), "{program}");
    // A function argument that is a name of the module gets its wrapper
    // made once, with the contract attached then. One in a variable gets
    // it made and attached at each call.
    let named = definition(&program, "misused");
    assert!(
        named.contains("call-badly##contract-wrapper0") && !named.contains("attach-contract-struct!"),
        "{named}"
    );
    let variable = definition(&program, "given");
    assert!(
        !variable.contains("##contract-wrapper") && variable.contains("attach-contract-struct!"),
        "{variable}"
    );

    let mut engine = Engine::new();
    engine.register_steel_module("functions".to_owned(), FUNCTION_ARGUMENTS.to_owned());
    engine.register_steel_module("blamed".to_owned(), FUNCTION_ARGUMENT_CALLER.to_owned());
    assert_eq!(run(&mut engine, r#"(require "blamed") (fine)"#).to_string(), "(2 4 2)");
    // The function passed on carries the contract, whether it was a name
    // or came in a variable
    assert_eq!(
        run(&mut engine, "(list (contract-of-name) (contract-of-variable number->string))")
            .to_string(),
        r#"("(-> fixnum? string?)" "(-> fixnum? string?)")"#
    );

    let returned = error_message_of(&mut engine, "(given counting)");
    assert!(
        returned.contains("the result is \"not a fixnum\"")
            && returned.ends_with("blaming the caller of apply-to in blamed"),
        "{returned}"
    );
    assert_eq!(run(&mut engine, "(calls)").to_string(), "1");
    let called = error_message_of(&mut engine, "(misused)");
    assert!(
        called.contains("argument 1 is \"bad\"") && called.ends_with("blaming call-badly"),
        "{called}"
    );
    assert_calls_blamed(
        &mut engine,
        &[("(given counting)", "apply-to"), ("(misused)", "call-badly")],
    );
}

// Two calls a macro writes are at the same place in the source. Each
// function argument still gets a wrapper of its own.
#[test]
fn calls_at_the_same_place_wrap_their_own_function_arguments() {
    let mut engine = Engine::new();
    engine.register_steel_module("functions".to_owned(), FUNCTION_ARGUMENTS.to_owned());
    engine.register_steel_module(
        "caller".to_owned(),
        r#"(require "functions")
           (provide both-ways)
           (define (inc x) (+ x 1))
           (define (dec x) (- x 1))
           (define-syntax both
             (syntax-rules ()
               [(_ g h n) (list (apply-to g n) (apply-to h n))]))
           (define (both-ways n) (both inc dec n))"#
            .to_owned(),
    );
    assert_eq!(
        run(&mut engine, r#"(require "caller") (both-ways 10)"#).to_string(),
        "(11 9)"
    );
}

const NOTED: &str = r#"
(provide noted notes)
(define count 0)
(define (note! x)
  (set! count (+ count 1))
  #t)
(define (notes) count)
(define/contract (noted x)
  (->i ([x fixnum?]) #:pre (x) (begin (note! x) #t) [result any/c])
  x)
"#;

// A condition can run code that changes something before it gives its
// answer. A call is not taken as passing it on the strength of the answer
// alone: the condition still runs.
#[test]
fn a_condition_that_changes_something_still_runs() {
    let mut engine = Engine::new();
    engine.register_steel_module("noted".to_owned(), NOTED.to_owned());
    engine.register_steel_module(
        "caller".to_owned(),
        r#"(require "noted") (provide constant) (define (constant) (noted 5))"#.to_owned(),
    );
    assert_eq!(
        run(
            &mut engine,
            r#"(require "caller") (require "noted") (list (constant) (notes))"#
        )
        .to_string(),
        "(5 1)"
    );
}

// What a contract asks is read from how it is written, where `listof` is
// known by its name. A module that has its own `listof` means that one, so
// its contract is not taken for the contract module's.
#[test]
fn a_combinator_a_module_defines_itself_is_not_the_contract_modules() {
    let module = r#"
        (provide (contract/out lenient (->/c (listof fixnum?) any/c)))
        (define (listof part) (lambda (value) #t))
        (define (lenient x) x)"#;
    let mut engine = Engine::new();
    engine.register_steel_module("own".to_owned(), module.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "own")"#, None)
        .unwrap();
    assert!(!program.contains("lenient##contract-slow"), "{program}");

    let mut engine = Engine::new();
    engine.register_steel_module("own".to_owned(), module.to_owned());
    assert_eq!(
        run(&mut engine, r#"(require "own") (lenient "not a list")"#).to_string(),
        r#""not a list""#
    );
}

// A module compiled in an earlier program keeps what its contracts ask, for
// the calls of a module compiled later: names and all, though quoted names
// lose their module's prefix on the way to running.
#[test]
fn a_later_compile_checks_calls_of_an_earlier_module() {
    let compiled_earlier = || {
        let mut engine = engine();
        engine.register_steel_module(
            "later".to_owned(),
            r#"(require "checked")
               (provide fine wrong)
               (define (fine) (add 1 2))
               (define (wrong) (add 1 "two"))"#
                .to_owned(),
        );
        engine.check_contracts_when_compiling(ContractChecking::Warn);
        engine.run(r#"(require "checked")"#.to_owned()).unwrap();
        assert!(engine.take_contract_warnings().is_empty());
        engine
    };

    // The arguments are known to pass, so only the check of the result is left
    let program = compiled_earlier()
        .emit_fully_expanded_ast_to_string(r#"(require "later")"#, None)
        .unwrap();
    let fine = definition(&program, "fine");
    assert!(
        !fine.contains("add##contracted") && !fine.contains("#%contract-violation"),
        "{fine}"
    );

    let mut engine = compiled_earlier();
    engine.run(r#"(require "later")"#.to_owned()).unwrap();
    let warnings: Vec<String> = (engine.take_contract_warnings().into_iter())
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains(r#"argument 2 is "two", which fixnum? refuses"#), "{warnings:?}");
    assert_eq!(run(&mut engine, "(fine)").to_string(), "3");
    assert_breaks_a_contract(&mut engine, "(wrong)");
}

const COLLECTIONS: &str = r#"
(provide (contract/out total (->/c (vectorof fixnum?) fixnum?))
         (contract/out ages (->/c (hashof string? fixnum?) fixnum?))
         (contract/out norm (->/c (struct/c point? number? number?) number?))
         (contract/out same (->/c point? any/c))
         (contract/out wide (->/c (struct/c point? number?) any/c))
         point
         point-x)
(struct point (x y))
(define (total v) (vector-length v))
(define (ages h) (hash-length h))
(define (norm p) (+ (point-x p) (point-y p)))
(define (same p) p)
(define (wide p) p)
"#;

const COLLECTION_CALLER: &str = r#"
(require "collections")
(provide fine literal mixed text number sum unknown miscounted)
(define (fine) (list (total (vector 1 2)) (ages (hash "a" 1)) (norm (point 1 2)) (point-x (same (point 3 4)))))
(define (literal) (total #(1 2 3)))
(define (mixed) (total #(1 "x")))
(define (text) (ages "str"))
(define (number) (norm 5))
(define (sum x) (same (+ x 1)))
(define (unknown v h p) (list (total v) (ages h) (norm p)))
(define (miscounted) (wide (point 1 2)))
"#;

fn collection_engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("collections".to_owned(), COLLECTIONS.to_owned());
    engine.register_steel_module("caller".to_owned(), COLLECTION_CALLER.to_owned());
    engine
}

// `vectorof`, `hashof` and `struct/c` are written out like `listof`, and so
// is the predicate of a module's own struct. A vector written in the
// program is checked when the call is compiled; a hash or a struct never is
// a constant, so all that is known there is that some other value is not
// one.
#[test]
fn vector_hash_and_struct_contracts_are_written_out() {
    let program = collection_engine()
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();
    for name in ["total", "ages", "norm", "same", "wide"] {
        assert!(program.contains(&format!("{name}##contract-slow")), "{name}: {program}");
    }
    let literal = definition(&program, "literal");
    assert!(
        !literal.contains("vector?") && literal.contains("contract-output"),
        "{literal}"
    );

    let mut engine = collection_engine();
    engine.check_contracts_when_compiling(ContractChecking::Warn);
    engine.run(r#"(require "caller") (require "collections")"#.to_owned()).unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 4, "{warnings:?}");
    assert!(warnings[0].contains(r#"#(1 "x"), which (vectorof fixnum?) refuses"#), "{warnings:?}");
    assert!(warnings[1].contains("which (hashof string? fixnum?) refuses"), "{warnings:?}");
    assert!(warnings[2].contains("is 5, which (struct/c point? number? number?) refuses"), "{warnings:?}");
    assert!(warnings[3].contains("of type number, which point? refuses"), "{warnings:?}");

    assert_eq!(
        run(
            &mut engine,
            r#"(list (fine) (literal) (unknown (vector) (hash "k" 2) (point 3 4)))"#
        )
        .to_string(),
        "((2 1 3 3) 3 (0 1 7))"
    );
    for call in [
        "(mixed)",
        "(text)",
        "(number)",
        "(sum 1)",
        "(unknown (vector 'a) (hash) (point 1 2))",
        "(unknown (list 1) (hash) (point 1 2))",
        r#"(unknown (vector) (hash 'k 2) (point 1 2))"#,
        r#"(unknown (vector) (hash "k" "v") (point 1 2))"#,
        r#"(unknown (vector) (hash) (point 1 "y"))"#,
        "(unknown (vector) (hash) 7)",
    ] {
        let error = engine.run(call.to_owned()).expect_err(call);
        assert_eq!(error.kind(), crate::rerrs::ErrorKind::ContractViolation, "{call}");
    }
    let miscounted = engine.run("(miscounted)".to_owned()).expect_err("miscounted");
    assert!(
        miscounted.to_string().contains("is not the predicate of a struct with 1 fields"),
        "{miscounted}"
    );
}

// A module that has its own `vectorof` means that one. The predicate of a
// struct that is assigned is not written out as a call: the contract keeps
// the predicate it was made with.
#[test]
fn collection_contracts_of_other_meanings_are_not_written_out() {
    let module = r#"
        (provide (contract/out lenient (->/c (vectorof fixnum?) any/c))
                 (contract/out loose (->/c point? any/c))
                 loosen!)
        (define (vectorof part) (lambda (value) #t))
        (struct point (x))
        (define (loosen!) (set! point? (lambda (value) #t)))
        (define (lenient x) x)
        (define (loose x) x)"#;
    let mut engine = Engine::new();
    engine.register_steel_module("own".to_owned(), module.to_owned());
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "own")"#, None)
        .unwrap();
    assert!(!program.contains("lenient##contract-slow"), "{program}");
    assert!(!program.contains("loose##contract-slow"), "{program}");

    let mut engine = Engine::new();
    engine.register_steel_module("own".to_owned(), module.to_owned());
    assert_eq!(
        run(&mut engine, r#"(require "own") (loosen!) (lenient "not a vector")"#).to_string(),
        r#""not a vector""#
    );
    assert_breaks_a_contract(&mut engine, "(loose 5)");
}

const GEOMETRY: &str = r#"
(provide point point? point-x small?)
(struct point (x y))
(define (small? n) (and (number? n) (< n 10)))
"#;

const GEOMETRY_USER: &str = r#"
(require "geometry")
(provide (contract/out left (->/c point? any/c))
         (contract/out paired (->/c (cons/c small? point?) any/c))
         (contract/out tiny (->/c small? any/c)))
(define (left p) (point-x p))
(define (paired p) (car p))
(define (tiny n) n)
"#;

const GEOMETRY_CALLER: &str = r#"
(require "geometry")
(require "geometry-user")
(provide fine not-a-point not-a-pair unknown)
(define (fine) (list (left (point 1 2)) (paired (cons 3 (point 1 2))) (tiny 4)))
(define (not-a-point) (left 5))
(define (not-a-pair) (paired 5))
(define (unknown p pair n) (list (left p) (paired pair) (tiny n)))
"#;

fn geometry_engine() -> Engine {
    let mut engine = Engine::new();
    engine.register_steel_module("geometry".to_owned(), GEOMETRY.to_owned());
    engine.register_steel_module("geometry-user".to_owned(), GEOMETRY_USER.to_owned());
    engine.register_steel_module("caller".to_owned(), GEOMETRY_CALLER.to_owned());
    engine
}

// A contract can use a predicate another module provides: the predicate of
// a struct, or a pure function of one argument. `cons/c` is written out as
// tests of the two halves of a pair.
#[test]
fn contracts_use_the_predicates_other_modules_provide() {
    let program = geometry_engine()
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();
    for name in ["left", "paired", "tiny"] {
        assert!(program.contains(&format!("{name}##contract-slow")), "{name}: {program}");
    }

    let mut engine = geometry_engine();
    engine.check_contracts_when_compiling(ContractChecking::Warn);
    engine
        .run(r#"(require "caller") (require "geometry")"#.to_owned())
        .unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains("is 5, which point? refuses"), "{warnings:?}");
    assert!(warnings[1].contains("is 5, which (cons/c small? point?) refuses"), "{warnings:?}");

    assert_eq!(
        run(&mut engine, "(list (fine) (unknown (point 5 6) (cons 7 (point 1 2)) 8))").to_string(),
        "((1 3 4) (5 7 8))"
    );
    for call in [
        "(not-a-point)",
        "(not-a-pair)",
        "(unknown 1 (cons 7 (point 1 2)) 8)",
        "(unknown (point 5 6) (cons 70 (point 1 2)) 8)",
        "(unknown (point 5 6) (cons 7 8) 8)",
        "(unknown (point 5 6) (cons 7 (point 1 2)) 80)",
    ] {
        assert_breaks_a_contract(&mut engine, call);
    }
}

const DEPENDENT_ARGUMENTS: &str = r#"
(provide (contract/out grow (->/c (->i ([n fixnum?]) [r (n) (>/c n)]) fixnum? fixnum?))
         (contract/out grow-badly (->/c (->i ([n fixnum?]) [r (n) (>/c n)]) fixnum?))
         (contract/out described (->/c (->i ([n fixnum?]) [r (n) (>/c n)]) string?)))
(define (grow f x) (f x))
(define (grow-badly f) (f "bad"))
(define (described f) (contract->string (get-contract-struct f)))
"#;

const DEPENDENT_ARGUMENT_CALLER: &str = r#"
(require "dependent-functions")
(provide fine given misused contract-of)
(define (inc x) (+ x 1))
(define (fine) (list (grow inc 1) (grow (lambda (x) (* x 2)) 5)))
(define (given f x) (list 1 (grow f x)))
(define (misused) (list 1 (grow-badly inc)))
(define (contract-of) (described inc))
"#;

// The same goes for a function argument whose contract is an `->i` one:
// what its result has to be depends on what it was called with.
#[test]
fn a_function_argument_with_a_dependent_contract_is_checked_the_same_way() {
    let dependent_engine = || {
        let mut engine = Engine::new();
        engine.register_steel_module("dependent-functions".to_owned(), DEPENDENT_ARGUMENTS.to_owned());
        engine.register_steel_module("blamed".to_owned(), DEPENDENT_ARGUMENT_CALLER.to_owned());
        engine
    };
    let program = dependent_engine()
        .emit_fully_expanded_ast_to_string(r#"(require "blamed")"#, None)
        .unwrap();
    for written in ["grow", "grow-badly", "described"] {
        assert!(program.contains(&format!("{written}##contract-slow")), "{written}: {program}");
    }
    let named = definition(&program, "misused");
    assert!(named.contains("grow-badly##contract-wrapper0"), "{named}");

    let mut engine = dependent_engine();
    assert_eq!(
        run(&mut engine, r#"(require "blamed") (list (fine) (given (lambda (x) (+ x 10)) 1))"#).to_string(),
        "((2 10) (1 11))"
    );
    assert_eq!(
        run(&mut engine, "(contract-of)").to_string(),
        r#""(->i ((n fixnum?)) (r (n) (>/c n)))""#
    );

    let returned = error_message_of(&mut engine, "(given (lambda (x) (- x 1)) 5)");
    assert!(
        returned.contains("the result is 4, which (>/c 5) refuses")
            && returned.ends_with("blaming the caller of grow in blamed"),
        "{returned}"
    );
    let called = error_message_of(&mut engine, "(misused)");
    assert!(
        called.contains("\"bad\"") && called.ends_with("blaming grow-badly"),
        "{called}"
    );
    assert_calls_blamed(
        &mut engine,
        &[("(given (lambda (x) x) 5)", "grow"), ("(misused)", "grow-badly")],
    );
}

// A program outside any module calls what a module provides by a name of
// its own. Such a call is reported when it always breaks the contract, and
// left as it is: a later program can give the name another meaning.
#[test]
fn calls_outside_modules_are_reported() {
    let mut engine = collection_engine();
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    let program = r#"
        (require "collections")
        (define (fine) (total (vector 1 2)))
        (define (text) (total "numbers"))
        (define (shadowed total) (total "numbers"))
        (define (number) (norm 5))"#;
    let expanded = engine.emit_fully_expanded_ast_to_string(program, None).unwrap();
    let warnings: Vec<String> = engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains(r#"is "numbers", which (vectorof fixnum?) refuses"#), "{warnings:?}");
    assert!(warnings[1].contains("is 5, which (struct/c point? number? number?) refuses"), "{warnings:?}");
    let text = &expanded[expanded.rfind("(define text").unwrap()..];
    assert!(text.contains("(total \"numbers\")"), "{text}");

    // The name means something else from here on
    let mut engine = collection_engine();
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine
        .run(r#"(require "collections") (define (text) (total "numbers"))"#.to_owned())
        .unwrap();
    assert_eq!(engine.take_contract_warnings().len(), 1);
    assert_eq!(
        run(&mut engine, r#"(define (total x) x) (text)"#).to_string(),
        r#""numbers""#
    );
}

const DOTTED: &str = r#"
(provide (contract/out as-list (->/c list? any/c))
         (contract/out as-pair (->/c improper-pair? any/c))
         (contract/out of-numbers (->/c (listof fixnum?) any/c)))
(define (as-list x) 'ran)
(define (as-pair x) 'ran)
(define (of-numbers x) 'ran)
"#;

const DOTTED_CALLER: &str = r#"
(require "dotted")
(provide not-a-list a-pair not-all-numbers)
(define (not-a-list) (as-list '(1 . 2)))
(define (a-pair) (as-pair '(1 . 2)))
(define (not-all-numbers) (of-numbers '(1 2 . 3)))
"#;

// `'(1 . 2)` is a pair, not a list of two
#[test]
fn a_quoted_dotted_list_is_checked_as_the_pair_it_is() {
    let mut engine = Engine::new();
    engine.register_steel_module("dotted".to_owned(), DOTTED.to_owned());
    engine.register_steel_module("caller".to_owned(), DOTTED_CALLER.to_owned());
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains("is (1 . 2), which list? refuses"), "{warnings:?}");
    assert!(warnings[1].contains("which (listof fixnum?) refuses"), "{warnings:?}");

    assert_eq!(run(&mut engine, "(a-pair)").to_string(), "ran");
    assert_breaks_a_contract(&mut engine, "(not-a-list)");
    assert_breaks_a_contract(&mut engine, "(not-all-numbers)");
}

fn contract_warnings(engine: &mut Engine) -> Vec<String> {
    engine
        .take_contract_warnings()
        .into_iter()
        .map(|x| x.message)
        .collect()
}

// `reserved?` is too large to inline, so the test of `unreserved?` stays
// `(not (reserved? d))` where it is inlined, and the compiler swaps the
// branches of an `if` on a `not`.
fn negated_module() -> String {
    let arms: String = (1..30).map(|n| format!("[(= d {}) #t] ", n * 7)).collect();
    format!(
        r#"
(provide (contract/out move (->/c unreserved? any/c)))
(define (reserved? d) (cond {arms}[else #f]))
(define (unreserved? d) (not (reserved? d)))
(define (move d) (list 'moved d))
"#
    )
}

const NEGATED_CALLER: &str = r#"
(require "negated")
(provide moved)
(define (moved x) (move x))
"#;

const NEGATED_USER: &str = r#"
(require "caller")
(provide fifth seventh)
(define (fifth) (moved 5))
(define (seventh) (moved 7))
"#;

#[test]
fn a_check_on_a_negated_test_is_not_reported_as_always_failing() {
    let mut engine = Engine::new();
    engine.register_steel_module("negated".to_owned(), negated_module());
    engine.register_steel_module("caller".to_owned(), NEGATED_CALLER.to_owned());
    engine.register_steel_module("user".to_owned(), NEGATED_USER.to_owned());
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    assert_eq!(
        run(&mut engine, r#"(require "user") (fifth)"#).to_string(),
        "(moved 5)"
    );
    assert_eq!(contract_warnings(&mut engine), Vec::<String>::new());
    assert_breaks_a_contract(&mut engine, "(seventh)");
}

// A `begin` at the top level is not a module: its names can be defined
// again, so the contract keeps the predicate it was made with.
#[test]
fn a_begin_at_the_top_level_is_not_a_module() {
    let mut engine = Engine::new();
    engine
        .run(
            r#"(begin (define (whole? x) (int? x))
                      (define/contract (same x) (->/c whole? whole?) x))"#
                .to_owned(),
        )
        .unwrap();
    assert_eq!(run(&mut engine, "(same 1)").to_string(), "1");
    engine.run("(define (whole? x) #t)".to_owned()).unwrap();
    assert_breaks_a_contract(&mut engine, r#"(same "text")"#);
}

const LARGE_NUMBERS: &str = r#"
(provide (contract/out under (->/c small? any/c)) half)
(define (small? x) (< x 100000000000000000000000))
(define (half x) (* x 1/2))
(define (under x) 'ran)
"#;

const LARGE_NUMBER_CALLER: &str = r#"
(require "large")
(provide fine over)
(define (fine) (under 5))
(define (over) (under 1000000000000000000000000))
"#;

// A pure function is kept in the program as data, numbers of every kind included
#[test]
fn a_pure_function_can_hold_a_large_number_or_a_fraction() {
    let mut engine = Engine::new();
    engine.register_steel_module("large".to_owned(), LARGE_NUMBERS.to_owned());
    engine.register_steel_module("caller".to_owned(), LARGE_NUMBER_CALLER.to_owned());
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "caller")"#, None)
        .unwrap();
    assert!(program.contains("under##contracted"), "{program}");
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains("which small? refuses"), "{warnings:?}");

    let mut engine = Engine::new();
    engine.register_steel_module("large".to_owned(), LARGE_NUMBERS.to_owned());
    engine.register_steel_module("caller".to_owned(), LARGE_NUMBER_CALLER.to_owned());
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    assert_eq!(run(&mut engine, "(fine)").to_string(), "ran");
    assert_breaks_a_contract(&mut engine, "(over)");
}

const COUNTED_CHECKS: &str = r#"
(provide count-down checks-made)
(define checks 0)
(define (counted? x) (set! checks (+ checks 1)) (int? x))
(define/contract (count-down n)
  (->/c counted? any/c)
  (if (= n 0) 'done (count-down (- n 1))))
(define (checks-made) checks)
"#;

// A function's calls of itself are not checked, whether or not its contract
// is one the compiler writes out: `counted?` changes something, so it is not.
#[test]
fn a_function_with_a_contract_calls_itself_unchecked() {
    let mut engine = Engine::new();
    engine.register_steel_module("counted".to_owned(), COUNTED_CHECKS.to_owned());
    assert_eq!(
        run(&mut engine, r#"(require "counted") (list (count-down 10) (checks-made))"#).to_string(),
        "(done 1)"
    );
    assert_breaks_a_contract(&mut engine, r#"(count-down "ten")"#);
}

#[test]
fn the_rest_argument_is_numbered_after_the_optional_ones() {
    let mut engine = Engine::new();
    engine
        .run(
            r#"(define/contract (gather a [b 0] . others)
                 (->i ([a int?]) ([b int?]) #:rest [others (listof int?)] any)
                 (list a b others))
               (define (unknown) (read (open-input-string "\"x\"")))"#
                .to_owned(),
        )
        .unwrap();
    let message = run(
        &mut engine,
        "(with-handler (lambda (e) (error-object-message e)) (gather 1 2 (unknown)))",
    )
    .to_string();
    assert!(message.contains(r#"argument 3 is (\"x\")"#), "{message}");
}

// Two calls a macro writes have the place of the name it was given
#[test]
fn calls_at_the_same_place_that_break_a_contract_are_each_reported() {
    let mut engine = engine();
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine
        .emit_fully_expanded_ast_to_string(
            r#"(require "checked")
               (define-syntax both
                 (syntax-rules () [(_ f) (list (f -1) (f -2))]))
               (define (twice) (both positive))"#,
            None,
        )
        .unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].contains("argument 1 is -1"), "{warnings:?}");
    assert!(warnings[1].contains("argument 1 is -2"), "{warnings:?}");
}

#[test]
fn a_misspelt_setting_for_contract_checking_is_not_read_as_error() {
    use crate::config::ConfigValue;
    assert_eq!(ContractChecking::parse("wran"), None);
    assert_eq!(ContractChecking::parse("error"), Some(ContractChecking::Error));
    assert_eq!(ContractChecking::parse("1"), Some(ContractChecking::Error));
    assert_eq!(ContractChecking::parse("off"), Some(ContractChecking::Off));
}

// A comparison with a string raises in the builtin, which is not what a
// contract that refuses the value does
#[test]
fn a_comparison_contract_refuses_what_is_not_a_number() {
    let mut engine = engine();
    engine
        .run(
            r#"(require "checked")
               (define (unknown) (read (open-input-string "\"x\"")))"#
                .to_owned(),
        )
        .unwrap();
    assert_breaks_a_contract(&mut engine, "(positive (unknown))");
    let message = error_message(&mut engine, "(positive (unknown))");
    assert!(message.contains("which (>/c 0) refuses"), "{message}");
}

const KEYWORDS: &str = r#"
(provide (contract/out scaled (->i ([x number?] #:by [by number?]) [result number?])))
(define (scaled x #:by by) (* x by))
"#;

#[test]
fn a_call_without_a_keyword_it_has_to_give_breaks_the_contract() {
    let mut engine = Engine::new();
    engine.register_steel_module("keywords".to_owned(), KEYWORDS.to_owned());
    engine.run(r#"(require "keywords")"#.to_owned()).unwrap();
    assert_eq!(run(&mut engine, "(scaled 2 #:by 3)").to_string(), "6");
    assert_breaks_a_contract(&mut engine, "(scaled 2)");
    let message = run(
        &mut engine,
        "(with-handler (lambda (e) (error-object-message e)) (scaled 2))",
    )
    .to_string();
    assert!(
        message.contains("the argument #:by is missing, blaming the caller of scaled"),
        "{message}"
    );
}

// Each `let` calls a function of the module, which takes a step of what a
// check may run. Running each one twice takes more steps than there are, and
// the call is then not known to break the contract.
#[test]
fn a_predicate_with_nested_lets_is_run_once_through() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "nested".to_owned(),
        r#"(provide (contract/out small (->/c below-ten? any/c)))
           (define (next v) (+ v 1))
           (define (below-ten? x) (< LETS 10))
           (define (small x) x)"#
            .replace("LETS", "(let ([v13 (let ([v12 (let ([v11 (let ([v10 (let ([v9 (let ([v8 (let ([v7 (let ([v6 (let ([v5 (let ([v4 (let ([v3 (let ([v2 (let ([v1 (let ([v0 x]) (next v0))]) (next v1))]) (next v2))]) (next v3))]) (next v4))]) (next v5))]) (next v6))]) (next v7))]) (next v8))]) (next v9))]) (next v10))]) (next v11))]) (next v12))]) (next v13))"),
    );
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine
        .run(
            r#"(require "nested")
               (define (over) (small 0))"#
                .to_owned(),
        )
        .unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains("argument 1 is 0"), "{warnings:?}");
}

// How deep the stack is where `program` raises
fn frames_where_it_raises(program: &str) -> usize {
    let mut engine = Engine::new();
    let error = engine.run(program.to_owned()).unwrap_err();
    let trace = error.stack_trace().as_ref().expect("a stack trace");
    trace.trace().len()
}

// With `any` for the result there is nothing to do after the function
// returns, so a loop through the contract does not grow the stack
#[test]
fn a_dependent_contract_with_any_result_calls_in_tail_position() {
    let looping = |contract: &str| {
        format!(
            r#"(define even-steps #f)
               (define odd-steps #f)
               (define contract {contract})
               (set! even-steps
                     (bind/c contract (lambda (n) (if (= n 0) (error "done") (odd-steps (- n 1)))) 'even-steps))
               (set! odd-steps
                     (bind/c contract (lambda (n) (if (= n 0) (error "done") (even-steps (- n 1)))) 'odd-steps))
               (even-steps (read (open-input-string "300")))"#
        )
    };
    let direct = frames_where_it_raises(&looping("(->i ([n int?]) any)"));
    assert!(direct < 50, "{direct} frames");
    // An optional argument takes the path that collects the arguments
    let general = frames_where_it_raises(&looping("(->i ([n int?]) ([m int?]) any)"));
    assert!(general < 50, "{general} frames");
    let checked = frames_where_it_raises(&looping("(->i ([n int?]) [result any/c])"));
    assert!(checked > 300, "{checked} frames");
}

#[test]
fn a_call_in_a_later_program_is_checked_by_the_name_it_was_required_under() {
    let mut engine = engine();
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine.run(r#"(require "checked")"#.to_owned()).unwrap();
    assert!(contract_warnings(&mut engine).is_empty());

    engine.run(r#"(define (wrong) (add 1 "two"))"#.to_owned()).unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains(r#"argument 2 is "two""#), "{warnings:?}");

    // A program that uses no contract leaves the name as it was
    engine.run("(define unrelated 5)".to_owned()).unwrap();
    engine.run(r#"(define (wrong-again) (add 1 "two"))"#.to_owned()).unwrap();
    assert_eq!(contract_warnings(&mut engine).len(), 1);

    // Defined again, the name is no longer the module's function
    engine.run("(define (add a b) (list a b))".to_owned()).unwrap();
    assert_eq!(run(&mut engine, r#"(add 1 "two")"#).to_string(), r#"(1 "two")"#);
    assert!(contract_warnings(&mut engine).is_empty());
}

#[test]
fn a_call_by_a_prefixed_name_in_a_module_is_checked() {
    let mut engine = engine();
    engine.register_steel_module(
        "prefixed".to_owned(),
        r#"(require (prefix-in c: "checked"))
           (provide fine wrong)
           (define (fine) (c:add 1 2))
           (define (wrong) (c:add 1 "two"))"#
            .to_owned(),
    );
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    let program = engine
        .emit_fully_expanded_ast_to_string(r#"(require "prefixed")"#, None)
        .unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains(r#"argument 2 is "two""#), "{warnings:?}");
    // The arguments are known to pass, so the call makes no check of them
    let fine = definition(&program, "fine");
    assert!(!fine.contains("#%contract-violation"), "{fine}");

    let mut engine = self::engine();
    engine.register_steel_module(
        "prefixed".to_owned(),
        r#"(require (prefix-in c: "checked"))
           (provide wrong)
           (define (wrong) (c:add 1 (read (open-input-string "\"two\""))))"#
            .to_owned(),
    );
    engine.run(r#"(require "prefixed")"#.to_owned()).unwrap();
    assert_breaks_a_contract(&mut engine, "(wrong)");
}

// A function that uses no variable of the one it is written in is moved out
// of it before contracts are written out. Either way it is part of the
// function, which calls itself without its checks.
#[test]
fn a_function_inside_a_contracted_one_calls_it_unchecked_wherever_it_ends_up() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "inside".to_owned(),
        r#"(provide moved kept)
           (define/contract (moved x)
             (->/c int? any/c)
             (if (int? x) (lambda (y) (moved y)) 'unchecked))
           (define/contract (kept x)
             (->/c int? any/c)
             (if (int? x) (lambda (y) (kept (if (int? x) y x))) 'unchecked))"#
            .to_owned(),
    );
    engine.run(r#"(require "inside")"#.to_owned()).unwrap();
    assert_eq!(run(&mut engine, r#"((kept 1) "s")"#).to_string(), "unchecked");
    assert_eq!(run(&mut engine, r#"((moved 1) "s")"#).to_string(), "unchecked");
    assert_breaks_a_contract(&mut engine, r#"(moved "s")"#);
}

#[test]
fn a_function_contract_with_no_parts_is_a_syntax_error() {
    let error = Engine::new().run("(->/c)".to_owned()).unwrap_err();
    assert!(error.to_string().contains("->/c: expected the contract of the result"), "{error}");
}

// `through` is inlined into `caller`, where its call of `add` always breaks
// the contract. The call in `through` itself does not.
#[test]
fn a_violation_found_after_inlining_is_reported_where_it_was_inlined() {
    let mut engine = engine();
    engine.register_steel_module(
        "through".to_owned(),
        r#"(require "checked")
           (provide through)
           (define (through x) (add x 1))"#
            .to_owned(),
    );
    engine.register_steel_module("caller".to_owned(), INLINED_CALLER.to_owned());
    engine.check_contracts_when_compiling(ContractChecking::Collect);
    engine.run(r#"(require "caller")"#.to_owned()).unwrap();
    let warnings = contract_warnings(&mut engine);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("a call made from here always breaks the contract of add"),
        "{warnings:?}"
    );
}

// A module that defines a name of the prelude has the definition that
// imports it as well as its own. The function's use of its own name in the
// contract's `bind/c` has to be found whichever one it refers to.
#[test]
fn a_contracted_function_can_have_the_name_of_a_prelude_function() {
    let mut engine = Engine::new();
    engine.register_steel_module(
        "shadowing".to_owned(),
        r#"(provide sum length)
           (define/contract (sum . xs) (->*/c () #:rest (listof int?) int?) (apply + xs))
           (define/contract (length x) (->/c int? int?) (if (= x 0) 0 (+ 1 (length (- x 1)))))"#
            .to_owned(),
    );
    engine.run(r#"(require "shadowing")"#.to_owned()).unwrap();
    assert_eq!(run(&mut engine, "(list (sum 1 2) (length 3))").to_string(), "(3 3)");
    assert_breaks_a_contract(&mut engine, r#"(sum 1 "two")"#);
}
