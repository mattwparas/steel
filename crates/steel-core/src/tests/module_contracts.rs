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
        domain.contains("domain position: 1") && domain.contains("blaming  add"),
        "{domain}"
    );
    let range = error_message(&mut engine, "(bad-result 1)");
    assert!(
        range.contains("range position") && range.contains("string?"),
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
        r#"("(-> fixnum? fixnum? fixnum? )" "(-> fixnum? string? )" "(-> any/c list? any/c )" "(-> (>/c 0) fixnum? )")"#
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
    let total_body = definition(&program, "use-total");
    assert!(!total_body.contains("#%prim."), "{total_body}");
    assert!(program.contains("add##contracted"), "{program}");
    assert!(program.contains("positive##contracted"), "{program}");
    assert!(!program.contains("total##contracted"), "{program}");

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

// A contract violation points at the call that broke it, whether the checks
// were inlined into the caller or not.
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
            ("(applied 1)", "apply"),
        ],
    );
}

// Each call raises, with the error pointing at the name given
fn assert_calls_blamed(engine: &mut Engine, calls: &[(&str, &str)]) {
    for (call, blamed) in calls {
        let error = engine
            .run(format!("(require \"blamed\") {call}"))
            .expect_err(call);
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
    assert!(engine
        .run(r#"(require "checked") (keyed 1)"#.to_owned())
        .is_err());

    for (call, expected) in [
        ("(vector-at (vector 'a 'b) 2)", "domain position: 1"),
        ("(vector-at (vector 'a 'b) 2)", "blaming  vector-at (callsite)"),
        ("(vector-at '(a b) 0)", "domain position: 0"),
        ("(below 3 3)", "domain position: 0"),
        ("(below 3 'three)", "domain position: 1"),
        ("(ordered 5 2)", "#:pre condition"),
        ("(ordered 0 2)", "range position"),
        ("(ordered 0 2)", "blaming:  ordered"),
        ("(ordered 1 2)", "#:post condition"),
        ("(keyed 1 #:low 'four)", "domain position: #:low"),
        ("(padded \"ab\" 1)", "domain position: 1"),
        ("(padded \"ab\" #:fill 5)", "domain position: #:fill"),
        ("(through-define 3 2)", "domain position: 1"),
        ("(through-define 1 2)", "range position"),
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
    assert!(!program.contains("summed##contracted"), "{program}");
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
    engine.check_contracts_when_compiling();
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
            error.contains(&format!("always breaks the contract of {function} at {function}")),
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
    assert!(engine.run("(f)".to_owned()).is_err());
}
