mod common;

use common::*;
use steel_language_server::backend::OffsetEncoding;
use tower_lsp::lsp_types::*;

fn flat_symbols(response: Option<DocumentSymbolResponse>) -> Vec<SymbolInformation> {
    match response {
        Some(DocumentSymbolResponse::Flat(symbols)) => symbols,
        other => panic!("expected a flat symbol response, got {:?}", other),
    }
}

mod goto_definition_tests {
    use super::*;

    #[test]
    fn definition_of_a_function_argument() {
        let source = r#"(define (add-one x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let location = server.definition_location(&uri, find_nth(source, "x", 1));

        assert_eq!(location.uri, uri);
        assert_eq!(location.range, range_of_nth(source, "x", 0));
    }

    #[test]
    fn definition_of_a_top_level_define_from_a_call_site() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let location = server.definition_location(&uri, find_nth(source, "add-one", 1));

        assert_eq!(location.uri, uri);
        assert_eq!(location.range, range_of_nth(source, "add-one", 0));
    }

    #[test]
    fn definition_of_a_top_level_value() {
        let source = r#"(define total 10)

(define (double)
  (+ total total))
"#;

        let mut server = TestServer::new();
        let uri = server.open("value.scm", source);

        let location = server.definition_location(&uri, find_nth(source, "total", 1));

        assert_eq!(location.uri, uri);
        assert_eq!(location.range, range_of_nth(source, "total", 0));
    }

    #[test]
    fn definition_of_a_let_binding() {
        let source = r#"(define (compute)
  (let ([total 10]
        [other 20])
    (+ total other)))
"#;

        let mut server = TestServer::new();
        let uri = server.open("let.scm", source);

        let location = server.definition_location(&uri, find_nth(source, "total", 1));

        assert_eq!(location.uri, uri);
        assert_eq!(location.range, range_of_nth(source, "total", 0));
    }

    #[test]
    fn definition_crosses_into_a_required_file() {
        let lib_source = r#"(provide greet counter)

(define (greet name)
  (string-append "hello " name))

(define counter 0)
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))

(define total counter)
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.index_workspace();

        let app = server.open("app.scm", app_source);

        let location = server.definition_location(&app, find(app_source, "greet"));

        assert_eq!(location.uri, lib);
        assert_eq!(location.range, range_of_nth(lib_source, "greet", 1));

        let location = server.definition_location(&app, find(app_source, "counter"));

        assert_eq!(location.uri, lib);
        assert_eq!(location.range, range_of_nth(lib_source, "counter", 1));
    }

    #[test]
    fn definition_resolves_through_only_in() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require (only-in "lib.scm" greet))

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.index_workspace();

        let app = server.open("only-in.scm", app_source);

        let location = server.definition_location(&app, find_nth(app_source, "greet", 1));

        assert_eq!(location.uri, lib);
        assert_eq!(location.range, range_of_nth(lib_source, "greet", 1));
    }

    #[test]
    fn definition_resolves_through_prefix_in() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require (prefix-in lib. "lib.scm"))

(define (main)
  (lib.greet "world"))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.index_workspace();

        let app = server.open("prefix-in.scm", app_source);

        let location = server.definition_location(&app, find(app_source, "lib.greet"));

        assert_eq!(location.uri, lib);
        assert_eq!(location.range, range_of_nth(lib_source, "greet", 1));
    }

    #[test]
    fn definition_of_a_macro_in_the_same_file() {
        let source = r#"(define-syntax twice
  (syntax-rules ()
    [(_ e) (begin e e)]))

(define (run)
  (twice (displayln "hi")))
"#;

        let mut server = TestServer::new();
        server.write("macro.scm", source);
        server.index_workspace();

        let uri = server.open("macro.scm", source);

        // macros land on the define-syntax keyword, not on the macro name
        let location = server.definition_location(&uri, find_nth(source, "twice", 1));

        assert_eq!(location.uri, uri);
        assert_eq!(location.range, range_of(source, "define-syntax"));
    }

    #[test]
    fn definition_of_a_macro_from_a_required_file() {
        let lib_source = r#"(provide my-macro)

(define-syntax my-macro
  (syntax-rules ()
    [(_ a) (+ a 1)]))
"#;
        let app_source = r#"(require "lib.scm")

(define (run)
  (my-macro 1))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.write("imported.scm", app_source);
        server.index_workspace();

        let uri = server.open("imported.scm", app_source);

        let location = server.definition_location(&uri, find(app_source, "my-macro"));

        assert_eq!(location.uri, lib);
        assert_eq!(location.range, range_of(lib_source, "define-syntax"));
    }

    #[test]
    fn definition_of_a_builtin_is_not_reported() {
        let source = r#"(define (double xs)
  (map (lambda (y) (* y 2)) xs))
"#;

        let mut server = TestServer::new();
        let uri = server.open("builtin.scm", source);

        assert_eq!(server.goto_definition(&uri, find(source, "map")), None);
    }

    #[test]
    fn definition_at_a_position_with_no_identifier_is_not_reported() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        // the blank line between the two top level forms
        assert_eq!(server.goto_definition(&uri, position(2, 0)), None);
    }

    #[test]
    fn definition_in_an_unopened_document_is_not_reported() {
        let server = TestServer::new();
        let uri = server.unopened("never-opened.scm");

        assert_eq!(server.goto_definition(&uri, position(0, 10)), None);
    }
}

mod find_references_tests {
    use super::*;

    #[test]
    fn references_to_a_function_argument() {
        let source = r#"(define (add-one x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let locations = server
            .references(&uri, find_nth(source, "x", 1), true)
            .expect("expected references to the argument");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), range_of_nth(source, "x", 0)),
                Location::new(uri, range_of_nth(source, "x", 1)),
            ]
        );
    }

    #[test]
    fn references_to_a_top_level_define() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))

(define (combine)
  (add-one result))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let locations = server
            .references(&uri, find_nth(source, "add-one", 1), true)
            .expect("expected references to the define");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), range_of_nth(source, "add-one", 0)),
                Location::new(uri.clone(), range_of_nth(source, "add-one", 1)),
                Location::new(uri, range_of_nth(source, "add-one", 2)),
            ]
        );
    }

    #[test]
    fn references_can_exclude_the_declaration() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))

(define (combine)
  (add-one result))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let locations = server
            .references(&uri, find_nth(source, "add-one", 1), false)
            .expect("expected references to the define");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), range_of_nth(source, "add-one", 1)),
                Location::new(uri, range_of_nth(source, "add-one", 2)),
            ]
        );
    }

    #[test]
    fn references_to_a_let_binding() {
        let source = r#"(define (compute)
  (let ([total 10]
        [other 20])
    (+ total other total)))
"#;

        let mut server = TestServer::new();
        let uri = server.open("let.scm", source);

        let locations = server
            .references(&uri, find_nth(source, "total", 1), true)
            .expect("expected references to the let binding");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), range_of_nth(source, "total", 0)),
                Location::new(uri.clone(), range_of_nth(source, "total", 1)),
                Location::new(uri.clone(), range_of_nth(source, "total", 2)),
            ]
        );

        let locations = server
            .references(&uri, find_nth(source, "other", 1), true)
            .expect("expected references to the other let binding");

        assert_eq!(locations.len(), 2);
    }

    #[test]
    fn references_reach_across_files() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.write("app.scm", app_source);
        server.index_workspace();

        let app = server.open("app.scm", app_source);

        let locations = server
            .references(&app, find(app_source, "greet"), true)
            .expect("expected references across the module boundary");

        assert_eq!(
            deduped(locations),
            vec![
                Location::new(app.clone(), range_of(app_source, "greet")),
                Location::new(lib, range_of_nth(lib_source, "greet", 1)),
            ]
        );
    }

    #[test]
    fn references_reach_across_files_through_only_in() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require (only-in "lib.scm" greet))

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.write("only-in.scm", app_source);
        server.index_workspace();

        let app = server.open("only-in.scm", app_source);

        let locations = server
            .references(&app, find_nth(app_source, "greet", 1), true)
            .expect("expected references across the module boundary");

        assert_eq!(
            deduped(locations),
            vec![
                Location::new(lib, range_of_nth(lib_source, "greet", 1)),
                Location::new(app, range_of_nth(app_source, "greet", 1)),
            ]
        );
    }

    // TODO: @matt - once a file is indexed as a module, a use inside it is found twice -
    // once by the analysis of the open document, and again when the reverse dependency
    // walk re-analyzes that same file.
    #[test]
    #[ignore = "references reports the same location twice for an indexed requiring file"]
    fn references_does_not_report_duplicate_locations() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        let lib = server.write("lib.scm", lib_source);
        server.write("app.scm", app_source);
        server.index_workspace();

        let app = server.open("app.scm", app_source);

        let locations = server
            .references(&app, find(app_source, "greet"), true)
            .expect("expected references across the module boundary");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(app, range_of(app_source, "greet")),
                Location::new(lib, range_of_nth(lib_source, "greet", 1)),
            ]
        );
    }

    #[test]
    fn references_to_a_builtin_stay_inside_the_workspace() {
        let lib_source = r#"(provide scale)

(define (scale xs)
  (map (lambda (y) (* y 2)) xs))
"#;
        let source = r#"(define (run xs)
  (map (lambda (y) (+ y 1)) xs))
"#;

        let mut server = TestServer::new();
        server.write("lib.scm", lib_source);
        server.index_workspace();

        let uri = server.open("builtin.scm", source);

        let locations = server
            .references(&uri, find(source, "map"), true)
            .expect("expected at least the clicked occurrence");

        assert!(
            locations
                .iter()
                .all(|location| file_name(&location.uri) == "builtin.scm"),
            "references to a builtin leaked outside the workspace: {:?}",
            locations
                .iter()
                .map(|x| file_name(&x.uri))
                .collect::<Vec<_>>()
        );
    }

    // TODO: @matt - this is broken
    #[test]
    #[ignore = "references to a builtin only return the occurrence under the cursor"]
    fn references_to_a_builtin_find_every_use_in_the_file() {
        let source = r#"(define (run xs)
  (map (lambda (y) (+ y 1)) xs))

(define (run-again xs)
  (map (lambda (y) (- y 1)) xs))
"#;

        let mut server = TestServer::new();
        let uri = server.open("builtin.scm", source);

        let locations = server
            .references(&uri, find(source, "map"), true)
            .expect("expected references to the builtin");

        assert_eq!(
            deduped(locations),
            vec![
                Location::new(uri.clone(), range_of_nth(source, "map", 0)),
                Location::new(uri, range_of_nth(source, "map", 1)),
            ]
        );
    }

    #[test]
    fn references_in_an_unopened_document_are_not_reported() {
        let server = TestServer::new();
        let uri = server.unopened("never-opened.scm");

        assert_eq!(server.references(&uri, position(0, 10), true), None);
    }
}

mod workspace_tests {
    use super::*;

    #[test]
    fn references_work_with_both_files_open() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        server.write("lib.scm", lib_source);
        server.write("app.scm", app_source);
        server.index_workspace();

        let lib = server.open("lib.scm", lib_source);
        let app = server.open("app.scm", app_source);

        let expected = vec![
            Location::new(app.clone(), range_of(app_source, "greet")),
            Location::new(lib.clone(), range_of_nth(lib_source, "greet", 1)),
        ];

        let from_app = server
            .references(&app, find(app_source, "greet"), true)
            .expect("expected references from the consumer");
        assert_eq!(deduped(from_app), expected);

        let from_lib = server
            .references(&lib, find_nth(lib_source, "greet", 1), true)
            .expect("expected references from the definition");
        assert_eq!(deduped(from_lib), expected);
    }

    #[test]
    fn definition_reaches_a_file_outside_the_workspace() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;

        let mut server = TestServer::new();
        let outside = server.write_outside("outside-lib.scm", lib_source);
        server.index_path(&outside);

        let app_source = require_by_path(&outside);
        let app = server.open("app.scm", &app_source);

        let location = server.definition_location(&app, call_site(&app_source));

        assert_eq!(location.uri, outside);
        assert_eq!(location.range, range_of_nth(lib_source, "greet", 1));
    }

    #[test]
    fn references_skip_closed_files_outside_the_workspace() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;

        let mut server = TestServer::new();
        let outside = server.write_outside("outside-lib.scm", lib_source);
        server.index_path(&outside);

        let app_source = require_by_path(&outside);
        let app = server.open("app.scm", &app_source);

        let locations = server
            .references(&app, call_site(&app_source), true)
            .expect("expected at least the local use");

        // the declaration is outside the workspace in a file the editor never opened, so
        // we leave it out
        assert_eq!(
            by_file(locations),
            vec![("app.scm".to_string(), range_of(&app_source, "greet"))]
        );
    }

    #[test]
    fn references_include_files_outside_the_workspace_once_they_are_open() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;

        let mut server = TestServer::new();
        let outside = server.write_outside("outside-lib.scm", lib_source);
        server.index_path(&outside);

        let app_source = require_by_path(&outside);
        let app = server.open("app.scm", &app_source);

        // opening it puts it in the vfs, which is what lifts the filter
        server.did_open(outside.clone(), lib_source);

        let locations = server
            .references(&app, call_site(&app_source), true)
            .expect("expected references once the library is open");

        assert_eq!(
            by_file(locations),
            vec![
                ("app.scm".to_string(), range_of(&app_source, "greet")),
                (
                    "outside-lib.scm".to_string(),
                    range_of_nth(lib_source, "greet", 1)
                ),
            ]
        );
    }

    fn require_by_path(uri: &Url) -> String {
        format!(
            r#"(require {:?})

(define (main)
  (greet "world"))
"#,
            uri.to_file_path().unwrap()
        )
    }

    fn call_site(source: &str) -> Position {
        let open_paren = find(source, "(greet");
        Position::new(open_paren.line, open_paren.character + 1)
    }
}

mod require_graph_tests {
    use super::*;

    #[test]
    fn references_span_a_diamond_require_graph() {
        let base = r#"(provide base-fn)

(define (base-fn x) x)
"#;
        let left = r#"(require "base.scm")
(provide left-call)

(define (left-call) (base-fn 1))
"#;
        let right = r#"(require "base.scm")
(provide right-call)

(define (right-call) (base-fn 2))
"#;
        let top = r#"(require "left.scm")
(require "right.scm")

(define (main)
  (list (left-call) (right-call)))
"#;

        let mut server = TestServer::new();
        server.write("base.scm", base);
        server.write("left.scm", left);
        server.write("right.scm", right);
        server.write("diamond.scm", top);
        server.index_workspace();

        let uri = server.open("base.scm", base);

        let locations = server
            .references(&uri, find_nth(base, "base-fn", 1), true)
            .expect("expected references from both branches of the diamond");

        assert_eq!(
            by_file(locations),
            vec![
                ("base.scm".to_string(), range_of_nth(base, "base-fn", 1)),
                ("left.scm".to_string(), range_of(left, "base-fn")),
                ("right.scm".to_string(), range_of(right, "base-fn")),
            ]
        );
    }

    // TODO: Resolution isn't going deep enough
    #[test]
    #[ignore = "definitions are not resolved through a re-providing intermediate module"]
    fn definition_follows_a_transitive_re_provide() {
        let deep = r#"(provide deep-fn)

(define (deep-fn x) (+ x 1))
"#;
        let middle = r#"(require "deep.scm")
(provide deep-fn)
"#;
        let top = r#"(require "middle.scm")

(define (main)
  (deep-fn 1))
"#;

        let mut server = TestServer::new();
        let deep_uri = server.write("deep.scm", deep);
        server.write("middle.scm", middle);
        server.write("top.scm", top);
        server.index_workspace();

        let uri = server.open("top.scm", top);

        let location = server.definition_location(&uri, find(top, "deep-fn"));

        assert_eq!(location.uri, deep_uri);
        assert_eq!(location.range, range_of_nth(deep, "deep-fn", 1));
    }

    // TODO: Resolution isn't going deep enough
    #[test]
    #[ignore = "references are not resolved through a re-providing intermediate module"]
    fn references_follow_a_transitive_re_provide() {
        let deep = r#"(provide deep-fn)

(define (deep-fn x) (+ x 1))
"#;
        let middle = r#"(require "deep.scm")
(provide deep-fn)
"#;
        let top = r#"(require "middle.scm")

(define (main)
  (deep-fn 1))
"#;

        let mut server = TestServer::new();
        server.write("deep.scm", deep);
        server.write("middle.scm", middle);
        server.write("top.scm", top);
        server.index_workspace();

        let uri = server.open("top.scm", top);

        let locations = server
            .references(&uri, find(top, "deep-fn"), true)
            .expect("expected references through the intermediate module");

        assert_eq!(
            by_file(locations),
            vec![
                ("deep.scm".to_string(), range_of_nth(deep, "deep-fn", 1)),
                ("top.scm".to_string(), range_of(top, "deep-fn")),
            ]
        );
    }
}

mod document_symbol_tests {
    use super::*;

    #[test]
    fn document_symbols_list_top_level_definitions() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))

(define (combine)
  (add-one result))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let symbols = flat_symbols(server.document_symbol(&uri));

        let names: Vec<_> = symbols.iter().map(|x| x.name.as_str()).collect();
        assert_eq!(names, vec!["add-one", "result", "combine"]);

        assert_eq!(symbols[0].kind, SymbolKind::FUNCTION);
        assert_eq!(
            symbols[0].location.range,
            range_of_nth(source, "add-one", 0)
        );

        assert_eq!(symbols[1].kind, SymbolKind::CONSTANT);
        assert_eq!(symbols[1].location.range, range_of_nth(source, "result", 0));

        assert!(symbols.iter().all(|symbol| symbol.location.uri == uri));
    }

    #[test]
    fn document_symbols_include_let_star_bindings() {
        let source = r#"(define (with-let-star z)
  (let* ([inner-star 1])
    (+ z inner-star)))

(let* ([outer-star 1]
       [second-star 2])
  (+ outer-star second-star))
"#;

        let mut server = TestServer::new();
        let uri = server.open("shapes.scm", source);

        let symbols = flat_symbols(server.document_symbol(&uri));
        let names: Vec<_> = symbols.iter().map(|x| x.name.as_str()).collect();

        assert_eq!(
            names,
            vec!["with-let-star", "inner-star", "outer-star", "second-star",]
        );

        let binding = |name: &str| {
            symbols
                .iter()
                .find(|symbol| symbol.name == name)
                .unwrap_or_else(|| panic!("expected {} among the symbols", name))
        };

        assert_eq!(binding("inner-star").kind, SymbolKind::VARIABLE);

        assert_eq!(
            binding("inner-star").location.range,
            range_of(source, "[inner-star 1]")
        );
        assert_eq!(
            binding("second-star").location.range,
            range_of(source, "[second-star 2]")
        );
    }

    #[test]
    fn document_symbols_leave_out_plain_lets_and_nested_defines() {
        let source = r#"(define (outer x)
  (define nested-define 2)
  (+ x nested-define))

(define (with-let y)
  (let ([plain-let-binding 1])
    (+ y plain-let-binding)))
"#;

        let mut server = TestServer::new();
        let uri = server.open("shapes.scm", source);

        let names: Vec<_> = flat_symbols(server.document_symbol(&uri))
            .into_iter()
            .map(|symbol| symbol.name)
            .collect();

        // only let* is scanned for bindings, and only top level defines are collected
        assert_eq!(names, vec!["outer", "with-let"]);
    }

    #[test]
    fn document_symbols_in_an_unopened_document_are_not_reported() {
        let server = TestServer::new();
        let uri = server.unopened("never-opened.scm");

        assert!(server.document_symbol(&uri).is_none());
    }
}

mod hover_tests {
    use super::*;

    #[test]
    fn hover_shows_builtin_documentation() {
        let source = r#"(define (double xs)
  (map (lambda (y) (* y 2)) xs))
"#;

        let mut server = TestServer::new();
        let uri = server.open("builtin.scm", source);

        let hover = server
            .hover(&uri, find(source, "map"))
            .expect("expected documentation for a builtin");

        assert!(
            hover_text(&hover).contains("(map func lst . lsts) -> list?"),
            "unexpected hover contents: {}",
            hover_text(&hover)
        );
    }

    #[test]
    fn hover_shows_the_doc_comment_of_a_define_in_the_same_file() {
        let source = r#";;@doc
;; Increments its argument.
(define (add-one x)
  (+ x 1))

(define (run)
  (add-one 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("documented.scm", source);

        let hover = server
            .hover(&uri, find_nth(source, "add-one", 1))
            .expect("expected documentation at the call site");
        assert_eq!(hover_text(&hover), "Increments its argument.");

        let hover = server
            .hover(&uri, find_nth(source, "add-one", 0))
            .expect("expected documentation on the definition");
        assert_eq!(hover_text(&hover), "Increments its argument.");
    }

    #[test]
    fn hover_shows_the_doc_comment_of_a_macro() {
        let source = r#";;@doc
;; Evaluates its argument two times.
(define-syntax twice
  (syntax-rules ()
    [(_ e) (begin e e)]))

(define (run)
  (twice 1))
"#;

        let mut server = TestServer::new();
        server.write("documented.scm", source);
        server.index_workspace();

        let uri = server.open("documented.scm", source);

        let hover = server
            .hover(&uri, find_nth(source, "twice", 1))
            .expect("expected documentation for the macro");

        assert_eq!(hover_text(&hover), "Evaluates its argument two times.");
    }

    #[test]
    fn hover_on_a_macro_is_not_of_a_function_whose_name_ends_the_same() {
        let source = r#";;@doc
;; Returns what it is given.
(define (checked-guard x)
  x)

;;@doc
;; Guards its argument.
(define-syntax guard
  (syntax-rules ()
    [(_ e) (checked-guard e)]))

(define (run)
  (guard 1))
"#;

        let mut server = TestServer::new();
        server.write("guarded.scm", source);
        server.index_workspace();

        let uri = server.open("guarded.scm", source);

        let hover = server
            .hover(&uri, find_nth(source, "guard", 3))
            .expect("expected documentation for the macro");

        assert_eq!(hover_text(&hover), "Guards its argument.");
    }

    #[test]
    fn hover_shows_the_doc_comment_of_a_required_function() {
        let lib_source = r#"(provide greet)

;;@doc
;; Greets the given name.
(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        server.write("lib.scm", lib_source);
        server.index_workspace();

        let app = server.open("app.scm", app_source);

        let hover = server
            .hover(&app, find(app_source, "greet"))
            .expect("expected documentation for the required function");

        let text = hover_text(&hover);
        assert!(
            text.contains("Greets the given name."),
            "unexpected hover contents: {}",
            text
        );

        assert!(
            text.contains("(define greet") && text.contains("(name)"),
            "unexpected hover contents: {}",
            text
        );
    }

    #[test]
    fn hover_shows_the_doc_comment_of_an_imported_macro() {
        let lib_source = r#"(provide shout)

;;@doc
;; Appends an exclamation mark.
(define-syntax shout
  (syntax-rules ()
    [(_ e) (string-append e "!")]))
"#;
        let app_source = r#"(require "macro-lib.scm")

(define (run)
  (shout "hi"))
"#;

        let mut server = TestServer::new();
        server.write("macro-lib.scm", lib_source);
        server.write("macro-app.scm", app_source);
        server.index_workspace();

        let uri = server.open("macro-app.scm", app_source);

        let hover = server
            .hover(&uri, find(app_source, "shout"))
            .expect("expected documentation for the imported macro");

        assert_eq!(hover_text(&hover), "Appends an exclamation mark.");
    }

    #[test]
    fn hover_renders_the_signature_of_an_undocumented_required_function() {
        let lib_source = r#"(provide undocumented)

(define (undocumented a b)
  (+ a b))
"#;
        let app_source = r#"(require "plain-lib.scm")

(define (main)
  (undocumented 1 2))
"#;

        let mut server = TestServer::new();
        server.write("plain-lib.scm", lib_source);
        server.index_workspace();

        let uri = server.open("plain-app.scm", app_source);

        let hover = server
            .hover(&uri, find(app_source, "undocumented"))
            .expect("expected a signature for the undocumented function");

        assert_eq!(
            hover_text(&hover),
            r#"```scheme
(define undocumented
  (λ (a b)
    ...))
```"#
        );
    }

    #[test]
    fn hover_on_an_undocumented_local_shows_only_its_type() {
        let source = r#"(define (add-one x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let hover = server
            .hover(&uri, find_nth(source, "x", 1))
            .expect("expected the inferred type");

        assert_eq!(hover_type(&hover).as_deref(), Some("x: any"));
        assert_eq!(hover_text(&hover), "");
    }

    // A hover shows the inferred type as a scheme block, then the
    // documentation after a rule. This is the documentation.
    fn hover_text(hover: &Hover) -> String {
        match &hover.contents {
            HoverContents::Markup(markup) => markup
                .value
                .split_once("\n\n---\n\n")
                .map(|(_, docs)| docs.to_string())
                .unwrap_or_default(),
            HoverContents::Scalar(MarkedString::String(text)) => text.clone(),
            other => panic!("unexpected hover contents {:?}", other),
        }
    }

    // The inferred type at the top of a hover.
    fn hover_type(hover: &Hover) -> Option<String> {
        match &hover.contents {
            HoverContents::Markup(markup) => markup
                .value
                .strip_prefix("```scheme\n")
                .and_then(|rest| rest.split_once("\n```"))
                .map(|(ty, _)| ty.to_string()),
            _ => None,
        }
    }
}

mod completion_tests {
    use super::*;

    #[test]
    fn completion_offers_globals_and_top_level_definitions() {
        let source = r#"(define (outer alpha)
  (+ alpha 1))

(define gamma 3)
"#;

        let mut server = TestServer::new();
        let uri = server.open("complete.scm", source);

        // inside (+ alpha 1), right before alpha
        let labels = completion_labels(&mut server, &uri, position(1, 5));

        // Functions, macros and the file's own definitions
        for expected in ["map", "car", "cond", "when", "outer", "gamma"] {
            assert!(
                labels.contains(&expected.to_string()),
                "expected {:?} among the completions",
                expected
            );
        }

        for internal in ["mangler#%", "##mm", "__module-", "!!dummy-rest"] {
            let leaked: Vec<_> = labels.iter().filter(|label| label.starts_with(internal)).collect();
            assert!(
                leaked.is_empty(),
                "{:?} leaked into the completions: {:?}",
                internal,
                leaked
            );
        }

        assert!(
            !labels.iter().any(|label| label.ends_with("__doc__")),
            "documentation bindings leaked into the completions"
        );
    }

    #[test]
    fn completion_filters_by_the_character_already_typed() {
        let source = r#"(define (outer alpha)
  (+ alpha 1))

(define gamma 3)
"#;

        let mut server = TestServer::new();
        let uri = server.open("complete.scm", source);

        // immediately after the a of alpha, which follows a space
        let labels = completion_labels(&mut server, &uri, position(1, 6));

        assert!(!labels.is_empty());
        assert!(
            labels.iter().all(|label| label.starts_with('a')),
            "completions were not filtered by the typed prefix: {:?}",
            labels
        );
        assert!(labels.contains(&"abs".to_string()));
    }

    #[test]
    fn completion_after_an_open_paren_is_not_filtered() {
        let source = r#"(define (outer alpha)
  (let ([local-binding 1])
    (+ alpha local-binding)))

(define gamma 3)
"#;

        let mut server = TestServer::new();
        let uri = server.open("scopes.scm", source);

        // ( is the trigger character, so it must not be taken for the first letter of
        // what we're typing. line 2 is `    (+ alpha local-binding)))`
        let labels = completion_labels(&mut server, &uri, position(2, 5));

        assert!(labels.contains(&"gamma".to_string()));
        assert!(labels.contains(&"map".to_string()));
        assert!(
            labels.iter().any(|label| !label.starts_with('(')),
            "the trigger character was mistaken for a filter prefix"
        );
    }

    #[test]
    fn completion_offers_macros_that_are_in_scope() {
        let source = r#"(define (outer alpha)
  (let ([local-binding 1])
    (+ alpha local-binding)))

(define gamma 3)
"#;

        let mut server = TestServer::new();
        let uri = server.open("scopes.scm", source);

        let labels = completion_labels(&mut server, &uri, position(2, 5));

        for expected in ["when", "unless"] {
            assert!(
                labels.contains(&expected.to_string()),
                "expected the macro {:?} among the completions",
                expected
            );
        }
    }

    #[test]
    #[ignore = "function arguments and let bindings never appear in completions"]
    fn completion_offers_local_bindings() {
        let source = r#"(define (outer alpha)
  (let ([local-binding 1])
    (+ alpha local-binding)))

(define gamma 3)
"#;

        let mut server = TestServer::new();
        let uri = server.open("scopes.scm", source);

        let labels = completion_labels(&mut server, &uri, position(2, 5));

        for expected in ["alpha", "local-binding"] {
            assert!(
                labels.contains(&expected.to_string()),
                "expected the local binding {:?} among the completions, got {} items",
                expected,
                labels.len()
            );
        }
    }

    #[test]
    fn completion_in_an_unopened_document_is_not_reported() {
        let server = TestServer::new();
        let uri = server.unopened("never-opened.scm");

        assert!(server.completion(&uri, position(1, 5)).is_none());
    }

    fn completion_labels(server: &mut TestServer, uri: &Url, position: Position) -> Vec<String> {
        match server.completion(uri, position) {
            Some(CompletionResponse::Array(items)) => {
                items.into_iter().map(|item| item.label).collect()
            }
            other => panic!("expected an array of completions, got {:?}", other),
        }
    }
}

mod rename_tests {
    use super::*;

    #[test]
    fn rename_rewrites_every_use_of_a_function_argument() {
        let source = r#"(define (add-one x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        let position = find_nth(source, "x", 1);

        assert_eq!(
            server.prepare_rename(&uri, position),
            Ok(Some(PrepareRenameResponse::Range(range_of_nth(
                source, "x", 1
            ))))
        );

        let edit = server
            .rename(&uri, position, "value")
            .expect("expected a workspace edit");

        let mut edits = edit.changes.expect("expected document changes")[&uri].clone();
        edits.sort_by_key(|edit| (edit.range.start.line, edit.range.start.character));

        assert_eq!(
            edits,
            vec![
                TextEdit::new(range_of_nth(source, "x", 0), "value".to_string()),
                TextEdit::new(range_of_nth(source, "x", 1), "value".to_string()),
            ]
        );
    }

    #[test]
    fn rename_rewrites_every_use_of_a_let_binding() {
        let source = r#"(define (compute)
  (let ([total 10]
        [other 20])
    (+ total other total)))
"#;

        let mut server = TestServer::new();
        let uri = server.open("let.scm", source);

        let edit = server
            .rename(&uri, find_nth(source, "total", 1), "sum")
            .expect("expected a workspace edit");

        let mut edits = edit.changes.expect("expected document changes")[&uri].clone();
        edits.sort_by_key(|edit| (edit.range.start.line, edit.range.start.character));

        assert_eq!(
            edits,
            vec![
                TextEdit::new(range_of_nth(source, "total", 0), "sum".to_string()),
                TextEdit::new(range_of_nth(source, "total", 1), "sum".to_string()),
                TextEdit::new(range_of_nth(source, "total", 2), "sum".to_string()),
            ]
        );
    }

    #[test]
    fn rename_refuses_globals_and_builtins() {
        let source = r#"(define (add-one x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        // renaming a global would have to touch every requiring file, which we don't do
        let error = server
            .prepare_rename(&uri, find_nth(source, "add-one", 0))
            .expect_err("expected renaming a global to be rejected");
        assert_eq!(error.code, tower_lsp::jsonrpc::ErrorCode::InvalidParams);

        assert_eq!(
            server.rename(&uri, find_nth(source, "add-one", 0), "nope"),
            None
        );

        let builtin = r#"(define (double xs)
  (map (lambda (y) (* y 2)) xs))
"#;

        let uri = server.open("builtin.scm", builtin);

        let error = server
            .prepare_rename(&uri, find(builtin, "map"))
            .expect_err("expected renaming a builtin to be rejected");
        assert_eq!(error.code, tower_lsp::jsonrpc::ErrorCode::InvalidParams);

        assert_eq!(server.rename(&uri, find(builtin, "map"), "nope"), None);
    }
}

mod diagnostics_tests {
    use super::*;

    #[test]
    fn diagnostics_report_free_identifiers_and_unused_arguments() {
        let source = r#"(define (f x)
  (undefined-function 10))
"#;

        let mut server = TestServer::new();
        let uri = server.open("free.scm", source);

        let diagnostics = server.diagnostics(&uri);

        let free = diagnostics
            .iter()
            .find(|d| d.message.contains("free identifier"))
            .expect("expected a free identifier diagnostic");
        assert_eq!(free.severity, Some(DiagnosticSeverity::ERROR));
        assert_eq!(free.message, "free identifier: undefined-function");
        assert_eq!(free.range, range_of(source, "undefined-function"));

        let unused = diagnostics
            .iter()
            .find(|d| d.message == "unused variable")
            .expect("expected an unused variable diagnostic");
        assert_eq!(unused.severity, Some(DiagnosticSeverity::INFORMATION));
        assert_eq!(unused.range, range_of_nth(source, "x", 0));
    }

    #[test]
    fn diagnostics_report_arity_mismatches() {
        let source = r#"(define (f x) x)
(f 1 2 3)
(car)
"#;

        let mut server = TestServer::new();
        let uri = server.open("arity.scm", source);

        let messages: Vec<_> = server
            .diagnostics(&uri)
            .into_iter()
            .map(|d| d.message)
            .collect();

        assert!(
            messages
                .iter()
                .any(|m| m == "ArityMismatch: f expects 1 arguments, found 3"),
            "expected an arity error for the user defined function, got {:?}",
            messages
        );
        assert!(
            messages.iter().any(|m| m.starts_with("ArityMismatch: car")),
            "expected an arity error for the builtin, got {:?}",
            messages
        );
    }

    #[test]
    fn diagnostics_report_every_builtin_arity_kind() {
        let source = r#"(define (run)
  (list (-)
        (log)
        (range 1 2 3)
        (car)))
"#;

        let mut server = TestServer::new();
        let uri = server.open("arities.scm", source);

        let mut diagnostics = server.diagnostics(&uri);
        diagnostics.sort_by_key(|d| d.range.start.line);

        let reported: Vec<_> = diagnostics
            .iter()
            .map(|d| (d.message.as_str(), d.range))
            .collect();

        assert_eq!(
            reported,
            vec![
                // AtLeast
                (
                    "ArityMismatch: - expects at least 1 arguments, found 0",
                    range_of(source, "-")
                ),
                // Range, below the minimum
                (
                    "ArityMismatch: log expects 1 to 2 arguments, found 0",
                    range_of(source, "log")
                ),
                // Range, above the maximum
                (
                    "ArityMismatch: range expects 1 to 2 arguments, found 3",
                    range_of(source, "range")
                ),
                // Exact
                (
                    "ArityMismatch: car expects 1 arguments, found 0",
                    range_of(source, "car")
                ),
            ]
        );

        assert!(diagnostics
            .iter()
            .all(|d| d.severity == Some(DiagnosticSeverity::ERROR)));
    }

    #[test]
    fn calls_within_arity_are_not_reported() {
        let source = r#"(define (run)
  (list (- 1)
        (log 1)
        (log 1 2)
        (range 1 2)
        (car '(1))))
"#;

        let mut server = TestServer::new();
        let uri = server.open("in-arity.scm", source);

        assert_eq!(server.diagnostics(&uri), vec![]);
    }

    #[test]
    fn diagnostics_report_arity_for_a_required_function() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        let app_source = r#"(require "arity-lib.scm")

(define (main)
  (greet "a" "b"))
"#;

        let mut server = TestServer::new();
        server.write("arity-lib.scm", lib_source);
        server.index_workspace();

        let uri = server.open("arity-app.scm", app_source);

        let diagnostics = server.diagnostics(&uri);

        assert_eq!(
            diagnostics
                .iter()
                .map(|d| (d.message.as_str(), d.range))
                .collect::<Vec<_>>(),
            vec![(
                "ArityMismatch: greet expects 1 arguments, found 2",
                range_of(app_source, "greet")
            )]
        );
    }

    #[test]
    fn diagnostics_report_parse_errors() {
        let source = r#"(define (f x)
"#;

        let mut server = TestServer::new();
        let uri = server.open("broken.scm", source);

        let diagnostics = server.diagnostics(&uri);

        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].severity, Some(DiagnosticSeverity::ERROR));
        assert!(
            diagnostics[0].message.contains("Unexpected EOF"),
            "unexpected diagnostic: {}",
            diagnostics[0].message
        );
    }

    #[test]
    fn a_clean_file_produces_no_diagnostics() {
        let source = r#"(define (add-one x)
  (+ x 1))

(define result (add-one 10))

(define (combine)
  (add-one result))
"#;

        let mut server = TestServer::new();
        let uri = server.open("single.scm", source);

        assert_eq!(server.diagnostics(&uri), vec![]);
    }

    #[test]
    fn diagnostics_are_cleared_once_the_problem_is_fixed() {
        let source = r#"(define (f x)
  (undefined-function x))
"#;
        let fixed = r#"(define (f x)
  (+ x 1))
"#;

        let mut server = TestServer::new();
        let uri = server.open("fixup.scm", source);

        assert!(!server.diagnostics(&uri).is_empty());

        server.did_change(uri.clone(), fixed);

        assert_eq!(server.diagnostics(&uri), vec![]);
    }
}

mod document_sync_tests {
    use super::*;

    #[test]
    fn edits_are_reflected_in_later_requests() {
        let original = r#"(define (f x) x)
(f 1)
"#;
        let updated = r#"(define (renamed y) y)
(renamed 1)
"#;

        let mut server = TestServer::new();
        let uri = server.open("change.scm", original);

        assert_eq!(
            flat_symbols(server.document_symbol(&uri))
                .into_iter()
                .map(|x| x.name)
                .collect::<Vec<_>>(),
            vec!["f"]
        );

        server.did_change(uri.clone(), updated);

        assert_eq!(
            flat_symbols(server.document_symbol(&uri))
                .into_iter()
                .map(|x| x.name)
                .collect::<Vec<_>>(),
            vec!["renamed"]
        );

        let location = server.definition_location(&uri, find_nth(updated, "renamed", 1));

        assert_eq!(location.range, range_of_nth(updated, "renamed", 0));
    }

    #[test]
    fn edits_to_a_library_are_visible_within_that_library() {
        let lib_source = r#"(provide greet)

(define (greet name)
  (string-append "hello " name))
"#;
        // the same library with the definition pushed one line down
        let lib_edited = r#"(provide greet)

;; a comment that was not here before
(define (greet name)
  (string-append "howdy " name))
"#;
        let app_source = r#"(require "lib.scm")

(define (main)
  (greet "world"))
"#;

        let mut server = TestServer::new();
        server.write("lib.scm", lib_source);
        server.write("app.scm", app_source);
        server.index_workspace();

        let lib = server.open("lib.scm", lib_source);
        server.open("app.scm", app_source);

        server.did_change(lib.clone(), lib_edited);

        let symbols = flat_symbols(server.document_symbol(&lib));
        let greet = symbols
            .iter()
            .find(|symbol| symbol.name == "greet")
            .expect("expected greet among the symbols");

        assert_eq!(greet.location.range, range_of_nth(lib_edited, "greet", 1));
    }
}

mod offset_encoding_tests {
    use super::*;

    #[test]
    fn positions_are_utf16_code_units() {
        let source = r#"(define (grüße naïve-name)
  (list naïve-name naïve-name))
"#;

        let mut server = TestServer::new();
        let uri = server.open("unicode.scm", source);

        let declaration = Range::new(Position::new(0, 15), Position::new(0, 25));
        let first_use = Range::new(Position::new(1, 8), Position::new(1, 18));
        let second_use = Range::new(Position::new(1, 19), Position::new(1, 29));

        let location = server.definition_location(&uri, first_use.start);
        assert_eq!(location.range, declaration);

        let locations = server
            .references(&uri, second_use.start, true)
            .expect("expected references to the argument");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), declaration),
                Location::new(uri.clone(), first_use),
                Location::new(uri, second_use),
            ]
        );
    }

    #[test]
    fn positions_are_bytes_in_utf8() {
        let source = r#"(define (grüße naïve-name)
  (list naïve-name naïve-name))
"#;

        let mut server = TestServer::with_encoding(OffsetEncoding::Utf8);
        let uri = server.open("unicode.scm", source);

        let declaration = Range::new(Position::new(0, 17), Position::new(0, 28));
        let first_use = Range::new(Position::new(1, 8), Position::new(1, 19));
        let second_use = Range::new(Position::new(1, 20), Position::new(1, 31));

        let location = server.definition_location(&uri, first_use.start);
        assert_eq!(location.range, declaration);

        let locations = server
            .references(&uri, second_use.start, true)
            .expect("expected references to the argument");

        assert_eq!(
            sorted(locations),
            vec![
                Location::new(uri.clone(), declaration),
                Location::new(uri.clone(), first_use),
                Location::new(uri, second_use),
            ]
        );
    }
}

mod malformed_source_tests {
    use super::*;

    // Each of these used to panic in the compiler
    const MALFORMED: &[&str] = &[
        "(define (foo 10)\n  \n  10)\n",
        "(define (foo \"x\") 1)\n",
        "(define (foo 'x) 1)\n",
        "(define (10 a) 1)\n",
        "(define 10 1)\n",
        "(lambda (10) 10)\n",
        "(lambda 5 1)\n",
        "(let ([10 1]) 2)\n",
        "(let loop ([10 1]) 2)\n",
        "(let 1 ([x 1]) 1)\n",
        "(%plain-let ((1 2)) 1)\n",
        "(define (f #:k #:j) 2)\n",
        "(define (f [[a] 1]) a)\n",
        "(define #:k 2)\n",
        "(define (()))\n",
        "(define (() x) 1)\n",
        "(struct #:k (x y))\n",
        "(provide 1)\n",
        "(provide (for-syntax 1))\n",
        "(require (only-in \"steel/option\" 1))\n",
    ];

    #[test]
    fn a_literal_where_a_name_goes_is_reported() {
        for source in MALFORMED {
            let mut server = TestServer::new();
            let uri = server.open("malformed.scm", source);

            assert!(
                !server.diagnostics(&uri).is_empty(),
                "expected a diagnostic for {:?}",
                source
            );
        }
    }

    #[test]
    fn the_server_carries_on_after_one() {
        let mut server = TestServer::new();
        let uri = server.open("typing.scm", "(define (foo x)\n  x)\n");
        assert!(server.diagnostics(&uri).is_empty());

        for source in MALFORMED {
            server.did_change(uri.clone(), source);
            assert!(!server.diagnostics(&uri).is_empty());
        }

        let fixed = "(define (foo x)\n  x)\n";
        server.did_change(uri.clone(), fixed);
        assert!(server.diagnostics(&uri).is_empty());

        let location = server.definition_location(&uri, find_nth(fixed, "x", 1));
        assert_eq!(location.range, range_of_nth(fixed, "x", 0));
    }
}

mod contract_diagnostics_tests {
    use super::*;

    // A call the compiler finds always breaks the contract of a function
    // another file provides is reported where it is written. A call that
    // could pass is not.
    #[test]
    fn diagnostics_report_calls_that_always_break_a_contract() {
        let provider = r#"(provide (contract/out halve (->/c even? number?))
         (contract/out total (->/c (vectorof number?) number?)))
(define (halve n) (/ n 2))
(define (total numbers) (vector-length numbers))
"#;
        let source = r#"(require "shapes.scm")
(define (fine n) (list (halve 4) (halve n) (total (vector 1 2))))
(define (odd) (halve 3))
(define (text) (total "numbers"))
"#;

        let mut server = TestServer::new();
        server.write("shapes.scm", provider);
        let uri = server.open("caller.scm", source);

        let mut broken: Vec<_> = server
            .diagnostics(&uri)
            .into_iter()
            .filter(|d| d.message.contains("breaks the contract"))
            .collect();
        broken.sort_by_key(|d| d.range.start.line);

        let reported: Vec<_> = broken
            .iter()
            .map(|d| (d.message.as_str(), d.range, d.severity))
            .collect();
        assert_eq!(
            reported,
            vec![
                (
                    "this call always breaks the contract of halve: argument 1 is 3, which even? refuses",
                    range_of_nth(source, "halve", 2),
                    Some(DiagnosticSeverity::ERROR)
                ),
                (
                    "this call always breaks the contract of total: argument 1 is \"numbers\", which (vectorof number?) refuses",
                    range_of_nth(source, "total", 1),
                    Some(DiagnosticSeverity::ERROR)
                ),
            ]
        );

        // Fixing the call takes the report away
        let fixed = source.replace("(halve 3)", "(halve 6)");
        server.did_change(uri.clone(), &fixed);
        let left: Vec<_> = server
            .diagnostics(&uri)
            .into_iter()
            .filter(|d| d.message.contains("breaks the contract"))
            .map(|d| d.range)
            .collect();
        assert_eq!(left, vec![range_of_nth(&fixed, "total", 1)]);
    }

    // Indexing the workspace compiles the file too. What that finds is not
    // shown a second time when the file is opened.
    #[test]
    fn a_file_the_index_compiled_reports_each_call_once() {
        let provider = r#"(provide (contract/out halve (->/c even? number?)))
(define (halve n) (/ n 2))
"#;
        let source = r#"(require "halves.scm")
(define (odd) (halve 3))
"#;

        let mut server = TestServer::new();
        server.write("halves.scm", provider);
        server.write("indexed-caller.scm", source);
        server.index_workspace();
        let uri = server.open("indexed-caller.scm", source);

        let broken: Vec<_> = server
            .diagnostics(&uri)
            .into_iter()
            .filter(|d| d.message.contains("breaks the contract"))
            .map(|d| d.range)
            .collect();
        assert_eq!(broken, vec![range_of_nth(source, "halve", 1)]);
    }
}
