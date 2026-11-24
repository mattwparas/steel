use compact_str::CompactString;
use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::ast::{
    List, QUASIQUOTE, QUOTE, RAW_QUOTE, UNQUOTE, UNQUOTE_COMMA, UNQUOTE_SPLICING,
};

use crate::{
    compiler::{modules::MANGLER_PREFIX, program::BEGIN},
    parser::{
        ast::{Atom, ExprKind, Quote},
        interner::InternedString,
        tokens::Datum,
    },
};

use super::VisitorMutRefUnit;

fn written_by_template(name: &ExprKind) -> bool {
    name.atom_syntax_object()
        .is_some_and(|syn| syn.scopes.introduced())
}

pub fn collect_globals(exprs: &[ExprKind]) -> FxHashSet<InternedString> {
    let mut global_defs = FxHashSet::default();

    for expr in exprs {
        match expr {
            ExprKind::Define(d) => {
                if written_by_template(&d.name) {
                    continue;
                }
                if let Some(name) = d.name.atom_identifier() {
                    if name.resolve().starts_with(MANGLER_PREFIX) {
                        continue;
                    }
                    global_defs.insert(*name);
                }
            }
            ExprKind::List(l)
                if l.first()
                    .and_then(|x| x.atom_syntax_object())
                    .is_some_and(|x| steel_parser::ast::CoreForm::is_define_head(&x.ty)) =>
            {
                match l.get(1) {
                    Some(name) if written_by_template(name) => {}
                    Some(ExprKind::Atom(_)) => {
                        if let Some(name) = l.second_ident() {
                            if name.resolve().starts_with(MANGLER_PREFIX) {
                                continue;
                            }
                            // println!("Inserting: {}", name);
                            global_defs.insert(*name);
                        }
                    }

                    Some(ExprKind::List(l)) if l.first().is_some_and(written_by_template) => {}
                    // A function, maybe curried
                    Some(signature @ ExprKind::List(_)) => {
                        let target = steel_parser::ast::CoreForm::define_target(signature);
                        if let Some(name) = target.and_then(ExprKind::atom_identifier) {
                            if name.resolve().starts_with(MANGLER_PREFIX) {
                                continue;
                            }
                            global_defs.insert(*name);
                        }
                    }

                    _ => {}
                }
            }
            ExprKind::List(l)
                if l.first_ident() == Some(&*BEGIN)
                    || l.first()
                        .and_then(|x| x.atom_syntax_object())
                        .map(|x| steel_parser::ast::CoreForm::Begin.is(&x.ty))
                        .unwrap_or_default() =>
            {
                if l.len() > 1 {
                    let collected_defs = collect_globals(&l[1..]);
                    global_defs.extend(collected_defs);
                }

                // let collected_defs =collect_globals(&l[])
            }
            ExprKind::Begin(b) => {
                let collected_defs = collect_globals(&b.exprs);
                global_defs.extend(collected_defs);
            }
            _ => {}
        }
    }

    global_defs
}

pub struct NameUnMangler<'a> {
    prefix: &'a str,
}

impl<'a> NameUnMangler<'a> {
    pub fn new(prefix: &'a str) -> Self {
        Self { prefix }
    }

    pub fn unmangle_vars(&mut self, exprs: &mut [ExprKind]) {
        for expr in exprs {
            self.visit(expr);
        }
    }

    pub fn unmangle_expr(&mut self, expr: &mut ExprKind) {
        self.visit(expr);
    }
}

impl<'a> VisitorMutRefUnit for NameUnMangler<'a> {
    #[inline]
    fn visit_quote(&mut self, q: &mut Quote) {
        if let Some(expression) = q.expr.atom_identifier_mut() {
            // TODO: Should roll up this into one thing, since strip prefix checks if
            // it starts with the right value
            if expression.resolve().starts_with(self.prefix) {
                *expression = expression
                    .resolve()
                    .strip_prefix(self.prefix)
                    .unwrap()
                    .into();
            }
        }
    }
}

pub(crate) fn is_prelude_builtin(name: &InternedString) -> bool {
    crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS.with(|names| names.contains(name))
}

#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub struct NameMangler {
    pub(crate) globals: FxHashSet<InternedString>,
    // The module's macros that aren't globals. Its templates refer to them with its prefix
    macros: FxHashSet<InternedString>,
    prefix: CompactString,
    mangle_cache: FxHashMap<InternedString, InternedString>,
    // The module's scope, which identifiers written by its own macros carry
    module: Option<steel_parser::scopes::Scope>,
}

impl NameMangler {
    pub fn new(globals: FxHashSet<InternedString>, prefix: CompactString) -> Self {
        Self {
            globals,
            macros: FxHashSet::default(),
            prefix,
            mangle_cache: FxHashMap::default(),
            module: None,
        }
    }

    pub(crate) fn in_module(mut self, name: &str) -> Self {
        self.module = Some(steel_parser::scopes::Scope::module(name));
        self
    }

    fn mangle(&mut self, i: &mut InternedString) {
        if let Some(new) = self.mangle_cache.get(i) {
            *i = *new;
        } else {
            let original = *i;
            *i = (self.prefix.clone() + i.resolve()).into();
            self.mangle_cache.insert(original, *i);
        }
    }

    pub(crate) fn add_macros(&mut self, macros: impl IntoIterator<Item = InternedString>) {
        self.macros.extend(macros);
    }

    pub fn mangle_vars(&mut self, exprs: &mut [ExprKind]) {
        for expr in exprs {
            self.visit(expr);
        }
    }

    fn visit_quasiquoted(&mut self, expr: &mut ExprKind, depth: usize) {
        match expr {
            ExprKind::List(l) => {
                let depth = match l.first_ident() {
                    Some(head) if *head == *QUASIQUOTE => depth + 1,
                    Some(head) if is_unquote(head) => depth - 1,
                    _ => depth,
                };
                for expr in &mut l.args {
                    if depth == 0 {
                        self.visit(expr);
                    } else {
                        self.visit_quasiquoted(expr, depth);
                    }
                }
            }
            ExprKind::Vector(v) => {
                for expr in &mut v.args {
                    self.visit_quasiquoted(expr, depth);
                }
            }
            ExprKind::Quote(q) => self.visit_quasiquoted(&mut q.expr, depth),
            _ => {}
        }
    }
}

pub(crate) fn is_unquote(head: &InternedString) -> bool {
    *head == *UNQUOTE || *head == *UNQUOTE_COMMA || *head == *UNQUOTE_SPLICING
}

pub fn mangle_vars_with_prefix(prefix: CompactString, exprs: &mut [ExprKind]) {
    let globals = collect_globals(exprs);

    let mut name_mangler = NameMangler::new(globals, prefix);

    for expr in exprs {
        name_mangler.visit(expr);
    }
}

// Whether this is a procedural macro definition, possibly written by a macro template
pub(crate) fn is_procedural_definition(l: &List) -> bool {
    l.first()
        .and_then(ExprKind::atom_syntax_object)
        .is_some_and(|x| match &x.ty {
            Datum::DefineSyntax => true,
            Datum::Identifier(x) => x.resolve() == "define-syntax",
            _ => false,
        })
        && match l.get(1) {
            Some(ExprKind::List(_)) => true,
            _ => !l.get(2).and_then(ExprKind::list).is_some_and(|x| {
                x.is_syntax_rules()
                    || x.first_ident()
                        .is_some_and(|x| x.resolve() == "syntax-rules")
            }),
        }
}

impl NameMangler {
    // Phase 1 code of the module. Only what its syntax templates write counts as module code
    pub(crate) fn visit_phase1_code(&mut self, expr: &mut ExprKind) {
        let mut variables = FxHashSet::default();
        collect_pattern_variables(expr, &mut variables);
        self.visit_phase1(expr, &variables);
    }

    // The transformer is phase 1 code, so only its syntax templates (minus their pattern
    // variables) get the module's names
    pub(crate) fn visit_procedural_definition(&mut self, l: &mut List) {
        let start = match l.args.get_mut(1) {
            Some(ExprKind::List(signature)) => {
                if let Some(name) = signature.args.first_mut() {
                    self.visit(name);
                }
                2
            }
            Some(name) => {
                self.visit(name);
                2
            }
            None => return,
        };

        let mut variables = FxHashSet::default();
        for expr in l.args.iter().skip(start) {
            collect_pattern_variables(expr, &mut variables);
        }

        for expr in l.args.iter_mut().skip(start) {
            self.visit_phase1(expr, &variables);
        }
    }

    fn visit_phase1(&mut self, expr: &mut ExprKind, variables: &FxHashSet<InternedString>) {
        // Other forms hold lists too
        struct Inner<'a>(&'a mut NameMangler, &'a FxHashSet<InternedString>);
        impl VisitorMutRefUnit for Inner<'_> {
            fn visit_list(&mut self, l: &mut List) {
                let mut expr =
                    ExprKind::List(core::mem::replace(l, List::new(thin_vec::ThinVec::new())));
                self.0.visit_phase1(&mut expr, self.1);
                if let ExprKind::List(visited) = expr {
                    *l = visited;
                }
            }
            fn visit_atom(&mut self, _: &mut Atom) {}
            fn visit_quote(&mut self, _: &mut Quote) {}
        }

        let ExprKind::List(l) = expr else {
            Inner(self, variables).visit(expr);
            return;
        };
        match crate::parser::kernel::form_name(l) {
            Some("syntax" | "quote-syntax") => {
                for expr in l.args.iter_mut().skip(1) {
                    self.visit_syntax_template(expr, variables, false);
                }
            }
            Some("quasisyntax") => {
                for expr in l.args.iter_mut().skip(1) {
                    self.visit_syntax_template(expr, variables, true);
                }
            }
            Some("quote" | "#%quote") => {}
            _ => {
                for expr in l.args.iter_mut() {
                    self.visit_phase1(expr, variables);
                }
            }
        }
    }

    fn visit_syntax_template(
        &mut self,
        expr: &mut ExprKind,
        variables: &FxHashSet<InternedString>,
        quasi: bool,
    ) {
        match expr {
            ExprKind::Atom(a) => {
                if a.syn
                    .ty
                    .identifier()
                    .is_some_and(|x| !variables.contains(x))
                {
                    self.visit_atom(a);
                }
            }
            ExprKind::List(l)
                if quasi
                    && crate::parser::kernel::form_name(l)
                        .is_some_and(|x| x == "unsyntax" || x == "unsyntax-splicing") =>
            {
                for expr in l.args.iter_mut().skip(1) {
                    self.visit_phase1(expr, variables);
                }
            }
            // A procedural macro the template writes has phase 1 code of its own
            ExprKind::List(l) if is_procedural_definition(l) => {
                let start = match l.args.get_mut(1) {
                    Some(ExprKind::List(signature)) => {
                        if let Some(name) = signature.args.first_mut() {
                            self.visit_syntax_template(name, variables, quasi);
                        }
                        2
                    }
                    Some(name) => {
                        self.visit_syntax_template(name, variables, quasi);
                        2
                    }
                    None => return,
                };

                let mut inner = variables.clone();
                for expr in l.args.iter().skip(start) {
                    collect_pattern_variables(expr, &mut inner);
                }

                for expr in l.args.iter_mut().skip(start) {
                    self.visit_phase1(expr, &inner);
                }
            }
            ExprKind::List(l) => {
                for expr in l.args.iter_mut() {
                    self.visit_syntax_template(expr, variables, quasi);
                }
            }
            ExprKind::Vector(v) => {
                for expr in v.args.iter_mut() {
                    self.visit_syntax_template(expr, variables, quasi);
                }
            }
            _ => {}
        }
    }
}

// Collects pattern variables of syntax-case clauses and with-syntax bindings in transformer code
fn collect_pattern_variables(expr: &ExprKind, variables: &mut FxHashSet<InternedString>) {
    let ExprKind::List(l) = expr else {
        return;
    };
    let mut patterns = Vec::new();
    match l.first_ident().map(|x| x.resolve()) {
        Some("syntax-case" | "#%syntax-case") => {
            for clause in l.args.iter().skip(3) {
                if let Some(pattern) = clause.list().and_then(|x| x.args.first()) {
                    crate::parser::kernel::pattern_variables(pattern, &mut patterns);
                }
            }
        }
        Some("with-syntax") => {
            if let Some(ExprKind::List(bindings)) = l.args.get(1) {
                for binding in &bindings.args {
                    if let Some(pattern) = binding.list().and_then(|x| x.args.first()) {
                        crate::parser::kernel::pattern_variables(pattern, &mut patterns);
                    }
                }
            }
        }
        _ => {}
    }
    variables.extend(
        patterns
            .iter()
            .filter_map(ExprKind::atom_identifier)
            .copied(),
    );
    for expr in &l.args {
        collect_pattern_variables(expr, variables);
    }
}

impl VisitorMutRefUnit for NameMangler {
    #[inline]
    fn visit_atom(&mut self, a: &mut Atom) {
        // A builtin written by another module's macro refers to the builtin. Identifiers written
        // by this module's own macros refer to its globals.
        let resolved_elsewhere = match self.module {
            Some(own) => a.syn.scopes.has_module_except(own),
            None => a.syn.scopes.has_module(),
        };

        if let Datum::Identifier(i) = &mut a.syn.ty {
            if resolved_elsewhere && is_prelude_builtin(i) {
                return;
            }

            // Nor does a macro name it wrote refer to this module's macro of that name
            if resolved_elsewhere && self.macros.contains(i) {
                return;
            }

            if self.globals.contains(i) || self.macros.contains(i) {
                self.mangle(i);
            }
        }
    }

    /// We don't want quoted values to be mangled since those should match
    /// the real name given
    #[inline]
    fn visit_quote(&mut self, _q: &mut Quote) {}

    // (Unfortunately) A macro template needs to keep `(quote x)` and `(quasiquote x)` as lists
    #[inline]
    fn visit_list(&mut self, l: &mut List) {
        if is_procedural_definition(l) {
            return self.visit_procedural_definition(l);
        }

        let quote_keyword = l
            .first()
            .and_then(|head| head.atom_syntax_object())
            .is_some_and(|head| steel_parser::ast::CoreForm::Quote.is(&head.ty));
        match l.first_ident() {
            _ if quote_keyword => {}
            Some(head) if *head == *QUOTE || *head == *RAW_QUOTE => {}
            Some(head) if *head == *QUASIQUOTE => {
                for expr in &mut l.args[1..] {
                    self.visit_quasiquoted(expr, 1);
                }
            }
            _ => {
                for expr in &mut l.args {
                    self.visit(expr);
                }
            }
        }
    }
}

#[cfg(test)]
mod name_mangling_tests {
    use steel_parser::visitors::Eraser;

    use super::*;

    use crate::parser::parser::Parser;

    #[test]
    fn basic_mangling() {
        let mut eraser = Eraser;

        let expr = r#"
           (define (foo x y z) (let ((a 10) (b 20)) (bar (+ x y z a b))))
           (define (bar applesauce) (+ applesauce 10))
        "#;

        let mut parsed = Parser::parse(expr).unwrap();

        mangle_vars_with_prefix("--test--".into(), &mut parsed);

        eraser.visit_many(&mut parsed);

        let mut expected = Parser::parse(
            r#"
            (define (--test--foo x y z) (let ((a 10) (b 20)) (--test--bar (+ x y z a b))))
            (define (--test--bar applesauce) (+ applesauce 10))
        "#,
        )
        .unwrap();

        eraser.visit_many(&mut expected);

        assert_eq!(parsed, expected);
    }

    #[test]
    fn shadowed_global_still_mangled() {
        let mut eraser = Eraser;

        let expr = r#"
        (define (foo x y z) (let ((foo 10) (b 20)) (foo (+ bar y z a b))))
        (define (bar applesauce) (+ applesauce 10))
     "#;

        let mut parsed = Parser::parse(expr).unwrap();

        mangle_vars_with_prefix("--test--".into(), &mut parsed);

        eraser.visit_many(&mut parsed);

        let mut expected = Parser::parse(
            r#"
            (define (--test--foo x y z) (let ((--test--foo 10) (b 20)) (--test--foo (+ --test--bar y z a b))))
            (define (--test--bar applesauce) (+ applesauce 10))
     "#,
        )
        .unwrap();

        eraser.visit_many(&mut expected);

        assert_eq!(parsed, expected);
    }

    #[test]
    fn still_collect_defines_in_begins() {
        let expr = r#"
        (begin 
            (begin 
                (begin 
                    (begin 
                        (define x 10)
                    ) 
                    (define y 20)
                )
            )
        )
        "#;

        let mut parsed = Parser::parse(expr).unwrap();

        mangle_vars_with_prefix("--test--".into(), &mut parsed);

        let expected = Parser::parse(
            r#"
        (begin 
            (begin 
                (begin 
                    (begin 
                        (define --test--x 10)
                    ) 
                    (define --test--y 20)
                )
            )
        )
        "#,
        )
        .unwrap();

        assert_eq!(parsed, expected);
    }
}
