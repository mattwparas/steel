use crate::compiler::modules::SharedCode;
use crate::compiler::session::{MACRO_INPUTS, RECORD_KERNEL_ENGINE};
use crate::parser::spec_requests::{self, SpecRequest};
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, RwLock},
};

use compact_str::CompactString;
use rustc_hash::{FxHashMap, FxHashSet};

#[cfg(feature = "sync")]
use once_cell::sync::Lazy;
use steel_parser::ast::{QUASIQUOTE, QUOTE, RAW_QUOTE};
use steel_parser::tokens::Datum;

use crate::{
    compiler::{
        modules::{MANGLER_PREFIX, MANGLER_SEPARATOR},
        passes::mangle::{is_unquote, NameMangler},
        passes::{VisitorMutRefUnit, VisitorMutUnitRef},
        program::{BEGIN_FOR_SYNTAX, DEFMACRO},
    },
    parser::{
        ast::{Atom, Define, LambdaFunction, Let, Quote, Set},
        expand_visitor::{is_define, is_lambda_head, is_let_head},
        parser::{SyntaxObject, SyntaxObjectId},
    },
    rvals::{Result, SteelString},
    steel_vm::builtin::BuiltInModule,
    steel_vm::register_fn::RegisterFn,
    values::lists::List,
};
use crate::{
    stdlib::KERNEL,
    steel_vm::engine::{Capabilities, Engine},
    SteelVal,
};

use steel_parser::expr_list;
use thin_vec::{thin_vec, ThinVec};

use super::{
    ast::{ExprKind, TryFromSteelValVisitorForExprKind},
    expand_visitor::GlobalMap,
    expander::SteelMacro,
    interner::InternedString,
    span_visitor::get_span,
    visitors::VisitorMutRef,
};

/// A fresh copy of the kernel image for `capabilities`: an engine with the builtin modules
/// and the code every engine starts with. Each set of capabilities has one, made the first
/// time an engine needs it.
pub(crate) fn fresh_kernel_image(capabilities: Capabilities) -> Engine {
    #[cfg(feature = "sync")]
    {
        steel_parser::process_state! {
            #[state(Remade)]
            static KERNEL_IMAGES: std::sync::Mutex<Vec<(Capabilities, Arc<Engine>)>> =
                std::sync::Mutex::new(Vec::new());
        }
        let found = KERNEL_IMAGES
            .lock()
            .unwrap()
            .iter()
            .find(|(made_for, _)| *made_for == capabilities)
            .map(|(_, image)| image.clone());
        let image = found.unwrap_or_else(|| {
            // Made outside the lock, which a nested image would wait on
            let image = Arc::new(Engine::new_bootstrap_kernel(capabilities));
            let mut images = KERNEL_IMAGES.lock().unwrap();
            match images.iter().find(|(made_for, _)| *made_for == capabilities) {
                Some((_, first)) => first.clone(),
                None => {
                    images.push((capabilities, image.clone()));
                    image
                }
            }
        });
        image.deep_clone()
    }

    #[cfg(not(feature = "sync"))]
    {
        steel_parser::process_state! {
            #[state(Remade)]
            thread_local! {
                static KERNEL_IMAGES: core::cell::RefCell<Vec<(Capabilities, alloc::rc::Rc<Engine>)>> =
                    const { core::cell::RefCell::new(Vec::new()) };
            }
        }
        let found = KERNEL_IMAGES.with(|images| {
            images
                .borrow()
                .iter()
                .find(|(made_for, _)| *made_for == capabilities)
                .map(|(_, image)| image.clone())
        });
        let image = found.unwrap_or_else(|| {
            let image = alloc::rc::Rc::new(Engine::new_bootstrap_kernel(capabilities));
            KERNEL_IMAGES.with(|images| images.borrow_mut().push((capabilities, image.clone())));
            image
        });
        image.deep_clone()
    }
}

type TransformerMap = FxHashMap<String, FxHashSet<InternedString>>;

// Internal set of transformers that we'll embed
#[derive(Clone, Debug)]
struct Transformers {
    set: Arc<RwLock<TransformerMap>>,
    // Every name registered as a transformer in any environment, so checking that a name
    // isn't one is cheap
    names: Arc<RwLock<FxHashSet<InternedString>>>,
    // Transformers made with `make-set!-transformer`. A `set!` of their name is passed to them.
    set_transformers: Arc<RwLock<FxHashSet<InternedString>>>,
    // The `begin-for-syntax` names, defined or imported, that each environment's transformer
    // code can use. The values live in the environment's phase 1 table.
    phase1: Arc<RwLock<FxHashMap<String, Vec<InternedString>>>>,
    // The code for each module's transformer environment, used to build fresh instances.
    // Shared between the copies each engine's kernel has, and copied when one changes.
    programs: Arc<RwLock<FxHashMap<String, SharedCode<Phase1Program>>>>,
}

// The code that builds a module's transformer environment. Each module that uses its macros
// gets its own instance built from this, as in Racket.
#[derive(Clone, Debug, Default, serde::Serialize, serde::Deserialize)]
struct Phase1Program {
    // Code of the modules it requires for syntax. Each instance runs it again under its own
    // names for those modules' prefixes.
    for_syntax: Vec<ExprKind>,
    for_syntax_prefixes: Vec<String>,
    imports: Vec<Phase1Import>,
    // `begin-for-syntax` and `defmacro` forms
    forms: Vec<ExprKind>,
    defmacros: Vec<InternedString>,
    // Names its transformer code can see, defined or imported
    names: Vec<InternedString>,
    // Each syntax-case macro, with its pattern matcher and body
    transformers: Vec<(InternedString, String, ExprKind)>,
    // Variables imported from other environments, keyed by the globals its code uses for them
    imported: FxHashMap<InternedString, InternedString>,
}

// The code can nest too deep to drop recursively without overflowing the stack
impl Drop for Phase1Program {
    fn drop(&mut self) {
        steel_parser::ast::drop_deep(core::mem::take(&mut self.for_syntax));
        steel_parser::ast::drop_deep(core::mem::take(&mut self.forms));
        steel_parser::ast::drop_deep(
            core::mem::take(&mut self.transformers)
                .into_iter()
                .map(|(_, _, body)| body),
        );
    }
}

// A binding that a module's transformer code imports
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub(crate) struct Phase1Import {
    // The name in the importing module
    pub(crate) local: InternedString,
    // The expression that reads its value in the kernel
    pub(crate) value: ExprKind,
    // For a `begin-for-syntax` binding, its environment and name
    pub(crate) source: Option<(String, InternedString)>,
}

impl Phase1Import {
    // A `begin-for-syntax` binding of another environment
    pub(crate) fn for_syntax_binding(
        local: InternedString,
        environment: &str,
        name: InternedString,
    ) -> Self {
        Self {
            source: Some((environment.to_owned(), name)),
            ..Self::lookup(local, "hash-ref", &phase1_table(environment), name)
        }
    }

    // A binding provided by a module instantiated in the kernel
    pub(crate) fn provided(
        local: InternedString,
        module_table: &str,
        name: InternedString,
    ) -> Self {
        Self::lookup(local, "%proto-hash-get%", module_table, name)
    }

    fn lookup(local: InternedString, getter: &str, table: &str, name: InternedString) -> Self {
        Self {
            local,
            source: None,
            value: expr_list![
                ExprKind::ident(getter),
                ExprKind::ident(table),
                ExprKind::Quote(Box::new(Quote::new(
                    ExprKind::atom(name),
                    SyntaxObject::default(Datum::Quote)
                ))),
            ],
        }
    }
}

// Expands the macros of modules required for syntax in transformer code. Code in templates
// and quoted data is left alone, since it's for the phase the macros expand into.
struct Phase1Expander<'a> {
    macros: &'a FxHashMap<InternedString, SteelMacro>,
    // Procedural macros from modules required for syntax, expanded by the kernel
    procedural: &'a FxHashMap<InternedString, (String, InternedString)>,
    kernel: Option<&'a mut Kernel>,
    // The environment's phase 1 variables, mapped to their kernel globals
    renames: &'a FxHashMap<InternedString, InternedString>,
    // Variables in scope, which hide macros with the same name. The first scope holds the
    // phase 1 variables.
    locals: Vec<FxHashSet<InternedString>>,
    // How many syntax-case clauses and with-syntax bodies this is inside
    patterns: usize,
    // For each of those, the index in `locals` of its scope and its pattern variables
    pattern_scopes: Vec<(usize, FxHashSet<InternedString>)>,
    // Inside a template already wrapped for that
    hiding: bool,
    // Current macro expansion depth
    depth: usize,
}

impl Phase1Expander<'_> {
    fn bind(&mut self, name: &ExprKind) {
        if let (Some(name), Some(scope)) = (name.atom_identifier(), self.locals.last_mut()) {
            scope.insert(*name);
        }
    }

    // A top level definition of a phase 1 variable defines its kernel global
    fn define(&mut self, name: &mut ExprKind) {
        self.bind(name);

        if self.locals.len() == 1 {
            self.rename(name);
        }
    }

    fn rename(&mut self, expr: &mut ExprKind) {
        if let ExprKind::Atom(a) = expr {
            let _ = self.visit_atom(a);
        }
    }

    // Visits a function body with its parameters bound. An optional parameter's default can
    // see the parameters before it.
    fn function(&mut self, params: &mut [ExprKind], body: &mut [ExprKind]) -> Result<()> {
        self.locals.push(FxHashSet::default());

        let result = self.function_scope(params, body);

        self.locals.pop();
        result
    }

    fn function_scope(&mut self, params: &mut [ExprKind], body: &mut [ExprKind]) -> Result<()> {
        for param in params.iter_mut() {
            match param {
                ExprKind::List(optional) => {
                    for default in optional.args.iter_mut().skip(1) {
                        self.visit(default)?;
                    }

                    if let Some(name) = optional.args.first() {
                        self.bind(name);
                    }
                }
                param => self.bind(param),
            }
        }

        self.bind_body_defines(body);

        body.iter_mut().try_for_each(|x| self.visit(x))
    }

    fn bind_body_defines(&mut self, body: &[ExprKind]) {
        let mut defined = Vec::new();

        for expr in body {
            phase1_definitions(expr, &mut defined);
        }

        if let Some(scope) = self.locals.last_mut() {
            scope.extend(defined);
        }
    }

    fn is_phase1_local(&self, name: &InternedString) -> bool {
        self.locals.iter().skip(1).any(|x| x.contains(name))
    }

    // Visits `body` with `names` bound, plus the names the body defines, which are in scope
    // in all of it
    fn scoped(&mut self, names: &[ExprKind], body: &mut [ExprKind]) -> Result<()> {
        self.locals.push(FxHashSet::default());

        for name in names {
            match name {
                ExprKind::List(l) => l.args.iter().for_each(|x| self.bind(x)),
                name => self.bind(name),
            }
        }

        self.bind_body_defines(body);

        let result = body.iter_mut().try_for_each(|x| self.visit(x));
        self.locals.pop();
        result
    }

    // `(let name? ([x e] ...) body ...)` and the forms like it
    fn visit_let_form(&mut self, l: &mut super::ast::List, recursive: bool) -> Result<()> {
        let named = matches!(l.args.get(1), Some(ExprKind::Atom(_)));
        let bindings_at = if named { 2 } else { 1 };

        let mut names: Vec<ExprKind> = l
            .args
            .get(1)
            .filter(|_| named)
            .cloned()
            .into_iter()
            .collect();

        if let Some(ExprKind::List(bindings)) = l.args.get(bindings_at) {
            names.extend(
                bindings
                    .args
                    .iter()
                    .filter_map(|x| x.list().and_then(|x| x.args.first()).cloned()),
            );
        }

        if recursive {
            self.locals.push(FxHashSet::default());
            names.iter().for_each(|x| self.bind(x));
        }

        if let Some(ExprKind::List(bindings)) = l.args.get_mut(bindings_at) {
            for binding in bindings.args.iter_mut() {
                if let ExprKind::List(binding) = binding {
                    for value in binding.args.iter_mut().skip(1) {
                        self.visit(value)?;
                    }
                }
            }
        }

        if recursive {
            self.locals.pop();
        }

        let body = l.args.get_mut(bindings_at + 1..).unwrap_or_default();
        self.scoped(&names, body)
    }

    fn enter_patterns(&mut self, variables: &[ExprKind]) {
        let names = variables
            .iter()
            .filter_map(ExprKind::atom_identifier)
            .copied()
            .collect();
        self.pattern_scopes.push((self.locals.len(), names));
    }

    // Pattern variables a template names that a variable bound inside their clause hides
    fn shadowed_patterns(&self, l: &super::ast::List) -> Vec<InternedString> {
        struct Names<'a>(&'a Phase1Expander<'a>, Vec<InternedString>);
        impl<'b> VisitorMutUnitRef<'b> for Names<'_> {
            fn visit_atom(&mut self, a: &'b Atom) {
                let Some(name) = a.syn.ty.identifier() else {
                    return;
                };
                let hidden = self
                    .0
                    .pattern_scopes
                    .iter()
                    .rev()
                    .find(|x| x.1.contains(name))
                    .is_some_and(|(scope, _)| {
                        self.0
                            .locals
                            .iter()
                            .skip(scope + 1)
                            .any(|x| x.contains(name))
                    });
                if hidden && !self.1.contains(name) {
                    self.1.push(*name);
                }
            }
        }
        let mut names = Names(self, Vec::new());
        for expr in l.args.iter().skip(1) {
            VisitorMutUnitRef::visit(&mut names, expr);
        }
        names.1
    }

    fn is_local(&self, name: &InternedString) -> bool {
        self.locals.iter().any(|x| x.contains(name))
    }

    // A quasi template is data, apart from its holes
    fn visit_template(&mut self, l: &mut super::ast::List) -> Result<()> {
        quasi_holes(l, &mut |x| self.visit(x))
    }
}

// The forms the phase 1 expander reads by their names, which a binding of the name hides
fn is_form_name(name: InternedString) -> bool {
    // Every spelling of a core form, `fn`, `λ` and `defn` included, and the macros read here
    steel_parser::ast::CoreForm::is_core_spelling(name)
        || matches!(
            name.resolve(),
            "begin"
                | "define-syntax"
                | "let*"
                | "letrec"
                | "letrec*"
                | "syntax-case"
                | "with-syntax"
                | "case"
                | "syntax-rules"
                | "quasiquote"
                | "quasisyntax"
                | "syntax"
                | "quote-syntax"
        )
}

// The form isn't inside any clause, so it runs with no pattern variables bound
fn without_patterns(l: &mut super::ast::List) {
    let form = core::mem::replace(l, super::ast::List::new(ThinVec::new()));
    *l = super::ast::List::new(thin_vec![
        ExprKind::ident("#%syntax-without-patterns"),
        ExprKind::List(form),
    ]);
}

// The name of the module table that a module's code defines, used to find the module again
fn module_table_defined_by(expr: &ExprKind) -> Option<String> {
    use crate::compiler::modules::MODULE_PREFIX;

    let forms: &[ExprKind] = match expr {
        ExprKind::Begin(b) => &b.exprs,
        expr => core::slice::from_ref(expr),
    };

    forms.iter().find_map(|form| {
        let name = match form {
            ExprKind::Define(d) => d.name.atom_identifier(),
            ExprKind::List(l) if l.args.len() == 3 && is_define(l) => l.args[1].atom_identifier(),
            _ => None,
        }?;

        name.resolve()
            .starts_with(MODULE_PREFIX)
            .then(|| name.resolve().to_owned())
    })
}

// Whether code builds syntax from a template, which reads the pattern variables
fn has_template(expr: &ExprKind) -> bool {
    match expr {
        ExprKind::List(l) => {
            matches!(
                form_name(l),
                Some("#%expand-syntax-case" | "#%quasisyntax" | "syntax" | "quasisyntax")
            ) || l.args.iter().any(has_template)
        }
        ExprKind::LambdaFunction(f) => has_template(&f.body),
        ExprKind::If(f) => {
            has_template(&f.test_expr) || has_template(&f.then_expr) || has_template(&f.else_expr)
        }
        ExprKind::Begin(b) => b.exprs.iter().any(has_template),
        ExprKind::Let(l) => {
            l.bindings.iter().any(|(_, x)| has_template(x)) || has_template(&l.body_expr)
        }
        ExprKind::Define(d) => has_template(&d.body),
        ExprKind::Set(s) => has_template(&s.expr),
        ExprKind::Return(r) => has_template(&r.expr),
        _ => false,
    }
}

// A function made in a clause reads that clause's pattern variables when it runs, wherever
// it's called from
fn keeps_pattern_variables(l: &mut super::ast::List) {
    let lambda = core::mem::replace(l, super::ast::List::new(ThinVec::new()));
    *l = super::ast::List::new(thin_vec![
        ExprKind::ident("#%syntax-closure"),
        ExprKind::List(lambda),
    ]);
}

const QUOTE_FORMS: &[&str] = &["quote", "#%quote", "syntax", "quote-syntax"];
const QUASI_FORMS: &[&str] = &["quasiquote", "quasisyntax"];

// A quasi form, and the forms that unquote its template
#[derive(Clone, Copy)]
pub(crate) enum Quasi {
    Quote,
    Syntax,
}

impl Quasi {
    // The kind of quasi form a list is
    pub(crate) fn of(l: &super::ast::List) -> Option<Quasi> {
        match form_name(l)? {
            "quasiquote" => Some(Quasi::Quote),
            "quasisyntax" | "#%quasisyntax" => Some(Quasi::Syntax),
            _ => None,
        }
    }

    fn unquotes(self, name: &str) -> bool {
        match self {
            Quasi::Quote => matches!(name, "unquote" | "unquote-splicing"),
            Quasi::Syntax => matches!(name, "unsyntax" | "unsyntax-splicing"),
        }
    }
}

// Calls `hole` on the code in a quasi form's template: what each unquote at the template's own
// depth holds. A nested quasi form of the same kind adds a level, and other quoting is data.
pub(crate) fn quasi_holes<E>(
    form: &mut super::ast::List,
    hole: &mut impl FnMut(&mut ExprKind) -> core::result::Result<(), E>,
) -> core::result::Result<(), E> {
    let Some(kind) = Quasi::of(form) else {
        return Ok(());
    };
    form.args
        .iter_mut()
        .skip(1)
        .try_for_each(|x| template_holes(x, kind, 1, hole))
}

// What a list in a quasi template at `depth` is
enum Step {
    // An unquote at the template's depth: its expression is code
    Hole,
    // Data, its parts at this depth, with an unquoted tail `(a . ,e)` (read as
    // `(a unquote e)`) when `tail`
    Data { depth: usize, tail: bool },
}

fn step(l: &super::ast::List, kind: Quasi, depth: usize) -> Step {
    let depth = match form_name(l) {
        Some(name) if kind.unquotes(name) && l.args.len() == 2 => {
            if depth == 1 {
                return Step::Hole;
            }
            depth - 1
        }
        _ if Quasi::of(l).is_some_and(|x| x as u8 == kind as u8) => depth + 1,
        _ => depth,
    };
    let len = l.args.len();
    let tail = depth == 1
        && !l.improper
        && len >= 3
        && l.args[len - 2]
            .atom_identifier()
            .is_some_and(|x| kind.unquotes(x.resolve()));
    Step::Data { depth, tail }
}

// Visits a quasi form with a renaming visitor: the template's identifiers are renamed like
// code, but quoted data in it only has its holes renamed
pub(crate) fn rename_quasi<V: VisitorMutRefUnit>(visitor: &mut V, form: &mut super::ast::List) {
    let Some(kind) = Quasi::of(form) else {
        return form.args.iter_mut().for_each(|x| visitor.visit(x));
    };
    visitor.visit(&mut form.args[0]);
    form.args
        .iter_mut()
        .skip(1)
        .for_each(|x| rename_template(visitor, x, kind, 1));
}

fn rename_template<V: VisitorMutRefUnit>(
    visitor: &mut V,
    expr: &mut ExprKind,
    kind: Quasi,
    depth: usize,
) {
    match expr {
        ExprKind::List(l) => match step(l, kind, depth) {
            Step::Hole => l.args.iter_mut().for_each(|x| visitor.visit(x)),
            Step::Data { depth, tail } => {
                let len = l.args.len();
                let end = if tail { len - 2 } else { len };
                for x in l.args[..end].iter_mut() {
                    rename_template(visitor, x, kind, depth);
                }
                if tail {
                    l.args[len - 2..].iter_mut().for_each(|x| visitor.visit(x));
                }
            }
        },
        ExprKind::Vector(v) => v
            .args
            .iter_mut()
            .for_each(|x| rename_template(visitor, x, kind, depth)),
        ExprKind::Quote(q) => {
            let _ = template_holes::<()>(&mut q.expr, kind, depth, &mut |x| {
                visitor.visit(x);
                Ok(())
            });
        }
        other => visitor.visit(other),
    }
}

// `depth` is how many quasi forms of `kind` the data is in, net of unquotes
pub(crate) fn template_holes<E>(
    expr: &mut ExprKind,
    kind: Quasi,
    depth: usize,
    hole: &mut impl FnMut(&mut ExprKind) -> core::result::Result<(), E>,
) -> core::result::Result<(), E> {
    match expr {
        ExprKind::List(l) => match step(l, kind, depth) {
            Step::Hole => hole(&mut l.args[1]),
            Step::Data { depth, tail } => {
                let len = l.args.len();
                let end = if tail { len - 2 } else { len };
                l.args[..end]
                    .iter_mut()
                    .try_for_each(|x| template_holes(x, kind, depth, hole))?;
                if tail {
                    hole(&mut l.args[len - 1])?;
                }
                Ok(())
            }
        },
        ExprKind::Vector(v) => v
            .args
            .iter_mut()
            .try_for_each(|x| template_holes(x, kind, depth, hole)),
        ExprKind::Quote(q) => template_holes(&mut q.expr, kind, depth, hole),
        _ => Ok(()),
    }
}

// The name of a list's head, including the core form keywords
pub(crate) fn form_name(l: &super::ast::List) -> Option<&str> {
    let head = l.first().and_then(ExprKind::atom_syntax_object)?;

    match &head.ty {
        Datum::Identifier(name) => Some(name.resolve()),
        Datum::Begin => Some("begin"),
        Datum::Quote => Some("quote"),
        _ => None,
    }
}

impl Phase1Expander<'_> {
    // Visits a macro's output, with a depth limit since expansion may never finish
    fn visit_expansion(
        &mut self,
        expanded: &mut ExprKind,
        span: steel_parser::span::Span,
    ) -> Result<()> {
        if self.depth >= crate::parser::expand_visitor::MAX_EXPANSION_DEPTH {
            stop!(BadSyntax => "macro expansion doesn't finish"; span);
        }

        self.depth += 1;
        let result = self.visit(expanded);
        self.depth -= 1;
        result
    }
}

impl VisitorMutRef for Phase1Expander<'_> {
    type Output = Result<()>;

    fn visit(&mut self, expr: &mut ExprKind) -> Result<()> {
        crate::compiler::passes::with_stack(|| {
            if let ExprKind::List(l) = expr {
                // The reader writes the core forms' names as keywords. One a phase 1 binding
                // of its name hides is that binding's, as an identifier: a variable, a local,
                // or a macro from a module required for syntax, which all shadow the language.
                if let Some(head) = l
                    .args
                    .first_mut()
                    .and_then(ExprKind::atom_syntax_object_mut)
                {
                    if let Some(name) = head.ty.core_name().filter(|_| !head.unresolved) {
                        let name = InternedString::from(name);
                        // The language's own macro for the form is the form
                        if self.is_local(&name)
                            || self.renames.contains_key(&name)
                            || self.macros.get(&name).is_some_and(|m| !m.is_core())
                            || self.procedural.contains_key(&name)
                        {
                            head.ty = Datum::Identifier(name);
                        }
                    }
                }

                let head = l.first().and_then(ExprKind::atom_syntax_object);

                let template = head.is_some_and(|x| x.unresolved);

                if let Some((name, span)) =
                    head.and_then(|x| x.ty.identifier().map(|name| (*name, x.span)))
                {
                    // A local or phase 1 variable of the same name hides the macro, as the
                    // module's bindings shadow its language, unless a template wrote it
                    let hidden =
                        !template && (self.is_local(&name) || self.renames.contains_key(&name));

                    if let Some((environment, real)) =
                        self.procedural.get(&name).filter(|_| !hidden).cloned()
                    {
                        if let Some(kernel) = self.kernel.as_deref_mut() {
                            let list = core::mem::replace(l, super::ast::List::new(ThinVec::new()));
                            let mut expanded = kernel.expand_in_environment(
                                &real,
                                ExprKind::List(list),
                                &environment,
                            )?;
                            self.visit_expansion(&mut expanded, span)?;
                            *expr = expanded;
                            return Ok(());
                        }
                    }

                    // Their output refers to their module's macros by the module's prefix
                    if let Some(kernel) = self.kernel.as_deref_mut() {
                        if let Some(mut expanded) = kernel.expand_prefixed_macro(
                            &name,
                            l,
                            None,
                            crate::parser::expand_visitor::UseKind::Form,
                        )? {
                            self.visit_expansion(&mut expanded, span)?;
                            *expr = expanded;
                            return Ok(());
                        }
                    }

                    if let Some(m) = self.macros.get(&name).filter(|_| !hidden) {
                        let list = core::mem::replace(l, super::ast::List::new(ThinVec::new()));
                        let (mut expanded, introduction) = m.expand_marked(
                            list,
                            span,
                            &Default::default(),
                            GlobalMap::Set(&Default::default()),
                        )?;
                        rename_template_binders(&mut expanded, introduction);
                        self.visit_expansion(&mut expanded, span)?;
                        *expr = expanded;
                        return Ok(());
                    }

                    // A phase 1 variable or local of the name of a form is called, not the form
                    if hidden && is_form_name(name) {
                        return l.args.iter_mut().try_for_each(|x| self.visit(x));
                    }
                }

                return self.visit_list(l);
            }

            match expr {
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    self.visit_lambda_function(l)?;

                    if self.patterns > 0 && has_template(&l.body) {
                        let lambda = core::mem::replace(expr, ExprKind::empty());
                        *expr = ExprKind::List(super::ast::List::new(thin_vec![
                            ExprKind::ident("#%syntax-closure"),
                            lambda,
                        ]));
                    }

                    Ok(())
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Vector(v) => self.visit_vector(v),
                _ => Ok(()),
            }
        })
    }

    fn visit_if(&mut self, f: &mut super::ast::If) -> Result<()> {
        self.visit(&mut f.test_expr)?;
        self.visit(&mut f.then_expr)?;
        self.visit(&mut f.else_expr)
    }

    fn visit_define(&mut self, define: &mut Define) -> Result<()> {
        self.define(&mut define.name);
        self.visit(&mut define.body)
    }

    fn visit_lambda_function(&mut self, lambda: &mut LambdaFunction) -> Result<()> {
        let args = lambda.args.to_vec();
        self.scoped(&args, core::slice::from_mut(&mut lambda.body))
    }

    fn visit_begin(&mut self, begin: &mut super::ast::Begin) -> Result<()> {
        for expr in begin.exprs.iter_mut() {
            self.visit(expr)?;
        }

        Ok(())
    }

    fn visit_return(&mut self, r: &mut super::ast::Return) -> Result<()> {
        self.visit(&mut r.expr)
    }

    // Quoted data, holes in a template are found from the template
    fn visit_quote(&mut self, _quote: &mut Quote) -> Result<()> {
        Ok(())
    }

    fn visit_macro(&mut self, _m: &mut super::ast::Macro) -> Result<()> {
        Ok(())
    }

    fn visit_atom(&mut self, a: &mut Atom) -> Result<()> {
        if let Datum::Identifier(name) = &mut a.syn.ty {
            if !self.is_phase1_local(name) {
                if let Some(global) = self.renames.get(name) {
                    *name = *global;
                }
            }
        }

        Ok(())
    }

    fn visit_list(&mut self, l: &mut super::ast::List) -> Result<()> {
        match form_name(l) {
            // Pattern variables are only in scope in the clauses that bind them, not in the
            // functions those clauses call
            // In a clause, variables the code binds hide pattern variables of their names
            Some("#%expand-syntax-case" | "#%quasisyntax" | "syntax" | "quasisyntax")
                if self.patterns > 0 && !self.hiding && !self.shadowed_patterns(l).is_empty() =>
            {
                let hidden = self.shadowed_patterns(l);
                let mut template =
                    ExprKind::List(core::mem::replace(l, super::ast::List::new(ThinVec::new())));
                self.hiding = true;
                let result = self.visit(&mut template);
                self.hiding = false;
                let ExprKind::List(wrapped) = without_pattern_variables(template, &hidden) else {
                    unreachable!()
                };
                *l = wrapped;
                result
            }
            Some("#%expand-syntax-case" | "#%quasisyntax" | "syntax" | "quasisyntax")
                if self.patterns == 0 =>
            {
                let mut template =
                    ExprKind::List(core::mem::replace(l, super::ast::List::new(ThinVec::new())));

                self.patterns += 1;
                let result = self.visit(&mut template);
                self.patterns -= 1;

                *l = super::ast::List::new(thin_vec![
                    ExprKind::ident("#%syntax-without-patterns"),
                    template,
                ]);

                result
            }
            // A with-syntax or syntax-case that an earlier pass took apart still needs its
            // phase 1 variables renamed to their globals
            Some("#%syntax-without-patterns") if !self.renames.is_empty() => {
                let Some(ExprKind::List(form)) = l.args.get_mut(1) else {
                    return Ok(());
                };
                if !matches!(form_name(form), Some("with-syntax" | "#%syntax-case")) {
                    return Ok(());
                }
                let mut form = ExprKind::List(core::mem::replace(
                    form,
                    super::ast::List::new(ThinVec::new()),
                ));
                let outside = self.patterns == 0;
                self.visit(&mut form)?;
                match form {
                    ExprKind::List(form) if outside => *l = form,
                    form => l.args[1] = form,
                }
                Ok(())
            }
            Some("#%syntax-without-patterns") => Ok(()),
            Some(head) if QUOTE_FORMS.contains(&head) => Ok(()),
            Some(head) if QUASI_FORMS.contains(&head) => self.visit_template(l),
            // Clause patterns aren't code. The expander leaves `syntax-case` alone, so in an
            // expression it's renamed to the kernel's own macro. The define-syntax takes apart
            // the one its transformer ends with, whatever it's named.
            Some("syntax-case" | "#%syntax-case") => {
                let outside = self.patterns == 0;

                if let Some(head) = l.args.first_mut() {
                    *head = ExprKind::ident("#%syntax-case");
                }

                if let Some(expr) = l.args.get_mut(1) {
                    self.visit(expr)?;
                }

                for clause in l.args.iter_mut().skip(3) {
                    if let ExprKind::List(clause) = clause {
                        let mut variables = Vec::new();

                        if let Some(pattern) = clause.args.first() {
                            pattern_variables(pattern, &mut variables);
                        }

                        let body = clause.args.get_mut(1..).unwrap_or_default();
                        self.patterns += 1;
                        self.enter_patterns(&variables);
                        let result = self.scoped(&variables, body);
                        self.pattern_scopes.pop();
                        self.patterns -= 1;
                        result?;
                    }
                }

                // Outside any other clause, its clauses see only the pattern variables it
                // binds, even when code in another clause calls them
                if outside {
                    without_patterns(l);
                }

                Ok(())
            }
            // Templates are expanded where the macro is used
            Some("syntax-rules") => Ok(()),
            // The datums of each clause aren't code
            Some("case") => {
                if let Some(key) = l.args.get_mut(1) {
                    self.visit(key)?;
                }

                for clause in l.args.iter_mut().skip(2) {
                    match clause {
                        ExprKind::List(clause) => clause
                            .args
                            .iter_mut()
                            .skip(1)
                            .try_for_each(|x| self.visit(x))?,
                        clause => self.visit(clause)?,
                    }
                }

                Ok(())
            }
            // The patterns bind pattern variables in the body
            Some("with-syntax") => {
                let outside = self.patterns == 0;
                let mut variables = Vec::new();

                if let Some(ExprKind::List(bindings)) = l.args.get_mut(1) {
                    for binding in bindings.args.iter_mut() {
                        if let ExprKind::List(binding) = binding {
                            if let Some(pattern) = binding.args.first() {
                                pattern_variables(pattern, &mut variables);
                            }

                            for value in binding.args.iter_mut().skip(1) {
                                self.visit(value)?;
                            }
                        }
                    }
                }

                let body = l.args.get_mut(2..).unwrap_or_default();
                self.patterns += 1;
                self.enter_patterns(&variables);
                let result = self.scoped(&variables, body);
                self.pattern_scopes.pop();
                self.patterns -= 1;

                if outside {
                    without_patterns(l);
                }

                result
            }
            _ if l.first().is_some_and(is_let_head) => self.visit_let_form(l, false),
            Some("let*" | "%plain-let") => self.visit_let_form(l, false),
            Some("letrec" | "letrec*") => self.visit_let_form(l, true),
            _ if l.first().is_some_and(is_lambda_head) => {
                let split = 2.min(l.args.len());
                let (head, body) = l.args.split_at_mut(split);

                let result = match head.get_mut(1) {
                    Some(ExprKind::List(params)) => self.function(&mut params.args, body),
                    Some(rest) => self.function(core::slice::from_mut(rest), body),
                    None => Ok(()),
                };

                if self.patterns > 0 && l.args.iter().skip(2).any(has_template) {
                    keeps_pattern_variables(l);
                }

                result
            }
            _ if is_define(l) => match l.args.get(1).cloned() {
                // The function's name is bound in the enclosing scope, its parameters in its body
                Some(ExprKind::List(_)) => {
                    let split = 2.min(l.args.len());
                    let (head, body) = l.args.split_at_mut(split);

                    let Some(ExprKind::List(f)) = head.get_mut(1) else {
                        return Ok(());
                    };

                    if let Some(name) = f.args.first_mut() {
                        self.define(name);
                    }

                    self.function(f.args.get_mut(1..).unwrap_or_default(), body)
                }
                Some(_) => {
                    if let Some(name) = l.args.get_mut(1) {
                        self.define(name);
                    }

                    l.args
                        .get_mut(2..)
                        .unwrap_or_default()
                        .iter_mut()
                        .try_for_each(|x| self.visit(x))
                }
                None => Ok(()),
            },
            // Racket's `datum->syntax`, called at run time, not the template's identifier joining
            Some("datum->syntax")
                if l.args.len() == 3 && !self.is_local(&"datum->syntax".into()) =>
            {
                if let Some(ExprKind::Atom(head)) = l.args.first_mut() {
                    head.syn.ty = Datum::Identifier("#%datum->syntax".into());
                }

                for expr in l.args.iter_mut().skip(1) {
                    self.visit(expr)?;
                }

                Ok(())
            }
            _ => {
                for expr in l.args.iter_mut() {
                    self.visit(expr)?;
                }

                Ok(())
            }
        }
    }

    fn visit_syntax_rules(&mut self, _l: &mut super::ast::SyntaxRules) -> Result<()> {
        Ok(())
    }

    fn visit_set(&mut self, s: &mut Set) -> Result<()> {
        self.rename(&mut s.variable);
        self.visit(&mut s.expr)
    }

    fn visit_require(&mut self, _s: &mut super::ast::Require) -> Result<()> {
        Ok(())
    }

    fn visit_let(&mut self, l: &mut Let) -> Result<()> {
        for (_, expr) in l.bindings.iter_mut() {
            self.visit(expr)?;
        }

        let names: Vec<ExprKind> = l.bindings.iter().map(|(name, _)| name.clone()).collect();
        self.scoped(&names, core::slice::from_mut(&mut l.body_expr))
    }

    fn visit_vector(&mut self, v: &mut super::ast::Vector) -> Result<()> {
        for expr in v.args.iter_mut() {
            self.visit(expr)?;
        }

        Ok(())
    }
}

// The global holding an environment's transformers. Named apart from the program's globals, as a
// module can be called `hash`.
fn transformers_global(environment: &str) -> String {
    format!("#%transformers:{environment}")
}

// Where an environment's phase 1 bindings are kept in the kernel
fn phase1_table(environment: &str) -> String {
    format!("#%phase1:{environment}")
}

fn instance_value(name: &str) -> String {
    format!("#%phase1-instance:{name}")
}

fn quoted(name: InternedString) -> ExprKind {
    ExprKind::Quote(Box::new(Quote::new(
        ExprKind::atom(name),
        SyntaxObject::default(Datum::Quote),
    )))
}

// Top level code for a fresh transformer environment of a module. It defines `value` as the
// environment's macros and the bindings its transformer code sees. Phase 1 variables are
// named for the environment here and renamed for the instance afterwards.
fn instance_code(
    environment: &str,
    instance: &str,
    value: &str,
    program: &Phase1Program,
) -> ThinVec<ExprKind> {
    let mut code = ThinVec::new();

    for import in program.imports.iter().filter(|x| x.source.is_none()) {
        code.push(expr_list![
            ExprKind::ident("#%define"),
            ExprKind::atom(phase1_variable(environment, import.local)),
            import.value.clone(),
        ]);
    }

    let is_defmacro = |x: &ExprKind| x.list().and_then(|l| l.first_ident()) == Some(&*DEFMACRO);

    code.extend(program.forms.iter().filter(|x| !is_defmacro(x)).cloned());

    let mut macros = thin_vec![ExprKind::ident("hash")];

    for name in &program.defmacros {
        macros.push(quoted(*name));
        macros.push(ExprKind::atom(*name));
    }

    for (index, (name, matcher, transformer)) in program.transformers.iter().enumerate() {
        let body_name = format!("#%transformer:{instance}:{index}");

        code.push(expr_list![
            ExprKind::ident("#%define"),
            ExprKind::ident(&body_name),
            transformer.clone(),
        ]);

        macros.push(quoted(*name));
        macros.push(expr_list![
            ExprKind::ident("#%syntax-case-transformer"),
            ExprKind::string_lit(matcher.clone()),
            ExprKind::ident(&body_name),
        ]);
    }

    let mut names = thin_vec![ExprKind::ident("hash")];

    for name in &program.names {
        let global = program
            .imported
            .get(name)
            .copied()
            .unwrap_or_else(|| phase1_variable(environment, *name));

        names.push(quoted(*name));
        names.push(ExprKind::atom(global));
    }

    // The defmacros are locals because they keep the names the module uses for them
    // The core form, whatever `let` means where the code runs
    let mut body = thin_vec![
        ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Let))),
        ExprKind::List(super::ast::List::new(ThinVec::new()))
    ];

    body.extend(program.forms.iter().filter(|x| is_defmacro(x)).cloned());

    body.push(expr_list![
        ExprKind::ident("hash"),
        quoted("macros".into()),
        ExprKind::List(super::ast::List::new(macros)),
        quoted("phase1".into()),
        ExprKind::List(super::ast::List::new(names)),
    ]);

    code.push(expr_list![
        ExprKind::ident("#%define"),
        ExprKind::ident(value),
        ExprKind::List(super::ast::List::new(body)),
    ]);

    remove_unused_imports(&mut code);

    code
}

// A module's code defines every name it imports, and the compiler drops the unused ones at
// the top level. An instance would look all of them up, so the unused ones are removed here.
fn remove_unused_imports(body: &mut ThinVec<ExprKind>) {
    fn is_import(expr: &ExprKind) -> Option<InternedString> {
        let ExprKind::Define(d) = expr else {
            return None;
        };

        let getter = d.body.list().and_then(|x| x.first_ident())?;

        matches!(getter.resolve(), "%module-get%" | "%proto-hash-get%")
            .then(|| d.name.atom_identifier().copied())
            .flatten()
    }

    struct Used(FxHashSet<InternedString>);

    impl VisitorMutRefUnit for Used {
        fn visit_atom(&mut self, a: &mut Atom) {
            if let Some(name) = a.syn.ty.identifier() {
                self.0.insert(*name);
            }
        }

        fn visit_define(&mut self, define: &mut Define) {
            self.visit(&mut define.body);
        }
    }

    fn prune(exprs: &mut Vec<ExprKind>, used: &FxHashSet<InternedString>) {
        exprs.retain(|x| is_import(x).is_none_or(|name| used.contains(&name)));

        for expr in exprs.iter_mut() {
            if let ExprKind::Begin(b) = expr {
                prune(&mut b.exprs, used);
            }
        }
    }

    let mut used = Used(FxHashSet::default());

    for expr in body.iter_mut() {
        used.visit(expr);
    }

    let mut exprs: Vec<ExprKind> = core::mem::take(body).into_iter().collect();
    prune(&mut exprs, &used.0);
    *body = exprs.into_iter().collect();
}

// Renames identifiers that match a name exactly
struct RenameExactly<'a> {
    names: &'a FxHashMap<InternedString, InternedString>,
}

impl VisitorMutRefUnit for RenameExactly<'_> {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Datum::Identifier(name) = &mut a.syn.ty {
            if let Some(new) = self.names.get(name) {
                *name = *new;
            }
        }
    }

    fn visit_list(&mut self, l: &mut super::ast::List) {
        rename_quasi(self, l);
    }

    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

// Renames identifiers in a module instance's code to the instance's names
pub(crate) struct RenameInstance<'a> {
    pub(crate) prefixes: &'a [(String, String)],
}

impl VisitorMutRefUnit for RenameInstance<'_> {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Datum::Identifier(name) = &mut a.syn.ty {
            let resolved = name.resolve();

            if let Some((from, to)) = self
                .prefixes
                .iter()
                .find(|(from, _)| resolved.contains(from.as_str()))
            {
                *name = resolved.replacen(from.as_str(), to, 1).into();
            }
        }
    }

    fn visit_list(&mut self, l: &mut super::ast::List) {
        rename_quasi(self, l);
    }

    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

pub(crate) fn pattern_variables(pattern: &ExprKind, variables: &mut Vec<ExprKind>) {
    match pattern {
        ExprKind::Atom(_) => variables.push(pattern.clone()),
        ExprKind::List(l) => l.args.iter().for_each(|x| pattern_variables(x, variables)),
        ExprKind::Vector(v) => v.args.iter().for_each(|x| pattern_variables(x, variables)),
        _ => {}
    }
}

// Transformer code becomes data for the kernel, which drops the scopes, so the binders an
// expansion's template wrote, and its references to them, get names of their own
pub(crate) fn rename_template_binders(
    expr: &mut ExprKind,
    introduction: steel_parser::scopes::Scope,
) {
    rename_binders(core::slice::from_mut(expr), false, &|syn| {
        syn.scopes
            .contains(introduction)
            .then(|| introduction.time().to_string())
    });
}

// The same once transformer code is expanded, for the binders any template wrote, by all the
// introduction scopes they have. A binder another macro made from a template's name, and the
// template's references to it, have the same ones wherever they ended up.
// Top-level definitions are the module's at phase 1, which other forms refer to, so
// `top_level` keeps their names.
pub(crate) fn rename_introduced_binders(exprs: &mut [ExprKind], top_level: bool) {
    rename_binders(exprs, top_level, &|syn| {
        let introductions: Vec<String> = syn
            .scopes
            .scopes()
            .iter()
            .filter(|x| x.is_introduction())
            .map(|x| x.time().to_string())
            .collect();
        (!introductions.is_empty()).then(|| introductions.join("."))
    });
}

// Renames the code's own local binders spelled like core forms, and their references. Phase 1
// code is compiled from data in places, where a lowered `lambda` and a local named `lambda`
// are both `(lambda ...)`, and a template's `lambda` is the form wherever it lands.
pub(crate) fn rename_core_spelled_binders(exprs: &mut [ExprKind], top_level: bool) {
    rename_binders(exprs, top_level, &|syn| {
        let name = binder_name(syn)?;
        let introduced = syn.scopes.scopes().iter().any(|x| x.is_introduction());
        (steel_parser::ast::CoreForm::is_core_spelling(name) && !introduced)
            .then(|| "local".to_owned())
    });
}

// The name an atom binds or refers to: an identifier's, or a core form's for a head the reader
// made a keyword, which a binder of the name hides
fn binder_name(syn: &SyntaxObject) -> Option<InternedString> {
    match &syn.ty {
        Datum::Identifier(name) => Some(*name),
        other => other.core_name().map(InternedString::from),
    }
}

// Renames the binders `key` gives a key, and the references in their scope with the same name
// and key
type BinderKey<'a> = &'a dyn Fn(&SyntaxObject) -> Option<String>;

fn rename_binders(exprs: &mut [ExprKind], top_level: bool, key: BinderKey<'_>) {
    type Bound = FxHashSet<(InternedString, String)>;

    struct Scoped<'k> {
        scopes: Vec<Bound>,
        key: BinderKey<'k>,
    }

    impl Scoped<'_> {
        // What a binder or reference is, by name and key
        fn binding(&self, expr: &ExprKind) -> Option<(InternedString, String)> {
            self.binding_of(expr.atom_syntax_object()?)
        }

        fn binding_of(&self, syn: &SyntaxObject) -> Option<(InternedString, String)> {
            Some((binder_name(syn)?, (self.key)(syn)?))
        }

        fn bind(&self, expr: &ExprKind, out: &mut Bound) {
            out.extend(self.binding(expr));
        }

        // Adds the names `f` finds to the innermost scope
        fn declare(&mut self, f: impl FnOnce(&Self, &mut Bound)) {
            let mut names = Bound::default();
            f(self, &mut names);
            self.scopes.last_mut().unwrap().extend(names);
        }

        // A parameter, or one with a default, `[name default]`. The default sees the names in
        // scope so far, and the name is in scope after it.
        fn param(&mut self, param: &mut ExprKind) {
            let name = match param {
                ExprKind::List(default) => {
                    default.args.iter_mut().skip(1).for_each(|x| self.visit(x));
                    default.args.first_mut()
                }
                param => Some(param),
            };
            if let Some(name) = name {
                self.declare(|this, out| this.bind(name, out));
                self.rename_expr(name);
            }
        }

        // The names a body's defines bind, which are in scope in all of the body
        fn body_defines(&self, body: &[ExprKind], out: &mut Bound) {
            for form in body {
                match form {
                    ExprKind::Define(d) => self.bind(&d.name, out),
                    ExprKind::Begin(b) => self.body_defines(&b.exprs, out),
                    // A call of a local named `define` defines nothing
                    ExprKind::List(l) if self.head_is_local(l) => {}
                    ExprKind::List(l) => match form_head(l) {
                        Some("define" | "defn" | "#%define" | "define-syntax") => {
                            // A curried define's name is innermost
                            let mut target = l.args.get(1);
                            while let Some(ExprKind::List(header)) = target {
                                target = header.args.first();
                            }
                            if let Some(name) = target {
                                self.bind(name, out);
                            }
                        }
                        Some("begin") => self.body_defines(&l.args[1..], out),
                        _ => {}
                    },
                    _ => {}
                }
            }
        }

        fn within(&mut self, names: Bound, f: impl FnOnce(&mut Self)) {
            self.scopes.push(names);
            f(self);
            self.scopes.pop();
        }

        fn rename(&self, a: &mut Atom) {
            let Some(binding) = self
                .binding_of(&a.syn)
                .filter(|x| self.scopes.iter().any(|scope| scope.contains(x)))
            else {
                return;
            };
            a.syn.ty = Datum::Identifier(format!("##{}#{}", binding.0.resolve(), binding.1).into());
        }

        fn rename_expr(&self, expr: &mut ExprKind) {
            if let ExprKind::Atom(a) = expr {
                self.rename(a);
            }
        }

        // A function's parameters and body, in a scope of its own. A parameter's default sees
        // the parameters before it, and the body all of them and its own defines.
        fn function(&mut self, params: &mut [ExprKind], body: &mut [ExprKind]) {
            self.scopes.push(Bound::default());
            params.iter_mut().for_each(|param| self.param(param));
            self.declare(|this, out| this.body_defines(body, out));
            body.iter_mut().for_each(|x| self.visit(x));
            self.scopes.pop();
        }

        // A lambda's or case-lambda clause's parameters, a list or one rest parameter, and body
        fn function_of(&mut self, params: Option<&mut ExprKind>, body: &mut [ExprKind]) {
            match params {
                Some(ExprKind::List(params)) => self.function(&mut params.args, body),
                Some(rest) => self.function(core::slice::from_mut(rest), body),
                None => {}
            }
        }

        // A define's `(name param ...)` header and body. A curried define, `((name a) b)`, is
        // a function of `a` returning one of `b`, each level's parameters in scope inside it.
        fn define_header(&mut self, header: &mut super::ast::List, body: &mut [ExprKind]) {
            let opened = self.open_curried(header);
            let params = header.args.get_mut(1..).unwrap_or_default();
            self.function(params, body);
            for _ in 0..opened {
                self.scopes.pop();
            }
        }

        // Renames a header's name, and opens a scope for the parameters of each level around
        // its last, returning how many
        fn open_curried(&mut self, header: &mut super::ast::List) -> usize {
            match header.args.first_mut() {
                Some(ExprKind::List(inner)) => {
                    let opened = self.open_curried(inner);
                    self.scopes.push(Bound::default());
                    inner
                        .args
                        .iter_mut()
                        .skip(1)
                        .for_each(|param| self.param(param));
                    opened + 1
                }
                Some(name) => {
                    self.rename_expr(name);
                    0
                }
                None => 0,
            }
        }

        // Whether a list's head is a local, which makes the list a call whatever it's spelled
        fn head_is_local(&self, l: &super::ast::List) -> bool {
            l.first()
                .and_then(|x| self.binding(x))
                .is_some_and(|x| self.scopes.iter().any(|scope| scope.contains(&x)))
        }
    }

    // The form a list is before it's parsed, by its head
    fn form_head(l: &super::ast::List) -> Option<&str> {
        match l
            .first()
            .and_then(ExprKind::atom_syntax_object)
            .map(|x| &x.ty)
        {
            Some(Datum::Let) => Some("let"),
            Some(Datum::Lambda) => Some("lambda"),
            Some(Datum::Define) => Some("define"),
            // A module's template writes the stdlib's forms under its prefix, and the module's
            // own definitions of those names under it too
            _ => form_name(l)
                .filter(|x| !crate::compiler::modules::names_own_definition(x))
                .map(crate::parser::expand_visitor::unmangled),
        }
    }

    impl VisitorMutRefUnit for Scoped<'_> {
        fn visit_atom(&mut self, a: &mut Atom) {
            self.rename(a);
        }

        fn visit_lambda_function(&mut self, l: &mut LambdaFunction) {
            let mut params = core::mem::take(&mut l.args);
            self.function(&mut params, core::slice::from_mut(&mut l.body));
            l.args = params;
        }

        fn visit_let(&mut self, l: &mut Let) {
            for (_, value) in l.bindings.iter_mut() {
                self.visit(value);
            }
            let mut names = Bound::default();
            for (name, _) in l.bindings.iter() {
                self.bind(name, &mut names);
            }
            self.body_defines(core::slice::from_ref(&l.body_expr), &mut names);
            self.within(names, |this| {
                for (name, _) in l.bindings.iter_mut() {
                    this.rename_expr(name);
                }
                this.visit(&mut l.body_expr);
            });
        }

        fn visit_define(&mut self, d: &mut Define) {
            self.rename_expr(&mut d.name);
            self.visit(&mut d.body);
        }

        fn visit_quote(&mut self, _: &mut Quote) {}

        fn visit_list(&mut self, l: &mut super::ast::List) {
            match form_head(l) {
                // A local's call, whatever its head is spelled
                _ if self.head_is_local(l) => l.args.iter_mut().for_each(|x| self.visit(x)),
                // Syntax templates are data the transformer returns
                Some("quote" | "syntax" | "quote-syntax") => {}
                // Quasi templates are data apart from their holes, which are code
                Some("quasiquote" | "quasisyntax" | "#%quasisyntax") => {
                    let _ = quasi_holes::<()>(l, &mut |x| {
                        self.visit(x);
                        Ok(())
                    });
                }
                Some(head @ ("let" | "let*" | "letrec" | "letrec*")) => {
                    let recursive = matches!(head, "letrec" | "letrec*");
                    let sequential = head == "let*";
                    // A named let binds its name in its body
                    let named = matches!(l.args.get(1), Some(ExprKind::Atom(_)));
                    let at = if named { 2 } else { 1 };
                    let split = (at + 1).min(l.args.len());
                    let (front, body) = l.args.split_at_mut(split);
                    if let Some(head) = front.first_mut() {
                        self.visit(head);
                    }
                    let mut names = Bound::default();
                    if named {
                        self.bind(&front[1], &mut names);
                    }
                    let binders = |this: &Self, front: &[ExprKind], out: &mut Bound| {
                        if let Some(ExprKind::List(bindings)) = front.get(at) {
                            for binding in bindings.args.iter() {
                                if let Some(name) = binding.list().and_then(|x| x.args.first()) {
                                    this.bind(name, out);
                                }
                            }
                        }
                    };
                    // A let's values are outside it, a letrec's see all its names, and a let*'s
                    // each see the names before them
                    if !recursive && !sequential {
                        if let Some(ExprKind::List(bindings)) = front.get_mut(at) {
                            for binding in bindings.args.iter_mut() {
                                if let ExprKind::List(binding) = binding {
                                    binding.args.iter_mut().skip(1).for_each(|x| self.visit(x));
                                }
                            }
                        }
                    }
                    if !sequential {
                        binders(self, front, &mut names);
                    }
                    // The body's defines are in its scope, not the values'
                    let mut body_names = Bound::default();
                    self.body_defines(body, &mut body_names);
                    self.within(names, |this| {
                        if named {
                            this.rename_expr(&mut front[1]);
                        }
                        if let Some(ExprKind::List(bindings)) = front.get_mut(at) {
                            for binding in bindings.args.iter_mut() {
                                if let ExprKind::List(binding) = binding {
                                    if recursive || sequential {
                                        binding.args.iter_mut().skip(1).for_each(|x| this.visit(x));
                                    }
                                    if let Some(name) = binding.args.first_mut() {
                                        if sequential {
                                            this.declare(|this, out| this.bind(name, out));
                                        }
                                        this.rename_expr(name);
                                    }
                                }
                            }
                        }
                        this.scopes.last_mut().unwrap().extend(body_names);
                        body.iter_mut().for_each(|x| this.visit(x));
                    });
                }
                // Each clause is a function
                Some("case-lambda") => {
                    for clause in l.args.iter_mut().skip(1) {
                        let ExprKind::List(clause) = clause else {
                            self.visit(clause);
                            continue;
                        };
                        let split = 1.min(clause.args.len());
                        let (front, body) = clause.args.split_at_mut(split);
                        self.function_of(front.first_mut(), body);
                    }
                }
                Some("lambda" | "λ" | "fn") => {
                    let split = 2.min(l.args.len());
                    let (front, body) = l.args.split_at_mut(split);
                    if let Some(head) = front.first_mut() {
                        self.visit(head);
                    }
                    self.function_of(front.get_mut(1), body);
                }
                // A procedural macro's transformer is a function of its header's parameters too
                Some("define" | "defn" | "#%define" | "define-syntax") => {
                    let split = 2.min(l.args.len());
                    let (front, body) = l.args.split_at_mut(split);
                    if let Some(head) = front.first_mut() {
                        self.visit(head);
                    }
                    match front.get_mut(1) {
                        // The function's name is bound around it, its parameters in its body
                        Some(ExprKind::List(header)) => self.define_header(header, body),
                        Some(name) => {
                            self.rename_expr(name);
                            body.iter_mut().for_each(|x| self.visit(x));
                        }
                        None => {}
                    }
                }
                _ => l.args.iter_mut().for_each(|x| self.visit(x)),
            }
        }
    }

    // At the top level, definitions are the module's phase 1 variables, which keep their names.
    // Elsewhere the forms are a body, whose defines are in scope in all of it.
    let mut scoped = Scoped {
        scopes: Vec::new(),
        key,
    };
    let mut names = Bound::default();
    if !top_level {
        scoped.body_defines(exprs, &mut names);
    }
    scoped.scopes.push(names);
    for expr in exprs.iter_mut() {
        scoped.visit(expr);
    }
}

// The kernel global for an environment's phase 1 variable
fn phase1_variable(environment: &str, name: InternedString) -> InternedString {
    format!("#%phase1-var:{environment}:{name}").into()
}

// The names a `begin-for-syntax` form defines
fn defmacro_name(form: &ExprKind) -> Option<InternedString> {
    let l = form.list()?;
    match l.args.get(2)? {
        ExprKind::List(f) => f.first_ident().copied(),
        name => name.atom_identifier().copied(),
    }
}

fn phase1_definitions(expr: &ExprKind, names: &mut Vec<InternedString>) {
    if let ExprKind::Define(d) = expr {
        names.extend(d.name.atom_identifier());
        return;
    }

    if let ExprKind::Begin(b) = expr {
        b.exprs.iter().for_each(|x| phase1_definitions(x, names));
        return;
    }

    let Some(l) = expr.list() else {
        return;
    };

    if is_define(l) {
        let name = l
            .get(1)
            .and_then(steel_parser::ast::CoreForm::define_target);
        names.extend(name.and_then(ExprKind::atom_identifier));
    } else if form_name(l) == Some("begin") {
        l.args
            .iter()
            .skip(1)
            .for_each(|x| phase1_definitions(x, names));
    }
}

/// The Kernel is an engine context used to evaluate defmacro style macros
/// It lives inside the compiler, so in theory there could be tiers of kernels
/// Note: this will be called along side syntax rules style macros. In this case macro
/// expansion then is a one step process, dispatching on the macros. However, at the moment this
/// will not support user defined def macros -> this kernel will only support the built in def macros
/// for structs.
#[derive(Clone)]
pub struct Kernel {
    transformers: Transformers,
    constants: FxHashSet<InternedString>,
    pub(crate) engine: Box<Engine>,
    // The modules instantiated once and shared by all transformer code
    shared_instances: FxHashSet<PathBuf>,
    // Whether modules required for syntax can use the host's builtin modules
    pub(crate) share_host_modules: bool,
    // The modules being compiled, innermost last. With none, it's the top level.
    compiling: Vec<String>,
    loaded: FxHashSet<String>,
    declared: FxHashMap<String, Vec<InternedString>>,
    // The transformer environment each module being compiled uses for another module's macros
    instances: FxHashMap<(String, String), String>,
    // Number of instances made so far, used to name their copies of modules
    instance_count: usize,
    // Tag given to modules required for syntax while a module compiles, so the instances
    // made for it share them, as in Racket
    compile_tags: FxHashMap<String, String>,
    // The macros each environment's transformer code can use, from modules required for syntax
    phase1_macros: FxHashMap<String, FxHashMap<InternedString, SteelMacro>>,
    // Names of the top level's instances of modules required for syntax
    phase1_renames: FxHashMap<String, Vec<(String, String)>>,
    // The macros each module's templates refer to by the module's prefix
    macro_modules: FxHashMap<CompactString, MacroModule>,
    // What its transformer code can reach outside the engine
    pub(crate) capabilities: Capabilities,
    // The macros the kernel defines itself, in the default environment
    builtin_macros: FxHashSet<InternedString>,
    // Macros defined in functions, with the scopes where each is defined
    local_macros: FxHashMap<InternedString, LocalCaptures>,
    // By name, the scopes where a template wrote a procedural macro's definition outside a
    // function. What the macro's templates write gets these scopes.
    macro_scopes: FxHashMap<InternedString, steel_parser::scopes::ScopeSetId>,
    // The phase 1 variables each environment imports, mapped to their globals
    phase1_aliases: FxHashMap<String, FxHashMap<InternedString, InternedString>>,
    // Procedural macros each environment's transformer code can use, with the environment
    // and name they have where they're defined
    phase1_procedural: FxHashMap<String, FxHashMap<InternedString, (String, InternedString)>>,
}

/// Runs `f` with kernels made in it recording what their engine does
pub(crate) fn recording_kernels<T>(f: impl FnOnce() -> T) -> T {
    let was = RECORD_KERNEL_ENGINE.with(|x| x.replace(true));
    let result = f();
    RECORD_KERNEL_ENGINE.with(|x| x.set(was));
    result
}

/// Registers the transformer functions in `engine` over new, empty tables
#[cfg(test)]
pub(crate) fn register_fresh_transformer_functions(engine: &mut Engine) {
    let transformers = Transformers {
        set: Arc::new(RwLock::new(HashMap::default())),
        names: Arc::new(RwLock::new(FxHashSet::default())),
        set_transformers: Arc::new(RwLock::new(FxHashSet::default())),
        phase1: Arc::new(RwLock::new(FxHashMap::default())),
        programs: Arc::new(RwLock::new(FxHashMap::default())),
    };
    register_transformer_functions(engine, &transformers);
}

// The names `register_transformer_functions` registers
const TRANSFORMER_FUNCTIONS: [&str; 5] = [
    "#%record-phase1-transformer!",
    "#%phase1-environment",
    "register-macro-transformer!",
    "#%register-set!-transformer!",
    "current-macro-transformers!",
];

// The functions transformer code uses to reach the kernel's transformer tables.
// They hold the tables, so a copy of the kernel's engine registers them again for
// its own copy of the tables.
fn register_transformer_functions(engine: &mut Engine, transformers: &Transformers) {
    // Records a module's syntax-case macro for the instances other modules get
    let embedded_transformer_object = transformers.clone();
    engine.register_fn(
        "#%record-phase1-transformer!",
        move |env: String, name: SteelVal, matcher: String, body: SteelVal| -> Result<()> {
            if let Some(program) = embedded_transformer_object
                .programs
                .write()
                .unwrap()
                .get_mut(&env)
            {
                if let SteelVal::SymbolV(name) = name {
                    let body = TryFromSteelValVisitorForExprKind::root_quoted(&body)?;
                    program
                        .transformers
                        .push((name.as_str().into(), matcher, body));
                }
            }

            Ok(())
        },
    );

    // Code with no file, or in a program's file, keeps its transformers in the top level
    let embedded_transformer_object = transformers.clone();
    engine.register_fn("#%phase1-environment", move |env: String| -> String {
        let phase1 = embedded_transformer_object.phase1.read().unwrap();

        if env != "default" && phase1.contains_key(&env) {
            env
        } else {
            "top-level".to_string()
        }
    });

    let embedded_transformer_object = transformers.clone();
    engine.register_fn(
        "register-macro-transformer!",
        move |name: String, env: String| {
            let name: InternedString = name.as_str().into();
            crate::parser::expand_visitor::registered_procedural(name);
            embedded_transformer_object
                .names
                .write()
                .unwrap()
                .insert(name);
            embedded_transformer_object
                .set
                .write()
                .unwrap()
                .entry(env)
                .or_default()
                .insert(name)
        },
    );

    let embedded_transformer_object = transformers.clone();
    engine.register_fn("#%register-set!-transformer!", move |name: String| {
        embedded_transformer_object
            .set_transformers
            .write()
            .unwrap()
            .insert(name.as_str().into());
    });

    let embedded_transformer_object = transformers.clone();
    engine.register_fn(
        "current-macro-transformers!",
        move |env: SteelString| -> SteelVal {
            embedded_transformer_object
                .set
                .read()
                .unwrap()
                .get(env.as_str())
                .map(|set| {
                    set.iter()
                        .map(|x| x.resolve().to_string())
                        .map(|x| SteelVal::SymbolV(x.into()))
                        .collect::<crate::values::lists::List<SteelVal>>()
                        .into()
                })
                .unwrap_or_else(|| SteelVal::ListV(List::new()))
        },
    );
}


// Macros that a module's templates and procedural macros refer to by the module's prefix.
// The module defines or imports them.
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub(crate) struct MacroModule {
    pub(crate) environment: String,
    pub(crate) mangler: NameMangler,
    pub(crate) rules: FxHashMap<InternedString, SteelMacro>,
    // The procedural ones, with the environment and name they have where they're defined
    pub(crate) procedural: FxHashMap<InternedString, (String, InternedString)>,
}

// The input to a kernel macro, used to tell what the use wrote from what the macro introduces
pub(crate) struct MacroInput {
    // The use-site scope. The input has it, what the macro introduces doesn't.
    use_site: steel_parser::scopes::Scope,
    // Set by syntax-case transformers, whose introduced identifiers are hygienic
    hygienic: bool,
    // Scopes of the use's head. What an unhygienic macro writes gets them, like Racket's
    // `datum->syntax` with the use as context.
    use_scopes: steel_parser::scopes::ScopeSetId,
}

impl MacroInput {
    // Whether the use wrote it, rather than the macro
    fn wrote(&self, syn: &SyntaxObject) -> bool {
        syn.scopes.contains(self.use_site)
    }
}

// Whether the identifier came from the input of the kernel macro being called
pub(crate) fn is_macro_input(syn: &SyntaxObject) -> bool {
    MACRO_INPUTS.with(|inputs| inputs.borrow().last().is_some_and(|input| input.wrote(syn)))
}

// Whether identifiers with these scopes came from the input of the kernel macro being called
pub(crate) fn is_macro_input_scopes(scopes: &steel_parser::scopes::ScopeSetId) -> bool {
    MACRO_INPUTS.with(|inputs| {
        inputs
            .borrow()
            .last()
            .is_some_and(|input| scopes.contains(input.use_site))
    })
}

// Called by a syntax-case transformer on its input
pub(crate) fn hygienic_macro_input(input: SteelVal) -> SteelVal {
    MACRO_INPUTS.with(|inputs| {
        if let Some(input) = inputs.borrow_mut().last_mut() {
            input.hygienic = true;
        }
    });

    input
}

// Finds the names a macro's output binds itself, which aren't references to globals
struct Binders<'a> {
    input: &'a MacroInput,
    binders: &'a mut FxHashSet<SyntaxObjectId>,
}

impl Binders<'_> {
    fn bind(&mut self, name: &ExprKind) {
        if let Some(syn) = name.atom_syntax_object() {
            if let Datum::Identifier(_) = syn.ty {
                if !self.input.wrote(syn) {
                    self.binders.insert(syn.syntax_object_id);
                }
            }
        }
    }
}

impl<'a> VisitorMutUnitRef<'a> for Binders<'_> {
    fn visit_define(&mut self, define: &'a Define) {
        self.bind(&define.name);
        self.visit(&define.body);
    }

    fn visit_lambda_function(&mut self, lambda: &'a LambdaFunction) {
        lambda.args.iter().for_each(|x| self.bind(x));
        self.visit(&lambda.body);
    }

    fn visit_let(&mut self, l: &'a Let) {
        for (name, value) in &l.bindings {
            self.bind(name);
            self.visit(value);
        }

        self.visit(&l.body_expr);
    }

    fn visit_quote(&mut self, _quote: &'a Quote) {}

    // Binding forms that haven't been parsed yet
    fn visit_list(&mut self, l: &'a super::ast::List) {
        let head = l.first();

        if is_define(l) || head.is_some_and(is_lambda_head) {
            match l.get(1) {
                Some(ExprKind::List(params)) => params.args.iter().for_each(|x| self.bind(x)),
                Some(name) => self.bind(name),
                None => {}
            }
        } else if head.is_some_and(is_let_head) {
            let bindings = match l.get(1) {
                Some(name @ ExprKind::Atom(_)) => {
                    self.bind(name);
                    l.get(2)
                }
                bindings => bindings,
            };

            if let Some(ExprKind::List(bindings)) = bindings {
                for binding in &bindings.args {
                    if let Some(name) = binding.list().and_then(|x| x.args.first()) {
                        self.bind(name);
                    }
                }
            }
        }

        for expr in &l.args {
            self.visit(expr);
        }
    }
}

// Gives scopes to what a kernel macro wrote. Identifiers a syntax-case transformer introduces
// get their own introduction scope, like those from a syntax-rules template, and a module's
// macro gives the ones it introduces the module's names.
struct Introduced<'a> {
    input: &'a MacroInput,
    // Names the macro binds itself. Its other identifiers refer to these or else to globals.
    defined: FxHashSet<SyntaxObjectId>,
    mangler: Option<&'a mut NameMangler>,
    quoted: usize,
    // Inside a `#%require-spec`, whose names are another module's, not the macro module's
    spec: usize,
    // Set for a macro defined in a function, so its other identifiers can refer to the
    // function's locals
    local: bool,
    // For a macro defined in a function, the locals it can refer to where it's defined
    captures: LocalCaptures,
    // The expansion's introduction scope, given to what the macro wrote
    scope: steel_parser::scopes::Scope,
    // The defining module's scope, unless the macro is defined in a function
    module: Option<steel_parser::scopes::Scope>,
}

#[derive(Clone, Debug, Default, serde::Serialize, serde::Deserialize)]
pub(crate) struct LocalCaptures {
    // Scopes where the macro is defined. What its templates write gets them.
    scopes: steel_parser::scopes::ScopeSetId,
}

impl Introduced<'_> {
    fn resolve(&mut self, expr: &mut ExprKind) {
        let mut binders = Binders {
            input: self.input,
            binders: &mut self.defined,
        };
        VisitorMutUnitRef::visit(&mut binders, expr);

        self.visit(expr);
    }

    fn visit_quoted(&mut self, expr: &mut ExprKind) {
        self.quoted += 1;
        self.visit(expr);
        self.quoted -= 1;
    }
}

impl VisitorMutRefUnit for Introduced<'_> {
    fn visit_vector(&mut self, v: &mut crate::parser::ast::Vector) {
        for expr in v.args.iter_mut() {
            self.visit(expr);
        }
    }

    fn visit_atom(&mut self, a: &mut Atom) {
        // A module path the macro wrote is the macro's, like its identifiers
        if let Datum::StringLiteral(_) = a.syn.ty {
            if self.input.hygienic && !self.input.wrote(&a.syn) {
                a.syn.scopes = a.syn.scopes.union(&self.captures.scopes).add(self.scope);
            }
            return;
        }
        let Datum::Identifier(_) = a.syn.ty else {
            return;
        };

        if self.input.wrote(&a.syn) {
            // Code the module itself wrote refers to the module's names. `datum->syntax` makes
            // such code when its context is a piece of one of the module's templates.
            if let (Some(module), Some(mangler), 0) =
                (self.module, self.mangler.as_deref_mut(), self.quoted)
            {
                if a.syn.scopes.modules().contains(&module) {
                    mangler.visit_atom(a);
                }
            }
            return;
        }

        a.syn.scopes = if self.input.hygienic {
            a.syn.scopes.union(&self.captures.scopes).add(self.scope)
        } else {
            a.syn.scopes.union(&self.input.use_scopes)
        };

        if self.input.hygienic {
            if let Some(module) = self.module {
                a.syn.scopes = a.syn.scopes.add(module);
            }
            a.syn.unresolved = !self.local && !self.defined.contains(&a.syn.syntax_object_id);
        }

        if self.quoted == 0 && self.spec == 0 {
            if let Some(mangler) = self.mangler.as_deref_mut() {
                mangler.visit_atom(a);
            }
        }
    }

    fn visit_quote(&mut self, quote: &mut Quote) {
        self.visit_quoted(&mut quote.expr);
    }

    fn visit_require(&mut self, r: &mut super::ast::Require) {
        for spec in r.modules.iter_mut() {
            self.visit(spec);
        }
    }

    // A syntax-rules macro it defines. What came from the input keeps its scopes.
    fn visit_macro(&mut self, m: &mut super::ast::Macro) {
        // What the template wrote gets the expansion's scopes, the same as outside a macro
        // definition
        struct TemplateScopes<'a>(
            &'a MacroInput,
            Option<(
                steel_parser::scopes::ScopeSetId,
                steel_parser::scopes::Scope,
            )>,
        );

        impl VisitorMutRefUnit for TemplateScopes<'_> {
            fn visit_vector(&mut self, v: &mut crate::parser::ast::Vector) {
                for expr in v.args.iter_mut() {
                    self.visit(expr);
                }
            }

            fn visit_atom(&mut self, a: &mut Atom) {
                if let (false, Some((captured, scope))) = (self.0.wrote(&a.syn), self.1.as_ref()) {
                    if a.syn.ty.identifier().is_some() {
                        a.syn.scopes = a.syn.scopes.union(captured).add(*scope);
                    }
                }
            }
        }

        let scopes = self
            .input
            .hygienic
            .then_some((self.captures.scopes.clone(), self.scope));
        let mut restore = TemplateScopes(self.input, scopes.clone());

        // If the template wrote the name, it gets the expansion's scopes like the uses the
        // template wrote
        match m.name.as_mut() {
            ExprKind::Atom(a) if !self.input.wrote(&a.syn) => {
                if let Some((captured, scope)) = scopes {
                    a.syn.scopes = a.syn.scopes.union(&captured).add(scope);
                }
            }
            name => restore.visit(name),
        }

        for pair in m.syntax_rules.patterns.iter_mut() {
            restore.visit(&mut pair.pattern);
            restore.visit(&mut pair.body);
        }

        // Then rename what the template wrote to the module's names, as outside a macro
        // definition, except its pattern variables and quoted data
        let Some(mangler) = self.mangler.as_deref_mut() else {
            return;
        };

        struct PatternVariables(FxHashSet<InternedString>);
        impl VisitorMutRefUnit for PatternVariables {
            fn visit_vector(&mut self, v: &mut crate::parser::ast::Vector) {
                for expr in v.args.iter_mut() {
                    self.visit(expr);
                }
            }

            fn visit_atom(&mut self, a: &mut Atom) {
                if let Datum::Identifier(name) = a.syn.ty {
                    self.0.insert(name);
                }
            }
        }

        struct TemplateNames<'a> {
            input: &'a MacroInput,
            variables: &'a FxHashSet<InternedString>,
            mangler: &'a mut NameMangler,
        }
        impl VisitorMutRefUnit for TemplateNames<'_> {
            fn visit_atom(&mut self, a: &mut Atom) {
                if let Datum::Identifier(name) = a.syn.ty {
                    if !self.input.wrote(&a.syn) && !self.variables.contains(&name) {
                        self.mangler.visit_atom(a);
                    }
                }
            }

            fn visit_quote(&mut self, _quote: &mut Quote) {}

            fn visit_list(&mut self, l: &mut super::ast::List) {
                let quoted = l
                    .first_ident()
                    .is_some_and(|head| [*QUOTE, *RAW_QUOTE, *QUASIQUOTE].contains(head));
                if !quoted {
                    for arg in l.args.iter_mut() {
                        self.visit(arg);
                    }
                }
            }
        }

        for pair in m.syntax_rules.patterns.iter_mut() {
            let mut variables = PatternVariables(FxHashSet::default());
            variables.visit(&mut pair.pattern);
            TemplateNames {
                input: self.input,
                variables: &variables.0,
                mangler,
            }
            .visit(&mut pair.body);
        }
    }

    fn visit_list(&mut self, l: &mut super::ast::List) {
        let quoted = l
            .first()
            .and_then(ExprKind::atom_syntax_object)
            .is_some_and(|head| steel_parser::ast::CoreForm::Quote.is(&head.ty))
            || l.first_ident()
                .is_some_and(|head| [*QUOTE, *RAW_QUOTE, *QUASIQUOTE].contains(head));

        let unquoted = l.first_ident().is_some_and(is_unquote);
        let spec = l
            .first_ident()
            .is_some_and(|x| x.resolve() == "#%require-spec");

        let outer = self.quoted;
        self.spec += spec as usize;

        if quoted {
            self.quoted += 1;
        } else if unquoted && self.quoted > 0 {
            self.quoted -= 1;
        }

        // A procedural macro it defines. Its transformer is phase 1 code, where only syntax
        // templates get the module's names.
        let transformer =
            self.quoted == 0 && crate::compiler::passes::mangle::is_procedural_definition(l);
        let mangler = if transformer {
            self.mangler.take()
        } else {
            None
        };

        for expr in &mut l.args {
            self.visit(expr);
        }

        if transformer {
            self.mangler = mangler;
            if let Some(mangler) = self.mangler.as_deref_mut() {
                mangler.visit_procedural_definition(l);
            }
        }

        self.quoted = outer;
        self.spec -= spec as usize;
    }
}

impl Default for Kernel {
    fn default() -> Self {
        Self::new()
    }
}

pub(crate) fn is_phase1_form(expr: &ExprKind) -> bool {
    expr.list()
        .and_then(|l| l.first_ident())
        .is_some_and(|x| *x == *DEFMACRO)
        || has_phase1(expr)
}

// Whether this is a begin-for-syntax, or a begin with one in it
pub(crate) fn has_phase1(expr: &ExprKind) -> bool {
    match expr {
        ExprKind::List(l) if l.first_ident() == Some(&*BEGIN_FOR_SYNTAX) => true,
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
            l.args.iter().skip(1).any(has_phase1)
        }
        ExprKind::Begin(b) => b.exprs.iter().any(has_phase1),
        _ => false,
    }
}

// Top level begins are spliced, so a begin-for-syntax in one is at the top level
fn splice_phase1(expr: ExprKind, out: &mut Vec<ExprKind>) {
    match expr {
        ExprKind::List(l)
            if crate::parser::expand_visitor::is_begin(&l)
                && l.args.iter().skip(1).any(has_phase1) =>
        {
            l.into_args()
                .into_iter()
                .skip(1)
                .for_each(|x| splice_phase1(x, out))
        }
        ExprKind::Begin(b) if b.exprs.iter().any(has_phase1) => {
            b.exprs.into_iter().for_each(|x| splice_phase1(x, out))
        }
        expr => out.push(expr),
    }
}

impl Transformers {
    // New tables with the same contents
    fn deep_clone(&self) -> Self {
        fn copy<T: Clone>(table: &Arc<RwLock<T>>) -> Arc<RwLock<T>> {
            Arc::new(RwLock::new(table.read().unwrap().clone()))
        }

        Transformers {
            set: copy(&self.set),
            names: copy(&self.names),
            set_transformers: copy(&self.set_transformers),
            phase1: copy(&self.phase1),
            programs: copy(&self.programs),
        }
    }
}

/// A kernel for a boot image saved to disk: everything but its engine, which is
/// made again by doing what it was made to do (`BootStep`).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct SavedKernel {
    set: TransformerMap,
    names: FxHashSet<InternedString>,
    set_transformers: FxHashSet<InternedString>,
    phase1: FxHashMap<String, Vec<InternedString>>,
    programs: FxHashMap<String, SharedCode<Phase1Program>>,
    constants: FxHashSet<InternedString>,
    shared_instances: FxHashSet<PathBuf>,
    share_host_modules: bool,
    loaded: FxHashSet<String>,
    declared: FxHashMap<String, Vec<InternedString>>,
    instances: FxHashMap<(String, String), String>,
    instance_count: usize,
    compile_tags: FxHashMap<String, String>,
    phase1_macros: FxHashMap<String, FxHashMap<InternedString, SteelMacro>>,
    phase1_renames: FxHashMap<String, Vec<(String, String)>>,
    macro_modules: FxHashMap<CompactString, MacroModule>,
    capabilities: u16,
    builtin_macros: FxHashSet<InternedString>,
    local_macros: FxHashMap<InternedString, LocalCaptures>,
    macro_scopes: FxHashMap<InternedString, steel_parser::scopes::ScopeSetId>,
    phase1_aliases: FxHashMap<String, FxHashMap<InternedString, InternedString>>,
    phase1_procedural: FxHashMap<String, FxHashMap<InternedString, (String, InternedString)>>,
}

impl Kernel {
    pub(crate) fn save(&self) -> SavedKernel {
        // Every field, so a new one has to be saved here or said why not
        let Kernel {
            transformers,
            constants,
            // Made again by replaying what it was made to do
            engine: _,
            shared_instances,
            share_host_modules,
            // The modules being compiled now: none between compiles
            compiling,
            loaded,
            declared,
            instances,
            instance_count,
            compile_tags,
            phase1_macros,
            phase1_renames,
            macro_modules,
            capabilities,
            builtin_macros,
            local_macros,
            macro_scopes,
            phase1_aliases,
            phase1_procedural,
        } = self;
        debug_assert!(compiling.is_empty(), "a kernel is saved between compiles");
        let Transformers {
            set,
            names,
            set_transformers,
            phase1,
            programs,
        } = transformers;
        SavedKernel {
            set: set.read().unwrap().clone(),
            names: names.read().unwrap().clone(),
            set_transformers: set_transformers.read().unwrap().clone(),
            phase1: phase1.read().unwrap().clone(),
            programs: programs.read().unwrap().clone(),
            constants: constants.clone(),
            shared_instances: shared_instances.clone(),
            share_host_modules: *share_host_modules,
            loaded: loaded.clone(),
            declared: declared.clone(),
            instances: instances.clone(),
            instance_count: *instance_count,
            compile_tags: compile_tags.clone(),
            phase1_macros: phase1_macros.clone(),
            phase1_renames: phase1_renames.clone(),
            macro_modules: macro_modules.clone(),
            capabilities: capabilities.bits(),
            builtin_macros: builtin_macros.clone(),
            local_macros: local_macros.clone(),
            macro_scopes: macro_scopes.clone(),
            phase1_aliases: phase1_aliases.clone(),
            phase1_procedural: phase1_procedural.clone(),
        }
    }

    /// The saved kernel, with the engine `make_engine` makes. It is given a function
    /// that registers the kernel's transformer functions, over this kernel's tables,
    /// in an engine, for it to put in the slots they had.
    pub(crate) fn restore(
        saved: SavedKernel,
        make_engine: impl FnOnce(&dyn Fn(&mut Engine)) -> Engine,
    ) -> Kernel {
        let transformers = Transformers {
            set: Arc::new(RwLock::new(saved.set)),
            names: Arc::new(RwLock::new(saved.names)),
            set_transformers: Arc::new(RwLock::new(saved.set_transformers)),
            phase1: Arc::new(RwLock::new(saved.phase1)),
            programs: Arc::new(RwLock::new(saved.programs)),
        };
        let mut engine = make_engine(&|engine: &mut Engine| {
            register_transformer_functions(engine, &transformers)
        });
        engine.virtual_machine.compiler.write().jit = false;

        Kernel {
            transformers,
            engine: Box::new(engine),
            compiling: Vec::new(),
            constants: saved.constants,
            shared_instances: saved.shared_instances,
            share_host_modules: saved.share_host_modules,
            loaded: saved.loaded,
            declared: saved.declared,
            instances: saved.instances,
            instance_count: saved.instance_count,
            compile_tags: saved.compile_tags,
            phase1_macros: saved.phase1_macros,
            phase1_renames: saved.phase1_renames,
            macro_modules: saved.macro_modules,
            capabilities: Capabilities::from_bits(saved.capabilities),
            builtin_macros: saved.builtin_macros,
            local_macros: saved.local_macros,
            macro_scopes: saved.macro_scopes,
            phase1_aliases: saved.phase1_aliases,
            phase1_procedural: saved.phase1_procedural,
        }
    }
}

impl Kernel {
    /// A saved kernel over a copy of `engine`, the engine of a kernel made from the
    /// same programs (whose transformer functions get the saved kernel's tables)
    pub(crate) fn restore_over(
        saved: SavedKernel,
        engine: &Engine,
        then: impl FnOnce(&mut Engine),
    ) -> Kernel {
        Kernel::restore(saved, |register| {
            let mut engine = engine.deep_clone();
            let slots: Vec<_> = TRANSFORMER_FUNCTIONS
                .iter()
                .map(|name| engine.virtual_machine.compiler.read().get_idx(name))
                .collect();
            register(&mut engine);
            for (name, slot) in TRANSFORMER_FUNCTIONS.iter().zip(slots) {
                if let (Some(slot), Ok(function)) = (slot, engine.extract_value(name)) {
                    engine.virtual_machine.insert_binding(slot, function);
                }
            }
            then(&mut engine);
            engine
        })
    }

    /// A kernel whose macros, transformer tables and engine are its own: macros
    /// defined in the copy don't reach this one or the reverse. Values in the
    /// engine's heap (boxes, mutable structs) are shared, as with
    /// [`Engine::deep_clone`].
    pub(crate) fn deep_clone(&self) -> Self {
        let transformers = self.transformers.deep_clone();
        let mut engine = self.engine.deep_clone();

        // A registered value gets a slot of its own, and the kernel's code refers to
        // the slots the functions had. Put the new functions in those too.
        let slots: Vec<_> = TRANSFORMER_FUNCTIONS
            .iter()
            .map(|name| engine.virtual_machine.compiler.read().get_idx(name))
            .collect();
        register_transformer_functions(&mut engine, &transformers);
        for (name, slot) in TRANSFORMER_FUNCTIONS.iter().zip(slots) {
            if let (Some(slot), Ok(function)) = (slot, engine.extract_value(name)) {
                engine.virtual_machine.insert_binding(slot, function);
            }
        }

        let mut kernel = self.clone();
        kernel.transformers = transformers;
        kernel.engine = Box::new(engine);
        kernel
    }

    pub fn new() -> Self {
        Self::with_capabilities(Self::default_capabilities())
    }

    // What macros can reach unless an engine says otherwise: nothing outside the engine
    pub(crate) fn default_capabilities() -> Capabilities {
        match cfg!(feature = "unsandboxed-kernel") {
            true => Capabilities::ALL,
            false => Capabilities::NONE,
        }
    }

    pub(crate) fn with_capabilities(capabilities: Capabilities) -> Self {
        // Made while a program compiles, which its interrupts would leave half made
        let _uninterrupted = crate::steel_vm::vm::CompileGuard::uninterrupted();
        let mut engine = fresh_kernel_image(capabilities);
        if RECORD_KERNEL_ENGINE.with(|x| x.get()) {
            engine.virtual_machine.recording.start();
        }

        let transformers = Transformers {
            set: Arc::new(RwLock::new(HashMap::default())),
            names: Arc::new(RwLock::new(FxHashSet::default())),
            set_transformers: Arc::new(RwLock::new(FxHashSet::default())),
            phase1: Arc::new(RwLock::new(FxHashMap::default())),
            programs: Arc::new(RwLock::new(FxHashMap::default())),
        };

        register_transformer_functions(&mut engine, &transformers);

        // The kernel image imports the stdlib, control and ports modules, which kernel.scm uses
        // Run the script for building the core interface for structs
        if let Err(err) = engine.compile_and_run_raw_program(KERNEL) {
            panic!("Kernel failed to load: This shouldn't happen! {err}");
        }

        // The kernel's own macros, which a program's definitions don't replace
        let builtin_macros = transformers
            .set
            .read()
            .unwrap()
            .get("default")
            .cloned()
            .unwrap_or_default();

        Kernel {
            builtin_macros,
            transformers,
            constants: FxHashSet::default(),
            engine: Box::new(engine),
            shared_instances: FxHashSet::default(),
            share_host_modules: false,
            compiling: Vec::new(),
            loaded: FxHashSet::default(),
            declared: FxHashMap::default(),
            instances: FxHashMap::default(),
            instance_count: 0,
            compile_tags: FxHashMap::default(),
            phase1_macros: FxHashMap::default(),
            phase1_renames: FxHashMap::default(),
            macro_modules: FxHashMap::default(),
            capabilities,
            local_macros: FxHashMap::default(),
            macro_scopes: FxHashMap::default(),
            phase1_aliases: FxHashMap::default(),
            phase1_procedural: FxHashMap::default(),
        }
    }

    // pub(crate) fn bootstrap(_engine: Engine) -> (Self, RawProgramWithSymbols) {
    //     todo!()

    // let transformers = Transformers {
    //     set: Arc::new(RwLock::new(HashSet::default())),
    // };

    // let embedded_transformer_object = transformers.clone();
    // engine.register_fn("register-macro-transformer!", move |name: String| {
    //     embedded_transformer_object
    //         .set
    //         .write()
    //         .unwrap()
    //         .insert(name.as_str().into())
    // });

    // let embedded_transformer_object = transformers.clone();
    // engine.register_fn("current-macro-transformers!", move || -> SteelVal {
    //     embedded_transformer_object
    //         .set
    //         .read()
    //         .unwrap()
    //         .iter()
    //         .map(|x| x.resolve().to_string())
    //         .map(|x| SteelVal::SymbolV(x.into()))
    //         .collect::<crate::values::lists::List<SteelVal>>()
    //         .into()
    // });

    // Run the script for building the core interface for structs
    // engine.compile_and_run_raw_program(KERNEL).unwrap();

    // let raw_program = engine.emit_raw_program_no_path(KERNEL).unwrap();
    // engine.run_raw_program(raw_program.clone()).unwrap();

    // let mut macros = HashSet::new();
    // macros.insert("%better-lambda%".to_string());
    // macros.insert(*STRUCT_KEYWORD);
    // macros.insert(*DEFINE_VALUES);

    // (
    //     Kernel {
    //         // macros,
    //         transformers,
    //         constants: HashSet::new(),
    //         engine: Box::new(engine),
    //     },
    //     raw_program,
    // )
    // }

    // pub(crate) fn initialize_post_bootstrap(_engine: Engine) -> Self {
    // let transformers = Transformers {
    //     set: Arc::new(RwLock::new(HashSet::default())),
    // };

    // let embedded_transformer_object = transformers.clone();
    // engine.register_fn("register-macro-transformer!", move |name: String| {
    //     embedded_transformer_object
    //         .set
    //         .write()
    //         .unwrap()
    //         .insert(name.as_str().into())
    // });

    // let embedded_transformer_object = transformers.clone();
    // engine.register_fn("current-macro-transformers!", move || -> SteelVal {
    //     embedded_transformer_object
    //         .set
    //         .read()
    //         .unwrap()
    //         .iter()
    //         .map(|x| x.resolve().to_string())
    //         .map(|x| SteelVal::SymbolV(x.into()))
    //         .collect::<crate::values::lists::List<SteelVal>>()
    //         .into()
    // });

    // Kernel {
    //     // macros,
    //     transformers,
    //     constants: HashSet::new(),
    //     engine: Box::new(engine),
    // }

    //     todo!()
    // }

    pub fn is_constant(&self, ident: &InternedString) -> bool {
        self.constants.contains(ident)
    }

    // Define environment? Each module has its own set of transformers?
    pub(crate) fn load_syntax_transformers(
        &mut self,
        exprs: &mut Vec<ExprKind>,
        environment: String,
        imports: &[Phase1Import],
        for_syntax: Vec<ExprKind>,
        for_syntax_prefixes: Vec<String>,
    ) -> Result<()> {
        enum IndexKind {
            DefMacro(usize),
            BeginForSyntax(usize),
        }

        if exprs.iter().any(has_phase1) {
            let mut spliced = Vec::with_capacity(exprs.len());

            for mut expr in core::mem::take(exprs) {
                if has_phase1(&expr) {
                    crate::parser::expand_visitor::rename_template_definitions(
                        core::slice::from_mut(&mut expr),
                    );
                }

                splice_phase1(expr, &mut spliced);
            }

            *exprs = spliced;
        }

        let mut def_macro_expr_indices = smallvec::SmallVec::<[IndexKind; 5]>::new();

        let mut provide_definitions = thin_vec![ExprKind::ident("provide")];
        // TOOD: Consider using Arc<String> instead of just plain String!
        let environment_ident = ExprKind::string_lit(environment.clone());

        for (i, expr) in exprs.iter_mut().enumerate() {
            let first_ident = expr.list().and_then(|l| l.first_ident());

            match first_ident {
                Some(ident) if *ident == *DEFMACRO => {
                    let underlying = expr.list_mut_or_else(|| unreachable!()).unwrap();

                    match &underlying[1] {
                        ExprKind::List(l) => provide_definitions.push(l[0].clone()),
                        ExprKind::Atom(_) => {
                            provide_definitions.push(underlying.args[1].clone());
                        }
                        _ => {
                            let span = underlying[0].atom_syntax_object().unwrap().span;
                            stop!(BadSyntax => "malformed defmacro"; span);
                        }
                    }

                    underlying.args.insert(1, environment_ident.clone());

                    def_macro_expr_indices.push(IndexKind::DefMacro(i));
                }

                Some(ident) if *ident == *BEGIN_FOR_SYNTAX => {
                    def_macro_expr_indices.push(IndexKind::BeginForSyntax(i));
                }

                _ => {}
            }
        }

        // if def_macro_expr_indices.is_empty() {
        //     return Ok(());
        // }

        // Fill up the define macro expressions with the correct ones
        // Lets do some debug logging to make sure this even makes sense
        // in the first place
        let mut def_macro_exprs = ThinVec::with_capacity(def_macro_expr_indices.len() + 3);

        let mut macro_of_choice: InternedString = "#%syntax-transformer-module".into();

        // More code for an environment extends it. The top level's persists across compiles.
        let extending = !self.loaded.insert(environment.clone());
        let update = if environment == "top-level" {
            self.engine
                .extract_value(&transformers_global("top-level"))
                .is_ok()
        } else {
            extending
        };
        if update {
            macro_of_choice = "#%syntax-transformer-module-update".into();
        }

        def_macro_exprs.push(ExprKind::atom(macro_of_choice));
        def_macro_exprs.push(ExprKind::ident(&transformers_global(&environment)));

        let has_provides = !def_macro_expr_indices.is_empty();

        if has_provides {
            def_macro_exprs.push(ExprKind::List(steel_parser::ast::List::new(
                provide_definitions.clone(),
            )));
        }

        // Each form, and whether it's a defmacro
        let mut exprs_buffer = Vec::with_capacity(def_macro_expr_indices.len());

        while let Some(i) = def_macro_expr_indices.pop() {
            match i {
                IndexKind::DefMacro(i) => {
                    let def_macro = exprs.remove(i);

                    exprs_buffer.push((true, def_macro));
                }
                IndexKind::BeginForSyntax(i) => {
                    let begin_for_syntax = exprs.remove(i);

                    let mut iter = begin_for_syntax.into_list().into_args().into_iter();
                    iter.next();

                    exprs_buffer.extend(iter.rev().map(|x| (false, x)));
                }
            }
        }

        exprs_buffer.reverse();

        // The environment's phase 1 variables hide the language's macros in all its phase 1
        // code. They're renamed to their globals later, so here each names itself.
        let mut hiding: FxHashMap<InternedString, InternedString> = self
            .phase1_variables(&environment)
            .into_keys()
            .map(|x| (x, x))
            .collect();
        let mut defined = Vec::new();
        for (_, expr) in exprs_buffer.iter() {
            phase1_definitions(expr, &mut defined);
        }
        hiding.extend(defined.into_iter().map(|x| (x, x)));

        for (_, expr) in exprs_buffer.iter_mut() {
            self.expand_phase1(&environment, core::slice::from_mut(expr), &hiding, None)?;
        }

        // The kernel's own macros, like struct, don't exist where phase 1 code runs, so they're
        // expanded here. This also exposes the definitions they make.
        for (defmacro, expr) in exprs_buffer.iter_mut() {
            if !*defmacro {
                let none = FxHashSet::default();
                crate::parser::expand_visitor::expand_with_kernel_defining(
                    expr,
                    &FxHashMap::default(),
                    crate::parser::expand_visitor::GlobalMap::Set(&none),
                    crate::parser::expand_visitor::KernelExpander::in_environment(
                        Some(&mut *self),
                        crate::steel_vm::engine::ModuleContainer::default(),
                        "default",
                    ),
                    false,
                )?;
            }
        }

        let defmacros: Vec<InternedString> = provide_definitions
            .iter()
            .skip(1)
            .filter_map(ExprKind::atom_identifier)
            .copied()
            .collect();

        let mut names: Vec<InternedString> = imports.iter().map(|import| import.local).collect();

        exprs_buffer
            .iter()
            .for_each(|(_, x)| phase1_definitions(x, &mut names));
        let loading: FxHashSet<InternedString> = names.iter().copied().collect();

        // A module defines each phase 1 name once, across its loads
        if extending && environment != "top-level" {
            let programs = self.transformers.programs.read().unwrap();
            if let Some(program) = programs.get(&environment) {
                for (defmacro, form) in &exprs_buffer {
                    let mut defined = Vec::new();
                    if *defmacro {
                        defined.extend(defmacro_name(form));
                    } else {
                        phase1_definitions(form, &mut defined);
                    }
                    let imported =
                        |name: &InternedString| program.imports.iter().any(|x| x.local == *name);
                    if let Some(name) = defined.iter().find(|name| {
                        (program.names.contains(name) && !imported(name))
                            || program.defmacros.contains(name)
                    }) {
                        stop!(BadSyntax => format!("define: duplicate binding name: {name}"); crate::parser::span_visitor::get_span(form));
                    }
                }
            }
        }

        let mut added = Vec::new();
        let defining = environment.clone();

        {
            let mut phase1 = self.transformers.phase1.write().unwrap();
            let known = phase1.entry(environment.clone()).or_default();

            for name in &names {
                if !known.contains(name) {
                    known.push(*name);
                    added.push(*name);
                }
            }
        }

        // Phase 1 variables are kernel globals that the environment's macros refer to. An
        // imported variable is the source instance's variable, not a copy.
        let mut imported = FxHashMap::default();

        for import in imports {
            if let Some((source, name)) = &import.source {
                let instance = self.instance_of(source)?;
                imported.insert(import.local, phase1_variable(&instance, *name));
            }
        }

        self.phase1_aliases
            .entry(environment.clone())
            .or_default()
            .extend(imported.iter().map(|(local, global)| (*local, *global)));

        let renames = self.phase1_variables(&environment);

        for (_, expr) in exprs_buffer.iter_mut() {
            Phase1Expander {
                macros: &FxHashMap::default(),
                procedural: &FxHashMap::default(),
                kernel: None,
                renames: &renames,
                locals: vec![FxHashSet::default()],
                patterns: 0,
                pattern_scopes: Vec::new(),
                hiding: false,
                depth: 0,
            }
            .visit(expr)?;
        }

        let forms: Vec<ExprKind> = exprs_buffer.iter().map(|(_, x)| x.clone()).collect();

        // The imported phase 1 bindings come first, and the table of all of them last
        let table = ExprKind::ident(&phase1_table(&environment));

        let mut phase1_exprs: Vec<ExprKind> = imports
            .iter()
            .filter(|import| import.source.is_none())
            .map(|import| {
                expr_list![
                    ExprKind::ident("#%define"),
                    ExprKind::atom(phase1_variable(&environment, import.local)),
                    import.value.clone(),
                ]
            })
            .collect();

        let mut defmacro_exprs = Vec::new();

        for (defmacro, expr) in exprs_buffer {
            if defmacro {
                defmacro_exprs.push(expr);
            } else {
                phase1_exprs.push(expr);
            }
        }

        if !names.is_empty() {
            let mut entries = thin_vec![ExprKind::ident("hash")];

            for name in &names {
                entries.push(quoted(*name));
                entries.push(ExprKind::atom(self.phase1_global(&environment, *name)));
            }

            phase1_exprs.push(expr_list![
                ExprKind::ident("set!"),
                table.clone(),
                expr_list![
                    ExprKind::ident("hash-union"),
                    ExprKind::List(steel_parser::ast::List::new(entries)),
                    table,
                ],
            ]);
        }

        if self
            .engine
            .extract_value(&phase1_table(&environment))
            .is_err()
        {
            self.engine.run_raw_program_from_exprs(vec![expr_list![
                ExprKind::ident("#%define"),
                ExprKind::ident(&phase1_table(&environment)),
                expr_list![ExprKind::ident("hash")],
            ]])?;
        }

        // A module's transformer environment can be built again for each module that uses it
        if environment != "top-level" && environment != "default" {
            self.forget_instances(&environment, extending);
            let mut programs = self.transformers.programs.write().unwrap();
            let existing = programs.get_mut(&environment).filter(|_| extending);
            match existing {
                // In load order
                Some(program) => {
                    program.for_syntax.extend(for_syntax);
                    program.for_syntax_prefixes.extend(for_syntax_prefixes);
                    program.imports.extend(imports.iter().cloned());
                    program.forms.extend(forms);
                    program.defmacros.extend(defmacros);
                    for name in names {
                        if !program.names.contains(&name) {
                            program.names.push(name);
                        }
                    }
                    program.imported.extend(imported);
                }
                None => {
                    programs.insert(
                        environment.clone(),
                        Phase1Program {
                            for_syntax,
                            for_syntax_prefixes,
                            imports: imports.to_vec(),
                            forms,
                            defmacros,
                            names,
                            transformers: Vec::new(),
                            imported,
                        }
                        .into(),
                    );
                }
            }
        }

        if !has_provides && !defmacro_exprs.is_empty() {
            def_macro_exprs.push(expr_list![ExprKind::ident("provide")]);
        }

        def_macro_exprs.extend(defmacro_exprs);

        // Create the generated module
        let generated_module = ExprKind::List(steel_parser::ast::List::new(def_macro_exprs));

        // self.engine.run(format!(
        //     "(set! #%loading-current-module \"{}\")",
        //     if cfg!(windows) {
        //         environment.replace("\\", "/")
        //     } else {
        //         environment
        //     }
        // ))?;

        self.engine.call_function_by_name_with_args_from_mut_slice(
            "#%set-module",
            &mut [SteelVal::StringV(
                if cfg!(windows) {
                    environment.replace("\\", "/")
                } else {
                    environment
                }
                .into(),
            )],
        )?;

        // TODO: Load this as a module instead, so that way we have some real
        // separation from each other.
        //
        // Meaning something like:
        // (create-environment <environment> (provide <defmacros> ...) <defmacro definitions> ...)
        //
        // Expands into something like:
        //
        // (define env (let () <defmacro definitions> (hash <defmacro defs>)))
        //
        // Then, expansion would work by just interacting with that environment - something like
        // (call-function-in-environment foo env)
        // Which will extract the function from the module, and call it with the arguments. In theory
        // that should give us the necessary isolation between modules that we want
        // for the purposes of this.
        phase1_exprs.push(generated_module);

        let result = self.engine.run_raw_program_from_exprs(phase1_exprs);

        // self.engine
        //     .run("(set! #%loading-current-module \"default\")".to_owned())?;

        self.engine.call_function_by_name_with_args_from_mut_slice(
            "#%set-module",
            &mut [SteelVal::StringV("default".into())],
        )?;

        // If the code failed, the names it didn't get to define aren't defined
        if result.is_err() {
            let undefined: Vec<InternedString> = added
                .iter()
                .filter(|name| {
                    let global = self.phase1_global(&defining, **name);
                    self.engine.extract_value(global.resolve()).is_err()
                })
                .copied()
                .collect();
            if let Some(known) = self.transformers.phase1.write().unwrap().get_mut(&defining) {
                known.retain(|name| !undefined.contains(name));
            }
            self.forget_declared(&defining);
        } else if let Some(declared) = self.declared.get_mut(&defining) {
            declared.retain(|name| !loading.contains(name));
        }

        result.map(|_| ())
    }

    // Whether transformer code has a global of this name. The kernel loads the prelude as
    // modules of its own, under the same names.
    pub(crate) fn defines(&self, name: &str) -> bool {
        self.engine.extract_value(name).is_ok()
    }

    pub(crate) fn has_shared_instance(&self, module: &Path, table: &str) -> bool {
        self.shared_instances.contains(module) || self.engine.extract_value(table).is_ok()
    }

    // From now on, macro uses are part of compiling this module, which gets its own
    // transformer environments for other modules' macros
    pub(crate) fn begin_compiling(&mut self, module: String) {
        // Drop the old code's phase 1 names
        self.transformers.phase1.write().unwrap().remove(&module);
        self.loaded.remove(&module);
        self.phase1_macros.remove(&module);
        self.phase1_procedural.remove(&module);
        self.phase1_renames.remove(&module);
        self.compiling.push(module);
    }

    pub(crate) fn end_compiling(&mut self) {
        let Some(module) = self.compiling.pop() else {
            return;
        };

        self.compile_tags.remove(&module);

        let done: Vec<_> = self
            .instances
            .iter()
            .filter(|((_, user), _)| *user == module)
            .map(|(key, name)| (key.clone(), name.clone()))
            .collect();

        for (key, name) in done {
            self.instances.remove(&key);

            for global in [
                instance_value(&name),
                phase1_table(&name),
                transformers_global(&name),
            ] {
                if self.engine.extract_value(&global).is_ok() {
                    self.engine.register_value(&global, SteelVal::Void);
                }
            }
        }
    }

    fn user(&self) -> String {
        self.compiling
            .last()
            .cloned()
            .unwrap_or_else(|| "top-level".to_string())
    }

    pub(crate) fn declare_phase1_names(
        &mut self,
        environment: &str,
        forms: &[ExprKind],
    ) -> Result<()> {
        // Drop names a failed compile declared
        self.forget_declared(environment);
        fn phase1_forms<'a>(form: &'a ExprKind, out: &mut Vec<&'a ExprKind>) {
            match form {
                ExprKind::Begin(b) => b.exprs.iter().for_each(|x| phase1_forms(x, out)),
                ExprKind::List(l) if l.first_ident() == Some(&*BEGIN_FOR_SYNTAX) => {
                    out.extend(l.args[1..].iter())
                }
                ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
                    l.args[1..].iter().for_each(|x| phase1_forms(x, out))
                }
                _ => {}
            }
        }
        let mut code = Vec::new();
        forms.iter().for_each(|x| phase1_forms(x, &mut code));

        // Only the kernel's own macros are expanded, for the names they define
        let mut names = Vec::new();
        for written in code {
            let mut form = written.clone();
            let none = FxHashSet::default();
            let expanded = crate::parser::expand_visitor::expand_with_kernel_defining(
                &mut form,
                &FxHashMap::default(),
                crate::parser::expand_visitor::GlobalMap::Set(&none),
                crate::parser::expand_visitor::KernelExpander::in_environment(
                    Some(&mut *self),
                    crate::steel_vm::engine::ModuleContainer::default(),
                    "default",
                ),
                false,
            );
            match expanded {
                Ok(_) => phase1_definitions(&form, &mut names),
                Err(_) => phase1_definitions(written, &mut names),
            }
        }
        // A builtin or an import keeps meaning that until the definition loads
        names.retain(|name| self.engine.extract_value(name.resolve()).is_err());
        let mut declared = Vec::new();
        {
            let mut phase1 = self.transformers.phase1.write().unwrap();
            let known = phase1.entry(environment.to_owned()).or_default();
            for name in names {
                if !known.contains(&name) {
                    known.push(name);
                    declared.push(name);
                }
            }
        }
        self.declared
            .entry(environment.to_owned())
            .or_default()
            .extend(declared.iter().copied());

        // Undefined until the definitions load. The top level keeps an older value.
        for name in declared {
            let global = self.phase1_global(environment, name);
            if environment != "top-level" || self.engine.extract_value(global.resolve()).is_err() {
                self.engine.undefine_global(global.resolve());
            }
        }
        Ok(())
    }

    fn forget_declared(&mut self, environment: &str) {
        let Some(mut declared) = self.declared.remove(environment) else {
            return;
        };
        declared.retain(|name| {
            let global = self.phase1_global(environment, *name);
            self.engine.extract_value(global.resolve()).is_err()
        });
        if let Some(known) = self
            .transformers
            .phase1
            .write()
            .unwrap()
            .get_mut(environment)
        {
            known.retain(|name| !declared.contains(name));
        }
    }

    // Adds the macros of modules required for syntax for the environment's transformer code.
    // `renames` are the instance names of those modules, when they differ from the modules' own.
    pub(crate) fn add_phase1_macros(
        &mut self,
        environment: &str,
        macros: FxHashMap<InternedString, SteelMacro>,
        procedural: FxHashMap<InternedString, (String, InternedString)>,
        renames: Vec<(String, String)>,
    ) {
        self.phase1_macros
            .entry(environment.to_owned())
            .or_default()
            .extend(macros);
        self.phase1_procedural
            .entry(environment.to_owned())
            .or_default()
            .extend(procedural);
        // Requiring a module for syntax again gives it a new instance
        let known = self
            .phase1_renames
            .entry(environment.to_owned())
            .or_default();
        known.retain(|(from, _)| !renames.iter().any(|(new, _)| new == from));
        known.extend(renames);
    }

    // Forgets the instances of an environment and of environments that import from it, so
    // they are rebuilt from its new code
    fn forget_instances(&mut self, environment: &str, extending: bool) {
        let mut stale = vec![environment.to_owned()];

        // Only a recompile resets the top level's instances
        let reloaded = !extending
            && self
                .transformers
                .programs
                .read()
                .unwrap()
                .contains_key(environment);

        {
            let programs = self.transformers.programs.read().unwrap();
            let mut i = 0;

            while let Some(source) = stale.get(i).cloned() {
                for (env, program) in programs.iter() {
                    let imports_it = program.imports.iter().any(|import| {
                        import
                            .source
                            .as_ref()
                            .is_some_and(|(from, _)| *from == source)
                    });

                    if imports_it && !stale.contains(env) {
                        stale.push(env.clone());
                    }
                }

                i += 1;
            }
        }

        self.instances.retain(|(env, _), _| !stale.contains(env));

        // The top level's modules required for syntax are rebuilt with the new code
        if reloaded {
            self.compile_tags.remove("top-level");
        }
    }

    // The environment whose phase 1 variables the code of `environment` sees. Code with no
    // file, or in a program's file, sees the top level's.
    fn phase1_environment(&self, environment: &str) -> String {
        let phase1 = self.transformers.phase1.read().unwrap();

        if environment != "default" && phase1.contains_key(environment) {
            environment.to_owned()
        } else {
            "top-level".to_owned()
        }
    }

    // The globals for an environment's phase 1 variables
    fn phase1_variables(&self, environment: &str) -> FxHashMap<InternedString, InternedString> {
        let environment = self.phase1_environment(environment);

        self.transformers
            .phase1
            .read()
            .unwrap()
            .get(&environment)
            .into_iter()
            .flatten()
            .map(|name| (*name, self.phase1_global(&environment, *name)))
            .collect()
    }

    // The global for an environment's phase 1 variable. For an imported one it's the variable
    // of the instance it comes from.
    fn phase1_global(&self, environment: &str, name: InternedString) -> InternedString {
        self.phase1_aliases
            .get(environment)
            .and_then(|aliases| aliases.get(&name))
            .copied()
            .unwrap_or_else(|| phase1_variable(environment, name))
    }

    // Runs an expression as transformer code of the environment
    pub(crate) fn eval_phase1(
        &mut self,
        environment: &str,
        mut expr: ExprKind,
    ) -> Result<SteelVal> {
        self.expand_phase1(
            environment,
            core::slice::from_mut(&mut expr),
            &FxHashMap::default(),
            None,
        )?;
        let none = FxHashSet::default();
        crate::parser::expand_visitor::expand_with_kernel_defining(
            &mut expr,
            &FxHashMap::default(),
            crate::parser::expand_visitor::GlobalMap::Set(&none),
            crate::parser::expand_visitor::KernelExpander::in_environment(
                Some(&mut *self),
                crate::steel_vm::engine::ModuleContainer::default(),
                "default",
            ),
            false,
        )?;
        let renames = self.phase1_variables(environment);
        Phase1Expander {
            macros: &FxHashMap::default(),
            procedural: &FxHashMap::default(),
            kernel: None,
            renames: &renames,
            locals: vec![FxHashSet::default()],
            patterns: 0,
            pattern_scopes: Vec::new(),
            hiding: false,
            depth: 0,
        }
        .visit(&mut expr)?;
        Ok(self
            .engine
            .run_raw_program_from_exprs(vec![expr])?
            .pop()
            .unwrap_or(SteelVal::Void))
    }

    // Expands transformer code with the environment's macros from modules required for
    // syntax, and renames its phase 1 variables to their globals. `locals` are the variables
    // in scope in a body.
    fn expand_phase1(
        &mut self,
        environment: &str,
        exprs: &mut [ExprKind],
        renames: &FxHashMap<InternedString, InternedString>,
        locals: Option<FxHashSet<InternedString>>,
    ) -> Result<()> {
        // A program's code, from its file or not, uses what the top level requires for syntax
        let environment = if self.compiling.is_empty() {
            "top-level"
        } else {
            environment
        };

        let macros = self.phase1_macros.remove(environment).unwrap_or_default();
        let procedural = self
            .phase1_procedural
            .get(environment)
            .cloned()
            .unwrap_or_default();

        let mut result = Ok(());
        let body = locals.is_some();

        {
            let mut expander = Phase1Expander {
                macros: &macros,
                procedural: &procedural,
                kernel: Some(self),
                renames,
                locals: core::iter::once(FxHashSet::default())
                    .chain(locals)
                    .collect(),
                patterns: 0,
                pattern_scopes: Vec::new(),
                hiding: false,
                depth: 0,
            };

            if body {
                expander.bind_body_defines(exprs);
            }

            result = exprs.iter_mut().try_for_each(|expr| expander.visit(expr));
        }

        if !macros.is_empty() {
            self.phase1_macros.insert(environment.to_owned(), macros);
        }

        result?;

        rename_introduced_binders(exprs, !body);
        rename_core_spelled_binders(exprs, !body);

        if let Some(prefixes) = self.phase1_renames.get(environment) {
            if !prefixes.is_empty() {
                for expr in exprs.iter_mut() {
                    RenameInstance { prefixes }.visit(expr);
                }
            }
        }

        Ok(())
    }

    // The transformer environment that expands the macros of `environment` for the module
    // being compiled. A module other than the defining one gets its own instance.
    fn instance_of(&mut self, environment: &str) -> Result<String> {
        let user = self.user();

        if environment == user {
            return Ok(environment.to_owned());
        }

        let key = (environment.to_owned(), user.clone());

        if let Some(name) = self.instances.get(&key) {
            return Ok(name.clone());
        }

        // With no state at phase 1, every module can use the defining module's macros. Decided
        // before taking a copy of the program, which most calls don't need.
        let is_defmacro = |x: &ExprKind| x.list().and_then(|l| l.first_ident()) == Some(&*DEFMACRO);
        let program = {
            let programs = self.transformers.programs.read().unwrap();
            match programs.get(environment) {
                Some(program)
                    if !(program.for_syntax.is_empty()
                        && program.imports.is_empty()
                        && program.forms.iter().all(is_defmacro)) =>
                {
                    program.clone()
                }
                _ => return Ok(environment.to_owned()),
            }
        };

        // The variables it imports come from the instances the same module gets
        let mut imported = FxHashMap::default();

        for import in &program.imports {
            if let (Some((source, name)), Some(global)) =
                (&import.source, program.imported.get(&import.local))
            {
                let instance = self.instance_of(source)?;
                imported.insert(*global, phase1_variable(&instance, *name));
            }
        }

        // Tag for the module being compiled's copies of the modules this transformer code
        // requires
        let tag = match self.compile_tags.get(&user) {
            Some(tag) => tag.clone(),
            None => {
                self.instance_count += 1;
                let tag = format!("#instance-{}", self.instance_count);
                self.compile_tags.insert(user.clone(), tag.clone());
                tag
            }
        };

        // If the module being compiled requires a module for syntax itself, its own copy is used
        let own_prefixes: Vec<String> = self
            .transformers
            .programs
            .read()
            .unwrap()
            .get(&user)
            .map(|x| x.for_syntax_prefixes.clone())
            .unwrap_or_default();
        let own_renames = self.phase1_renames.get(&user).cloned().unwrap_or_default();

        let prefixes: Vec<(String, String)> = program
            .for_syntax_prefixes
            .iter()
            .map(|prefix| {
                if let Some((_, renamed)) = own_renames.iter().find(|(from, _)| from == prefix) {
                    return (prefix.clone(), renamed.clone());
                }

                if own_prefixes.contains(prefix) {
                    return (prefix.clone(), prefix.clone());
                }

                let renamed =
                    prefix.replacen(MANGLER_SEPARATOR, &format!("{tag}{MANGLER_SEPARATOR}"), 1);
                (prefix.clone(), renamed)
            })
            .collect();

        let name = format!("{environment}@{user}");
        let value = instance_value(&name);

        // The instance gets its own globals for its phase 1 variables
        let mut prefixes = prefixes;
        prefixes.push((
            phase1_variable(environment, "".into()).to_string(),
            phase1_variable(&name, "".into()).to_string(),
        ));

        let mut code = program.for_syntax.clone();
        code.extend(instance_code(environment, &name, &value, &program));

        for expr in code.iter_mut() {
            RenameExactly { names: &imported }.visit(expr);
            RenameInstance {
                prefixes: &prefixes,
            }
            .visit(expr);
        }

        // Skip modules that another instance for the same compile already ran
        code.retain(|expr| {
            module_table_defined_by(expr).map_or(true, |table| !self.defines(&table))
        });

        code.extend([
            expr_list![
                ExprKind::ident("#%define"),
                ExprKind::ident(&transformers_global(&name)),
                expr_list![
                    ExprKind::ident("hash-ref"),
                    ExprKind::ident(&value),
                    quoted("macros".into()),
                ],
            ],
            expr_list![
                ExprKind::ident("#%define"),
                ExprKind::ident(&phase1_table(&name)),
                expr_list![
                    ExprKind::ident("hash-ref"),
                    ExprKind::ident(&value),
                    quoted("phase1".into()),
                ],
            ],
        ]);

        self.engine.run_raw_program_from_exprs(code)?;

        self.instances.insert(key, name.clone());

        Ok(name)
    }

    // Expands the transformer of a `define-syntax`, which is code for the phase its macro
    // runs at
    fn expand_transformer_code(&mut self, environment: &str, expr: &mut ExprKind) -> Result<()> {
        let ExprKind::List(l) = expr else {
            return Ok(());
        };

        let mut params = FxHashSet::default();

        let start = match l.args.get(1) {
            Some(ExprKind::List(f)) => {
                params.extend(f.args.iter().skip(1).filter_map(ExprKind::atom_identifier));
                2
            }
            _ => {
                let rules = l.args.get(2).and_then(ExprKind::list).is_some_and(|x| {
                    x.first_ident()
                        .is_some_and(|x| x.resolve() == "syntax-rules")
                        || x.is_syntax_rules()
                });

                if rules {
                    return Ok(());
                }

                2
            }
        };

        let renames = self.phase1_variables(environment);

        let body = l.args.get_mut(start..).unwrap_or_default();
        self.expand_phase1(environment, body, &renames, Some(params))
    }

    // Makes a module of the host available to transformer code
    pub(crate) fn share_module(&mut self, module: &BuiltInModule) {
        let name = module.name();

        if self.engine.has_module(name.as_ref()) {
            return;
        }

        // A builtin module as the kernel's capabilities have it; the host's own are its call
        let module = crate::steel_vm::sandbox::restricted(module, self.capabilities)
            .unwrap_or_else(|| module.clone());
        self.engine.register_module(module);
    }

    // Runs module code at phase 1. `shared` are the modules it instantiates for everyone.
    pub(crate) fn instantiate(&mut self, code: Vec<ExprKind>, shared: Vec<PathBuf>) -> Result<()> {
        self.engine.run_raw_program_from_exprs(code)?;
        self.shared_instances.extend(shared);
        Ok(())
    }

    // Whether the environment's transformer code has a phase 1 binding of this name
    pub(crate) fn defines_for_syntax(&self, environment: &str, name: &InternedString) -> bool {
        self.transformers
            .phase1
            .read()
            .unwrap()
            .get(environment)
            .is_some_and(|names| names.contains(name))
    }

    // Whether the environment defines procedural macros
    pub(crate) fn has_procedural_macros(&self, environment: &str) -> bool {
        self.transformers
            .set
            .read()
            .unwrap()
            .contains_key(environment)
    }

    pub fn exported_defmacros(&self, environment: &str) -> Option<FxHashSet<InternedString>> {
        self.transformers
            .set
            .read()
            .unwrap()
            .get(environment)
            .cloned()
    }

    // A definition at the top level replaces a macro of its name for what comes after it
    pub(crate) fn forget_macro(&mut self, environment: &str, name: &InternedString) {
        let mut set = self.transformers.set.write().unwrap();

        if let Some(macros) = set.get_mut(environment) {
            macros.remove(name);
        }

        // The repl's macros are in the default environment
        if !self.builtin_macros.contains(name) {
            if let Some(macros) = set.get_mut("default") {
                macros.remove(name);
            }
        }
    }

    pub(crate) fn is_local_macro(&self, name: &InternedString) -> bool {
        self.local_macros.contains_key(name)
    }

    // Whether the template that wrote a use with these scopes also wrote the macro's definition
    pub(crate) fn defined_by_template_of(
        &self,
        name: &InternedString,
        scopes: steel_parser::scopes::ScopeSetId,
    ) -> bool {
        self.macro_scopes.get(name).is_some_and(|defined| {
            let introductions = defined.introductions();
            !introductions.is_empty() && introductions.is_subset(&scopes)
        })
    }

    pub(crate) fn define_macro_scopes(
        &mut self,
        name: InternedString,
        scopes: steel_parser::scopes::ScopeSetId,
    ) {
        self.macro_scopes.insert(name, scopes);
    }

    pub(crate) fn define_local_macro(
        &mut self,
        name: InternedString,
        scopes: steel_parser::scopes::ScopeSetId,
    ) {
        self.local_macros.insert(name, LocalCaptures { scopes });
    }

    pub(crate) fn add_macro_module(&mut self, prefix: CompactString, module: MacroModule) {
        self.macro_modules.insert(prefix, module);
    }

    // Looks up a module's macro by its prefixed name, as the module's templates write it
    fn prefixed_macro(&self, name: &InternedString) -> Option<(&MacroModule, InternedString)> {
        let resolved = name.resolve();
        let end = resolved
            .starts_with(MANGLER_PREFIX)
            .then(|| resolved.find(MANGLER_SEPARATOR))
            .flatten()
            .map(|i| i + MANGLER_SEPARATOR.len())?;
        let local = InternedString::try_get(&resolved[end..])?;
        let module = self.macro_modules.get(&resolved[..end])?;
        Some((module, local))
    }

    // Whether the name is a module's procedural macro under its prefixed name
    pub(crate) fn names_prefixed_procedural(&self, name: &InternedString) -> bool {
        self.prefixed_macro(name)
            .is_some_and(|(module, local)| module.procedural.contains_key(&local))
    }

    pub(crate) fn expand_prefixed_macro(
        &mut self,
        name: &InternedString,
        l: &mut super::ast::List,
        environment: Option<&str>,
        kind: crate::parser::expand_visitor::UseKind,
    ) -> Result<Option<ExprKind>> {
        let _accepting = spec_requests::accepting(false);
        self.expand_prefixed_macro_suspending(name, l, environment, kind)?
            .map(Expansion::done)
            .transpose()
    }

    pub(crate) fn expand_prefixed_macro_suspending(
        &mut self,
        name: &InternedString,
        l: &mut super::ast::List,
        environment: Option<&str>,
        kind: crate::parser::expand_visitor::UseKind,
    ) -> Result<Option<Expansion>> {
        use crate::parser::expand_visitor::UseKind;
        let resolved = name.resolve();

        let Some(end) = resolved
            .starts_with(MANGLER_PREFIX)
            .then(|| resolved.find(MANGLER_SEPARATOR))
            .flatten()
            .map(|i| i + MANGLER_SEPARATOR.len())
        else {
            return Ok(None);
        };

        let Some(local) = InternedString::try_get(&resolved[end..]) else {
            return Ok(None);
        };

        let Some(module) = self.macro_modules.get(&resolved[..end]) else {
            return Ok(None);
        };

        // A module's code refers to its own definitions by its prefix, never to a macro that
        // one of its functions defines
        if self.local_macros.contains_key(&local) && !module.rules.contains_key(&local) {
            return Ok(None);
        }

        // As a bare identifier or in a `set!`, only a procedural macro expands, and a `set!`
        // only for a set! transformer
        if kind != UseKind::Form {
            let Some((environment, name)) = module.procedural.get(&local).cloned() else {
                return Ok(None);
            };
            if kind == UseKind::Set && !self.is_set_transformer(&name) {
                return Ok(None);
            }
            let input = crate::parser::expand_visitor::use_input(l, kind == UseKind::Identifier);
            return self
                .expand_in_environment_suspending(&name, input, &environment)
                .map(Some);
        }

        if let Some(m) = module.rules.get(&local) {
            let span = l
                .first()
                .and_then(ExprKind::atom_syntax_object)
                .map(|x| x.span);
            let list = core::mem::replace(l, super::ast::List::new(ThinVec::new()));

            let (expanded, introduction) = m.expand_marked(
                list,
                span.unwrap_or_default(),
                &Default::default(),
                GlobalMap::Set(&module.mangler.globals),
            )?;

            if environment.is_some_and(|environment| environment != module.environment) {
                crate::parser::expand_visitor::record_foreign(introduction);
            }

            return Ok(Some(Expansion::Done(expanded)));
        }

        let Some((environment, name)) = module.procedural.get(&local).cloned() else {
            return Ok(None);
        };

        let expr = ExprKind::List(core::mem::replace(l, super::ast::List::new(ThinVec::new())));

        self.expand_in_environment_suspending(&name, expr, &environment)
            .map(Some)
    }

    // Expands a use of a procedural macro in its defining environment, so what it introduces
    // gets its module's names
    fn expand_in_environment(
        &mut self,
        name: &InternedString,
        expr: ExprKind,
        environment: &str,
    ) -> Result<ExprKind> {
        let _accepting = spec_requests::accepting(false);
        self.expand_in_environment_suspending(name, expr, environment)?
            .done()
    }

    fn expand_in_environment_suspending(
        &mut self,
        name: &InternedString,
        expr: ExprKind,
        environment: &str,
    ) -> Result<Expansion> {
        let prefix = self
            .macro_modules
            .iter()
            .find(|(_, x)| x.environment == environment)
            .map(|(prefix, _)| prefix.clone());
        self.with_defining(prefix, |kernel, mangler| {
            kernel.expand_syntax_object_suspending(name, expr, environment, mangler)
        })
    }

    // Runs `f` with the mangler of the macro module of this prefix, taken out of the table
    // meanwhile. A suspension resumes with it again.
    fn with_defining(
        &mut self,
        prefix: Option<CompactString>,
        f: impl FnOnce(&mut Self, Option<&mut NameMangler>) -> Result<Expansion>,
    ) -> Result<Expansion> {
        let mut defining = prefix
            .as_ref()
            .and_then(|prefix| self.macro_modules.remove(prefix));

        let result = f(self, defining.as_mut().map(|x| &mut x.mangler));

        let found = defining.is_some();
        if let (Some(prefix), Some(defining)) = (prefix.clone(), defining) {
            self.macro_modules.insert(prefix, defining);
        }

        match result {
            Ok(Expansion::Suspended(mut suspension)) if found => {
                suspension.prefix = prefix;
                Ok(Expansion::Suspended(suspension))
            }
            other => other,
        }
    }

    /// Goes on with a transformer that asked, given the answer. `mangler` is what the
    /// expansion it suspended was given.
    pub(crate) fn resume(
        &mut self,
        suspension: Box<Suspension>,
        answer: Result<SteelVal>,
        mangler: Option<&mut NameMangler>,
    ) -> Result<Expansion> {
        match suspension.prefix.clone() {
            Some(prefix) => self.with_defining(Some(prefix), |kernel, mangler| {
                kernel.resume_transformer(suspension, answer, mangler)
            }),
            None => self.resume_transformer(suspension, answer, mangler),
        }
    }

    fn resume_transformer(
        &mut self,
        suspension: Box<Suspension>,
        answer: Result<SteelVal>,
        mangler: Option<&mut NameMangler>,
    ) -> Result<Expansion> {
        let Suspension {
            continuation,
            mut finish,
            ..
        } = *suspension;
        let answer = spec_requests::resume_value(answer)?;
        // Looked up first: only `finish_expansion` pops the input
        let resume = self.engine.extract_value("#%resume-transformer")?;
        let input = finish.input.take().unwrap();
        MACRO_INPUTS.with(|x| x.borrow_mut().push(input));
        // Rooted by the call's arguments from here
        let continuation = continuation.value().clone();
        let result = self.call_transformer(
            resume,
            vec![continuation, answer],
            &finish.environment,
            true,
        );
        self.finish_expansion(result, finish, mangler)
    }

    // Calls a transformer, with its syntax-case literals referring to names in the module that
    // defines it
    fn call_transformer(
        &mut self,
        function: SteelVal,
        mut args: Vec<SteelVal>,
        environment: &str,
        suspendable: bool,
    ) -> Result<SteelVal> {
        crate::limits::check_scopes()?;
        let literals = crate::parser::expand_visitor::LiteralModule::set(Some(environment.into()));
        let can_ask = spec_requests::suspendable(suspendable);
        let result = self
            .engine
            .call_function_with_args_from_mut_slice(function, &mut args);
        drop(can_ask);
        drop(literals);
        result
    }

    // Whether the environment defines a procedural macro of this name itself
    pub(crate) fn has_own_macro(&self, environment: &str, ident: &InternedString) -> bool {
        let set = self.transformers.set.read().unwrap();

        // Top level macros defined after the first input live in the default environment,
        // along with the kernel's own
        set.get(environment).is_some_and(|x| x.contains(ident))
            || environment == "top-level"
                && !self.builtin_macros.contains(ident)
                && set.get("default").is_some_and(|x| x.contains(ident))
    }

    // The procedural macros the environment defines itself
    pub(crate) fn procedural_names(&self, environment: &str) -> FxHashSet<InternedString> {
        let set = self.transformers.set.read().unwrap();
        let mut names: FxHashSet<InternedString> = set
            .get(environment)
            .into_iter()
            .flatten()
            .copied()
            .collect();

        if environment == "top-level" {
            names.extend(
                set.get("default")
                    .into_iter()
                    .flatten()
                    .filter(|x| !self.builtin_macros.contains(*x))
                    .copied(),
            );
        }

        names
    }

    // Whether a required module's macro introduced a name with these scopes
    pub(crate) fn is_foreign(&self, scopes: &steel_parser::scopes::ScopeSetId) -> bool {
        crate::parser::expand_visitor::is_foreign(scopes)
    }

    // Whether the macro of this name handles a `set!` of it
    pub(crate) fn is_set_transformer(&self, ident: &InternedString) -> bool {
        self.transformers
            .set_transformers
            .read()
            .unwrap()
            .contains(ident)
    }

    // Whether any environment has had a procedural macro of this name
    pub(crate) fn may_have_macro(&self, ident: &InternedString) -> bool {
        self.transformers.names.read().unwrap().contains(ident)
    }

    pub fn contains_syntax_object_macro(
        &self,
        ident: &InternedString,
        environment: Option<&str>,
    ) -> bool {
        if let Some(environment) = environment {
            // TODO: Come back to this - but we really just
            // want a chain of environment that we've added to
            // transformers
            let base_environment = self
                .transformers
                .set
                .read()
                .unwrap()
                .get(environment)
                .map(|x| x.contains(ident))
                .unwrap_or_default();

            base_environment
                || self
                    .transformers
                    .set
                    .read()
                    .unwrap()
                    .get("default")
                    .map(|x| x.contains(ident))
                    .unwrap_or_default()
        } else {
            self.transformers
                .set
                .read()
                .unwrap()
                .get("default")
                .map(|x| x.contains(ident))
                .unwrap_or_default()
        }
    }

    pub fn call_function(&mut self, ident: &InternedString, args: &[SteelVal]) -> Result<SteelVal> {
        let function = self.engine.extract_value(ident.resolve())?;

        self.engine.call_function_with_args(function, args.to_vec())
    }

    // A module's macros use `mangler` to give the identifiers they introduce the module's names
    pub(crate) fn expand_syntax_object(
        &mut self,
        ident: &InternedString,
        expr: ExprKind,
        environment: &str,
        mangler: Option<&mut NameMangler>,
    ) -> Result<ExprKind> {
        let _accepting = spec_requests::accepting(false);
        self.expand_syntax_object_suspending(ident, expr, environment, mangler)?
            .done()
    }

    /// Like `expand_syntax_object`, but a transformer that asks the compiler something waits
    /// for the answer, if the expander calling can answer it (`spec_requests`)
    pub(crate) fn expand_syntax_object_suspending(
        &mut self,
        ident: &InternedString,
        mut expr: ExprKind,
        environment: &str,
        mangler: Option<&mut NameMangler>,
    ) -> Result<Expansion> {
        // Only this transformer can wait, not ones that expanding its code calls
        let suspendable = spec_requests::take_accepting();

        // The input gets a use-site scope before the transformer sees it, to tell what the use
        // wrote from what the templates write
        let use_site = steel_parser::scopes::Scope::fresh_use_site();
        {
            // Literals too, since `datum->syntax` can use them as context
            struct UseSite(steel_parser::scopes::Scope);
            impl VisitorMutRefUnit for UseSite {
                fn visit_vector(&mut self, v: &mut crate::parser::ast::Vector) {
                    for expr in v.args.iter_mut() {
                        self.visit(expr);
                    }
                }

                fn visit_atom(&mut self, a: &mut Atom) {
                    a.syn.scopes = a.syn.scopes.add(self.0);
                }
            }
            UseSite(use_site).visit(&mut expr);
        }

        let span = get_span(&expr);
        // Where the macro's name is written, which output with no location of its own gets, as
        // a syntax-rules template's atoms do
        let head_span = match &expr {
            ExprKind::List(l) => l
                .first()
                .and_then(|x| x.atom_syntax_object())
                .map(|x| x.span),
            _ => None,
        }
        .filter(|x| x.source_id().is_some())
        .unwrap_or(span);

        let mut expr = expr;

        if ident.resolve() == "define-syntax" {
            // A define-syntax that another module's template wrote is that module's phase 1 code
            let written_in = match &expr {
                ExprKind::List(l) => crate::parser::expand_visitor::definition_scopes(l)
                    .modules()
                    .into_iter()
                    .filter(|x| *x != steel_parser::scopes::Scope::prelude())
                    .filter_map(|x| x.module_name())
                    .find(|x| {
                        x != environment && self.transformers.phase1.read().unwrap().contains_key(x)
                    }),
                _ => None,
            };
            self.expand_transformer_code(written_in.as_deref().unwrap_or(environment), &mut expr)?;
        }

        let syntax_objects =
            super::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(expr)?;

        let mut in_environment = false;

        let instance;

        // The transformer comes from the module's instance for the module being compiled. Its
        // literals and what it introduces are still the defining module's.
        let instance_environment = if environment == "default" {
            environment
        } else {
            instance = self.instance_of(environment)?;
            instance.as_str()
        };

        let function = if environment == "default" {
            // TODO: This actually needs to go through the proper resolution process,
            // probably some sort of transformer map.
            self.engine.extract_value(ident.resolve())?
        } else {
            // Check if there is anything to expand in this environment
            if let Ok(SteelVal::HashMapV(map)) = self
                .engine
                .extract_value(&transformers_global(instance_environment))
            {
                if let Some(func) = map.get(&SteelVal::SymbolV(ident.resolve().to_string().into()))
                {
                    in_environment = true;
                    func.clone()
                } else {
                    self.engine.extract_value(ident.resolve())?
                }
            } else {
                self.engine.extract_value(ident.resolve())?
            }
        };

        let use_scopes = match &syntax_objects {
            SteelVal::SyntaxObject(syntax) => match &syntax.syntax {
                SteelVal::ListV(items) => match items.iter().next() {
                    Some(SteelVal::SyntaxObject(head)) => head.scopes(),
                    _ => syntax.scopes(),
                },
                _ => syntax.scopes(),
            },
            _ => steel_parser::scopes::ScopeSetId::EMPTY,
        };

        // The input's lists get the use's scopes like its atoms, since `datum->syntax` can use
        // them as context
        let syntax_objects = crate::rvals::with_list_scopes(&syntax_objects, &use_scopes, use_site);

        // Looked up first: only `finish_expansion` pops the input
        let run = if suspendable {
            Some(self.engine.extract_value("#%run-transformer")?)
        } else {
            None
        };

        MACRO_INPUTS.with(|x| {
            x.borrow_mut().push(MacroInput {
                use_site,
                hygienic: false,
                use_scopes,
            })
        });

        let result = match run {
            Some(run) => {
                self.call_transformer(run, vec![function, syntax_objects], environment, true)
            }
            None => self.call_transformer(function, vec![syntax_objects], environment, false),
        };

        let finish = Finish {
            ident: *ident,
            span,
            head_span,
            use_site,
            in_environment,
            environment: environment.to_string(),
            input: None,
        };
        self.finish_expansion(result, finish, mangler)
    }

    // What a transformer's call gave: its output, made ready for the expander, or a request
    fn finish_expansion(
        &mut self,
        result: Result<SteelVal>,
        mut finish: Finish,
        mangler: Option<&mut NameMangler>,
    ) -> Result<Expansion> {
        let mut input = MACRO_INPUTS.with(|x| x.borrow_mut().pop()).unwrap();

        // A request whose escape failed, and was caught, is left behind: the transformer
        // returned normally
        let request = spec_requests::take_suspended()
            .filter(|_| matches!(result, Ok(SteelVal::ContinuationFunction(_))));
        if let Some(request) = request {
            // Only Rust holds it while it waits, so a collection the answer runs has to
            // see what its stack refers to
            let continuation = result?.as_rooted();
            finish.input = Some(input);
            return Ok(Expansion::Suspended(Box::new(Suspension {
                request,
                continuation,
                finish,
                prefix: None,
            })));
        }

        let Finish {
            ident,
            span,
            head_span,
            use_site,
            in_environment,
            environment,
            ..
        } = finish;
        let ident = &ident;
        let environment = environment.as_str();

        // Keep the macro's span when it points inside the use
        let result = result.map_err(|x| match x.span() {
            Some(at)
                if at.source_id() == span.source_id()
                    && at.start() >= span.start()
                    && at.end() <= span.end() =>
            {
                x
            }
            _ => x.set_span(span),
        })?;

        // Syntax the macro made, by a template or `datum->syntax`, is hygienic as in Racket,
        // whether or not syntax-case took its input apart. Plain data, like a defmacro returns,
        // means what it does at the use site.
        if let SteelVal::SyntaxObject(_) = result {
            input.hygienic = true;
        }

        // This shouldn't be lowering all the way. It should just be back to list right?
        let mut res = TryFromSteelValVisitorForExprKind::root(&result);

        if let Ok(expr) = &mut res {
            super::tryfrom_visitor::syntax_rules_as_lists(expr);
        }

        if let Ok(expr) = &mut res {
            // Output with no location is reported at the use site
            struct UseSite(steel_parser::span::Span);

            impl VisitorMutRefUnit for UseSite {
                fn visit_vector(&mut self, v: &mut crate::parser::ast::Vector) {
                    for expr in v.args.iter_mut() {
                        self.visit(expr);
                    }
                }

                fn visit_atom(&mut self, a: &mut Atom) {
                    if a.syn.span.source_id().is_none() {
                        a.syn.span = self.0;
                    }
                }
            }

            UseSite(head_span).visit(expr);

            // Free names of a macro defined outside any function refer to globals
            let captures = self.local_macros.get(ident).cloned();
            let local = captures.is_some();
            let captures = captures.or_else(|| {
                self.macro_scopes.get(ident).map(|scopes| LocalCaptures {
                    scopes: scopes.clone(),
                })
            });

            let introduction = steel_parser::scopes::Scope::fresh_introduction();

            // Expanded for another module's code
            if mangler.is_some() {
                crate::parser::expand_visitor::record_foreign(introduction);
            }

            crate::parser::expand_visitor::made_use_site(Some(use_site));

            Introduced {
                input: &input,
                defined: FxHashSet::default(),
                mangler: mangler.filter(|_| in_environment),
                quoted: 0,
                spec: 0,
                local,
                captures: captures.unwrap_or_default(),
                scope: introduction,
                module: (!local).then(|| steel_parser::scopes::Scope::module(environment)),
            }
            .resolve(expr);
        }

        res.map(Expansion::Done)
    }
}

/// A transformer waiting for the compiler's answer to what it asked
pub(crate) struct Suspension {
    pub(crate) request: SpecRequest,
    continuation: crate::values::closed::RootedSteelVal,
    finish: Finish,
    // The macro module whose mangler finishing it uses, when it's taken from the kernel's table
    prefix: Option<CompactString>,
}

// What finishing an expansion needs from before its transformer ran
struct Finish {
    ident: InternedString,
    span: steel_parser::span::Span,
    head_span: steel_parser::span::Span,
    use_site: steel_parser::scopes::Scope,
    in_environment: bool,
    environment: String,
    // While it waits
    input: Option<MacroInput>,
}

pub(crate) enum Expansion {
    Done(ExprKind),
    Suspended(Box<Suspension>),
}

impl Expansion {
    // For callers that can't answer: they don't let transformers ask
    fn done(self) -> Result<ExprKind> {
        match self {
            Expansion::Done(expr) => Ok(expr),
            Expansion::Suspended(_) => {
                stop!(Generic => "a transformer asked the compiler where it can't answer")
            }
        }
    }
}

// Runs a template with these left out of the pattern's bindings, so they stay as written
fn without_pattern_variables(template: ExprKind, names: &[InternedString]) -> ExprKind {
    let call = |args: ThinVec<ExprKind>| ExprKind::List(super::ast::List::new(args));
    let mut bindings = call(thin_vec![ExprKind::ident("#%syntax-bindings")]);
    for name in names {
        bindings = call(thin_vec![
            ExprKind::ident("#%prim.hash-remove"),
            bindings,
            ExprKind::Quote(Box::new(Quote::new(
                ExprKind::ident(name.resolve()),
                SyntaxObject::default(Datum::Quote),
            ))),
        ]);
    }
    call(thin_vec![
        ExprKind::ident("parameterize"),
        call(thin_vec![call(thin_vec![
            ExprKind::ident("#%syntax-bindings"),
            bindings
        ])]),
        template,
    ])
}

#[cfg(test)]
impl Kernel {
    /// What `save` leaves out
    pub(crate) fn unsaved_state(&self) -> Vec<(&'static str, String)> {
        vec![("compiling", format!("{:?}", self.compiling))]
    }
}

impl Kernel {
    /// The phase-1 environments' macros, the kernel's tables, and its engine
    /// (memory_report.rs)
    pub(crate) fn report(&self, r: &mut crate::memory_report::Reporter) {
        r.scope("phase1-macros", |r| {
            for (environment, macros) in &self.phase1_macros {
                r.macros(environment, macros.values());
            }
        });
        r.owned("transformers", &self.transformers);
        r.owned("macro-modules", &self.macro_modules);
        r.owned("instances", &self.instances);
        r.owned("declared", &self.declared);
        r.owned("phase1-renames", &self.phase1_renames);
        r.scope("engine", |r| self.engine.virtual_machine.report(r));
    }
}
