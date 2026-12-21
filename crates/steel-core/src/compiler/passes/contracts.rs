use std::path::PathBuf;

use compact_str::CompactString;
use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::ast::{Atom, Define, If, LambdaFunction, Let, List, Quote, Set};
use steel_parser::tokens::Datum;
use thin_vec::ThinVec;

use crate::compiler::modules::{CompiledModule, MODULE_PREFIX};
use crate::parser::ast::ExprKind;
use crate::parser::interner::InternedString;
use crate::parser::parser::{Sources, SyntaxObject, SyntaxObjectId};
use crate::parser::span::Span;

use core::cell::Cell;

use crate::parser::tryfrom_visitor::TryFromExprKindForSteelVal;
use crate::rvals::{IntoSteelVal, SteelVal};

use super::analysis::Analysis;
use super::purity::{pure_functions, ConstantBuiltins};
use super::types::{ContractTypes, ContractedCall, Ty, TypeInfo};
use super::{VisitorMutRefUnit, VisitorMutUnit};

/// The module that defines `bind/c` and the contract combinators.
const CONTRACT_MODULE: &str = "#%private/steel/contract";

/// Builtin predicates that test what kind of value their argument is. They take
/// one argument, never raise and have no effects, so checking one twice is the
/// same as checking it once.
const TYPE_PREDICATES: &[&str] = &[
    "boolean?",
    "bool?",
    "bytes?",
    "bytevector?",
    "char?",
    "complex?",
    "empty?",
    "exact-integer?",
    "fixnum?",
    "flat-vector?",
    "float?",
    "function?",
    "hash?",
    "immutable-vector?",
    "improper-pair?",
    "int?",
    "integer?",
    "list?",
    "mutable-vector?",
    "null?",
    "number?",
    "pair?",
    "procedure?",
    "rational?",
    "real?",
    "set?",
    "string?",
    "symbol?",
    "vector?",
    "void?",
];

/// Builtin predicates on numbers. Given something else they raise, the same
/// way wherever they are called.
const NUMBER_PREDICATES: &[&str] = &["even?", "negative?", "odd?", "positive?", "zero?"];

/// The contract module's comparisons, like `(</c n)`, with the builtin each calls.
const COMPARISONS: &[(&str, &str)] = &[
    ("</c", "#%prim.<"),
    (">/c", "#%prim.>"),
    ("<=/c", "#%prim.<="),
    (">=/c", "#%prim.>="),
];

/// How one value is checked against a contract.
enum Check {
    /// `any/c`, which every value satisfies.
    Nothing,
    /// A call to a builtin predicate.
    Predicate(InternedString),
    /// A builtin comparison of the value with an expression.
    Comparison(&'static str, ExprKind),
    /// `(and/c a b)`
    Both(Box<Check>, Box<Check>),
    /// `(or/c a b)`
    Either(Box<Check>, Box<Check>),
    /// `(listof a)`, with the contract module's function that tests a list
    Every(ExprKind, Box<Check>),
}

/// What an element of a list is called in the test of it
fn element() -> InternedString {
    "##contract-element".into()
}

impl Check {
    /// The test `value` has to pass, or `None` when every value does.
    fn test(&self, value: InternedString) -> Option<ExprKind> {
        match self {
            Check::Nothing => None,
            Check::Predicate(predicate) => {
                Some(list(vec![ExprKind::atom(*predicate), ExprKind::atom(value)]))
            }
            Check::Comparison(builtin, operand) => Some(list(vec![
                ExprKind::atom(*builtin),
                ExprKind::atom(value),
                operand.clone(),
            ])),
            Check::Both(first, second) => match (first.test(value), second.test(value)) {
                (Some(first), Some(second)) => {
                    Some(if_expr(first, second, ExprKind::bool_lit(false)))
                }
                (first, second) => first.or(second),
            },
            Check::Either(first, second) => Some(if_expr(
                first.test(value)?,
                ExprKind::bool_lit(true),
                second.test(value)?,
            )),
            Check::Every(list_of, each) => {
                let passes = each.test(element()).unwrap_or(ExprKind::bool_lit(true));
                let passes = ExprKind::LambdaFunction(Box::new(LambdaFunction::new(
                    ThinVec::from(vec![ExprKind::atom(element())]),
                    passes,
                    SyntaxObject::default(Datum::Lambda),
                )));
                Some(list(vec![list_of.clone(), passes, ExprKind::atom(value)]))
            }
        }
    }
}

/// What a comparison in a contract can compare with.
#[derive(Clone, Copy)]
enum Operands {
    /// A number written out. The contract is made once, so anything else
    /// would be computed once as well.
    Numbers,
    /// Any expression. The contract is made again for each call.
    Expressions,
}

/// A function provided with `(contract/out name contract)` is bound to the
/// result of `bind/c`, a closure the inliner can't see into. When the
/// contract is an `->/c` or an `->i` whose parts are all checks this pass can
/// write out, this binds it instead to a function that makes the checks
/// itself, and defined in the module so a call from another module can be
/// inlined. A failed check has `bind/c`'s function check again and report
/// it. The function is defined twice: once taking where the call is, for
/// the calls `check_contracted_calls` finds, and once for every other use,
/// which reports where the contract is. Returns whether anything changed.
///
/// A function defined with `define/contract` gets the same, in place of the
/// `set!` that gives it its contract.
pub fn specialize_flat_contracts(
    exprs: &mut Vec<ExprKind>,
    analysis: &Analysis,
    modules: &crate::HashMap<PathBuf, CompiledModule>,
) -> bool {
    let Some(mut exports) = ContractExports::of(modules) else {
        return false;
    };
    let mut assigned = FxHashMap::default();
    for expr in exprs.iter() {
        exports.collect_aliases(expr);
        AssignedNames(&mut assigned).visit(expr);
    }

    let mut located = LocateContracts {
        exports: &exports,
        changed: false,
    };
    for expr in exprs.iter_mut() {
        located.visit(expr);
    }

    let mut changed = located.changed;
    changed |= specialize_definitions(exprs, analysis, &exports, &assigned);
    // The builtins a predicate of a module's own can call
    let mut constants = None;
    for expr in exprs.iter_mut() {
        if let ExprKind::Begin(b) = expr {
            if binds_a_contract(&b.exprs, &exports) {
                let constants = constants
                    .get_or_insert_with(crate::steel_vm::primitives::constant_primitives);
                exports.take_predicates_of(&b.exprs, &assigned, constants);
            }
            changed |= specialize_module(&mut b.exprs, &exports, &assigned);
            changed |= specialize_definitions(&mut b.exprs, analysis, &exports, &assigned);
            exports.predicates = Predicates::Known(FxHashSet::default());
        }
    }
    changed
}

/// Whether `block`, the code of a module, gives a function a contract.
fn binds_a_contract(block: &[ExprKind], exports: &ContractExports) -> bool {
    struct Binds<'a>(&'a ContractExports, bool);
    impl VisitorMutUnit for Binds<'_> {
        fn visit_list(&mut self, l: &List) {
            self.1 |= l.first().is_some_and(|x| self.0.is(x, "bind/c"));
            if !self.1 {
                for expr in &l.args {
                    self.visit(expr);
                }
            }
        }
        // A contract given inside a function is not one this pass writes out
        fn visit_lambda_function(&mut self, _: &LambdaFunction) {}
    }
    let mut binds = Binds(exports, false);
    for expr in block {
        binds.visit(expr);
    }
    binds.1
}

/// Gives each `(bind/c contract f 'f)` where the contract was written, which
/// is where a violation is reported unless the call is known.
struct LocateContracts<'a> {
    exports: &'a ContractExports,
    changed: bool,
}

impl VisitorMutRefUnit for LocateContracts<'_> {
    fn visit_list(&mut self, l: &mut List) {
        for expr in l.args.iter_mut() {
            self.visit(expr);
        }
        let [head, contract, function, ExprKind::Quote(_)] = l.args.as_slice() else {
            return;
        };
        if !self.exports.is(head, "bind/c") {
            return;
        }
        let written = [contract, function]
            .map(crate::parser::span_visitor::get_span)
            .into_iter()
            .find(|span| span.source_id.is_some());
        if let Some(span) = written {
            l.args.push(quoted(span_datum(span)));
            self.changed = true;
        }
    }
}

fn quoted(datum: ExprKind) -> ExprKind {
    ExprKind::Quote(Box::new(Quote::new(
        datum,
        SyntaxObject::default(Datum::Quote),
    )))
}

/// `span` as the list a span is at run time
fn span_datum(span: Span) -> ExprKind {
    let number = |x: u32| ExprKind::integer_literal(x as isize, Span::default());
    list(vec![
        number(span.start),
        number(span.end),
        span.source_id
            .map_or(ExprKind::bool_lit(false), |source| number(source.0)),
    ])
}

/// What a call of a contracted function is reported with when it breaks the
/// contract: where to report it, and who made the call when that is known.
fn site(span: ExprKind, client: Option<String>) -> ExprKind {
    quoted(list(vec![
        span,
        client.map_or(ExprKind::bool_lit(false), ExprKind::string_lit),
    ]))
}

/// The parameter of the function that makes the checks for a known call
fn site_parameter() -> InternedString {
    "##contract-site".into()
}

/// The names the contract module's functions are bound to.
struct ContractExports {
    prefix: CompactString,
    // A module's own name for something the contract module provides
    aliases: FxHashMap<InternedString, InternedString>,
    predicates: Predicates,
}

/// The functions of the module being looked at that a check can call: its
/// own pure functions of one argument.
enum Predicates {
    Known(FxHashSet<InternedString>),
    /// Any name this pass left as one, when reading back what it wrote
    AsWritten,
}

/// The contract module's function that says whether a value is a list
/// whose elements all pass a test
const LIST_OF: &str = "#%list-of?";

impl ContractExports {
    /// `None` before the contract module is compiled.
    fn of(modules: &crate::HashMap<PathBuf, CompiledModule>) -> Option<Self> {
        let prefix = modules
            .iter()
            .find(|(name, _)| name.to_str() == Some(CONTRACT_MODULE))
            .map(|(_, module)| module.prefix())?;
        Some(ContractExports {
            prefix,
            aliases: FxHashMap::default(),
            predicates: Predicates::Known(FxHashSet::default()),
        })
    }

    /// Adds the names the modules in `expr` give what the contract module provides.
    fn collect_aliases(&mut self, expr: &ExprKind) {
        let module: InternedString = (CompactString::new(MODULE_PREFIX) + &self.prefix).into();
        collect_aliases(expr, module, &mut self.aliases);
    }

    /// Whether `expr` names the contract module's `export`.
    fn is(&self, expr: &ExprKind, export: &str) -> bool {
        let Some(name) = expr.atom_identifier() else {
            return false;
        };
        name.resolve()
            .strip_prefix(self.prefix.as_str())
            .is_some_and(|rest| rest == export)
            || self
                .aliases
                .get(name)
                .is_some_and(|x| x.resolve() == export)
    }

    fn name(&self, export: &str) -> ExprKind {
        ExprKind::atom(CompactString::new(&self.prefix) + export)
    }

    /// Whether `name` is one of the contract module's own
    fn provides(&self, name: &InternedString) -> bool {
        name.resolve().starts_with(self.prefix.as_str()) || self.aliases.contains_key(name)
    }

    /// Whether a check can call `name` as the predicate it was written as
    fn is_predicate(&self, name: &InternedString) -> bool {
        match &self.predicates {
            Predicates::Known(predicates) => predicates.contains(name),
            Predicates::AsWritten => true,
        }
    }

    /// Takes the pure functions of one argument that `block`, the code of a
    /// module, defines as the predicates a check can call.
    fn take_predicates_of(
        &mut self,
        block: &[ExprKind],
        assigned: &FxHashMap<InternedString, usize>,
        constants: &ConstantBuiltins,
    ) {
        let pure = pure_functions(block, assigned, constants);
        let unary = pure.into_iter().filter(|(_, function)| function.args.len() == 1);
        self.predicates = Predicates::Known(unary.map(|(name, _)| name).collect());
    }
}

/// `(define x (%proto-hash-get% <the contract module> 'name))`, at the top level
/// of a module.
fn collect_aliases(
    expr: &ExprKind,
    module: InternedString,
    aliases: &mut FxHashMap<InternedString, InternedString>,
) {
    match expr {
        ExprKind::Begin(b) => {
            for expr in &b.exprs {
                collect_aliases(expr, module, aliases);
            }
        }
        ExprKind::Define(d) => {
            let (Some(name), Some(body)) = (d.name.atom_identifier(), d.body.list()) else {
                return;
            };
            if let [head, from, ExprKind::Quote(q)] = body.args.as_slice() {
                if head
                    .atom_identifier()
                    .is_some_and(|x| x.resolve() == "%proto-hash-get%")
                    && from.atom_identifier() == Some(&module)
                {
                    if let Some(export) = q.expr.atom_identifier() {
                        aliases.insert(*name, *export);
                    }
                }
            }
        }
        _ => {}
    }
}

/// Every variable something assigns with `set!`, with how many times.
struct AssignedNames<'a>(&'a mut FxHashMap<InternedString, usize>);

impl VisitorMutUnit for AssignedNames<'_> {
    fn visit_set(&mut self, s: &Set) {
        if let Some(name) = s.variable.atom_identifier() {
            *self.0.entry(*name).or_default() += 1;
        }
        self.visit(&s.expr);
    }
}

/// `define/contract` leaves `(define f (lambda ...))` and, after it,
/// `(set! f (bind/c contract f 'f))`. When nothing else assigns `f`, this
/// defines the function under another name and `f` as the function that
/// checks the contract, so `f` is never assigned. The function's calls of
/// itself go to that other name: the contract is checked when something
/// else calls it, and a call of itself in tail position stays a jump.
fn specialize_definitions(
    exprs: &mut Vec<ExprKind>,
    analysis: &Analysis,
    exports: &ContractExports,
    assigned: &FxHashMap<InternedString, usize>,
) -> bool {
    let mut changed = false;
    let mut position = 0;
    while position < exprs.len() {
        let specialized = specialize_definition(exprs, position, analysis, exports, assigned);
        match specialized {
            Some(definitions) => {
                position += definitions.len();
                exprs.splice(position - definitions.len()..=position - definitions.len(), definitions);
                changed = true;
            }
            None => position += 1,
        }
    }
    changed
}

/// The definitions to put in place of `exprs[position]`, when it is the
/// `set!` of a `define/contract`. The function's own definition is renamed.
fn specialize_definition(
    exprs: &mut [ExprKind],
    position: usize,
    analysis: &Analysis,
    exports: &ContractExports,
    assigned: &FxHashMap<InternedString, usize>,
) -> Option<Vec<ExprKind>> {
    let (before, rest) = exprs.split_at_mut(position);
    let ExprKind::Set(set) = rest.first()? else {
        return None;
    };
    let name = *set.variable.atom_identifier()?;
    let bind = set.expr.list()?;
    if assigned.get(&name) != Some(&1) || bind.args.get(2)?.atom_identifier() != Some(&name) {
        return None;
    }
    let definition = before.iter_mut().rev().find_map(|expr| match expr {
        ExprKind::Define(d)
            if d.name.atom_identifier() == Some(&name)
                && matches!(d.body, ExprKind::LambdaFunction(_)) =>
        {
            Some(d)
        }
        _ => None,
    })?;

    let (names, function) = Names::of_definition(name);
    let definitions = checked_definitions(bind, &ExprKind::atom(function), &names, exports)?;
    let defined = definition.name.atom_syntax_object()?.syntax_object_id;
    RenameReferences {
        analysis,
        defined,
        to: function,
    }
    .visit(&mut definition.body);
    definition.name = ExprKind::atom(function);
    Some(definitions)
}

/// Renames the references to one definition.
struct RenameReferences<'a> {
    analysis: &'a Analysis,
    defined: SyntaxObjectId,
    to: InternedString,
}

impl super::VisitorMutRefUnit for RenameReferences<'_> {
    fn visit_atom(&mut self, a: &mut Atom) {
        let refers_here = self
            .analysis
            .get(&a.syn)
            .is_some_and(|x| x.refers_to == Some(self.defined));
        if refers_here {
            a.syn.ty = Datum::Identifier(self.to);
        }
    }
}

fn specialize_module(
    exprs: &mut Vec<ExprKind>,
    exports: &ContractExports,
    assigned: &FxHashMap<InternedString, usize>,
) -> bool {
    let Some(position) = exprs.iter().position(|expr| {
        matches!(expr, ExprKind::Define(d)
            if d.name.atom_identifier().is_some_and(|x| x.resolve().starts_with(MODULE_PREFIX)))
    }) else {
        return false;
    };

    let mut definitions = Vec::new();
    if let ExprKind::Define(d) = &mut exprs[position] {
        let ExprKind::List(hash) = &mut d.body else {
            return false;
        };
        if !hash
            .first_ident()
            .is_some_and(|x| x.resolve() == "%proto-hash%")
        {
            return false;
        }
        for value in hash.args.iter_mut().skip(2).step_by(2) {
            if let Some(specialized) = specialize(value, exports, assigned) {
                definitions.extend(specialized);
            }
        }
    }

    let changed = !definitions.is_empty();
    exprs.splice(position..position, definitions);
    changed
}

/// For `(bind/c contract f 'f)`, the definitions of a function that checks
/// the contract itself, replacing the expression with its name.
fn specialize(
    value: &mut ExprKind,
    exports: &ContractExports,
    assigned: &FxHashMap<InternedString, usize>,
) -> Option<Vec<ExprKind>> {
    let bind = value.list()?;
    let function = bind.args.get(2)?;
    let function_name = *function.atom_identifier()?;
    if assigned.contains_key(&function_name) {
        return None;
    }
    let names = Names::of(function_name);
    let definitions = match checked_definitions(bind, function, &names, exports) {
        Some(definitions) => definitions,
        // Defined by name all the same, so that a call of it can be found
        None if is_located_bind(bind, exports) => vec![define(names.checked, value.clone())],
        None => return None,
    };
    *value = ExprKind::atom(names.checked);
    Some(definitions)
}

/// Whether `bind` is a `(bind/c contract f 'f location)`
fn is_located_bind(bind: &List, exports: &ContractExports) -> bool {
    matches!(
        bind.args.as_slice(),
        [head, _, _, ExprKind::Quote(_), ExprKind::Quote(_)] if exports.is(head, "bind/c")
    )
}

/// For `bind`, a `(bind/c contract f 'f)`, the definitions of what `names`
/// has: the function `bind/c` makes for `function`, and one that checks the
/// contract itself and calls `function`.
fn checked_definitions(
    bind: &List,
    function: &ExprKind,
    names: &Names,
    exports: &ContractExports,
) -> Option<Vec<ExprKind>> {
    let [head, contract, _, name @ ExprKind::Quote(_), location @ ExprKind::Quote(_)] =
        bind.args.as_slice()
    else {
        return None;
    };
    let summary = ContractSummary::of(bind, function, names.slow, exports)?;
    let checking = |name: InternedString, site: ExprKind, leading: Vec<ExprKind>| {
        let (parameters, body) = summary.checking_function(exports, &site);
        let mut checking = define(
            name,
            ExprKind::LambdaFunction(Box::new(LambdaFunction::new(
                leading.into_iter().chain(parameters).collect(),
                body,
                SyntaxObject::default(Datum::Lambda),
            ))),
        );
        // The function can take keyword and optional arguments, which the rest of
        // the program has already had lowered
        crate::parser::expand_visitor::expand_keyword_arguments(&mut checking).ok()?;
        Some(checking)
    };
    // A call the compiler does not know of is reported where the contract is
    let checked = checking(names.checked, site(summary.location.clone(), None), Vec::new())?;
    let site = ExprKind::atom(site_parameter());
    let sited = checking(summary.sited(), site.clone(), vec![site])?;

    Some(vec![
        define(
            names.slow,
            list(vec![
                head.clone(),
                contract.clone(),
                function.clone(),
                name.clone(),
                location.clone(),
            ]),
        ),
        checked,
        sited,
        // Values the contract module looks up a function's contract on
        list(vec![
            exports.name("#%contract-attach"),
            ExprKind::atom(names.checked),
            ExprKind::atom(names.slow),
        ]),
    ])
}

const SLOW: &str = "##contract-slow";
const RAW: &str = "##contract-raw";
const SITED: &str = "##contract-at";

/// What the definitions for one contracted function are called.
struct Names {
    /// The function `bind/c` made
    slow: InternedString,
    /// The function that makes the checks itself
    checked: InternedString,
}

impl Names {
    /// For a function provided with `contract/out`
    fn of(function: InternedString) -> Self {
        Names {
            slow: format!("{}{SLOW}", function.resolve()).into(),
            checked: format!("{}##contracted", function.resolve()).into(),
        }
    }

    /// The function a `define/contract` of `name` leaves without its checks
    fn of_definition(name: InternedString) -> (Self, InternedString) {
        let names = Names {
            slow: format!("{}{SLOW}", name.resolve()).into(),
            checked: name,
        };
        (names, format!("{}{RAW}", name.resolve()).into())
    }

    /// The function that makes the checks, given the one `bind/c` made as
    /// `slow` for `function`
    fn checked_beside(slow: &str, function: &str) -> Option<InternedString> {
        let name = slow.strip_suffix(SLOW)?;
        Some(match function.strip_suffix(RAW) {
            Some(defined) if defined == name => name.into(),
            _ => format!("{name}##contracted").into(),
        })
    }
}

/// The result of a call, in the code that checks it
fn output() -> InternedString {
    "##contract-output".into()
}

fn parameter(index: usize) -> InternedString {
    format!("##contract-arg{index}").into()
}

/// A call of `function` with the parameters of a function of `arity`, after `leading`.
fn call_with_parameters(function: ExprKind, leading: Vec<ExprKind>, arity: usize) -> ExprKind {
    list(
        core::iter::once(function)
            .chain(leading)
            .chain((0..arity).map(|i| ExprKind::atom(parameter(i))))
            .collect(),
    )
}

/// `body` when each of `tests` passes, taken last to first, and `failed` otherwise.
fn guarded(tests: Vec<ExprKind>, body: ExprKind, failed: &ExprKind) -> ExprKind {
    tests
        .into_iter()
        .rev()
        .fold(body, |body, test| if_expr(test, body, failed.clone()))
}

/// The call of the function, with its result bound and put through `tests`.
/// Without any, it is left a tail call.
fn checked_call(call: ExprKind, tests: Vec<ExprKind>, violation: &ExprKind) -> ExprKind {
    if tests.is_empty() {
        return call;
    }
    ExprKind::Let(Box::new(Let::new(
        vec![(ExprKind::atom(output()), call)],
        guarded(tests, ExprKind::atom(output()), violation),
        SyntaxObject::default(Datum::Let),
    )))
}

/// One argument of a contracted function.
#[derive(Debug)]
struct Parameter {
    /// The keyword a call gives it by
    keyword: Option<ExprKind>,
    optional: bool,
}

/// What a test made before the function is called is of.
#[derive(Debug, Clone, Copy)]
enum Subject {
    Argument(usize),
    Precondition,
}

#[derive(Debug)]
struct ArgumentTest {
    subject: Subject,
    test: ExprKind,
    /// The contract as it was written
    contract: String,
}

/// What a contract this pass can write out asks of a call. The argument at
/// each position is named by `parameter`, and the result by `output`.
#[derive(Debug)]
pub(crate) struct ContractSummary {
    /// The function without its contract
    function: ExprKind,
    /// The function `bind/c` made, which reports a check that failed
    slow: InternedString,
    /// The span the contract was written at, as `span_datum` has it
    location: ExprKind,
    parameters: Vec<Parameter>,
    /// In the order they are made
    argument_tests: Vec<ArgumentTest>,
    result_tests: Vec<ExprKind>,
    /// The call that reports a result the tests refuse, without the site
    /// it takes after the function
    result_violation: ExprKind,
}

impl ContractSummary {
    /// For `bind`, a `(bind/c contract f 'f)` whose result is `slow`, with
    /// `function` as the function to call once the checks pass.
    fn of(
        bind: &List,
        function: &ExprKind,
        slow: InternedString,
        exports: &ContractExports,
    ) -> Option<Self> {
        let [head, contract, _, ExprKind::Quote(_), ExprKind::Quote(location)] =
            bind.args.as_slice()
        else {
            return None;
        };
        if !exports.is(head, "bind/c") {
            return None;
        }
        let contract = contract.list()?;
        let location = &location.expr;
        function_contract_checks(contract, function, slow, location, exports)
            .or_else(|| dependent_contract_checks(contract, function, slow, location, exports))
    }

    /// What a message calls the argument at `position`: its keyword, or
    /// its place among the ones given by position.
    fn argument_name(&self, position: usize) -> String {
        match &self.parameters[position].keyword {
            Some(keyword) => keyword.to_string(),
            None => {
                let before = &self.parameters[..position];
                (before.iter().filter(|x| x.keyword.is_none()).count() + 1).to_string()
            }
        }
    }

    /// The function that makes the checks for a call the compiler knows
    /// of. It takes the site of the call before the arguments.
    fn sited(&self) -> InternedString {
        let slow = self.slow.resolve();
        format!("{}{SITED}", slow.strip_suffix(SLOW).unwrap_or(slow)).into()
    }

    /// The call that reports a result the tests refuse, for a call at `site`
    fn result_violation_at(&self, site: &ExprKind) -> ExprKind {
        let mut violation = self.result_violation.clone();
        if let ExprKind::List(report) = &mut violation {
            report.args.insert(2, site.clone());
        }
        violation
    }

    /// The parameters and the body of a function that makes the checks,
    /// for calls at `site`
    fn checking_function(
        &self,
        exports: &ContractExports,
        site: &ExprKind,
    ) -> (Vec<ExprKind>, ExprKind) {
        let arguments = Arguments {
            parameters: &self.parameters,
            exports,
        };
        let body = checked_call(
            arguments.forwarded(&self.function, 0, Vec::new()),
            self.result_tests.clone(),
            &self.result_violation_at(site),
        );
        // A failed argument check has the function `bind/c` made check again and report it
        let failed = arguments.forwarded(
            &exports.name(ARGUMENT_VIOLATION),
            0,
            vec![ExprKind::atom(self.slow), site.clone()],
        );
        let tests = self.argument_tests.iter().map(|x| x.test.clone()).collect();
        (arguments.parameters(), guarded(tests, body, &failed))
    }
}

/// How the contract in `(make/c contract 'text)` was written.
fn contract_text(condition: &ExprKind) -> String {
    match condition.list().map(|x| x.args.as_slice()) {
        Some([_, _, ExprKind::Quote(text)]) => text.expr.to_string(),
        _ => condition.to_string(),
    }
}

/// The summary of `(make-function/c (make/c p 'p) ...)`.
fn function_contract_checks(
    contract: &List,
    function: &ExprKind,
    slow: InternedString,
    location: &ExprKind,
    exports: &ContractExports,
) -> Option<ContractSummary> {
    let (make_function, conditions) = contract.args.split_first()?;
    if !exports.is(make_function, "make-function/c") || conditions.is_empty() {
        return None;
    }
    let checks = conditions
        .iter()
        .map(|condition| check_of(condition, exports, Operands::Numbers))
        .collect::<Option<Vec<_>>>()?;
    let (result, arguments) = checks.split_last()?;

    Some(ContractSummary {
        function: function.clone(),
        slow,
        location: location.clone(),
        parameters: arguments
            .iter()
            .map(|_| Parameter {
                keyword: None,
                optional: false,
            })
            .collect(),
        argument_tests: arguments
            .iter()
            .zip(conditions)
            .enumerate()
            .filter_map(|(i, (check, condition))| {
                Some(ArgumentTest {
                    subject: Subject::Argument(i),
                    test: check.test(parameter(i))?,
                    contract: contract_text(condition),
                })
            })
            .collect(),
        result_tests: result.test(output()).into_iter().collect(),
        result_violation: list(vec![
            exports.name("#%contract-result-violation"),
            ExprKind::atom(slow),
            ExprKind::atom(output()),
        ]),
    })
}

/// One argument, the result or a condition of an `->i` contract, as
/// `(DependentPart 'name dependencies contract 'text #f keyword optional?)`.
struct Part<'a> {
    name: InternedString,
    /// The names the contract uses, each with what the function that makes
    /// the contract calls it
    dependencies: Vec<(InternedString, &'a ExprKind)>,
    /// The contract, or for a condition the expression that says whether the call is allowed
    contract: &'a ExprKind,
    /// The contract as it was written
    text: &'a ExprKind,
    operands: Operands,
    /// The keyword a call gives the argument by
    keyword: Option<&'a ExprKind>,
    optional: bool,
}

fn is_false(expr: &ExprKind) -> bool {
    expr.atom_syntax_object()
        .is_some_and(|x| matches!(x.ty, Datum::BooleanLiteral(false)))
}

/// The keyword in `(keyword-argument 'keyword keyword)`, or `None` inside for `#f`.
fn keyword_of<'a>(expr: &'a ExprKind, exports: &ContractExports) -> Option<Option<&'a ExprKind>> {
    if is_false(expr) {
        return Some(None);
    }
    let [head, ExprKind::Quote(_), keyword] = expr.list()?.args.as_slice() else {
        return None;
    };
    let is_keyword = keyword
        .atom_syntax_object()
        .is_some_and(|x| matches!(x.ty, Datum::Keyword(_)));
    (exports.is(head, "keyword-argument") && is_keyword).then_some(Some(keyword))
}

impl<'a> Part<'a> {
    fn parse(expr: &'a ExprKind, exports: &ContractExports) -> Option<Self> {
        let [head, ExprKind::Quote(name), dependencies, contract, ExprKind::Quote(text), positions, keyword, optional] =
            expr.list()?.args.as_slice()
        else {
            return None;
        };
        if !exports.is(head, "DependentPart") || !is_false(positions) {
            return None;
        }
        let name = *name.expr.atom_identifier()?;
        let keyword = keyword_of(keyword, exports)?;
        let optional = match optional.atom_syntax_object()?.ty {
            Datum::BooleanLiteral(optional) => optional,
            _ => return None,
        };
        if is_false(dependencies) {
            return Some(Part {
                name,
                dependencies: Vec::new(),
                contract,
                text: &text.expr,
                operands: Operands::Numbers,
                keyword,
                optional,
            });
        }

        let ExprKind::Quote(dependencies) = dependencies else {
            return None;
        };
        let dependencies = match &dependencies.expr {
            ExprKind::List(l) => l
                .args
                .iter()
                .map(|x| x.atom_identifier().copied())
                .collect::<Option<Vec<_>>>()?,
            _ => return None,
        };
        let ExprKind::LambdaFunction(make) = contract else {
            return None;
        };
        if make.rest || make.args.len() != dependencies.len() {
            return None;
        }
        Some(Part {
            name,
            dependencies: dependencies.into_iter().zip(make.args.iter()).collect(),
            contract: &make.body,
            text: &text.expr,
            operands: Operands::Expressions,
            keyword,
            optional,
        })
    }

    /// `test` with the names this part's contract uses bound to the variables holding them
    fn bind_dependencies(
        &self,
        test: ExprKind,
        variables: &FxHashMap<InternedString, InternedString>,
    ) -> Option<ExprKind> {
        if self.dependencies.is_empty() {
            return Some(test);
        }
        let bindings = self
            .dependencies
            .iter()
            .map(|(name, parameter)| {
                Some(((*parameter).clone(), ExprKind::atom(*variables.get(name)?)))
            })
            .collect::<Option<Vec<_>>>()?;
        Some(ExprKind::Let(Box::new(Let::new(
            bindings,
            test,
            SyntaxObject::default(Datum::Let),
        ))))
    }

    /// The test `value` has to pass. The outer `None` is a contract this pass
    /// can't write out, and the inner one a contract every value passes.
    fn contract_test(
        &self,
        value: InternedString,
        variables: &FxHashMap<InternedString, InternedString>,
        exports: &ContractExports,
    ) -> Option<Option<ExprKind>> {
        match check_of(self.contract, exports, self.operands)?.test(value) {
            Some(test) => Some(Some(self.bind_dependencies(test, variables)?)),
            None => Some(None),
        }
    }

    /// The test of a `#:pre` or `#:post` condition
    fn condition_test(
        &self,
        variables: &FxHashMap<InternedString, InternedString>,
    ) -> Option<ExprKind> {
        self.bind_dependencies(self.contract.clone(), variables)
    }
}

/// `expr` as a part, or `None` inside when it is `#f` for a part left out.
fn optional_part<'a>(
    expr: &'a ExprKind,
    exports: &ContractExports,
) -> Option<Option<Part<'a>>> {
    if is_false(expr) {
        Some(None)
    } else {
        Part::parse(expr, exports).map(Some)
    }
}

/// The positions of `parts` in an order where each comes after the ones it depends on.
fn checking_order(parts: &[Part]) -> Option<Vec<usize>> {
    let mut order: Vec<usize> = Vec::with_capacity(parts.len());
    while order.len() < parts.len() {
        let ready = (0..parts.len()).find(|i| {
            !order.contains(i)
                && parts[*i].dependencies.iter().all(|(name, _)| {
                    order.iter().any(|checked| parts[*checked].name == *name)
                })
        })?;
        order.push(ready);
    }
    Some(order)
}

/// The parts for the arguments, from `(list part ...)`, or from
/// `(append (list part ...) (list part ...))` when some are optional.
fn argument_parts<'a>(arguments: &'a ExprKind, exports: &ContractExports) -> Option<Vec<Part<'a>>> {
    let (function, arguments) = arguments.list()?.args.split_first()?;
    match function.atom_identifier()?.resolve() {
        "#%prim.list" => arguments
            .iter()
            .map(|x| Part::parse(x, exports))
            .collect(),
        "#%prim.append" => {
            let mut parts = Vec::new();
            for group in arguments {
                parts.extend(argument_parts(group, exports)?);
            }
            Some(parts)
        }
        _ => None,
    }
}

/// The most ways a call can leave out optional arguments, for a contract this pass writes out
const MOST_WAYS_TO_CALL: usize = 8;

/// The arguments of a contracted function, each held in the parameter with its position.
struct Arguments<'a> {
    parameters: &'a [Parameter],
    exports: &'a ContractExports,
}

impl Arguments<'_> {
    fn unsupplied(&self, position: usize) -> ExprKind {
        list(vec![
            self.exports.name("unsupplied-arg?"),
            ExprKind::atom(parameter(position)),
        ])
    }

    /// The parameters of a function that takes the arguments
    fn parameters(&self) -> Vec<ExprKind> {
        let mut parameters = Vec::new();
        for (position, part) in self.parameters.iter().enumerate() {
            parameters.extend(part.keyword.clone());
            let name = ExprKind::atom(parameter(position));
            parameters.push(if part.optional {
                list(vec![name, self.exports.name("the-unsupplied-arg")])
            } else {
                name
            });
        }
        parameters
    }

    /// How many ways a call can leave out optional arguments
    fn ways_to_call(&self) -> usize {
        let optional = |keyword: bool| {
            self.parameters
                .iter()
                .filter(|x| x.optional && x.keyword.is_some() == keyword)
                .count()
        };
        (optional(false) + 1) << optional(true)
    }

    /// A call of `callee` with the arguments that were given. `position` is
    /// the next argument to decide on, and `given` what is passed so far.
    fn forwarded(&self, callee: &ExprKind, position: usize, given: Vec<ExprKind>) -> ExprKind {
        let Some(part) = self.parameters.get(position) else {
            return list(core::iter::once(callee.clone()).chain(given).collect());
        };
        let mut with = given.clone();
        with.extend(part.keyword.clone());
        with.push(ExprKind::atom(parameter(position)));
        if !part.optional {
            return self.forwarded(callee, position + 1, with);
        }
        // After an optional argument by position that was left out, so were the rest
        let without = if part.keyword.is_some() {
            self.forwarded(callee, position + 1, given)
        } else {
            self.forwarded_keywords(callee, position + 1, given)
        };
        if_expr(
            self.unsupplied(position),
            without,
            self.forwarded(callee, position + 1, with),
        )
    }

    /// `forwarded`, skipping the arguments given by position
    fn forwarded_keywords(&self, callee: &ExprKind, position: usize, given: Vec<ExprKind>) -> ExprKind {
        match self.parameters.get(position) {
            Some(part) if part.keyword.is_none() => {
                self.forwarded_keywords(callee, position + 1, given)
            }
            _ => self.forwarded(callee, position, given),
        }
    }
}

/// The summary of `(make-dependent-function/c arguments #f pre range post)`,
/// an `->i` contract with no `#:rest`.
fn dependent_contract_checks(
    contract: &List,
    function: &ExprKind,
    slow: InternedString,
    location: &ExprKind,
    exports: &ContractExports,
) -> Option<ContractSummary> {
    let [make, arguments, rest, pre, range, post] = contract.args.as_slice() else {
        return None;
    };
    if !exports.is(make, "make-dependent-function/c") || !is_false(rest) {
        return None;
    }
    let parts = argument_parts(arguments, exports)?;
    let pre = optional_part(pre, exports)?;
    let range = optional_part(range, exports)?;
    let post = optional_part(post, exports)?;
    let parameters: Vec<Parameter> = parts
        .iter()
        .map(|part| Parameter {
            keyword: part.keyword.cloned(),
            optional: part.optional,
        })
        .collect();
    let arguments = Arguments {
        parameters: &parameters,
        exports,
    };
    if arguments.ways_to_call() > MOST_WAYS_TO_CALL {
        return None;
    }

    let mut variables: FxHashMap<InternedString, InternedString> = parts
        .iter()
        .enumerate()
        .map(|(i, part)| (part.name, parameter(i)))
        .collect();

    let mut argument_tests = Vec::new();
    for position in checking_order(&parts)? {
        let Some(test) =
            parts[position].contract_test(parameter(position), &variables, exports)?
        else {
            continue;
        };
        argument_tests.push(ArgumentTest {
            subject: Subject::Argument(position),
            // An optional argument that was left out is not checked
            test: if parts[position].optional {
                if_expr(
                    arguments.unsupplied(position),
                    ExprKind::bool_lit(true),
                    test,
                )
            } else {
                test
            },
            contract: parts[position].text.to_string(),
        });
    }
    if let Some(pre) = &pre {
        argument_tests.push(ArgumentTest {
            subject: Subject::Precondition,
            test: pre.condition_test(&variables)?,
            contract: pre.text.to_string(),
        });
    }

    let mut result_tests = Vec::new();
    if let Some(range) = &range {
        result_tests.extend(range.contract_test(output(), &variables, exports)?);
        variables.insert(range.name, output());
    }
    if let Some(post) = &post {
        result_tests.push(post.condition_test(&variables)?);
    }

    Some(ContractSummary {
        function: function.clone(),
        slow,
        location: location.clone(),
        result_violation: call_with_parameters(
            exports.name("#%dependent-result-violation"),
            vec![ExprKind::atom(slow), ExprKind::atom(output())],
            parts.len(),
        ),
        parameters,
        argument_tests,
        result_tests,
    })
}

/// The check a contract expression stands for, when it is one this pass can
/// write out: `any/c`, a builtin predicate, a pure function of the module's
/// own, a comparison like `(</c n)`, and `and/c`, `or/c` and `listof` of those.
fn check_of(condition: &ExprKind, exports: &ContractExports, operands: Operands) -> Option<Check> {
    if exports.is(condition, "any/c") {
        return Some(Check::Nothing);
    }
    if let Some(name) = condition.atom_identifier() {
        let known = match name.resolve().strip_prefix("#%prim.") {
            Some(builtin) => {
                TYPE_PREDICATES.contains(&builtin) || NUMBER_PREDICATES.contains(&builtin)
            }
            None => exports.is_predicate(name),
        };
        return known.then_some(Check::Predicate(*name));
    }

    match condition.list()?.args.as_slice() {
        [make, predicate, ExprKind::Quote(_)] if exports.is(make, "make/c") => {
            check_of(predicate, exports, operands)
        }
        [combinator, first, second] if exports.is(combinator, "and/c") => Some(Check::Both(
            Box::new(check_of(first, exports, operands)?),
            Box::new(check_of(second, exports, operands)?),
        )),
        [combinator, first, second] if exports.is(combinator, "or/c") => Some(Check::Either(
            Box::new(check_of(first, exports, operands)?),
            Box::new(check_of(second, exports, operands)?),
        )),
        [combinator, each] if exports.is(combinator, "listof") => Some(Check::Every(
            exports.name(LIST_OF),
            Box::new(check_of(each, exports, operands)?),
        )),
        [comparison, operand] => {
            let (_, builtin) = COMPARISONS
                .iter()
                .find(|(name, _)| exports.is(comparison, name))?;
            let number = operand
                .atom_syntax_object()
                .is_some_and(|x| matches!(x.ty, Datum::Number(_)));
            (number || matches!(operands, Operands::Expressions))
                .then(|| Check::Comparison(builtin, operand.clone()))
        }
        _ => None,
    }
}

fn list(args: Vec<ExprKind>) -> ExprKind {
    ExprKind::List(List::new(ThinVec::from(args)))
}

fn if_expr(test: ExprKind, then: ExprKind, otherwise: ExprKind) -> ExprKind {
    ExprKind::If(Box::new(If::new(
        test,
        then,
        otherwise,
        SyntaxObject::default(Datum::If),
    )))
}

fn define(name: InternedString, body: ExprKind) -> ExprKind {
    ExprKind::Define(Box::new(Define::new(
        ExprKind::atom(name),
        body,
        SyntaxObject::default(Datum::Define),
    )))
}

/// A call that is known to break a contract whenever it runs.
#[derive(Debug, Clone)]
pub struct ProvenViolation {
    pub span: Span,
    pub message: String,
}

/// The contract module's function that reports an argument a check refused.
/// It takes the function `bind/c` made, the site of the call and the arguments.
const ARGUMENT_VIOLATION: &str = "#%contract-violation";

/// What `call` says about a contract, when it is a call that reports a violation.
fn violation_message(call: &List) -> Option<String> {
    let broken = match name_in_module(call.first_ident()?.resolve()) {
        ARGUMENT_VIOLATION => "this call",
        "#%contract-result-violation" | "#%dependent-result-violation" => "the result of this call",
        _ => return None,
    };
    let function = name_in_module(call.args.get(1)?.atom_identifier()?.resolve());
    Some(format!(
        "{broken} always breaks the contract of {}",
        function.strip_suffix(SLOW).unwrap_or(function)
    ))
}

/// What separates a module's prefix from a name in it
const MODULE_PREFIX_END: &str = "__%#__";

/// The call in `expr` that reports a violation, when running `expr` always reaches one.
fn certain_violation(expr: &ExprKind) -> Option<&List> {
    match expr {
        ExprKind::List(l) => violation_message(l).map(|_| l),
        ExprKind::If(f) => {
            certain_violation(&f.then_expr).and_then(|x| certain_violation(&f.else_expr).and(Some(x)))
        }
        ExprKind::Let(l) => certain_violation(&l.body_expr),
        ExprKind::Begin(b) => b.exprs.last().and_then(certain_violation),
        _ => None,
    }
}

/// The calls in a program that are known to break a contract whenever they
/// run. The checks of a contract this pass wrote out are inlined into the
/// calls of the function, where constant folding decides the ones it can. A
/// check left to run keeps the report of its failure in its else branch, so
/// a report anywhere else is of a check that was decided, and failed.
pub fn proven_violations(exprs: &[ExprKind]) -> Vec<ProvenViolation> {
    let mut found = Vec::new();
    for expr in exprs {
        collect_proven_violations(expr, &mut found);
    }
    found
}

/// Where the call an inlined `call` replaced is in the source
fn place_of_call(call: &List) -> Option<Span> {
    let operator = call.first()?.atom_syntax_object()?.span;
    [call.location, operator]
        .into_iter()
        .find(|span| span.source_id.is_some())
}

fn collect_proven_violations(expr: &ExprKind, found: &mut Vec<ProvenViolation>) {
    if let Some(call) = certain_violation(expr) {
        // The function that makes the checks has no place in the source
        if let (Some(message), Some(span)) = (violation_message(call), place_of_call(call)) {
            found.push(ProvenViolation { span, message });
        }
        return;
    }
    match expr {
        ExprKind::If(f) => {
            collect_proven_violations(&f.test_expr, found);
            collect_proven_violations(&f.then_expr, found);
            if certain_violation(&f.else_expr).is_none() {
                collect_proven_violations(&f.else_expr, found);
            }
        }
        ExprKind::Define(d) => collect_proven_violations(&d.body, found),
        ExprKind::LambdaFunction(l) => collect_proven_violations(&l.body, found),
        ExprKind::Begin(b) => b
            .exprs
            .iter()
            .for_each(|x| collect_proven_violations(x, found)),
        ExprKind::Return(r) => collect_proven_violations(&r.expr, found),
        ExprKind::Let(l) => {
            for (_, value) in &l.bindings {
                collect_proven_violations(value, found);
            }
            collect_proven_violations(&l.body_expr, found);
        }
        ExprKind::List(l) => l
            .args
            .iter()
            .for_each(|x| collect_proven_violations(x, found)),
        ExprKind::Set(s) => collect_proven_violations(&s.expr, found),
        _ => {}
    }
}

/// Whether the program has a check of a contract written out in it.
pub fn has_contract_checks(exprs: &[ExprKind]) -> bool {
    struct Checks(bool);
    impl VisitorMutUnit for Checks {
        fn visit_if(&mut self, f: &If) {
            if certain_violation(&f.else_expr).is_some() {
                self.0 = true;
            }
            if !self.0 {
                self.visit(&f.test_expr);
                self.visit(&f.then_expr);
                self.visit(&f.else_expr);
            }
        }
    }
    let mut checks = Checks(false);
    for expr in exprs {
        checks.visit(expr);
    }
    checks.0
}

/// Decides the checks of contracts that the types of the values settle: a
/// builtin type predicate on a variable that holds only values it accepts,
/// or none of them. Constant folding then takes the check away, or leaves
/// only the report that it failed. Returns whether anything changed.
///
/// When the proofs are being verified, a check stays, and coming out the
/// other way is reported as the compiler's mistake.
pub fn decide_checks_by_type(
    exprs: &mut [ExprKind],
    types: &TypeInfo,
    modules: &crate::HashMap<PathBuf, CompiledModule>,
    proven: ProvenCalls,
) -> bool {
    let exports = ContractExports::of(modules).filter(|_| proven == ProvenCalls::Verified);
    let mut decider = DecideChecks {
        types,
        verify: exports.as_ref(),
        changed: false,
    };
    for expr in exprs.iter_mut() {
        super::VisitorMutRefUnit::visit(&mut decider, expr);
    }
    decider.changed
}

struct DecideChecks<'a> {
    types: &'a TypeInfo,
    /// Set to leave each decided test in
    verify: Option<&'a ContractExports>,
    changed: bool,
}

impl DecideChecks<'_> {
    /// `test` is what a check tests: a predicate call, or `and/c` and `or/c`
    /// of them as `if`s, inside the `let` that names what it depends on.
    fn decide(&mut self, test: &mut ExprKind) {
        match test {
            ExprKind::If(f) => {
                self.decide(&mut f.test_expr);
                self.decide(&mut f.then_expr);
                self.decide(&mut f.else_expr);
            }
            ExprKind::Let(l) => self.decide(&mut l.body_expr),
            ExprKind::List(l) => {
                let [predicate, ExprKind::Atom(value)] = l.args.as_slice() else {
                    return;
                };
                let decided = predicate
                    .atom_identifier()
                    .zip(self.types.references.get(&value.syn.syntax_object_id))
                    .and_then(|(predicate, ty)| {
                        super::types::decided_predicate(predicate.resolve(), *ty)
                    });
                let Some(decided) = decided else { return };
                self.changed = true;
                let Some(exports) = self.verify else {
                    *test = ExprKind::bool_lit(decided);
                    return;
                };
                let wrong = proof_failure(exports, &predicate.to_string());
                let kept = core::mem::replace(test, ExprKind::bool_lit(decided));
                *test = if decided {
                    if_expr(kept, ExprKind::bool_lit(true), wrong)
                } else {
                    if_expr(kept, wrong, ExprKind::bool_lit(false))
                };
            }
            _ => {}
        }
    }
}

impl super::VisitorMutRefUnit for DecideChecks<'_> {
    fn visit_if(&mut self, f: &mut If) {
        if certain_violation(&f.else_expr).is_some() {
            self.decide(&mut f.test_expr);
        }
        self.visit(&mut f.test_expr);
        self.visit(&mut f.then_expr);
        self.visit(&mut f.else_expr);
    }
}

/// The summaries of the contracted functions a module defines, by the name
/// of the function that makes the checks.
#[derive(Debug, Default)]
pub(crate) struct ContractSummaries {
    written: FxHashMap<InternedString, ContractSummary>,
    /// The functions `bind/c` made for a contract this pass can't write
    /// out, by the name each is bound to, with where the contract was
    /// written as `span_datum` has it
    general: FxHashMap<InternedString, ExprKind>,
    /// The module's pure functions, when a test of a summary calls one
    pure: FxHashMap<InternedString, LambdaFunction>,
}

impl ContractSummaries {
    /// Read back from the definitions `checked_definitions` left in `module`,
    /// a module's code.
    pub(crate) fn of(
        module: Option<&ExprKind>,
        modules: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Self {
        let mut summaries = ContractSummaries::default();
        let Some(ExprKind::Begin(block)) = module else {
            return summaries;
        };
        let Some(mut exports) = ContractExports::of(modules) else {
            return summaries;
        };
        exports.collect_aliases(module.unwrap_or(&ExprKind::empty()));
        exports.predicates = Predicates::AsWritten;
        let mut assigned = FxHashMap::default();
        for expr in &block.exprs {
            AssignedNames(&mut assigned).visit(expr);
        }
        for expr in &block.exprs {
            let (name, value) = match expr {
                ExprKind::Define(d) => (&d.name, &d.body),
                // What `define/contract` leaves, for a function nothing else assigns
                ExprKind::Set(s) => (&s.variable, &s.expr),
                _ => continue,
            };
            let (Some(name), Some(bind)) = (name.atom_identifier(), value.list()) else {
                continue;
            };
            if !is_located_bind(bind, &exports) {
                continue;
            }
            if !name.resolve().ends_with(SLOW) {
                // Bound once, so a copy of the function stays a copy of it
                let bound_once = match expr {
                    ExprKind::Set(_) => assigned.get(name) == Some(&1),
                    _ => !assigned.contains_key(name),
                };
                if let (true, Some(ExprKind::Quote(location))) = (bound_once, bind.args.last()) {
                    summaries.general.insert(*name, location.expr.clone());
                }
                continue;
            }
            let summary = bind.args.get(2).and_then(|function| {
                let checked =
                    Names::checked_beside(name.resolve(), function.atom_identifier()?.resolve())?;
                Some((checked, ContractSummary::of(bind, function, *name, &exports)?))
            });
            summaries.written.extend(summary);
        }

        let mut called = Called {
            exports: &exports,
            found: false,
        };
        for summary in summaries.written.values() {
            let tests = summary.argument_tests.iter().map(|x| &x.test);
            for test in tests.chain(&summary.result_tests) {
                called.visit(test);
            }
        }
        if called.found {
            let constants = crate::steel_vm::primitives::constant_primitives();
            let pure = pure_functions(&block.exprs, &assigned, &constants);
            summaries.pure = (pure.into_iter())
                .map(|(name, function)| (name, function.clone()))
                .collect();
        }
        summaries
    }
}

/// Whether a test calls a function that is neither a builtin nor the
/// contract module's.
struct Called<'a> {
    exports: &'a ContractExports,
    found: bool,
}

impl VisitorMutUnit for Called<'_> {
    fn visit_list(&mut self, l: &List) {
        self.found |= l.first_ident().is_some_and(|name| {
            !name.resolve().starts_with("#%prim.") && !self.exports.provides(name)
        });
        for expr in &l.args {
            self.visit(expr);
        }
    }
}

/// What to do with a call whose checks are known to pass.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ProvenCalls {
    /// Leave the checks in
    Checked,
    /// Take the checks out
    Unchecked,
    /// Leave the checks in, and have one that fails say the compiler was wrong
    Verified,
}

impl ProvenCalls {
    pub fn from_config() -> Self {
        let config = crate::config::config();
        if config.verify_contract_proofs {
            ProvenCalls::Verified
        } else if config.decide_contract_checks {
            ProvenCalls::Unchecked
        } else {
            ProvenCalls::Checked
        }
    }
}

/// What a contract says of a value: the result of a contracted call, its
/// arguments once it has returned, and the parameters of a contracted
/// function. This is the use made of it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ContractFacts {
    /// Only to find calls that break a contract
    FindViolations,
    /// To decide the checks they settle as well
    DecideChecks,
}

impl ContractFacts {
    pub fn from_config() -> Self {
        if crate::config::config().trust_contract_facts {
            ContractFacts::DecideChecks
        } else {
            ContractFacts::FindViolations
        }
    }

    /// The use to make of them for calls handled as `proven` says. With the
    /// proofs being verified, a check they settle is left in to confirm it.
    pub fn when(self, proven: ProvenCalls) -> Self {
        if proven == ProvenCalls::Verified {
            ContractFacts::DecideChecks
        } else {
            self
        }
    }
}

/// What `check_contracted_calls` did.
#[derive(Default)]
pub struct CheckedCalls {
    pub violations: Vec<ProvenViolation>,
    pub changed: bool,
}

/// Checks each call of a contracted function against the function's
/// summary, with what is known of the arguments where the call is: the ones
/// written as constants, and the types of the others. A call with a check
/// that fails is a violation. A call whose checks all pass is handled as
/// `proven` says.
///
/// A call left with checks to make is given its place in the source and the
/// module it is in, to report a violation with.
///
/// Only functions defined in modules have summaries. `types` infers the
/// types of the program, and is called when a call needs them.
pub fn check_contracted_calls(
    exprs: &mut Vec<ExprKind>,
    modules: &crate::HashMap<PathBuf, CompiledModule>,
    sources: &Sources,
    proven: ProvenCalls,
    facts: ContractFacts,
    types: impl Fn(&[ExprKind], Option<&ContractTypes>) -> TypeInfo,
) -> CheckedCalls {
    let Some(exports) = ContractExports::of(modules) else {
        return CheckedCalls::default();
    };
    let mut summaries = FxHashMap::default();
    let mut general = FxHashMap::default();
    let mut pure = FxHashMap::default();
    for module in modules.values() {
        let found = module.contract_summaries(modules);
        summaries.extend(found.written.iter().map(|(name, summary)| (*name, summary)));
        general.extend(found.general.iter().map(|(name, location)| (*name, location)));
        pure.extend(found.pure.iter().map(|(name, function)| (*name, function)));
    }
    // Every function `bind/c` made that a copy can be made of
    let made: FxHashSet<InternedString> = (summaries.values().map(|x| x.slow))
        .chain(general.keys().copied())
        .collect();
    if summaries.is_empty() && general.is_empty() {
        return CheckedCalls::default();
    }

    let mut assigned = FxHashMap::default();
    let mut uses = UsesToCheck {
        summaries: &summaries,
        general: &general,
        found: false,
        typed: false,
    };
    for expr in exprs.iter() {
        AssignedNames(&mut assigned).visit(expr);
        uses.visit(expr);
    }
    if !uses.found {
        return CheckedCalls::default();
    }

    // The ones this program binds, which a copy can't be made of before then
    let mut unbound = FxHashSet::default();
    for expr in exprs.iter() {
        let block = match expr {
            ExprKind::Begin(b) => b.exprs.as_slice(),
            other => core::slice::from_ref(other),
        };
        unbound.extend(block.iter().filter_map(|x| bound_here(x, &made)));
    }

    // When what the contracts say only finds violations, the types without
    // it decide which checks pass.
    let known = types_of_contracts(&summaries, exprs, &assigned, &exports);
    let (types, types_with_contracts) = if !uses.typed {
        (TypeInfo::default(), None)
    } else if known.is_empty() {
        (types(exprs, None), None)
    } else if facts == ContractFacts::DecideChecks {
        (types(exprs, Some(&known)), None)
    } else {
        (types(exprs, None), Some(types(exprs, Some(&known))))
    };
    let mut checker = CallChecker {
        summaries,
        general,
        made,
        pure,
        fuel: Cell::new(0),
        unbound,
        copies: Vec::new(),
        copied: FxHashSet::default(),
        assigned,
        exports,
        sources,
        constants: crate::steel_vm::primitives::constant_primitives(),
        types: &types,
        types_with_contracts: types_with_contracts.as_ref(),
        proven,
        checked: CheckedCalls::default(),
        scope: Vec::new(),
        functions: 0,
        unconfirmed: Cell::new(false),
    };
    checker.check_block(exprs, true);
    checker.checked
}

/// The function `bind/c` made that `expr` binds, when it is one of `made`
fn bound_here(expr: &ExprKind, made: &FxHashSet<InternedString>) -> Option<InternedString> {
    let name = match expr {
        ExprKind::Define(d) if matches!(d.body, ExprKind::List(_)) => &d.name,
        ExprKind::Set(s) => &s.variable,
        _ => return None,
    };
    name.atom_identifier().filter(|x| made.contains(x)).copied()
}

/// What `test` passing says the value named `subject` is. `test` is a
/// predicate call, or `and/c` and `or/c` of them as `if`s.
fn accepted_by(test: &ExprKind, subject: InternedString) -> Ty {
    match test {
        ExprKind::List(l) => match l.args.as_slice() {
            [predicate, ExprKind::Atom(value)] if value.ident() == Some(&subject) => predicate
                .atom_identifier()
                .and_then(|x| super::types::accepted_by_predicate(x.resolve()))
                .unwrap_or(Ty::TOP),
            _ => Ty::TOP,
        },
        ExprKind::If(f) if is_false(&f.else_expr) => {
            accepted_by(&f.test_expr, subject).intersect(accepted_by(&f.then_expr, subject))
        }
        ExprKind::If(f) if is_true(&f.then_expr) => {
            accepted_by(&f.test_expr, subject).union(accepted_by(&f.else_expr, subject))
        }
        _ => Ty::TOP,
    }
}

fn is_true(expr: &ExprKind) -> bool {
    expr.atom_syntax_object()
        .is_some_and(|x| matches!(x.ty, Datum::BooleanLiteral(true)))
}

/// Whether the function a top-level `define` in `exprs` binds to `name`
/// refers to itself.
fn refers_to_itself(exprs: &[ExprKind], name: InternedString) -> bool {
    struct Refers(InternedString, bool);
    impl VisitorMutUnit for Refers {
        fn visit_atom(&mut self, a: &Atom) {
            self.1 |= a.ident() == Some(&self.0);
        }
    }
    let mut refers = Refers(name, false);
    for expr in exprs {
        let block = match expr {
            ExprKind::Begin(b) => b.exprs.as_slice(),
            other => core::slice::from_ref(other),
        };
        for expr in block {
            if let ExprKind::Define(d) = expr {
                if d.name.atom_identifier() == Some(&name) {
                    refers.visit(&d.body);
                }
            }
        }
    }
    refers.1
}

/// What the contracts with summaries say of the values in `exprs`, for the
/// type inference to take as known.
fn types_of_contracts(
    summaries: &FxHashMap<InternedString, &ContractSummary>,
    exprs: &[ExprKind],
    assigned: &FxHashMap<InternedString, usize>,
    exports: &ContractExports,
) -> ContractTypes {
    let mut types = ContractTypes::default();
    for (checked, summary) in summaries {
        if assigned.contains_key(checked) {
            continue;
        }
        let by_position = (summary.parameters.iter()).all(|x| x.keyword.is_none() && !x.optional);
        let arguments: Vec<Ty> = if by_position {
            (0..summary.parameters.len())
                .map(|position| {
                    (summary.argument_tests.iter())
                        .filter(|x| matches!(x.subject, Subject::Argument(i) if i == position))
                        .fold(Ty::TOP, |accepted, x| {
                            accepted.intersect(accepted_by(&x.test, parameter(position)))
                        })
                })
                .collect()
        } else {
            Vec::new()
        };
        let result = (summary.result_tests.iter()).fold(Ty::TOP, |accepted, test| {
            accepted.intersect(accepted_by(test, output()))
        });
        let says_nothing = result.is_top() && arguments.iter().all(|x| x.is_top());
        if says_nothing {
            continue;
        }

        // The function without its contract is called once the checks have
        // passed. A function that calls itself does so without them.
        let raw = summary.function.atom_identifier().copied();
        let raw = raw.filter(|x| x.resolve().ends_with(RAW) && by_position);
        if let Some(raw) = raw.filter(|x| !refers_to_itself(exprs, *x)) {
            types.entered.insert(raw, arguments.clone());
        }
        types.reported.insert(summary.slow, result);
        for (name, leading) in [(*checked, 0), (summary.sited(), 1)] {
            types.checked.insert(
                name,
                ContractedCall {
                    leading,
                    arguments: arguments.clone(),
                    result,
                },
            );
        }
    }
    if !types.is_empty() {
        let reports = [
            ARGUMENT_VIOLATION,
            "#%contract-result-violation",
            "#%dependent-result-violation",
        ];
        types.reports = (reports.iter())
            .filter_map(|x| exports.name(x).atom_identifier().copied())
            .collect();
    }
    types
}

/// What the contracts of the functions `modules` define say of the values
/// in `exprs`. `None` when they say nothing.
pub fn contract_types(
    exprs: &[ExprKind],
    modules: &crate::HashMap<PathBuf, CompiledModule>,
) -> Option<ContractTypes> {
    let exports = ContractExports::of(modules)?;
    let mut summaries = FxHashMap::default();
    for module in modules.values() {
        let found = module.contract_summaries(modules);
        summaries.extend(found.written.iter().map(|(name, summary)| (*name, summary)));
    }
    let mut assigned = FxHashMap::default();
    for expr in exprs {
        AssignedNames(&mut assigned).visit(expr);
    }
    let types = types_of_contracts(&summaries, exprs, &assigned, &exports);
    (!types.is_empty()).then_some(types)
}

/// Whether a program uses a contracted function where it can be given the
/// place of the use: `found`, and `typed` for a call that has a summary to
/// check it against.
struct UsesToCheck<'a> {
    summaries: &'a FxHashMap<InternedString, &'a ContractSummary>,
    general: &'a FxHashMap<InternedString, &'a ExprKind>,
    found: bool,
    typed: bool,
}

impl VisitorMutUnit for UsesToCheck<'_> {
    fn visit_list(&mut self, l: &List) {
        self.typed |= l
            .first_ident()
            .is_some_and(|name| self.summaries.contains_key(name));
        self.found |= self.typed;
        if !self.typed {
            for expr in &l.args {
                self.visit(expr);
            }
        }
    }

    fn visit_atom(&mut self, a: &Atom) {
        self.found |= a.syn.span.source_id.is_some()
            && a.ident().is_some_and(|name| {
                self.summaries.contains_key(name) || self.general.contains_key(name)
            });
    }
}

/// What is known of a value where a contract tests it.
#[derive(Clone)]
enum Known {
    Constant(SteelVal),
    Type(Ty),
    /// A value of a known length, with its type when that is known too
    Sized(Shape, Option<Ty>),
    /// An optional argument the call left out
    Unsupplied,
    Nothing,
}

/// The kinds of value whose length a call that makes one can fix.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Sequence {
    Vector,
    List,
    String,
}

impl Sequence {
    /// The builtins that return the length of one
    fn length_builtins(self) -> &'static [&'static str] {
        match self {
            Sequence::Vector => &["#%prim.vector-length", "#%prim.mut-vec-len"],
            Sequence::List => &["#%prim.length"],
            Sequence::String => &["#%prim.string-length"],
        }
    }

    fn name(self) -> &'static str {
        match self {
            Sequence::Vector => "vector",
            Sequence::List => "list",
            Sequence::String => "string",
        }
    }
}

/// How long a value is, from the call that made it.
#[derive(Clone, Copy)]
struct Shape {
    sequence: Sequence,
    length: usize,
    /// Whether something can make it longer or shorter later
    resizable: bool,
}

impl Shape {
    /// For `expr` when it is a call that makes a value of a length that can be read off it.
    fn of(expr: &ExprKind) -> Option<Shape> {
        let call = expr.list().filter(|x| !x.improper)?;
        let (function, arguments) = call.args.split_first()?;
        let given = || match arguments.first()?.atom_syntax_object()?.ty {
            Datum::Number(ref n) => match n.resolve().into_steelval() {
                Ok(SteelVal::IntV(n)) => usize::try_from(n).ok(),
                _ => None,
            },
            _ => None,
        };
        let (sequence, length, resizable) = match function.atom_identifier()?.resolve() {
            "#%prim.vector" => (Sequence::Vector, arguments.len(), true),
            "#%prim.immutable-vector" => (Sequence::Vector, arguments.len(), false),
            "#%prim.list" => (Sequence::List, arguments.len(), false),
            "#%prim.make-vector" => (Sequence::Vector, given()?, true),
            "#%prim.make-string" => (Sequence::String, given()?, false),
            _ => return None,
        };
        Some(Shape {
            sequence,
            length,
            resizable,
        })
    }
}

/// Builtins that take a vector and leave it the length it was.
const LENGTH_KEEPING: &[&str] = &[
    "#%prim.vector-ref",
    "#%prim.mut-vector-ref",
    "#%prim.vector-set!",
    "#%prim.vector-length",
    "#%prim.mut-vec-len",
    "#%prim.vector-fill!",
    "#%prim.vector-swap!",
];

/// Counts the places a variable is handed to something that could change
/// the length of the vector it holds.
struct Escapes {
    name: InternedString,
    lambdas: usize,
    found: usize,
    last: Option<SyntaxObjectId>,
    /// Whether one of them is in a function, which can run more than once
    repeated: bool,
}

impl Escapes {
    /// The one place in `body` where the variable `name` escapes, when
    /// there is exactly one and it runs at most once each time `body` does.
    /// The vector is as long there as when it was made.
    fn only(name: InternedString, body: &ExprKind) -> Option<SyntaxObjectId> {
        let mut escapes = Escapes {
            name,
            lambdas: 0,
            found: 0,
            last: None,
            repeated: false,
        };
        escapes.visit(body);
        escapes
            .last
            .filter(|_| escapes.found == 1 && !escapes.repeated)
    }
}

impl VisitorMutUnit for Escapes {
    fn visit_atom(&mut self, a: &Atom) {
        if a.ident() == Some(&self.name) {
            self.found += 1;
            self.last = Some(a.syn.syntax_object_id);
            self.repeated |= self.lambdas > 0;
        }
    }

    fn visit_list(&mut self, l: &List) {
        let keeps_length = l
            .first_ident()
            .is_some_and(|x| LENGTH_KEEPING.contains(&x.resolve()));
        for expr in &l.args {
            if !(keeps_length && expr.atom_identifier() == Some(&self.name)) {
                self.visit(expr);
            }
        }
    }

    fn visit_lambda_function(&mut self, l: &LambdaFunction) {
        self.lambdas += 1;
        self.visit(&l.body);
        self.lambdas -= 1;
    }
}

/// A variable in scope that holds a value of a known length.
struct Sequenced {
    shape: Shape,
    ty: Option<Ty>,
    /// For a value that can be resized, the one reference it is known at
    only_at: Option<SyntaxObjectId>,
}

/// What an argument of a call is: the keyword that says which parameter the
/// next one is for, or the value of the parameter at a position.
enum Argument {
    Keyword,
    Parameter(usize),
}

/// What each argument of a call is, when the call gives the parameters what they need.
fn arguments_of(parameters: &[Parameter], arguments: &[ExprKind]) -> Option<Vec<Argument>> {
    let keyword_of = |expr: &ExprKind| match expr.atom_syntax_object().map(|x| &x.ty) {
        Some(Datum::Keyword(keyword)) => Some(*keyword),
        _ => None,
    };
    let mut given = vec![false; parameters.len()];
    let mut found = Vec::with_capacity(arguments.len());
    let mut awaited = None;
    for argument in arguments {
        if let Some(position) = awaited.take() {
            found.push(Argument::Parameter(position));
            continue;
        }
        let keyword = keyword_of(argument);
        let position = parameters.iter().enumerate().position(|(i, parameter)| {
            !given[i] && parameter.keyword.as_ref().and_then(keyword_of) == keyword
        })?;
        given[position] = true;
        if keyword.is_some() {
            awaited = Some(position);
            found.push(Argument::Keyword);
        } else {
            found.push(Argument::Parameter(position));
        }
    }
    let complete = awaited.is_none()
        && parameters
            .iter()
            .zip(&given)
            .all(|(parameter, given)| *given || parameter.optional);
    complete.then_some(found)
}

struct CallChecker<'a> {
    summaries: FxHashMap<InternedString, &'a ContractSummary>,
    /// The functions `bind/c` made that have no summary, each with where
    /// its contract was written
    general: FxHashMap<InternedString, &'a ExprKind>,
    /// Every function `bind/c` made, with a summary or not
    made: FxHashSet<InternedString>,
    /// The pure functions the tests of the summaries call, by name
    pure: FxHashMap<InternedString, &'a LambdaFunction>,
    /// How much more of those functions the check of one call can run
    fuel: Cell<usize>,
    /// The ones of `made` that the code still to run binds
    unbound: FxHashSet<InternedString>,
    /// Definitions to put before the top-level expression being checked
    copies: Vec<ExprKind>,
    /// The names `copies` has defined
    copied: FxHashSet<InternedString>,
    assigned: FxHashMap<InternedString, usize>,
    exports: ContractExports,
    /// Names the module a call is in
    sources: &'a Sources,
    /// The builtins that can be run when compiling, by name
    constants: ConstantBuiltins,
    types: &'a TypeInfo,
    /// The types with what contracts say taken as known, when `types` is without
    types_with_contracts: Option<&'a TypeInfo>,
    proven: ProvenCalls,
    checked: CheckedCalls,
    /// The variables in scope, innermost last, with what is known of the
    /// length of the value each holds
    scope: Vec<(InternedString, Option<Sequenced>)>,
    /// How many functions the code being visited is inside
    functions: usize,
    /// Whether the test being decided used a length, or ran a function of
    /// the program. A proof that did is reported when it fails, and is not
    /// relied on yet when it passes.
    unconfirmed: Cell<bool>,
}

/// The values of the variables a test can use, innermost last.
type Variables = Vec<(InternedString, Known)>;

impl<'a> CallChecker<'a> {
    /// What is known of an argument where the call is.
    fn known_argument(&self, argument: &ExprKind) -> Known {
        let ty = match argument {
            ExprKind::Atom(a) if a.ident().is_some() => {
                let ty = self.types.references.get(&a.syn.syntax_object_id).copied();
                if let Some(held) = self.sequence_held(a) {
                    return Known::Sized(held.shape, ty.or(held.ty));
                }
                ty
            }
            ExprKind::Atom(_) | ExprKind::Quote(_) => {
                return self.value(argument, &mut Vec::new())
            }
            ExprKind::List(l) => {
                // A list of constants is one itself
                if l.first_ident().is_some_and(|x| x.resolve() == "#%prim.list") {
                    let elements = l.args[1..].iter().map(|x| {
                        match self.value(x, &mut Vec::new()) {
                            Known::Constant(element) => Some(element),
                            _ => None,
                        }
                    });
                    if let Some(elements) = elements.collect::<Option<Vec<_>>>() {
                        return Known::Constant(SteelVal::ListV(elements.into()));
                    }
                }
                let ty = self.types.calls.get(&l.syntax_object_id).copied();
                if let Some(shape) = Shape::of(argument) {
                    return Known::Sized(shape, ty);
                }
                ty
            }
            _ => None,
        };
        ty.map_or(Known::Nothing, Known::Type)
    }

    /// What the variable `reference` reads holds, when its length is known there.
    fn sequence_held(&self, reference: &Atom) -> Option<&Sequenced> {
        let name = reference.ident()?;
        let (_, held) = self.scope.iter().rev().find(|(bound, _)| bound == name)?;
        held.as_ref().filter(|held| {
            !held.shape.resizable || held.only_at == Some(reference.syn.syntax_object_id)
        })
    }

    /// Visits `body` with `bound` added to the scope.
    fn visit_with(&mut self, bound: Vec<(InternedString, Option<Sequenced>)>, body: &mut ExprKind) {
        let outer = self.scope.len();
        self.scope.extend(bound);
        self.visit(body);
        self.scope.truncate(outer);
    }

    /// The variable `name` bound to `value`, as an entry of the scope.
    /// `body` is the code the variable is in scope for, when that is known.
    fn bound(
        &self,
        name: &ExprKind,
        value: &ExprKind,
        body: Option<&ExprKind>,
    ) -> Option<(InternedString, Option<Sequenced>)> {
        let name = *name.atom_identifier()?;
        let held = Shape::of(value)
            .filter(|_| !self.assigned.contains_key(&name))
            .and_then(|shape| {
                let only_at = match (shape.resizable, body) {
                    (false, _) => None,
                    (true, Some(body)) => Some(Escapes::only(name, body)?),
                    (true, None) => return None,
                };
                let ty = value
                    .list()
                    .and_then(|x| self.types.calls.get(&x.syntax_object_id).copied());
                Some(Sequenced { shape, ty, only_at })
            });
        Some((name, held))
    }

    /// What `expr`, part of a test, comes to.
    fn value(&self, expr: &ExprKind, variables: &mut Variables) -> Known {
        match expr {
            ExprKind::Atom(a) => match &a.syn.ty {
                Datum::Identifier(name) => variables
                    .iter()
                    .rev()
                    .find(|(variable, _)| variable == name)
                    .map_or(Known::Nothing, |(_, known)| known.clone()),
                Datum::BooleanLiteral(b) => Known::Constant(SteelVal::BoolV(*b)),
                Datum::Number(n) => n
                    .resolve()
                    .into_steelval()
                    .map_or(Known::Nothing, Known::Constant),
                Datum::StringLiteral(s) => Known::Constant(SteelVal::StringV(s.clone().into())),
                Datum::CharacterLiteral(c) => Known::Constant(SteelVal::CharV(*c)),
                _ => Known::Nothing,
            },
            ExprKind::Quote(q) => {
                TryFromExprKindForSteelVal::try_from_expr_kind_quoted(q.expr.clone())
                    .map_or(Known::Nothing, Known::Constant)
            }
            ExprKind::If(f) => match self.truth(&f.test_expr, variables) {
                Some(true) => self.value(&f.then_expr, variables),
                Some(false) => self.value(&f.else_expr, variables),
                None => Known::Nothing,
            },
            ExprKind::Let(l) => {
                let outer = variables.len();
                let bound: Vec<_> = l
                    .bindings
                    .iter()
                    .filter_map(|(name, value)| {
                        Some((*name.atom_identifier()?, self.value(value, variables)))
                    })
                    .collect();
                variables.extend(bound);
                let value = self.value(&l.body_expr, variables);
                variables.truncate(outer);
                value
            }
            // Only pure code is run here, so what comes before the last
            // expression changes nothing
            ExprKind::Begin(b) => (b.exprs.last()).map_or(Known::Nothing, |x| self.value(x, variables)),
            ExprKind::List(l) => self.call_value(l, variables).unwrap_or(Known::Nothing),
            _ => Known::Nothing,
        }
    }

    /// Takes one step of running a pure function. `None` once the check of
    /// a call has run as much as it is allowed.
    fn spend(&self) -> Option<()> {
        self.fuel.set(self.fuel.get().checked_sub(1)?);
        Some(())
    }

    /// What `function` returns, given `arguments`
    fn applied(&self, function: &LambdaFunction, arguments: Vec<Known>) -> Option<Known> {
        self.spend()?;
        self.unconfirmed.set(true);
        if function.rest || function.args.len() != arguments.len() {
            return None;
        }
        let names = function.args.iter().map(|x| x.atom_identifier().copied());
        let names = names.collect::<Option<Vec<_>>>()?;
        let mut variables: Variables = names.into_iter().zip(arguments).collect();
        // A function that calls itself goes as deep here as it would running
        match super::with_stack(|| self.value(&function.body, &mut variables)) {
            Known::Nothing => None,
            known => Some(known),
        }
    }

    /// What `(#%list-of? passes? value)` returns: whether `value` is a list
    /// whose elements all pass.
    fn list_of(&self, passes: &ExprKind, value: &Known, variables: &mut Variables) -> Option<bool> {
        let ExprKind::LambdaFunction(passes) = passes else {
            return None;
        };
        let [each] = passes.args.as_slice() else {
            return None;
        };
        let each = *each.atom_identifier()?;
        let elements = match value {
            Known::Constant(SteelVal::ListV(elements)) => elements,
            Known::Constant(_) => return Some(false),
            Known::Type(ty) | Known::Sized(_, Some(ty)) => {
                let never = super::types::decided_predicate("#%prim.list?", *ty) == Some(false);
                return never.then_some(false);
            }
            _ => return None,
        };
        let mut all = Some(true);
        for element in elements.iter() {
            self.spend()?;
            variables.push((each, Known::Constant(element.clone())));
            let passed = self.truth(&passes.body, variables);
            variables.pop();
            match passed {
                Some(false) => return Some(false),
                Some(true) => {}
                None => all = None,
            }
        }
        all
    }

    /// What a call in a test returns.
    fn call_value(&self, call: &List, variables: &mut Variables) -> Option<Known> {
        let (function, arguments) = call.args.split_first()?;
        let arguments: Vec<Known> = arguments
            .iter()
            .map(|x| self.value(x, variables))
            .collect();
        if self.exports.is(function, "unsupplied-arg?") {
            return match arguments.as_slice() {
                [Known::Unsupplied] => Some(Known::Constant(SteelVal::BoolV(true))),
                [Known::Constant(_) | Known::Sized(..)] => {
                    Some(Known::Constant(SteelVal::BoolV(false)))
                }
                _ => None,
            };
        }

        if self.exports.is(function, LIST_OF) {
            let passes = self.list_of(call.args.get(1)?, arguments.get(1)?, variables)?;
            return Some(Known::Constant(SteelVal::BoolV(passes)));
        }
        // A function called where it is written is a `let`
        if let ExprKind::LambdaFunction(applied) = function {
            let outer = variables.len();
            let names = applied.args.iter().map(|x| x.atom_identifier().copied());
            let names = names.collect::<Option<Vec<_>>>()?;
            if applied.rest || names.len() != arguments.len() {
                return None;
            }
            variables.extend(names.into_iter().zip(arguments));
            let value = self.value(&applied.body, variables);
            variables.truncate(outer);
            return Some(value);
        }

        let name = function.atom_identifier()?;
        if let Some(function) = self.pure.get(name) {
            return self.applied(function, arguments);
        }
        if let [Known::Sized(shape, ty)] = arguments.as_slice() {
            if shape.sequence.length_builtins().contains(&name.resolve()) {
                self.unconfirmed.set(true);
                return Some(Known::Constant(SteelVal::IntV(shape.length as isize)));
            }
            let decided = super::types::decided_predicate(name.resolve(), (*ty)?)?;
            return Some(Known::Constant(SteelVal::BoolV(decided)));
        }
        if let [Known::Type(ty)] = arguments.as_slice() {
            let decided = super::types::decided_predicate(name.resolve(), *ty)?;
            return Some(Known::Constant(SteelVal::BoolV(decided)));
        }
        let mut constants = arguments
            .into_iter()
            .map(|x| match x {
                Known::Constant(value) => Some(value),
                _ => None,
            })
            .collect::<Option<Vec<_>>>()?;
        // A call that raises is left to raise when the program runs
        let result = match self.constants.get(name)? {
            SteelVal::FuncV(f) => f(&constants).ok()?,
            SteelVal::MutFunc(f) => f(&mut constants).ok()?,
            _ => return None,
        };
        Some(Known::Constant(result))
    }

    /// Whether `test` passes, when that is known.
    fn truth(&self, test: &ExprKind, variables: &mut Variables) -> Option<bool> {
        match test {
            ExprKind::If(f) => match self.truth(&f.test_expr, variables) {
                Some(true) => self.truth(&f.then_expr, variables),
                Some(false) => self.truth(&f.else_expr, variables),
                // Whether an argument was left out is not known for one
                // that was given: it could be the value that stands for that
                None if self.is_unsupplied_test(&f.test_expr) => {
                    let then = self.truth(&f.then_expr, variables)?;
                    (self.truth(&f.else_expr, variables)? == then).then_some(then)
                }
                None => None,
            },
            _ => match self.value(test, variables) {
                Known::Constant(value) => Some(value.is_truthy()),
                _ => None,
            },
        }
    }

    fn is_unsupplied_test(&self, test: &ExprKind) -> bool {
        test.list()
            .and_then(|x| x.first())
            .is_some_and(|x| self.exports.is(x, "unsupplied-arg?"))
    }

    /// The summary for `call`, with what each of its arguments is.
    fn contracted_call(&self, call: &List) -> Option<(&'a ContractSummary, Vec<Argument>)> {
        let name = call.first_ident()?;
        let summary = *self.summaries.get(name)?;
        if call.improper || self.assigned.contains_key(name) {
            return None;
        }
        Some((summary, arguments_of(&summary.parameters, &call.args[1..])?))
    }

    /// Checks each expression of a program, or of a module in it, in the
    /// order they run. `modules` is whether a `begin` in it is a module.
    fn check_block(&mut self, exprs: &mut Vec<ExprKind>, modules: bool) {
        let mut position = 0;
        while position < exprs.len() {
            match &mut exprs[position] {
                ExprKind::Begin(module) if modules => self.check_block(&mut module.exprs, false),
                expr => self.visit(expr),
            }
            if let Some(bound) = bound_here(&exprs[position], &self.made) {
                self.unbound.remove(&bound);
            }
            let copies = core::mem::take(&mut self.copies);
            position += copies.len() + 1;
            exprs.splice(position - copies.len() - 1..position - copies.len() - 1, copies);
        }
    }

    /// Points `call` at a copy of the function it calls that reports where
    /// the call is, when the function is one `bind/c` made for a contract
    /// with no summary. The copy is made once, before the expression the
    /// call is in runs, so the function has to be bound by then.
    fn call_copy_at_site(&mut self, call: &mut List) {
        let Some(name) = call.first_ident().copied() else {
            return;
        };
        if !self.general.contains_key(&name)
            || self.unbound.contains(&name)
            || call.improper
            || self.assigned.get(&name).is_some_and(|x| *x > 1)
        {
            return;
        }
        let Some(place) = place_of_call(call) else {
            return;
        };
        let source = place.source_id.map_or(0, |x| x.0);
        let copy: InternedString =
            format!("{}{SITED}##{source}:{}:{}", name.resolve(), place.start, place.end).into();
        if self.copied.insert(copy) {
            self.copies.push(define(
                copy,
                list(vec![
                    self.exports.name("#%contract-at-site"),
                    ExprKind::atom(name),
                    self.site_at(place),
                ]),
            ));
        }
        call.args[0] = operator_of(call, ExprKind::atom(copy));
        self.checked.changed = true;
    }

    /// Points `reference`, a contracted function used as a value, at a copy
    /// of the function for the module the reference is in. Whatever calls
    /// it, a violation blames that module, and is reported where the
    /// contract is. A module has one copy of a function.
    fn use_copy_for_module(&mut self, reference: &mut Atom) {
        let Some(name) = reference.ident().copied() else {
            return;
        };
        let summary = self.summaries.get(&name).copied();
        let (made, location) = match (summary, self.general.get(&name)) {
            (Some(summary), _) if !self.assigned.contains_key(&name) => {
                (summary.slow, &summary.location)
            }
            (None, Some(location)) if self.assigned.get(&name).is_none_or(|x| *x == 1) => {
                (name, *location)
            }
            _ => return,
        };
        if self.unbound.contains(&made) {
            return;
        }
        let Some(source) = reference.syn.span.source_id else {
            return;
        };
        let Some(module) = self.sources.get_path(&source) else {
            return;
        };
        let copy: InternedString = format!("{}##contract-in##{}", name.resolve(), source.0).into();
        if !self.copied.contains(&copy) {
            let site = site(location.clone(), Some(module.to_string_lossy().into_owned()));
            let definitions = match summary {
                Some(summary) => {
                    let (parameters, body) = summary.checking_function(&self.exports, &site);
                    let mut checking = define(
                        copy,
                        ExprKind::LambdaFunction(Box::new(LambdaFunction::new(
                            parameters.into(),
                            body,
                            SyntaxObject::default(Datum::Lambda),
                        ))),
                    );
                    if crate::parser::expand_visitor::expand_keyword_arguments(&mut checking)
                        .is_err()
                    {
                        return;
                    }
                    let attach = list(vec![
                        self.exports.name("#%contract-attach"),
                        ExprKind::atom(copy),
                        ExprKind::atom(made),
                    ]);
                    vec![checking, attach]
                }
                None => vec![define(
                    copy,
                    list(vec![
                        self.exports.name("#%contract-at-site"),
                        ExprKind::atom(name),
                        site,
                    ]),
                )],
            };
            self.copies.extend(definitions);
            self.copied.insert(copy);
        }
        reference.syn.ty = Datum::Identifier(copy);
        self.checked.changed = true;
    }

    /// What is known of each parameter of the function `call` calls
    fn known_arguments(
        &self,
        summary: &ContractSummary,
        arguments: &[Argument],
        call: &List,
    ) -> Variables {
        let mut variables: Variables = (0..summary.parameters.len())
            .map(|position| (parameter(position), Known::Unsupplied))
            .collect();
        for (argument, value) in arguments.iter().zip(&call.args[1..]) {
            if let Argument::Parameter(position) = argument {
                variables[*position].1 = self.known_argument(value);
            }
        }
        variables
    }

    /// What to say of `call` when `test`, which the types alone leave
    /// undecided, always fails given what contracts say of the arguments.
    fn refused_given_contracts(
        &mut self,
        summary: &ContractSummary,
        test: &ArgumentTest,
        arguments: &[Argument],
        call: &List,
    ) -> Option<String> {
        let with_contracts = self.types_with_contracts?;
        let types = core::mem::replace(&mut self.types, with_contracts);
        let mut variables = self.known_arguments(summary, arguments, call);
        let refused = self.truth(&test.test, &mut variables) == Some(false);
        let message = refused.then(|| self.violation_message(summary, test, &variables));
        self.types = types;
        message
    }

    /// Checks `expr` when it is a call of a contracted function, after the
    /// calls inside it.
    fn check_call(&mut self, expr: &mut ExprKind) {
        let ExprKind::List(call) = expr else { return };
        let Some((summary, arguments)) = self.contracted_call(call) else {
            self.call_copy_at_site(call);
            return;
        };

        self.fuel.set(MOST_STEPS_FOR_A_CALL);
        let mut variables = self.known_arguments(summary, &arguments, call);

        // The tests the call still has to make, each with whether it is
        // one the compiler decided and is only making to be verified
        let mut left = Vec::new();
        let mut decided = 0;
        for test in &summary.argument_tests {
            self.unconfirmed.set(false);
            match self.truth(&test.test, &mut variables) {
                // Not relied on yet, only verified
                Some(true) if self.proven == ProvenCalls::Unchecked => {
                    if self.unconfirmed.get() {
                        left.push((test, false));
                    } else {
                        decided += 1;
                    }
                }
                Some(true) => {
                    decided += 1;
                    left.push((test, true));
                }
                Some(false) => {
                    let message = self.violation_message(summary, test, &variables);
                    self.checked.violations.extend(
                        place_of_call(call).map(|span| ProvenViolation { span, message }),
                    );
                    self.call_at_site(call, summary);
                    return;
                }
                None => {
                    if let Some(message) = self.refused_given_contracts(summary, test, &arguments, call) {
                        self.checked.violations.extend(
                            place_of_call(call).map(|span| ProvenViolation { span, message }),
                        );
                        self.call_at_site(call, summary);
                        return;
                    }
                    left.push((test, false))
                }
            }
        }
        let undecided = left.iter().filter(|(_, verifying)| !verifying).count();
        // The function that makes the checks reads its keyword and optional
        // arguments out of a list, which the call can do without
        let listed = summary.parameters.iter().any(|x| x.optional || x.keyword.is_some());
        if self.proven == ProvenCalls::Checked
            || undecided > MOST_TESTS_AT_A_CALL
            || (undecided > 0 && decided == 0 && !listed)
        {
            self.call_at_site(call, summary);
            return;
        }

        self.checked.changed = true;
        if left.is_empty() && summary.result_tests.is_empty() {
            call.args[0] = operator_of(call, summary.function.clone());
            return;
        }
        *expr = self.checked_at_call(summary, call, &arguments, &left);
    }

    /// Has `call` make its checks in the function that takes where the call
    /// is. A call with no place in the source is left as it is, and is
    /// reported where the contract is.
    fn call_at_site(&mut self, call: &mut List, summary: &ContractSummary) {
        if let Some(place) = place_of_call(call) {
            call.args[0] = operator_of(call, ExprKind::atom(summary.sited()));
            call.args.insert(1, self.site_at(place));
            self.checked.changed = true;
        }
    }

    /// The site of a call at `place`, made by the module `place` is in
    fn site_at(&self, place: Span) -> ExprKind {
        let module = place
            .source_id
            .and_then(|source| self.sources.get_path(&source))
            .map(|path| path.to_string_lossy().into_owned());
        site(span_datum(place), module)
    }

    /// `call` with the checks of its contract written out where it is: the
    /// tests in `left`, then the function without its contract, then the
    /// checks of the result. Each test comes with whether it is being
    /// verified. One that isn't is reported when it fails, with the site of
    /// the call.
    fn checked_at_call(
        &self,
        summary: &ContractSummary,
        call: &List,
        arguments: &[Argument],
        left: &[(&ArgumentTest, bool)],
    ) -> ExprKind {
        let mut bindings = Vec::new();
        let mut forwarded = Vec::new();
        let mut given = vec![false; summary.parameters.len()];
        for (argument, value) in arguments.iter().zip(&call.args[1..]) {
            match argument {
                Argument::Keyword => forwarded.push(value.clone()),
                Argument::Parameter(position) => {
                    given[*position] = true;
                    bindings.push((ExprKind::atom(parameter(*position)), value.clone()));
                    forwarded.push(ExprKind::atom(parameter(*position)));
                }
            }
        }
        // The tests and the report of a result read every parameter
        for position in (0..given.len()).filter(|position| !given[*position]) {
            bindings.push((
                ExprKind::atom(parameter(position)),
                self.exports.name("the-unsupplied-arg"),
            ));
        }

        // A call with no place in the source is reported where the contract is
        let site = match place_of_call(call) {
            Some(place) => self.site_at(place),
            None => site(summary.location.clone(), None),
        };
        let calling = |function: ExprKind, leading: Vec<ExprKind>| {
            let operator = core::iter::once(operator_of(call, function));
            let passed = leading.into_iter().chain(forwarded.iter().cloned());
            let mut calling = List::new(operator.chain(passed).collect());
            calling.location = call.location;
            ExprKind::List(calling)
        };
        // A report found to be certain once the call is inlined is placed by these
        let mut violation = summary.result_violation_at(&site);
        if let ExprKind::List(report) = &mut violation {
            report.location = call.location;
            if let Some(reporter) = report.args.first_mut() {
                *reporter = operator_of(call, reporter.clone());
            }
        }
        let body = checked_call(
            calling(summary.function.clone(), Vec::new()),
            summary.result_tests.clone(),
            &violation,
        );
        let body = left.iter().rev().fold(body, |body, (test, verifying)| {
            let failed = if *verifying {
                proof_failure(&self.exports, summary.slow.resolve())
            } else {
                calling(
                    self.exports.name(ARGUMENT_VIOLATION),
                    vec![ExprKind::atom(summary.slow), site.clone()],
                )
            };
            if_expr(test.test.clone(), body, failed)
        });
        ExprKind::Let(Box::new(Let::new(
            bindings,
            body,
            SyntaxObject::default(Datum::Let),
        )))
    }

    fn violation_message(
        &self,
        summary: &ContractSummary,
        failed: &ArgumentTest,
        variables: &Variables,
    ) -> String {
        let function = name_in_module(summary.slow.resolve());
        let function = function.strip_suffix(SLOW).unwrap_or(function);
        let reason = match failed.subject {
            Subject::Precondition => format!("its #:pre condition {} is false", failed.contract),
            Subject::Argument(position) => {
                let value = match &variables[position].1 {
                    Known::Constant(value) => value.to_string(),
                    Known::Type(ty) => format!("of type {}", self.types.show(*ty)),
                    Known::Sized(shape, _) => shape.to_string(),
                    Known::Unsupplied | Known::Nothing => "what it is".to_string(),
                };
                format!(
                    "argument {} is {value}, which {} refuses",
                    summary.argument_name(position),
                    failed.contract
                )
            }
        };
        // The lengths the contract could have compared with
        let lengths: String = (variables.iter().enumerate())
            .filter(|(position, _)| !matches!(failed.subject, Subject::Argument(x) if x == *position))
            .filter_map(|(position, (_, known))| match known {
                Known::Sized(shape, _) => Some(format!(
                    ", and argument {} is {shape}",
                    summary.argument_name(position)
                )),
                _ => None,
            })
            .collect();
        format!("this call always breaks the contract of {function}: {reason}{lengths}")
    }
}

impl super::VisitorMutRefUnit for CallChecker<'_> {
    fn visit(&mut self, expr: &mut ExprKind) {
        super::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => self.visit_lambda_function(l),
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::List(l) => self.visit_list(l),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
            ExprKind::Atom(a) => self.use_copy_for_module(a),
            _ => {}
        });
        self.check_call(expr);
    }

    fn visit_set(&mut self, s: &mut Set) {
        self.visit(&mut s.expr);
    }

    fn visit_let(&mut self, l: &mut Let) {
        for (_, value) in l.bindings.iter_mut() {
            self.visit(value);
        }
        let bound = (l.bindings.iter())
            .filter_map(|(name, value)| self.bound(name, value, Some(&l.body_expr)))
            .collect();
        self.visit_with(bound, &mut l.body_expr);
    }

    // A function called where it is written is a `let`
    fn visit_list(&mut self, l: &mut List) {
        let bound = match l.args.split_first_mut() {
            Some((ExprKind::LambdaFunction(function), arguments))
                if !function.rest && function.args.len() == arguments.len() =>
            {
                for argument in arguments.iter_mut() {
                    self.visit(argument);
                }
                (function.args.iter().zip(arguments.iter()))
                    .filter_map(|(name, value)| self.bound(name, value, Some(&function.body)))
                    .collect()
            }
            _ => {
                // The function a call names is called, and not used as a value
                let named = matches!(l.args.first(), Some(ExprKind::Atom(_)));
                for expr in l.args.iter_mut().skip(named as usize) {
                    self.visit(expr);
                }
                return;
            }
        };
        if let Some(ExprKind::LambdaFunction(function)) = l.args.first_mut() {
            self.visit_with(bound, &mut function.body);
        }
    }

    fn visit_lambda_function(&mut self, l: &mut LambdaFunction) {
        let outer = self.scope.len();
        let parameters = l.args.iter().filter_map(|x| Some((*x.atom_identifier()?, None)));
        self.scope.extend(parameters);
        self.functions += 1;
        self.visit(&mut l.body);
        self.functions -= 1;
        self.scope.truncate(outer);
    }

    fn visit_define(&mut self, d: &mut Define) {
        // What a module provides is the function itself, for each module
        // that requires it to make its own copy of
        if (d.name.atom_identifier()).is_some_and(|x| x.resolve().starts_with(MODULE_PREFIX)) {
            return;
        }
        self.visit(&mut d.body);
        // A definition at the top of a module holds what it was given from then on
        if self.functions == 0 {
            let bound = self.bound(&d.name, &d.body, None);
            self.scope.extend(bound.filter(|(_, held)| held.is_some()));
        }
    }
}

impl core::fmt::Display for Shape {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "a {} of length {}", self.sequence.name(), self.length)
    }
}

/// The most steps of a module's own functions that checking one call runs.
/// A test that needs more is left to the program.
const MOST_STEPS_FOR_A_CALL: usize = 2000;

/// The most tests a call has written out where it is. A call with more
/// left goes to the function that makes them all.
const MOST_TESTS_AT_A_CALL: usize = 3;

/// `function` as the operator of a call put in place of `call`, where
/// errors about `call` point.
fn operator_of(call: &List, mut function: ExprKind) -> ExprKind {
    if let (ExprKind::Atom(function), Some(operator)) =
        (&mut function, call.first().and_then(|x| x.atom_syntax_object()))
    {
        function.syn.span = operator.span;
    }
    function
}

/// A name without the prefix of the module that defines it.
fn name_in_module(name: &str) -> &str {
    name.rsplit_once(MODULE_PREFIX_END).map_or(name, |x| x.1)
}

/// The call that reports a check the compiler took as decided, and that
/// came out the other way. `checked` names the function or the predicate.
fn proof_failure(exports: &ContractExports, checked: &str) -> ExprKind {
    let checked = name_in_module(checked);
    list(vec![
        exports.name("#%contract-proof-failed"),
        ExprKind::string_lit(checked.strip_suffix(SLOW).unwrap_or(checked).to_string()),
    ])
}
