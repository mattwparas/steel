use std::path::PathBuf;

use compact_str::CompactString;
use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::ast::{Define, If, LambdaFunction, Let, List, Set};
use steel_parser::tokens::Datum;
use thin_vec::ThinVec;

use crate::compiler::modules::{CompiledModule, MODULE_PREFIX};
use crate::parser::ast::ExprKind;
use crate::parser::interner::InternedString;
use crate::parser::parser::SyntaxObject;
use crate::parser::span::Span;

use super::VisitorMutUnit;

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
/// inlined. A failed check goes through `bind/c`'s function, which checks
/// again and reports it as before. Returns whether anything changed.
pub fn specialize_flat_contracts(
    exprs: &mut [ExprKind],
    modules: &crate::HashMap<PathBuf, CompiledModule>,
) -> bool {
    let Some(contracts) = modules
        .iter()
        .find(|(name, _)| name.to_str() == Some(CONTRACT_MODULE))
        .map(|(_, module)| module.prefix())
    else {
        return false;
    };

    let mut aliases = FxHashMap::default();
    let mut assigned = FxHashSet::default();
    let module_name: InternedString = (CompactString::new(MODULE_PREFIX) + &contracts).into();
    for expr in exprs.iter() {
        collect_aliases(expr, module_name, &mut aliases);
        AssignedNames(&mut assigned).visit(expr);
    }

    let exports = ContractExports {
        prefix: contracts,
        aliases,
    };

    let mut changed = false;
    for expr in exprs.iter_mut() {
        if let ExprKind::Begin(b) = expr {
            changed |= specialize_module(&mut b.exprs, &exports, &assigned);
        }
    }
    changed
}

/// The names the contract module's functions are bound to.
struct ContractExports {
    prefix: CompactString,
    // A module's own name for something the contract module provides
    aliases: FxHashMap<InternedString, InternedString>,
}

impl ContractExports {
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

/// Every variable something assigns with `set!`.
struct AssignedNames<'a>(&'a mut FxHashSet<InternedString>);

impl VisitorMutUnit for AssignedNames<'_> {
    fn visit_set(&mut self, s: &Set) {
        if let Some(name) = s.variable.atom_identifier() {
            self.0.insert(*name);
        }
        self.visit(&s.expr);
    }
}

fn specialize_module(
    exprs: &mut Vec<ExprKind>,
    exports: &ContractExports,
    assigned: &FxHashSet<InternedString>,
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
    assigned: &FxHashSet<InternedString>,
) -> Option<Vec<ExprKind>> {
    let ExprKind::List(bind) = value else {
        return None;
    };
    let [head, contract, function, ExprKind::Quote(_)] = bind.args.as_slice() else {
        return None;
    };
    if !exports.is(head, "bind/c") {
        return None;
    }
    let function_name = *function.atom_identifier()?;
    if assigned.contains(&function_name) {
        return None;
    }
    let ExprKind::List(contract) = contract else {
        return None;
    };

    let names = Names::of(function_name);
    let (parameters, body) = function_contract_checks(contract, function, &names, exports)
        .or_else(|| dependent_contract_checks(contract, function, &names, exports))?;

    let mut checked = define(
        names.checked,
        ExprKind::LambdaFunction(Box::new(LambdaFunction::new(
            parameters.into(),
            body,
            SyntaxObject::default(Datum::Lambda),
        ))),
    );
    // The function can take keyword and optional arguments, which the rest of
    // the program has already had lowered
    crate::parser::expand_visitor::expand_keyword_arguments(&mut checked).ok()?;

    let original = core::mem::replace(value, ExprKind::atom(names.checked));
    Some(vec![
        define(names.slow, original),
        checked,
        // Values the contract module looks up a function's contract on
        list(vec![
            exports.name("#%contract-attach"),
            ExprKind::atom(names.checked),
            ExprKind::atom(names.slow),
        ]),
    ])
}

/// What the definitions for one contracted function are called.
struct Names {
    /// The function `bind/c` made
    slow: InternedString,
    /// The function that makes the checks itself
    checked: InternedString,
    /// The result of a call, in the function that checks it
    output: InternedString,
}

impl Names {
    fn of(function: InternedString) -> Self {
        Names {
            slow: format!("{}##contract-slow", function.resolve()).into(),
            checked: format!("{}##contracted", function.resolve()).into(),
            output: "##contract-output".into(),
        }
    }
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
fn checked_call(call: ExprKind, tests: Vec<ExprKind>, violation: ExprKind, names: &Names) -> ExprKind {
    if tests.is_empty() {
        return call;
    }
    ExprKind::Let(Box::new(Let::new(
        vec![(ExprKind::atom(names.output), call)],
        guarded(tests, ExprKind::atom(names.output), &violation),
        SyntaxObject::default(Datum::Let),
    )))
}

/// The parameters and the body of a function that checks
/// `(make-function/c (make/c p 'p) ...)`.
fn function_contract_checks(
    contract: &List,
    function: &ExprKind,
    names: &Names,
    exports: &ContractExports,
) -> Option<(Vec<ExprKind>, ExprKind)> {
    let (make_function, conditions) = contract.args.split_first()?;
    if !exports.is(make_function, "make-function/c") || conditions.is_empty() {
        return None;
    }
    let checks = conditions
        .iter()
        .map(|condition| check_of(condition, exports, Operands::Numbers))
        .collect::<Option<Vec<_>>>()?;
    let (result, arguments) = checks.split_last()?;
    let arity = arguments.len();

    let body = checked_call(
        call_with_parameters(function.clone(), Vec::new(), arity),
        result.test(names.output).into_iter().collect(),
        list(vec![
            exports.name("#%contract-result-violation"),
            ExprKind::atom(names.slow),
            ExprKind::atom(names.output),
        ]),
        names,
    );

    // A failed argument check calls the function `bind/c` made, which reports it
    let failed = call_with_parameters(ExprKind::atom(names.slow), Vec::new(), arity);
    let tests = arguments
        .iter()
        .enumerate()
        .filter_map(|(i, check)| check.test(parameter(i)))
        .collect();
    Some((
        (0..arity).map(|i| ExprKind::atom(parameter(i))).collect(),
        guarded(tests, body, &failed),
    ))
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
        let [head, ExprKind::Quote(name), dependencies, contract, ExprKind::Quote(_), positions, keyword, optional] =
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

/// The arguments of an `->i` contract, each held in the parameter with its position.
struct Arguments<'a, 'b> {
    parts: &'b [Part<'a>],
    exports: &'b ContractExports,
}

impl Arguments<'_, '_> {
    fn unsupplied(&self, position: usize) -> ExprKind {
        list(vec![
            self.exports.name("unsupplied-arg?"),
            ExprKind::atom(parameter(position)),
        ])
    }

    /// The parameters of a function that takes the arguments
    fn parameters(&self) -> Vec<ExprKind> {
        let mut parameters = Vec::new();
        for (position, part) in self.parts.iter().enumerate() {
            parameters.extend(part.keyword.cloned());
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
            self.parts
                .iter()
                .filter(|x| x.optional && x.keyword.is_some() == keyword)
                .count()
        };
        (optional(false) + 1) << optional(true)
    }

    /// A call of `callee` with the arguments that were given. `position` is
    /// the next argument to decide on, and `given` what is passed so far.
    fn forwarded(&self, callee: &ExprKind, position: usize, given: Vec<ExprKind>) -> ExprKind {
        let Some(part) = self.parts.get(position) else {
            return list(core::iter::once(callee.clone()).chain(given).collect());
        };
        let mut with = given.clone();
        with.extend(part.keyword.cloned());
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
        match self.parts.get(position) {
            Some(part) if part.keyword.is_none() => {
                self.forwarded_keywords(callee, position + 1, given)
            }
            _ => self.forwarded(callee, position, given),
        }
    }
}

/// The parameters and the body of a function that checks
/// `(make-dependent-function/c arguments #f pre range post)`, an `->i`
/// contract with no `#:rest`.
fn dependent_contract_checks(
    contract: &List,
    function: &ExprKind,
    names: &Names,
    exports: &ContractExports,
) -> Option<(Vec<ExprKind>, ExprKind)> {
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
    let arguments = Arguments {
        parts: &parts,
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
        // An optional argument that was left out is not checked
        argument_tests.push(if parts[position].optional {
            if_expr(
                arguments.unsupplied(position),
                ExprKind::bool_lit(true),
                test,
            )
        } else {
            test
        });
    }
    if let Some(pre) = &pre {
        argument_tests.push(pre.condition_test(&variables)?);
    }

    let mut result_tests = Vec::new();
    if let Some(range) = &range {
        result_tests.extend(range.contract_test(names.output, &variables, exports)?);
        variables.insert(range.name, names.output);
    }
    if let Some(post) = &post {
        result_tests.push(post.condition_test(&variables)?);
    }

    let body = checked_call(
        arguments.forwarded(function, 0, Vec::new()),
        result_tests,
        call_with_parameters(
            exports.name("#%dependent-result-violation"),
            vec![ExprKind::atom(names.slow), ExprKind::atom(names.output)],
            parts.len(),
        ),
        names,
    );
    let failed = arguments.forwarded(&ExprKind::atom(names.slow), 0, Vec::new());
    Some((
        arguments.parameters(),
        guarded(argument_tests, body, &failed),
    ))
}

/// The check a contract expression stands for, when it is one this pass can
/// write out: `any/c`, a builtin predicate, a comparison like `(</c n)`, and
/// `and/c` and `or/c` of those.
fn check_of(condition: &ExprKind, exports: &ContractExports, operands: Operands) -> Option<Check> {
    if exports.is(condition, "any/c") {
        return Some(Check::Nothing);
    }
    if let Some(name) = condition.atom_identifier() {
        let builtin = name.resolve().strip_prefix("#%prim.")?;
        return (TYPE_PREDICATES.contains(&builtin) || NUMBER_PREDICATES.contains(&builtin))
            .then_some(Check::Predicate(*name));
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
pub struct ProvenViolation {
    pub span: Span,
    pub message: String,
}

/// What `call` says about a contract, when it is a call that reports a violation.
fn violation_message(call: &List) -> Option<String> {
    let name = call.first_ident()?.resolve();
    let name = name.rsplit_once(MODULE_PREFIX_END).map_or(name, |x| x.1);
    if let Some(function) = name.strip_suffix("##contract-slow") {
        return Some(format!(
            "this call always breaks the contract of {function}"
        ));
    }
    if name == "#%contract-result-violation" || name == "#%dependent-result-violation" {
        let function = call.args.get(1)?.atom_identifier()?.resolve();
        let function = function
            .rsplit_once(MODULE_PREFIX_END)
            .map_or(function, |x| x.1);
        return Some(format!(
            "the result of this call always breaks the contract of {}",
            function.strip_suffix("##contract-slow").unwrap_or(function)
        ));
    }
    None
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
