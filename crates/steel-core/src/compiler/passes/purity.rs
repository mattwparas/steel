use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::ast::{Begin, If, LambdaFunction, Let, List};

use crate::parser::ast::ExprKind;
use crate::parser::interner::InternedString;
use crate::rvals::SteelVal;

use super::with_stack;

/// The builtins that can be run when compiling, by name. A call of one with
/// the same arguments gives the same result and changes nothing.
pub(crate) type ConstantBuiltins =
    crate::values::HashMap<InternedString, SteelVal, rustc_hash::FxBuildHasher>;

/// The functions `block` defines at its top that are pure, by name: calling
/// one with the same arguments gives the same result and changes nothing,
/// though it can raise. `assigned` is the names something assigns.
///
/// A pure function has no `set!`, makes no closure, and calls only the
/// builtins in `constants`, functions it is given by `let`, and other pure
/// functions of the block. It refers to nothing else outside itself.
pub(crate) fn pure_functions<'a>(
    block: &'a [ExprKind],
    assigned: &FxHashMap<InternedString, usize>,
    constants: &ConstantBuiltins,
) -> FxHashMap<InternedString, &'a LambdaFunction> {
    let mut defined: FxHashMap<InternedString, usize> = FxHashMap::default();
    for expr in block {
        if let ExprKind::Define(d) = expr {
            if let Some(name) = d.name.atom_identifier() {
                *defined.entry(*name).or_default() += 1;
            }
        }
    }
    let mut pure: FxHashMap<InternedString, &LambdaFunction> = block
        .iter()
        .filter_map(|expr| {
            let ExprKind::Define(d) = expr else {
                return None;
            };
            let name = *d.name.atom_identifier()?;
            let ExprKind::LambdaFunction(function) = &d.body else {
                return None;
            };
            let defined_once = defined.get(&name) == Some(&1) && !assigned.contains_key(&name);
            (defined_once && !function.rest).then_some((name, &**function))
        })
        .collect();

    // Each starts out taken as pure. One that is not takes with it the ones
    // that call it, until none is left to take out.
    loop {
        let names: FxHashSet<InternedString> = pure.keys().copied().collect();
        let before = pure.len();
        pure.retain(|_, function| {
            let mut body = Body {
                functions: &names,
                constants,
                locals: function.args.iter().filter_map(local).collect(),
                pure: true,
            };
            body.visit(&function.body);
            body.pure
        });
        if pure.len() == before {
            return pure;
        }
    }
}

fn local(name: &ExprKind) -> Option<InternedString> {
    name.atom_identifier().copied()
}

/// Whether the body of a function is pure, given the functions taken to be.
struct Body<'a> {
    functions: &'a FxHashSet<InternedString>,
    constants: &'a ConstantBuiltins,
    locals: Vec<InternedString>,
    pure: bool,
}

impl Body<'_> {
    fn visit(&mut self, expr: &ExprKind) {
        if !self.pure {
            return;
        }
        with_stack(|| match expr {
            ExprKind::Atom(a) => {
                // A variable of its own. Any other name is something outside.
                if let Some(name) = a.ident() {
                    self.pure = self.locals.contains(name);
                }
            }
            ExprKind::Quote(_) => {}
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::List(l) => self.visit_call(l),
            _ => self.pure = false,
        })
    }

    fn visit_if(&mut self, f: &If) {
        self.visit(&f.test_expr);
        self.visit(&f.then_expr);
        self.visit(&f.else_expr);
    }

    fn visit_begin(&mut self, b: &Begin) {
        for expr in &b.exprs {
            self.visit(expr);
        }
    }

    fn visit_let(&mut self, l: &Let) {
        for (_, value) in &l.bindings {
            self.visit(value);
        }
        self.visit_with(l.bindings.iter().filter_map(|(name, _)| local(name)), &l.body_expr);
    }

    fn visit_with(&mut self, bound: impl Iterator<Item = InternedString>, body: &ExprKind) {
        let outer = self.locals.len();
        self.locals.extend(bound);
        self.visit(body);
        self.locals.truncate(outer);
    }

    fn visit_call(&mut self, call: &List) {
        let Some((function, arguments)) = call.args.split_first() else {
            return;
        };
        for argument in arguments {
            self.visit(argument);
        }
        match function {
            // A function called where it is written is a `let`
            ExprKind::LambdaFunction(applied)
                if !applied.rest && applied.args.len() == arguments.len() =>
            {
                self.visit_with(applied.args.iter().filter_map(local), &applied.body)
            }
            ExprKind::Atom(a) => {
                // A local could hold any function
                self.pure = a.ident().is_some_and(|name| {
                    !self.locals.contains(name)
                        && (self.functions.contains(name) || self.constants.contains_key(name))
                })
            }
            _ => self.pure = false,
        }
    }
}
