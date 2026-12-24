use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::{
    ast::{Define, ExprKind, If, LambdaFunction, List},
    interner::InternedString,
    parser::SyntaxObject,
    span::Span,
    tokens::Datum,
};
use thin_vec::ThinVec;

use super::analysis::{bound_names, set_targets};
use crate::compiler::program::is_closed_global;

// More than this and the merged function is too large to be worth it
const MOST_MEMBERS: usize = 8;
const MOST_ARGUMENTS: usize = 7;

// A top level function that can be part of a group: defined once, never
// assigned, and with a fixed number of arguments
struct Candidate<'a> {
    name: InternedString,
    function: &'a LambdaFunction,
}

fn top_level_defines<'a>(exprs: &'a [ExprKind], found: &mut Vec<(&'a ExprKind, &'a ExprKind)>) {
    for expr in exprs {
        match expr {
            ExprKind::Begin(b) => top_level_defines(&b.exprs, found),
            ExprKind::Define(d) => found.push((&d.name, &d.body)),
            _ => {}
        }
    }
}

// Calls `visit` with every expression in `expr` that is evaluated, outermost
// first. Quoted data is not.
fn each_expr<'a>(expr: &'a ExprKind, visit: &mut dyn FnMut(&'a ExprKind)) {
    super::with_stack(|| {
        visit(expr);
        match expr {
            ExprKind::If(f) => {
                each_expr(&f.test_expr, visit);
                each_expr(&f.then_expr, visit);
                each_expr(&f.else_expr, visit);
            }
            ExprKind::Let(l) => {
                l.bindings.iter().for_each(|(_, value)| each_expr(value, visit));
                each_expr(&l.body_expr, visit);
            }
            ExprKind::Define(d) => each_expr(&d.body, visit),
            ExprKind::LambdaFunction(l) => each_expr(&l.body, visit),
            ExprKind::Begin(b) => b.exprs.iter().for_each(|e| each_expr(e, visit)),
            ExprKind::Return(r) => each_expr(&r.expr, visit),
            ExprKind::List(l) => l.args.iter().for_each(|e| each_expr(e, visit)),
            ExprKind::Set(s) => {
                each_expr(&s.variable, visit);
                each_expr(&s.expr, visit);
            }
            _ => {}
        }
    })
}

fn each_expr_mut(expr: &mut ExprKind, visit: &mut dyn FnMut(&mut ExprKind)) {
    super::with_stack(|| {
        visit(expr);
        match expr {
            ExprKind::If(f) => {
                each_expr_mut(&mut f.test_expr, visit);
                each_expr_mut(&mut f.then_expr, visit);
                each_expr_mut(&mut f.else_expr, visit);
            }
            ExprKind::Let(l) => {
                l.bindings
                    .iter_mut()
                    .for_each(|(_, value)| each_expr_mut(value, visit));
                each_expr_mut(&mut l.body_expr, visit);
            }
            ExprKind::Define(d) => each_expr_mut(&mut d.body, visit),
            ExprKind::LambdaFunction(l) => each_expr_mut(&mut l.body, visit),
            ExprKind::Begin(b) => b.exprs.iter_mut().for_each(|e| each_expr_mut(e, visit)),
            ExprKind::Return(r) => each_expr_mut(&mut r.expr, visit),
            ExprKind::List(l) => l.args.iter_mut().for_each(|e| each_expr_mut(e, visit)),
            ExprKind::Set(s) => {
                each_expr_mut(&mut s.variable, visit);
                each_expr_mut(&mut s.expr, visit);
            }
            _ => {}
        }
    })
}

// The names bound by a `let` or as an argument anywhere in the program
fn local_names(exprs: &[ExprKind]) -> FxHashSet<InternedString> {
    let mut names = FxHashSet::default();
    for expr in exprs {
        each_expr(expr, &mut |expr| match expr {
            ExprKind::Let(l) => {
                names.extend(l.bindings.iter().filter_map(|(name, _)| name.atom_identifier()));
            }
            ExprKind::LambdaFunction(l) => {
                names.extend(l.args.iter().filter_map(|x| x.atom_identifier()));
            }
            _ => {}
        });
    }
    names
}

// Whether the arguments of `function` can be given other names: each is a
// plain name, bound once, and never assigned
fn arguments_can_be_renamed(
    function: &LambdaFunction,
    assigned: &FxHashSet<InternedString>,
) -> bool {
    let bound_inside = bound_names(core::slice::from_ref(&function.body));
    let mut seen = FxHashSet::default();
    function.args.iter().all(|arg| {
        arg.atom_identifier().is_some_and(|name| {
            seen.insert(*name) && !assigned.contains(name) && !bound_inside.contains(name)
        })
    })
}

fn candidates(exprs: &[ExprKind]) -> Vec<Candidate<'_>> {
    let mut defines = Vec::new();
    top_level_defines(exprs, &mut defines);

    let mut times_defined: FxHashMap<InternedString, usize> = FxHashMap::default();
    for (name, _) in &defines {
        if let Some(name) = name.atom_identifier() {
            *times_defined.entry(*name).or_default() += 1;
        }
    }
    let assigned = set_targets(exprs);
    let local = local_names(exprs);

    defines
        .into_iter()
        .filter_map(|(name, body)| {
            let name = *name.atom_identifier()?;
            let ExprKind::LambdaFunction(function) = body else {
                return None;
            };
            // A later compile can define an open global again, and the
            // others of its group would go on calling the old one
            let stable = is_closed_global(name.resolve())
                && times_defined[&name] == 1
                && !assigned.contains(&name)
                && !local.contains(&name);
            let plain = !function.rest
                && !function.kwargs
                && function.args.len() <= MOST_ARGUMENTS
                && arguments_can_be_renamed(function, &assigned);
            (stable && plain).then_some(Candidate { name, function })
        })
        .collect()
}

// Calls `found` with the function called and the number of arguments of every
// call in tail position in `expr`
fn each_tail_call(expr: &ExprKind, found: &mut dyn FnMut(&InternedString, usize)) {
    match expr {
        ExprKind::If(f) => {
            each_tail_call(&f.then_expr, found);
            each_tail_call(&f.else_expr, found);
        }
        ExprKind::Begin(b) => {
            if let Some(last) = b.exprs.last() {
                each_tail_call(last, found);
            }
        }
        ExprKind::Let(l) => each_tail_call(&l.body_expr, found),
        ExprKind::List(l) => {
            if let Some(called) = l.first_ident() {
                found(called, l.args.len() - 1);
            }
        }
        _ => {}
    }
}

/// The groups of top level functions that reach each other through calls in
/// tail position only, each as indices into the functions it was given.
fn groups(functions: &[Candidate<'_>]) -> Vec<Vec<usize>> {
    let index_of: FxHashMap<InternedString, usize> = functions
        .iter()
        .enumerate()
        .map(|(i, f)| (f.name, i))
        .collect();

    let mut calls: Vec<Vec<usize>> = Vec::with_capacity(functions.len());
    for candidate in functions {
        let mut called = Vec::new();
        each_tail_call(&candidate.function.body, &mut |name, given| {
            if let Some(&callee) = index_of.get(name) {
                if functions[callee].function.args.len() == given && !called.contains(&callee) {
                    called.push(callee);
                }
            }
        });
        calls.push(called);
    }

    strongly_connected(&calls)
        .into_iter()
        .filter(|group| group.len() > 1 && group.len() <= MOST_MEMBERS)
        .collect()
}

// Tarjan's algorithm, with its own stack since a chain of calls can be long
fn strongly_connected(edges: &[Vec<usize>]) -> Vec<Vec<usize>> {
    const UNSEEN: usize = usize::MAX;
    let count = edges.len();
    let mut order = vec![UNSEEN; count];
    let mut lowest = vec![0; count];
    let mut on_stack = vec![false; count];
    let mut stack = Vec::new();
    let mut next_order = 0;
    let mut found = Vec::new();

    for start in 0..count {
        if order[start] != UNSEEN {
            continue;
        }
        // (node, next edge to look at)
        let mut work = vec![(start, 0)];
        while let Some(&mut (node, ref mut edge)) = work.last_mut() {
            if *edge == 0 {
                order[node] = next_order;
                lowest[node] = next_order;
                next_order += 1;
                stack.push(node);
                on_stack[node] = true;
            }
            if let Some(&next) = edges[node].get(*edge) {
                *edge += 1;
                if order[next] == UNSEEN {
                    work.push((next, 0));
                } else if on_stack[next] {
                    lowest[node] = lowest[node].min(order[next]);
                }
                continue;
            }
            work.pop();
            if let Some(&(parent, _)) = work.last() {
                lowest[parent] = lowest[parent].min(lowest[node]);
            }
            if lowest[node] == order[node] {
                let mut group = Vec::new();
                loop {
                    let member = stack.pop().expect("the node itself is on the stack");
                    on_stack[member] = false;
                    group.push(member);
                    if member == node {
                        break;
                    }
                }
                group.sort_unstable();
                found.push(group);
            }
        }
    }
    found
}

/// Prints the groups found, for `STEEL_TAIL_GROUPS_DEBUG`.
pub(crate) fn print_groups(exprs: &[ExprKind]) {
    let functions = candidates(exprs);
    for group in groups(&functions) {
        let names: Vec<String> = group
            .iter()
            .map(|&i| {
                let f = &functions[i];
                let loops = calls_itself_last(f);
                format!(
                    "{}/{}{}",
                    f.name.resolve(),
                    f.function.args.len(),
                    if loops { " (loops)" } else { "" }
                )
            })
            .collect();
        eprintln!("[tail-groups] {}", names.join(", "));
    }
}

fn calls_itself_last(candidate: &Candidate<'_>) -> bool {
    let mut loops = false;
    each_tail_call(&candidate.function.body, &mut |name, _| {
        loops |= *name == candidate.name
    });
    loops
}

struct Member {
    name: InternedString,
    arguments: usize,
}

// One function to stand for a group. Its first argument says which member
// to run, and that member's arguments follow.
struct Merged {
    name: InternedString,
    members: Vec<Member>,
    most_arguments: usize,
}

impl Merged {
    fn call(&self, member: usize, mut given: ThinVec<ExprKind>) -> ExprKind {
        let mut args = ThinVec::with_capacity(self.most_arguments + 2);
        args.push(ExprKind::atom(self.name));
        args.push(ExprKind::integer_literal(member as isize, Span::default()));
        args.append(&mut given);
        // Arguments the member doesn't have
        while args.len() < self.most_arguments + 2 {
            args.push(ExprKind::bool_lit(false));
        }
        ExprKind::List(List::new(args))
    }
}

fn plan(exprs: &[ExprKind]) -> Vec<Merged> {
    let functions = candidates(exprs);
    groups(&functions)
        .into_iter()
        .map(|mut group| {
            // The members that loop come first, since the one to run is
            // found by going down the list on every round
            group.sort_by_key(|&i| !calls_itself_last(&functions[i]));
            let members: Vec<Member> = group
                .iter()
                .map(|&i| Member {
                    name: functions[i].name,
                    arguments: functions[i].function.args.len(),
                })
                .collect();
            Merged {
                name: format!("{}##tail-group", members[0].name.resolve()).into(),
                most_arguments: members.iter().map(|m| m.arguments).max().unwrap_or(0),
                members,
            }
        })
        .collect()
}

fn rename(expr: &mut ExprKind, names: &FxHashMap<InternedString, InternedString>) {
    each_expr_mut(expr, &mut |expr| {
        if let ExprKind::Atom(a) = expr {
            if let Datum::Identifier(name) = &mut a.syn.ty {
                if let Some(new) = names.get(name) {
                    *name = *new;
                }
            }
        }
    });
}

fn each_define_mut(exprs: &mut [ExprKind], visit: &mut dyn FnMut(&mut Define)) {
    for expr in exprs {
        match expr {
            ExprKind::Begin(b) => each_define_mut(&mut b.exprs, visit),
            ExprKind::Define(d) => visit(d),
            _ => {}
        }
    }
}

// Puts `new` right before the first definition of one of `names`
fn define_before(
    exprs: &mut Vec<ExprKind>,
    names: &FxHashSet<InternedString>,
    new: ExprKind,
) -> Option<ExprKind> {
    let mut new = Some(new);
    for i in 0..exprs.len() {
        match &mut exprs[i] {
            ExprKind::Begin(b) => {
                new = define_before(&mut b.exprs, names, new.take()?);
                if new.is_none() {
                    return None;
                }
            }
            ExprKind::Define(d) if d.name.atom_identifier().is_some_and(|x| names.contains(x)) => {
                exprs.insert(i, new.take()?);
                return None;
            }
            _ => {}
        }
    }
    new
}

/// Merges each group of functions that call each other in tail position
/// into one function, so those calls become the loop of that function.
///
/// ```text
/// (define (even? n) (if (= n 0) #t (odd? (- n 1))))
/// (define (odd? n) (if (= n 0) #f (even? (- n 1))))
/// ```
///
/// becomes
///
/// ```text
/// (define (group which n)
///   (if (= which 0)
///       (if (= n 0) #t (group 1 (- n 1)))
///       (if (= n 0) #f (group 0 (- n 1)))))
/// (define (even? n) (group 0 n))
/// (define (odd? n) (group 1 n))
/// ```
///
/// with every call of `even?` and `odd?` in the program calling `group`.
pub(crate) fn merge_tail_groups(exprs: &mut Vec<ExprKind>) -> usize {
    let merged = plan(exprs);
    if merged.is_empty() {
        return 0;
    }

    // (group, member) of each function
    let mut place: FxHashMap<InternedString, (usize, usize)> = FxHashMap::default();
    for (g, group) in merged.iter().enumerate() {
        for (m, member) in group.members.iter().enumerate() {
            place.insert(member.name, (g, m));
        }
    }

    // Calls with the wrong number of arguments stay as they are, and fail
    // as they did
    for expr in exprs.iter_mut() {
        each_expr_mut(expr, &mut |expr| {
            let ExprKind::List(l) = expr else {
                return;
            };
            let Some(&(g, m)) = l.first_ident().and_then(|name| place.get(name)) else {
                return;
            };
            if l.args.len() - 1 != merged[g].members[m].arguments {
                return;
            }
            let mut given = core::mem::take(&mut l.args);
            given.remove(0);
            *expr = merged[g].call(m, given);
        });
    }

    // Each member keeps its name and arguments, and calls the group. Its
    // body moves into the group under the group's argument names.
    let mut bodies: Vec<Vec<Option<(ExprKind, SyntaxObject)>>> = merged
        .iter()
        .map(|group| group.members.iter().map(|_| None).collect())
        .collect();
    let argument_name = |g: usize, i: usize| -> InternedString {
        format!("{}-argument{i}", merged[g].name.resolve()).into()
    };
    each_define_mut(exprs, &mut |define| {
        let Some(&(g, m)) = define.name.atom_identifier().and_then(|x| place.get(x)) else {
            return;
        };
        let ExprKind::LambdaFunction(function) = &mut define.body else {
            return;
        };
        let names: FxHashMap<InternedString, InternedString> = function
            .args
            .iter()
            .enumerate()
            .filter_map(|(i, arg)| Some((*arg.atom_identifier()?, argument_name(g, i))))
            .collect();
        let given = function
            .args
            .iter()
            .filter_map(|arg| arg.atom_identifier().map(|name| ExprKind::atom(*name)))
            .collect();
        let mut body = core::mem::replace(&mut function.body, merged[g].call(m, given));
        rename(&mut body, &names);
        bodies[g][m] = Some((body, function.location.clone()));
    });

    for (g, (group, bodies)) in merged.iter().zip(bodies).enumerate() {
        let which: InternedString = format!("{}-member", group.name.resolve()).into();
        let mut location = None;
        let mut body: Option<ExprKind> = None;
        for (m, found) in bodies.into_iter().enumerate().rev() {
            let (member, at) = found.expect("every member is a definition");
            body = Some(match body {
                // The last one needs no test
                None => member,
                Some(rest) => {
                    let test = ExprKind::List(List::new(
                        [
                            ExprKind::ident("#%prim.="),
                            ExprKind::atom(which),
                            ExprKind::integer_literal(m as isize, Span::default()),
                        ]
                        .into_iter()
                        .collect(),
                    ));
                    ExprKind::If(Box::new(If::new(
                        test,
                        member,
                        rest,
                        SyntaxObject::default(Datum::If),
                    )))
                }
            });
            location = Some(at);
        }
        let location = location.expect("a group has members");
        let mut args: ThinVec<ExprKind> = ThinVec::with_capacity(group.most_arguments + 1);
        args.push(ExprKind::atom(which));
        args.extend((0..group.most_arguments).map(|i| ExprKind::atom(argument_name(g, i))));
        let function = LambdaFunction::new(args, body.expect("a group has members"), location);
        let define = ExprKind::Define(Box::new(Define::new(
            ExprKind::atom(group.name),
            ExprKind::LambdaFunction(Box::new(function)),
            SyntaxObject::default(Datum::Define),
        )));
        let names: FxHashSet<InternedString> = group.members.iter().map(|m| m.name).collect();
        let left = define_before(exprs, &names, define);
        debug_assert!(left.is_none());
    }

    merged.len()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parser::Parser;

    // Names as a module's are, so they count as closed
    fn merged_program(source: &str) -> (usize, String) {
        let source = source.replace("m:", "mm1__%#__");
        let mut exprs = Parser::parse(&source).unwrap();
        let groups = merge_tail_groups(&mut exprs);
        let text = exprs
            .iter()
            .map(|e| e.to_string())
            .collect::<Vec<_>>()
            .join(" ")
            .replace("mm1__%#__", "m:")
            .replace("m:a##tail-group", "G");
        (groups, text)
    }

    #[test]
    fn functions_that_tail_call_each_other_become_one() {
        let (groups, text) = merged_program(
            "(define m:a (lambda (n) (if (m:done? n) 1 (m:b n 2))))
             (define m:b (lambda (n k) (m:a (m:next n k))))
             (m:a (m:b 1 2))",
        );
        assert_eq!(groups, 1);
        assert_eq!(
            text,
            "(define G (lambda (G-member G-argument0 G-argument1) \
             (if (#%prim.= G-member 0) \
             (if (m:done? G-argument0) 1 (G 1 G-argument0 2)) \
             (G 0 (m:next G-argument0 G-argument1) #false)))) \
             (define m:a (lambda (n) (G 0 n #false))) \
             (define m:b (lambda (n k) (G 1 n k))) \
             (G 0 (G 1 1 2) #false)"
        );
    }

    #[test]
    fn a_member_that_loops_is_tested_for_first() {
        let (groups, text) = merged_program(
            "(define m:a (lambda (n) (m:b n)))
             (define m:b (lambda (n) (if n (m:b n) (m:a n))))",
        );
        assert_eq!(groups, 1);
        assert!(
            text.contains("(define m:b (lambda (n) (m:b##tail-group 0 n)))"),
            "{text}"
        );
    }

    #[test]
    fn functions_stay_apart_when_merging_could_change_what_runs() {
        for unchanged in [
            // The call back is not the last thing done
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda (n) (+ 1 (m:a n))))",
            // One of them is assigned
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda (n) (m:a n))) (set! m:b 1)",
            // One of them takes any number of arguments
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda n (m:a n)))",
            // A local variable has the name of one of them
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda (m:a) (m:a 1)))",
            // An argument is assigned
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda (n) (begin (set! n 1) (m:a n))))",
            // Names a later compile can define again
            "(define a (lambda (n) (b n))) (define b (lambda (n) (a n)))",
        ] {
            let (groups, text) = merged_program(unchanged);
            let (_, original) = (0, Parser::parse(&unchanged.replace("m:", "mm1__%#__")).unwrap());
            let original = original
                .iter()
                .map(|e| e.to_string())
                .collect::<Vec<_>>()
                .join(" ")
                .replace("mm1__%#__", "m:");
            assert_eq!(groups, 0, "{unchanged}");
            assert_eq!(text, original);
        }
    }

    #[test]
    fn a_call_with_the_wrong_number_of_arguments_is_left_to_fail() {
        let (_, text) = merged_program(
            "(define m:a (lambda (n) (m:b n))) (define m:b (lambda (n) (m:a n))) (m:a 1 2)",
        );
        assert!(text.ends_with("(m:a 1 2)"), "{text}");
    }
}
