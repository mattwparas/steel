use super::{
    constants::ConstantMap,
    passes::analysis::{
        Analysis,
        CallKind::{Normal, SelfTailCall, TailCall},
    },
};
use crate::compiler::process_tables::FUNCTION_ID;
use crate::compiler::session::LOCAL_FUNCTION_IDS;
use crate::{
    compiler::passes::analysis::IdentifierStatus::{
        Captured, Free, Global, HeapAllocated, LetVar, Local, LocallyDefinedFunction,
    },
    core::{
        instructions::{u24, Instruction},
        labels::{resolve_labels, LabeledInstruction, Reloc},
        opcode::OpCode,
    },
    parser::{
        ast::{Atom, ExprKind, List},
        parser::SyntaxObject,
        tokens::Datum,
        tryfrom_visitor::TryFromExprKindForSteelVal,
        visitors::VisitorMut,
    },
    rvals::IntoSteelVal,
    stop, SteelVal,
};
use smallvec::SmallVec;
use steel_parser::tokens::{IntLiteral, NumberLiteral, RealLiteral};

use crate::rvals::Result;

// TODO: Have this interner also be a part of what gets saved...

/// Runs `f` with function ids numbered from 0, as a module's own
pub(crate) fn with_local_function_ids<T>(f: impl FnOnce() -> T) -> T {
    let outer = LOCAL_FUNCTION_IDS.with(|ids| ids.replace(Some(0)));
    let result = f();
    LOCAL_FUNCTION_IDS.with(|ids| ids.set(outer));
    result
}

pub fn fresh_function_id() -> usize {
    if let Some(next) = LOCAL_FUNCTION_IDS.with(|ids| ids.get()) {
        LOCAL_FUNCTION_IDS.with(|ids| ids.set(Some(next + 1)));
        return next;
    }
    FUNCTION_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

pub struct CodeGenerator<'a> {
    pub(crate) instructions: Vec<LabeledInstruction>,
    constant_map: &'a mut ConstantMap,
    analysis: &'a Analysis,
    local_count: Vec<usize>,
    // In a debug compile (`debug_compile`): what a debugger needs about the
    // functions made, recorded in the compile session
    debug: bool,
    // The variable the next function made is bound to
    name_hint: Option<crate::steel_vm::debugger::Binder>,
    // The variables the lets here bind, by position in `instructions`
    debug_locals: Vec<crate::steel_vm::debugger::LocalDebug>,
    // Where in `instructions` the functions made here are
    debug_functions: Vec<core::ops::Range<usize>>,
}

// A variable where it is bound by `binder`, for a debugger. `value` is what it
// is bound to, if that is known: a box the compiler made holds the value.
fn debug_binder(
    binder: &ExprKind,
    value: Option<&ExprKind>,
) -> Option<crate::steel_vm::debugger::Binder> {
    let atom = binder.atom_syntax_object()?;
    let name = *binder.atom_identifier()?;
    let boxed = value
        .and_then(|value| value.list())
        .and_then(|list| list.first_ident())
        .is_some_and(|head| head.resolve() == "#%box");
    let binder = crate::steel_vm::debugger::Binder {
        name,
        span: atom.span,
        boxed,
    };
    crate::compiler::session::BINDERS.with(|binders| {
        binders.borrow_mut().insert(name, binder.clone());
    });
    Some(binder)
}

/// Converts a syntax object's token into a `SteelVal` or returns an error if it is not a valid
/// `SteelVal`.
fn eval_atom(t: &SyntaxObject) -> Result<SteelVal> {
    try_eval_atom_with_context(t)
}

/// This is similar to eval_atom but does not allocate a string on a failed match.
fn try_eval_atom(t: &SyntaxObject) -> Option<SteelVal> {
    match &t.ty {
        Datum::BooleanLiteral(b) => Some((*b).into()),
        Datum::Number(n) => n.resolve().into_steelval().ok(),
        Datum::StringLiteral(s) => Some(SteelVal::StringV(s.to_string().into())),
        Datum::CharacterLiteral(c) => Some(SteelVal::CharV(*c)),
        // TODO: Keywords shouldn't be misused as an expression - only in function calls are keywords allowed
        Datum::Keyword(k) => Some(crate::rvals::keyword_argument(k.resolve())),
        _what => None,
    }
}

fn try_eval_atom_with_context(t: &SyntaxObject) -> Result<SteelVal> {
    match &t.ty {
        Datum::BooleanLiteral(b) => Ok((*b).into()),
        Datum::Number(n) => n.resolve().into_steelval().map_err(|e| e.with_span(t.span)),
        Datum::StringLiteral(s) => Ok(SteelVal::StringV(s.clone().into())),
        Datum::CharacterLiteral(c) => Ok(SteelVal::CharV(*c)),
        Datum::Keyword(k) => Ok(crate::rvals::keyword_argument(k.resolve())),
        _what => {
            stop!(UnexpectedToken => t.ty; t.span)
        }
    }
}

impl<'a> CodeGenerator<'a> {
    pub fn new(constant_map: &'a mut ConstantMap, analysis: &'a Analysis) -> Self {
        CodeGenerator {
            instructions: Vec::new(),
            constant_map,
            analysis,
            local_count: Vec::new(),
            debug: crate::compiler::session::debug_compile(),
            name_hint: None,
            debug_locals: Vec::new(),
            debug_functions: Vec::new(),
        }
    }

    /// `top_level_compile`, and the payloads to relocate (`Reloc`)
    pub fn top_level_compile_relocatable(
        mut self,
        expr: &ExprKind,
    ) -> Result<(Vec<Instruction>, Vec<(usize, Reloc)>)> {
        crate::limits::check("compiling")?;
        self.visit(expr)?;
        self.instructions
            .push(LabeledInstruction::builder(OpCode::POPPURE));
        Ok(crate::core::labels::resolve_labels_relocatable(
            self.instructions,
        ))
    }

    pub fn top_level_compile(mut self, expr: &ExprKind) -> Result<Vec<Instruction>> {
        // Once a form, as generating its code takes time in proportion to its size
        crate::limits::check("compiling")?;
        self.visit(expr)?;
        self.instructions
            .push(LabeledInstruction::builder(OpCode::POPPURE));

        Ok(resolve_labels(self.instructions))
    }

    fn push(&mut self, instr: LabeledInstruction) {
        self.instructions.push(instr);
    }

    fn len(&self) -> usize {
        self.instructions.len()
    }

    fn specialize_constant(&mut self, syn: &SyntaxObject) -> Result<()> {
        let value = eval_atom(syn)?;

        let idx = self.constant_map.add_or_get(value);
        // First, lets check that the value fits
        self.push(
            LabeledInstruction::builder(OpCode::PUSHCONST)
                .payload(idx)
                .reloc(Reloc::Constant)
                .contents(syn.clone()),
        );
        Ok(())
    }

    fn specialize_immediate(&self, l: &List) -> Option<OpCode> {
        if cfg!(feature = "jit2") {
            return None;
        }

        if l.args.len() == 3 {
            let function = l.first()?;

            let _ = l.args[1].atom_identifier()?;
            let _ = eval_atom(l.args[2].atom_syntax_object()?).ok()?;

            if let Some(info) = self.analysis.get(function.atom_syntax_object()?) {
                if info.kind == Free || info.kind == Global {
                    return match function.atom_identifier().unwrap().resolve() {
                        "+" | "#%prim.+" => Some(OpCode::ADDIMMEDIATE),
                        "-" | "#%prim.-" => Some(OpCode::SUBIMMEDIATE),
                        "<=" | "#%prim.<=" => Some(OpCode::LTEIMMEDIATE),
                        _ => None,
                    };
                }
            }
        }

        None
    }

    fn should_specialize_call(&self, l: &List) -> Option<OpCode> {
        if cfg!(feature = "jit2") {
            return None;
        }

        if l.args.len() == 3 {
            let function = l.first()?;

            let _ = l.args[1].atom_identifier()?;
            let _ = eval_atom(l.args[2].atom_syntax_object()?).ok()?;

            if let Some(info) = self.analysis.get(function.atom_syntax_object()?) {
                if info.kind == Free || info.kind == Global {
                    return match function.atom_identifier().unwrap().resolve() {
                        "+" => Some(OpCode::ADDREGISTER),
                        "-" => Some(OpCode::SUBREGISTER),
                        "<=" => Some(OpCode::LTEREGISTER),
                        _ => None,
                    };
                }
            }
        }

        None
    }

    fn specialize_immediate_call(&mut self, l: &List, op: OpCode) -> Option<()> {
        // let value = eval_atom(l.args[2].atom_syntax_object().unwrap())?;

        if l.args.len() != 3 {
            return None;
        }

        let value = if let Some(Datum::Number(n)) = l.args[2].atom_syntax_object().map(|x| &x.ty) {
            if let NumberLiteral::Real(RealLiteral::Int(IntLiteral::Small(l))) = n.resolve() {
                l
            } else {
                return None;
            }
        } else {
            return None;
            // stop!()
        };

        if value < 0 {
            return None;
        }

        // if let Some(analysis) = &l.args[1]
        //     .atom_syntax_object()
        //     .and_then(|a| self.analysis.get(a))
        // {
        //     if let Some(offset) = analysis.stack_offset {
        //         self.push(LabeledInstruction::builder(op).payload(offset));
        //     } else {
        //         stop!(Generic => "Missing stack offset!");
        //     }
        // } else {
        //     panic!("Shouldn't be happening")
        // }

        let analysis = &l.args[1]
            .atom_syntax_object()
            .and_then(|a| self.analysis.get(a))?;

        let offset = analysis.stack_offset?;

        self.push(LabeledInstruction::builder(op).payload(offset as _));

        // let idx = self.constant_map.add_or_get(value);

        self.push(LabeledInstruction::builder(OpCode::PASS).payload(value as usize));

        Some(())
    }

    #[allow(unused)]
    fn specialize_call(&mut self, l: &List, op: OpCode) -> Option<()> {
        if l.args.len() != 3 {
            return None;
        }

        let value = try_eval_atom(l.args[2].atom_syntax_object().unwrap())?;

        // Specialize SUB1 -> specializing here is a bit much but it should help
        // if value == SteelVal::IntV(1) && op == OpCode::SUBREGISTER {
        //     self.push(LabeledInstruction::builder(OpCode::SUBREGISTER1));

        //     if let Some(analysis) = &l.args[1]
        //         .atom_syntax_object()
        //         .and_then(|a| self.analysis.get(&a))
        //     {
        //         self.push(
        //             LabeledInstruction::builder(OpCode::PASS)
        //                 .payload(analysis.stack_offset.unwrap()),
        //         );
        //     } else {
        //         panic!("Shouldn't be happening")
        //     }

        //     return Ok(());
        // }

        let analysis = &l.args[1]
            .atom_syntax_object()
            .and_then(|a| self.analysis.get(a))?;

        let offset = analysis.stack_offset?;

        self.push(LabeledInstruction::builder(op).payload(offset as _));

        // if let Some(analysis) =
        // {
        //     if let Some(offset) = analysis.stack_offset {
        //         self.push(LabeledInstruction::builder(op).payload(offset));
        //     } else {
        //         return None;
        //     }
        // } else {
        //     panic!("Shouldn't be happening")
        // }

        // local variable, map to index:
        // if let ExprKind::Atom(a) = &l.args[1] {
        //     if let Some(analysis) = self.analysis.get(&a.syn) {
        //         self.push(
        //             LabeledInstruction::builder(OpCode::PASS)
        //                 .payload(analysis.stack_offset.unwrap()),
        //         );
        //     } else {
        //         panic!("Shouldn't be getting here")
        //     }
        // } else {
        //     panic!("Shouldn't be getting here")
        // }

        let idx = self.constant_map.add_or_get(value);

        // println!("Index: {:?}", idx);

        self.push(
            LabeledInstruction::builder(OpCode::PASS)
                .payload(idx)
                .reloc(Reloc::Constant),
        );

        Some(())

        // Ok(())
    }
}

impl<'a> VisitorMut for CodeGenerator<'a> {
    type Output = Result<()>;

    // TODO come back later and resolve this properly using labels
    // If looks like label resolution needs to be able to arbitrarily point to a label one
    // instruction after
    fn visit_if(&mut self, f: &crate::parser::ast::If) -> Self::Output {
        // load in the test condition
        self.visit(&f.test_expr)?;
        // Get the if index
        let if_idx = self.instructions.len();
        // push in if
        self.push(LabeledInstruction::builder(OpCode::IF).payload(self.instructions.len() + 2));
        // save spot of jump instruction, fill in after
        // let idx = self.len();
        // self.push(Instruction::new_jmp(0)); // dummy value

        // emit instructions for then
        self.visit(&f.then_expr)?;
        self.push(LabeledInstruction::builder(OpCode::JMP));
        let false_start = self.len();

        // emit instructions for else expression
        self.visit(&f.else_expr)?;
        let j3 = self.len(); // first instruction after else

        // println!("false_start: {:?}", false_start);
        // println!("j3: {:?}", j3);

        // // set index of jump instruction
        // if let Some(elem) = self.instructions.get_mut(idx) {
        //     (*elem).payload_size = false_start;
        // } else {
        //     stop!(Generic => "out of bounds jump");
        // }

        // if let Some(potential_pop_instr) = self.instructions.get(j3 - 1) {
        //     if potential_pop_instr.op_code == OpCode::POPPURE {
        //         println!("Found a pop instruction: {:?}", potential_pop_instr);
        //     }
        // }

        if let Some(elem) = self.instructions.get_mut(false_start - 1) {
            elem.payload_size = u24::from_usize(j3);
            // (*elem).payload_size = false_start;
        } else {
            stop!(Generic => "out of bounds jump");
        }

        if let Some(elem) = self.instructions.get_mut(if_idx) {
            elem.payload_size = u24::from_usize(false_start);
            // (*elem).payload_size = false_start;
        } else {
            stop!(Generic => "out of bounds jump");
        }

        Ok(())

        // self.visit(&f.test_expr)?;

        // let if_idx = self.instructions.len();

        // self.push(LabeledInstruction::builder(OpCode::IF).payload(self.instructions.len() + 2));

        // self.visit(&f.then_expr)?;

        // let false_start_label = fresh();
        // let j3_label = fresh();

        // self.push(LabeledInstruction::builder(OpCode::JMP).goto(j3_label));

        // let false_start = self.len(); // index after the jump

        // // self.instructions
        // //     .last_mut()
        // //     .unwrap()
        // //     .set_tag(false_start_label);

        // self.visit(&f.else_expr)?;

        // self.instructions.last_mut().unwrap().set_tag(j3_label);

        // // if let Some(elem) = self.instructions.get_mut(false_start - 1) {
        // //     // (*elem).goto = Some(j3);

        // //     elem.set_goto(j3_label);

        // //     // (*elem).payload_size = false_start;
        // // } else {
        // //     stop!(Generic => "out of bounds jump");
        // // }

        // if let Some(elem) = self.instructions.get_mut(if_idx) {
        //     // (*elem).goto = Some(false_start_label);

        //     elem.set_goto(false_start_label);

        //     // (*elem).payload_size = false_start;
        // } else {
        //     stop!(Generic => "out of bounds jump");
        // }

        // Ok(())
    }

    fn visit_define(&mut self, define: &crate::parser::ast::Define) -> Self::Output {
        // let sidx = self.len();

        if let ExprKind::Atom(name) = &define.name {
            self.push(LabeledInstruction::builder(OpCode::SDEF).contents(name.syn.clone()));

            if self.debug && matches!(define.body, ExprKind::LambdaFunction(_)) {
                self.name_hint = debug_binder(&define.name, None);
            }
            self.visit(&define.body)?;
            self.name_hint = None;

            // let defn_body_size = self.len() - sidx;

            // TODO: Consider whether SDEF and EDEF are even necessary at all
            // Just remove them otherwise
            self.push(LabeledInstruction::builder(OpCode::EDEF));

            // println!("binding global: {}", name);
            self.push(LabeledInstruction::builder(OpCode::BIND).contents(name.syn.clone()));

            self.push(LabeledInstruction::builder(OpCode::VOID));
        } else {
            panic!(
                "Complex defines not supported in bytecode generation: {}",
                define.name
            )
        }

        Ok(())
    }

    fn visit_lambda_function(
        &mut self,
        lambda_function: &crate::parser::ast::LambdaFunction,
    ) -> Self::Output {
        // Macros are expanded by now
        if let Some(parameter) = lambda_function
            .args
            .iter()
            .find(|arg| arg.atom_identifier().is_none())
        {
            stop!(BadSyntax => format!("a function's parameters have to be identifiers, found: {}", parameter); lambda_function.location.span);
        }

        let idx = self.len();

        // For a debugger: the name it is made under, and its parameters as
        // its first slots
        let name = self.name_hint.take();
        let parameters: Vec<_> = if self.debug {
            lambda_function
                .args
                .iter()
                .map(|arg| debug_binder(arg, None))
                .collect()
        } else {
            Vec::new()
        };

        // Grab the function information from the analysis - this is going to tell us what the captured
        // vars are, and subsequently how to compile the let for this use case
        let function_info = self
            .analysis
            .function_info
            .get(&lambda_function.syntax_object_id)
            .unwrap();

        // Distinguishing between a pure function and a non pure function will enable
        // thinner code for the resulting function
        let op_code = if function_info.captured_vars().is_empty() {
            OpCode::PUREFUNC
        } else {
            OpCode::NEWSCLOSURE
        };

        // Attach the debug symbols here
        self.push(LabeledInstruction::builder(op_code).contents(lambda_function.location.clone()));
        self.push(
            LabeledInstruction::builder(OpCode::PASS).payload(usize::from(lambda_function.rest)),
        );

        let arity = lambda_function.args.len();

        // Patching over the changes, see old code generator for more information
        // TODO: This is not a portable change. Syntax Object IDs need to have a patched unique ID
        // This should be doable by supplementing everything with an offset when consuming external modules
        // self.push(
        //     LabeledInstruction::builder(OpCode::PASS).payload(lambda_function.syntax_object_id),
        // );

        // Ids made for a module compiled on its own are given out again when
        // it is linked, so no debug table is kept under them
        let local_ids = LOCAL_FUNCTION_IDS.with(|ids| ids.get()).is_some();
        let function_id = fresh_function_id();
        self.push(
            LabeledInstruction::builder(OpCode::PASS)
                .payload(function_id)
                .reloc(Reloc::Function),
        );

        // Save how many locals we have, for when we hit lets
        self.local_count.push(arity);

        let (mut body_instructions, body_locals, inner_functions) = {
            let mut code_gen = CodeGenerator::new(self.constant_map, self.analysis);
            code_gen.visit(&lambda_function.body)?;
            (
                code_gen.instructions,
                code_gen.debug_locals,
                code_gen.debug_functions,
            )
        };

        // In the event we actually have a closure, we need to add the necessarily
        // boilerplate to lift out closed over variables since they could escape
        if op_code == OpCode::NEWSCLOSURE {
            // Mark the upvalues here
            self.push(
                LabeledInstruction::builder(OpCode::NDEFS)
                    .payload(function_info.captured_vars().len()),
            );

            let mut vars = function_info.captured_vars().iter().collect::<Vec<_>>();

            vars.sort_by_key(|x| x.1.id);

            // vars.sort_by_key(|x| x.stack_offset);

            // Here we're going to explicitly capture from either the enclosing scope
            // or the stack. For example:
            //
            // (lambda (x)
            //      (lambda (y)
            //            (+ x y)))
            //
            // The inner lambda here will capture x from the stack, since that
            // is the environment in which it was immediately available.
            // Whereas:
            //
            // (lambda (x)
            //      (lambda (y)
            //            (lambda (z)
            //                   (+ x y z))))
            //
            // The innermost lambda is going to have to capture x and y from the closure above it,
            // where they've already been captured.
            //
            // This way, at closure construction (in the VM) we can immediately patch in the kind
            // of closure that we want to create, and where to get it
            if self.debug && !local_ids {
                let captures = vars
                    .iter()
                    .map(|(key, var)| {
                        let known =
                            crate::compiler::session::BINDERS.with(|b| b.borrow().get(key).cloned());
                        let mut binder = known.unwrap_or(crate::steel_vm::debugger::Binder {
                            name: *key,
                            span: Default::default(),
                            boxed: false,
                        });
                        binder.boxed |= var.mutated;
                        binder
                    })
                    .collect();
                crate::compiler::session::DEBUG_TABLES.with(|tables| {
                    tables
                        .borrow_mut()
                        .entry(function_id as u32)
                        .or_default()
                        .captures = captures;
                });
            }

            for (key, var) in vars {
                // If we're patching in from the enclosing, check to see if this is a heap allocated var that
                // we need to patch in to the current scope
                if var.captured_from_enclosing {
                    if var.mutated {
                        self.push(
                            LabeledInstruction::builder(OpCode::COPYHEAPCAPTURECLOSURE)
                                .payload(var.parent_heap_offset.unwrap() as _)
                                .contents(SyntaxObject::default(Datum::Identifier(*key))),
                        );
                    } else {
                        // In this case we're gonna patch in the variable from the current captured scope
                        self.push(
                            LabeledInstruction::builder(OpCode::COPYCAPTURECLOSURE)
                                .payload(var.capture_offset.unwrap() as _)
                                .contents(SyntaxObject::default(Datum::Identifier(*key))),
                        );
                    }
                } else if var.mutated {
                    self.push(
                        LabeledInstruction::builder(OpCode::FIRSTCOPYHEAPCAPTURECLOSURE)
                            .payload(var.heap_offset.unwrap() as _)
                            .contents(SyntaxObject::default(Datum::Identifier(*key))),
                    );
                } else {
                    // In this case, it hasn't yet been captured, so we'll just capture
                    // directly from the stack
                    self.push(
                        LabeledInstruction::builder(OpCode::COPYCAPTURESTACK)
                            .payload(var.stack_offset.ok_or_else(crate::throw!(Generic => format!("Error compiling this function - are you missing an expression after a local define?"); lambda_function.location.span))? as _)
                            .contents(SyntaxObject::default(Datum::Identifier(*key))),
                    );
                }
            }
        }

        let pop_op_code = OpCode::POPPURE;

        // Elide the POPN if the POPPURE will take care of it
        if let Some(x) = body_instructions.last_mut() {
            if x.op_code == OpCode::POPN {
                x.op_code = OpCode::PASS;
            }
        }

        let size = body_instructions.len();

        for instr in &mut body_instructions {
            if instr.op_code == OpCode::JMP && instr.payload_size.to_usize() == size {
                instr.op_code = OpCode::POPJMP;
            }
        }

        body_instructions
            .push(LabeledInstruction::builder(pop_op_code).payload(lambda_function.args.len()));

        // Load in the heap alloc instructions - on each invocation we can copy in to the current frame
        {
            let mut captured_mutable_arguments = function_info
                .arguments()
                .iter()
                // .values()
                .filter(|x| x.1.captured && x.1.mutated)
                .collect::<Vec<_>>();

            captured_mutable_arguments.sort_by_key(|x| x.1.stack_offset);

            let allocs = captured_mutable_arguments.len();
            for (key, var) in captured_mutable_arguments {
                self.push(
                    LabeledInstruction::builder(OpCode::ALLOC)
                        .payload(var.stack_offset.unwrap() as _)
                        .contents(SyntaxObject::default(Datum::Identifier(*key))),
                );
            }

            // The body the vm runs starts with the ALLOCs
            if self.debug && !local_ids {
                let mut locals: Vec<_> = parameters
                    .into_iter()
                    .enumerate()
                    .filter_map(|(slot, binder)| {
                        let mut binder = binder?;
                        binder.boxed |= function_info
                            .arguments()
                            .iter()
                            .any(|(name, var)| *name == binder.name && var.captured && var.mutated);
                        Some(crate::steel_vm::debugger::LocalDebug {
                            slot,
                            binder,
                            live: 0..usize::MAX,
                        })
                    })
                    .collect();
                locals.extend(body_locals.into_iter().map(|mut local| {
                    local.live = local.live.start + allocs..local.live.end + allocs;
                    local
                }));
                let steps = body_instructions
                    .iter()
                    .enumerate()
                    .filter(|(at, _)| !inner_functions.iter().any(|inner| inner.contains(at)))
                    .filter_map(|(at, instruction)| {
                        let span = match instruction.contents.as_ref()? {
                            crate::core::labels::Expr::Atom(atom) => atom.span,
                            crate::core::labels::Expr::List(list) => {
                                crate::parser::span_visitor::get_span(list)
                            }
                        };
                        span.source_id().map(|_| (at + allocs, span))
                    })
                    .collect();
                crate::compiler::session::DEBUG_TABLES.with(|tables| {
                    let mut tables = tables.borrow_mut();
                    let table = tables.entry(function_id as u32).or_default();
                    table.name = name;
                    table.locals = locals;
                    table.steps = steps;
                });
            }
        }

        self.instructions.append(&mut body_instructions);

        // pop off the local variables from the run time stack, so we don't have them

        let closure_body_size = self.len() - idx;
        self.push(LabeledInstruction::builder(OpCode::ECLOSURE).payload(arity));
        if self.debug {
            self.debug_functions.push(idx..self.len());
        }

        if let Some(elem) = self.instructions.get_mut(idx) {
            elem.payload_size = u24::from_usize(closure_body_size);
        } else {
            stop!(Generic => "out of bounds closure len");
        }

        self.local_count.pop();

        Ok(())
    }

    fn visit_begin(&mut self, begin: &crate::parser::ast::Begin) -> Self::Output {
        if begin.exprs.is_empty() {
            self.push(LabeledInstruction::builder(OpCode::VOID));
            return Ok(());
        }

        let (last, elements) = begin.exprs.split_last().unwrap();

        // Just insert a single pop value from stack
        // when
        // for expr in &begin.exprs {
        //     self.visit(expr)?;
        // }

        for expr in elements {
            self.visit(expr)?;
            self.push(LabeledInstruction::builder(OpCode::POPSINGLE));
        }

        self.visit(last)?;

        // if begin.exprs.len() > 1 {
        //     self.push(LabeledInstruction::builder(OpCode::POPN).payload(begin.exprs.len() - 1));
        // }

        Ok(())
    }

    fn visit_return(&mut self, r: &crate::parser::ast::Return) -> Self::Output {
        self.visit(&r.expr)?;
        self.push(LabeledInstruction::builder(OpCode::POPPURE));
        Ok(())
    }

    fn visit_quote(&mut self, quote: &crate::parser::ast::Quote) -> Self::Output {
        let converted =
            SteelVal::try_from(crate::parser::ast::ExprKind::Quote(Box::new(quote.clone())))?;

        let idx = self.constant_map.add_or_get(converted);
        self.push(
            LabeledInstruction::builder(OpCode::PUSHCONST)
                .payload(idx)
                .reloc(Reloc::Constant)
                // TODO: This is a little suspect, we're doing a bunch of stuff twice
                // that we really don't need. In fact, we probably can get away with just...
                // embedding the steel val directly here.
                .list_contents(crate::parser::ast::ExprKind::Quote(Box::new(quote.clone()))),
        );

        Ok(())
    }

    fn visit_macro(&mut self, m: &crate::parser::ast::Macro) -> Self::Output {
        stop!(BadSyntax => format!("unexpected macro definition: {}", m); m.location.span)
    }

    fn visit_atom(&mut self, a: &crate::parser::ast::Atom) -> Self::Output {
        if let Some(analysis) = self.analysis.get(&a.syn) {
            // A debugger shows locals after their last use, so they aren't
            // moved out of their slots for it
            let last_usage = analysis.last_usage && !crate::compiler::session::debug_compile();
            let op_code = match (&analysis.kind, last_usage) {
                (Global, _) => OpCode::PUSH,
                (Local, true) | (LetVar, true) => OpCode::MOVEREADLOCAL,
                // (Local, true) | (LetVar, true) => OpCode::READLOCAL,
                (Local, false) | (LetVar, false) => OpCode::READLOCAL,

                (LocallyDefinedFunction, _) => {
                    stop!(Generic => "Unable to lower to bytecode: locally defined function should be lifted to an external scope")
                }
                // In the event we're captured, we're going to just read the
                // offset from the captured var
                (Captured, _) => OpCode::READCAPTURED,
                (Free, _) => OpCode::PUSH,
                (HeapAllocated, _) => OpCode::READALLOC,
                // This is technically true, but in an incremental compilation mode, we assume the variable is already bound
                // stop!(FreeIdentifier => format!("free identifier: {}", a); a.syn.span),
            };

            // println!("Atom: {}", a);
            // println!("{:#?}", analysis);

            let payload = match op_code {
                OpCode::READCAPTURED => analysis.read_capture_offset.unwrap(),
                OpCode::READALLOC => analysis.read_heap_offset.unwrap(),
                _ => analysis.stack_offset.unwrap_or_default(),
            };

            self.push(
                LabeledInstruction::builder(op_code)
                    .payload(payload as _)
                    .contents(a.syn.clone()),
            );

            Ok(())
        } else {
            self.specialize_constant(&a.syn)
        }
    }

    // TODO: Specialize the calls to binops here
    // This should be pretty straightforward - just check if they're still globals
    // then, specialize accordingly.
    fn visit_list(&mut self, l: &crate::parser::ast::List) -> Self::Output {
        if let Some(op) = self.specialize_immediate(l) {
            match self.specialize_immediate_call(l, op) {
                Some(r) => return Ok(r),
                None => {}
            }
        } else if let Some(op) = self.should_specialize_call(l) {
            match self.specialize_call(l, op) {
                Some(r) => return Ok(r),
                None => {}
            }
        }

        if l.args.is_empty() {
            stop!(BadSyntax => "function application empty");
        }

        let pop_len = if !l.args.is_empty() {
            l.args[1..].len()
        } else {
            0
        };

        for expr in &l.args[1..] {
            self.visit(expr)?;
        }

        // emit instructions for the func
        self.visit(&l.args[0])?;

        let contents = if let ExprKind::Atom(Atom { syn: s }) = &l.args[0] {
            s.clone()
        } else {
            let span = head_span(&l.args[0], HEAD_SPAN_LEVELS);
            SyntaxObject::new(Datum::Identifier("lambda".into()), span)
        };

        if let Some(call_info) = self.analysis.call_info.get(&l.syntax_object_id) {
            // TODO: Check the arity of the function call, against the arity
            // of the bound identifier. This can probably be included in the analysis
            // assuming we have it?
            let op_code = match call_info.kind {
                Normal => OpCode::FUNC,
                TailCall => OpCode::TAILCALL,
                super::passes::analysis::CallKind::NoArityNormal => OpCode::FUNCNOARITY,
                super::passes::analysis::CallKind::NoArityTailCall => OpCode::TAILCALLNOARITY,
                super::passes::analysis::CallKind::NoAritySelfTailCall(_) => {
                    self.instructions.pop();
                    OpCode::SELFTAILCALLNOARITY
                }
                // Elide the arity checks, if we can
                SelfTailCall(_) => {
                    // We don't need to push the function onto the stack if we're doing a self
                    // tail call
                    self.instructions.pop();
                    OpCode::TCOJMP
                }
            };

            self.push(
                LabeledInstruction::builder(op_code)
                    .contents(contents)
                    .payload(pop_len),
            );

            if let SelfTailCall(depth) = call_info.kind {
                self.push(LabeledInstruction::builder(OpCode::PASS).payload(depth - 1));
            }

            Ok(())
        } else {
            self.push(
                LabeledInstruction::builder(OpCode::FUNC)
                    .contents(contents)
                    .payload(pop_len),
            );

            Ok(())

            // stop!(Generic => "Unable to find analysis information for call site!")
        }
    }

    fn visit_syntax_rules(&mut self, l: &crate::parser::ast::SyntaxRules) -> Self::Output {
        stop!(BadSyntax => "unexpected syntax rules"; l.location.span)
    }

    fn visit_set(&mut self, s: &crate::parser::ast::Set) -> Self::Output {
        // stop!(BadSyntax => "set! is currently not implemented"; s.location.span);

        self.visit(&s.expr)?;

        let a = s.variable.atom_syntax_object().unwrap();

        if let Some(analysis) = self.analysis.get(a) {
            // TODO: We really want to fail as early as possible, but lets just try this here:
            if analysis.builtin {
                stop!(Generic => "set!: cannot mutate module-required identifier"; s.location.span);
            }

            let op_code = match &analysis.kind {
                Global => OpCode::SET,
                Local | LetVar => OpCode::SETLOCAL,

                LocallyDefinedFunction => {
                    stop!(Generic => "Unable to lower to bytecode: locally defined function should be lifted to an external scope")
                }
                // In the event we're captured, we're going to just read the
                // offset from the captured var
                Captured => {
                    stop!(Generic => "Compiler error: Should not be able to set! an immutably captured variable")
                }
                Free => OpCode::SET,
                HeapAllocated => OpCode::SETALLOC,
                // This is technically true, but in an incremental compilation mode, we assume the variable is already bound
                // stop!(FreeIdentifier => format!("free identifier: {}", a); a.syn.span),
            };

            let payload = match op_code {
                // OpCode::SETCAPTURED => analysis.read_capture_offset.unwrap(),
                OpCode::SETALLOC => analysis.read_heap_offset.unwrap(),
                _ => analysis.stack_offset.unwrap_or_default(),
            };

            self.push(
                LabeledInstruction::builder(op_code)
                    .payload(payload as _)
                    .contents(a.clone()),
            );

            Ok(())
        } else {
            stop!(Generic => "Something went wrong with getting the var in set!"; s.location.span);
        }
    }

    fn visit_require(&mut self, r: &crate::parser::ast::Require) -> Self::Output {
        stop!(BadSyntax => "unexpected require statement in code gen"; r.location.span)
    }

    fn visit_let(&mut self, l: &crate::parser::ast::Let) -> Self::Output {
        // What we're gonna do here is pretty straight forward:
        // Since we're entering a scope, we need to include the code to remove from this from
        // the stack as well
        //
        // Otherwise, the machinery is more or less the same as before - we're just not going to
        // enter a new section of bytecode, its all going to live under the same block.
        //
        // (let ((a 10) (b 20))
        //      (+ 1 2 3 4 5) <--- Could get dropped immediately, but for now it does not
        //      (+ 2 3 4 5 6) <--|
        //      (+ a b))
        //
        // This should result in something like
        // PUSHCONST 10
        // PUSHCONST 20
        // READLOCAL a
        // READLOCAL b
        // PUSH +
        // FUNC 2
        // LETENDSCOPE 0 <- index of the stack when we entered this let expr

        // if !l.bindings.is_empty() {
        self.push(
            LabeledInstruction::builder(OpCode::BEGINSCOPE)
                .payload(*self.local_count.last().unwrap_or(&0)),
        );
        // }

        let info = self
            .analysis
            .let_info
            .get(&l.syntax_object_id)
            .expect("Missing analysis information for let");

        // Push the scope + the number of arguments in this scope
        // self.push(LabeledInstruction::builder(OpCode::BEGINSCOPE).payload(l.bindings.len()));
        // self.push(LabeledInstruction::builder(OpCode::BEGINSCOPE).payload(info.stack_offset));

        // For a debugger: each variable, and the function it is bound to if
        // it is one
        let mut binders = Vec::new();

        // We just assume these will live on the stack at whatever position we're entering now
        for (binder, expr) in &l.bindings {
            if self.debug {
                let binder = debug_binder(binder, Some(expr));
                if matches!(expr, ExprKind::LambdaFunction(_)) {
                    self.name_hint = binder.clone();
                }
                binders.push(binder);
            }
            self.visit(expr)?;
            self.name_hint = None;
            // For the JIT -> push the last instruction to the internal scope
            // TODO: Rename from BEGINSCOPE to something like MARKLETVAR

            if cfg!(feature = "jit2") {
                self.push(LabeledInstruction::builder(OpCode::LetVar));
            }
        }

        let mut heap_allocated_arguments = info
            .arguments
            .values()
            .filter(|x| x.captured && x.mutated)
            .collect::<SmallVec<[_; 8]>>();

        heap_allocated_arguments.sort_by_key(|x| x.stack_offset);

        for var in heap_allocated_arguments {
            self.push(
                LabeledInstruction::builder(OpCode::ALLOC).payload(var.stack_offset.unwrap() as _),
            );
        }

        let body_start = self.len();
        self.visit(&l.body_expr)?;

        if self.debug {
            let end = self.len();
            for binder in binders.into_iter().flatten() {
                let slot = info
                    .arguments
                    .get(&binder.name)
                    .and_then(|var| var.stack_offset);
                if let Some(slot) = slot {
                    self.debug_locals.push(crate::steel_vm::debugger::LocalDebug {
                        slot: slot as usize,
                        binder,
                        live: body_start..end,
                    });
                }
            }
        }

        // TODO:
        // It is possible, that during the course of execution, local variables get captured.
        // For example:
        //
        // (let ((a 10) (b 20))
        //      (lambda (x) (+ x a b)))
        //
        // In this case, at the end of the let scope, we can move those variables
        // into the slot that exists on the heap - and local variable references internally
        // in the function will refer to the local function slots, rather than the spots on the stack
        //
        // Having things on the stack will make things much faster. Lets try to keep them there.
        //
        // The let will have to keep track of if any of these values are captured, and if they are
        // just insert an instruction to close that upvalue

        self.push(LabeledInstruction::builder(OpCode::LETENDSCOPE).payload(info.stack_offset));

        Ok(())
    }

    fn visit_vector(&mut self, v: &crate::parser::ast::Vector) -> Self::Output {
        for arg in &v.args {
            if v.bytes {
                self.visit(arg)?;
            } else {
                let converted = TryFromExprKindForSteelVal::try_from_expr_kind_quoted(arg.clone())?;

                let idx = self.constant_map.add_or_get(converted);
                self.push(
                    LabeledInstruction::builder(OpCode::PUSHCONST)
                        .payload(idx)
                        .reloc(Reloc::Constant),
                );
            }
        }

        let payload_size = 2 * v.args.len() + usize::from(v.bytes);
        self.push(LabeledInstruction::builder(OpCode::VEC).payload(payload_size));

        Ok(())
    }
}

// How far into a head with no span of its own `head_span` looks
const HEAD_SPAN_LEVELS: usize = 3;

// Where a call's head is, for errors: its own span, or for one with none, the spans
// `levels` deep in it merged. Merging the spans of everything in it went through all of it
// for each call, which nested calls made quadratic.
fn head_span(expr: &ExprKind, levels: usize) -> crate::parser::span::Span {
    match expr {
        ExprKind::List(l) if levels > 0 && l.location.start == l.location.end => {
            let spans = l
                .args
                .iter()
                .map(|x| head_span(x, levels - 1))
                .filter(|x| x.start != x.end)
                .collect::<Vec<_>>();
            if spans.is_empty() {
                l.location
            } else {
                crate::parser::span::Span::coalesce_span(&spans)
            }
        }
        _ => expr.span(),
    }
}

#[cfg(test)]
mod code_gen_tests {
    use super::*;

    // Only the levels it's given: a span deeper in doesn't count, and nothing past them is
    // visited, which a head nested as deep as the call made quadratic
    #[test]
    fn a_heads_span_comes_from_a_few_levels() {
        use crate::parser::span::Span;
        use steel_parser::ast::{Atom, List};
        use steel_parser::parser::SyntaxObject;
        use steel_parser::tokens::Datum;

        let named = |at: u32| {
            ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::Identifier("x".into()),
                Span::new(at, at + 1, None),
            )))
        };
        let nest = |inner: ExprKind, levels: usize| {
            (0..levels).fold(inner, |inner, _| {
                ExprKind::List(List::new(core::iter::once(inner).collect()))
            })
        };

        let within = nest(named(5), HEAD_SPAN_LEVELS);
        assert_eq!(head_span(&within, HEAD_SPAN_LEVELS), Span::new(5, 6, None));
        let deeper = nest(named(5), HEAD_SPAN_LEVELS + 1);
        let found = head_span(&deeper, HEAD_SPAN_LEVELS);
        assert_eq!(found.start, found.end, "looked past {HEAD_SPAN_LEVELS} levels: {found:?}");
    }

    use crate::parser::parser::Parser;

    #[test]
    fn check_function_calls() {
        let expr = r#"
        ;; (define fib (lambda (n) (if (<= n 2) 1 (+ (fib (- n 1)) (fib (- n 2))))))

        (fib 10)
            "#;

        let exprs = Parser::parse(expr).unwrap();
        let mut analysis = Analysis::from_exprs(&exprs);
        analysis.populate_captures(&exprs);

        let mut constants = ConstantMap::new();

        let mut code_gen = CodeGenerator::new(&mut constants, &analysis);

        code_gen.visit(&exprs[0]).unwrap();
        // code_gen.visit(&exprs[1]).unwrap();

        println!("{:#?}", code_gen.instructions);
    }

    #[test]
    fn check_fib() {
        let expr = r#"
        (define fib (lambda (n) (if (<= n 2) 1 (+ (fib (- n 1)) (fib (- n 2))))))

        (fib 10)
            "#;

        let exprs = Parser::parse(expr).unwrap();
        let mut analysis = Analysis::from_exprs(&exprs);
        analysis.populate_captures(&exprs);

        let mut constants = ConstantMap::new();

        let mut code_gen = CodeGenerator::new(&mut constants, &analysis);

        code_gen.visit(&exprs[0]).unwrap();
        code_gen.visit(&exprs[1]).unwrap();

        println!("{:#?}", code_gen.instructions);
    }

    #[test]
    fn check_new_closure() {
        let expr = r#"
            (lambda (x)
                (lambda (y) (+ x y)))
        "#;

        let exprs = Parser::parse(expr).unwrap();
        let mut analysis = Analysis::from_exprs(&exprs);
        analysis.populate_captures(&exprs);

        let mut constants = ConstantMap::new();

        let mut code_gen = CodeGenerator::new(&mut constants, &analysis);
        code_gen.visit(&exprs[0]).unwrap();
        println!("{:#?}", code_gen.instructions);
    }

    #[test]
    fn check_lambda_output() {
        let expr = r#"
        (lambda (x y z)
            (+ x y z))
        "#;

        let exprs = Parser::parse(expr).unwrap();

        let mut analysis = Analysis::from_exprs(&exprs);
        analysis.populate_captures(&exprs);

        let mut constants = ConstantMap::new();

        let mut code_gen = CodeGenerator::new(&mut constants, &analysis);

        code_gen.visit(&exprs[0]).unwrap();

        println!("{:#?}", code_gen.instructions);

        let expected = vec![
            (OpCode::PUREFUNC, 9), // This captures no variables - should be able to be lifted as well
            (OpCode::PASS, 0),     // multi arity
            (OpCode::PASS, 0),     // This shouldn't need to be here
            (OpCode::MOVEREADLOCAL, 0), // last usage of x, first var
            (OpCode::MOVEREADLOCAL, 1), // last usage of y
            (OpCode::MOVEREADLOCAL, 2), // last usage of z
            (OpCode::PUSH, 0), // + is a global, that is late bound and the index is resolved later
            (OpCode::TAILCALL, 3), // tail call function, with 3 arguments
            (OpCode::POPPURE, 3), // Pop 3 arguments
            (OpCode::ECLOSURE, 3), // Something about 3 arguments...
        ];

        let mut found = code_gen
            .instructions
            .iter()
            .map(|x| (x.op_code, x.payload_size.to_usize()))
            .collect::<Vec<_>>();

        // Wipe out the syntax object id from the PASS
        found[2].1 = 0;

        assert_eq!(expected, found);
    }

    #[test]
    fn check_let_captured_var() {
        let expr = r#"
        (%plain-let ((a 10) (b 20))
            (lambda () (+ a b)))
        "#;

        let exprs = Parser::parse(expr).unwrap();

        let mut analysis = Analysis::from_exprs(&exprs);
        analysis.populate_captures(&exprs);

        let mut constants = ConstantMap::new();

        let mut code_gen = CodeGenerator::new(&mut constants, &analysis);

        code_gen.visit(&exprs[0]).unwrap();
    }

    // #[test]
    // fn check_let_output() {
    //     let expr = r#"
    //         (%plain-let ((a 10) (b 20))
    //             (+ a b))
    //     "#;

    //     let exprs = Parser::parse(expr).unwrap();

    //     let analysis = Analysis::from_exprs(&exprs);
    //     let mut constants = ConstantMap::new();

    //     let mut code_gen = CodeGenerator::new(&mut constants, &analysis);

    //     code_gen.visit(&exprs[0]).unwrap();

    //     println!("{:#?}", code_gen.instructions);

    //     let expected = vec![
    //         (OpCode::BEGINSCOPE, 0),
    //         (OpCode::PUSHCONST, 0),   // Should be the only constant in the map
    //         (OpCode::PUSHCONST, 1),   // Should be the second constant in the map
    //         (OpCode::READLOCAL, 0),   // Corresponds to index 0
    //         (OpCode::READLOCAL, 1),   // Corresponds to index 1
    //         (OpCode::PUSH, 0), // + is a global, that is late bound and the index is resolved later
    //         (OpCode::FUNC, 2), // Function call with 2 arguments
    //         (OpCode::LETENDSCOPE, 2), // Exit the let scope and drop the vars and anything above it
    //     ];

    //     let found = code_gen
    //         .instructions
    //         .iter()
    //         .map(|x| (x.op_code, x.payload_size))
    //         .collect::<Vec<_>>();

    //     assert_eq!(expected, found);
    // }
}
