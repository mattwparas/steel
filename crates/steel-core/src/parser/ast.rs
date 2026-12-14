use crate::{
    parser::{parser::SyntaxObject, tokens::Datum::*, tryfrom_visitor::TryFromExprKindForSteelVal},
    rvals::SteelComplex,
};

use steel_parser::tokens::{IntLiteral, NumberLiteral, RealLiteral};
use thin_vec::ThinVec;

use crate::parser::span::Span;

use crate::{
    rerrs::SteelErr,
    rvals::SteelVal::{self, *},
};

pub use steel_parser::ast::{
    AstTools, Atom, Begin, Define, ExprKind, If, IteratorExtensions, LambdaFunction, Let, List,
    Macro, PatternPair, Quote, Require, Return, Set, SyntaxRules, Vector, STANDARD_MODULE_GET,
    UNREADABLE_MODULE_GET,
};

impl TryFrom<ExprKind> for SteelVal {
    type Error = SteelErr;

    fn try_from(e: ExprKind) -> core::result::Result<Self, Self::Error> {
        TryFromExprKindForSteelVal::try_from_expr_kind(e)
    }
}

/// Convert this ExprKind into a typed version of the AST
/// TODO: Matt -> actually do a full visitor on the AST
// pub(crate) fn from_list_repr_to_ast(expr: ExprKind) -> Result<ExprKind, ParseError> {
//     if let ExprKind::List(l) = expr {
//         ExprKind::try_from(
//             l.args
//                 .into_iter()
//                 .map(from_list_repr_to_ast)
//                 .collect::<Result<Vec<_>, ParseError>>()?,
//         )
//     } else {
//         Ok(expr)
//     }
// }

#[derive(Debug)]
pub(crate) struct TryFromSteelValVisitorForExprKind {
    pub(crate) qq_depth: usize,
    pub(crate) quoted: bool,
    pub(crate) force_hir: bool,
    // Scopes of the enclosing syntax object, given to the symbols inside it
    pub(crate) scopes: steel_parser::scopes::ScopeSetId,
    // Inside a procedural macro's definition. Definitions in it stay lists, like in written code
    pub(crate) in_transformer: bool,
    // The mutable vectors being converted, outermost first. One inside itself has no code.
    pub(crate) vectors: Vec<usize>,
}

// Whether this is a `(syntax-rules ...)` form, either as data or as syntax
pub(crate) fn is_syntax_rules(value: &SteelVal) -> bool {
    let value = value.as_syntax_object().map(|x| &x.syntax).unwrap_or(value);

    let head = match value {
        ListV(l) => l.first(),
        _ => None,
    };

    head.and_then(|x| {
        x.as_symbol()
            .or_else(|| x.as_syntax_object().and_then(|x| x.syntax.as_symbol()))
    })
    .is_some_and(|x| x.as_str() == "syntax-rules")
}

impl TryFromSteelValVisitorForExprKind {
    pub fn root(value: &SteelVal) -> core::result::Result<ExprKind, SteelErr> {
        Self {
            qq_depth: 0,
            quoted: false,
            force_hir: false,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            in_transformer: false,
            vectors: Vec::new(),
        }
        .visit(value)
    }

    pub fn root_quoted(value: &SteelVal) -> core::result::Result<ExprKind, SteelErr> {
        Self {
            qq_depth: 0,
            quoted: false,
            force_hir: true,
            scopes: steel_parser::scopes::ScopeSetId::EMPTY,
            in_transformer: false,
            vectors: Vec::new(),
        }
        .visit(value)
    }

    // A list in quoted data, or in a quasiquote outside its unquotes, is data, the same as in
    // written code. Inside an unquote it's code again.
    pub(crate) fn visit_data_list(
        &mut self,
        l: &crate::values::lists::List<SteelVal>,
    ) -> Option<core::result::Result<ExprKind, SteelErr>> {
        let head = l.first().and_then(|x| {
            x.as_symbol()
                .or_else(|| x.as_syntax_object().and_then(|x| x.syntax.as_symbol()))
        });
        let named = |names: &[&str]| head.is_some_and(|x| names.contains(&x.as_str()));

        // Code in a syntax template is data until the template is used
        if !self.quoted && self.qq_depth == 0 && named(&["syntax"]) {
            self.quoted = true;
            let items: core::result::Result<ThinVec<ExprKind>, _> =
                l.iter().map(|x| self.visit(x)).collect();
            self.quoted = false;
            return Some(items.map(|items| ExprKind::List(List::new(items))));
        }

        let depth = if self.quoted {
            self.qq_depth
        } else if named(&["quasiquote"]) {
            self.qq_depth + 1
        } else if self.qq_depth > 0 && named(&["unquote", "unquote-splicing"]) {
            self.qq_depth - 1
        } else if self.qq_depth > 0 {
            self.qq_depth
        } else {
            return None;
        };

        let outer = core::mem::replace(&mut self.qq_depth, depth);
        let items: core::result::Result<ThinVec<ExprKind>, _> =
            l.iter().map(|x| self.visit(x)).collect();
        self.qq_depth = outer;

        Some(items.map(|items| ExprKind::List(List::new(items))))
    }

    // Macro output can nest arbitrarily deep. Shared parts are converted each time they're
    // reached, so a small value can make a lot of code: that has to stop at the limits.
    pub fn visit(&mut self, value: &SteelVal) -> core::result::Result<ExprKind, SteelErr> {
        crate::limits::check_now_and_then("converting a value to code")?;
        crate::compiler::passes::with_stack(|| self.visit_value(value))
    }

    pub(crate) fn visit_mutable_vector(
        &mut self,
        vector: &crate::values::closed::HeapRef<crate::values::closed::HeapVec>,
    ) -> core::result::Result<ThinVec<ExprKind>, SteelErr> {
        let address = vector.as_ptr_usize();
        if self.vectors.contains(&address) {
            stop!(Generic => "can't convert a vector that contains itself to code")
        }
        self.vectors.push(address);
        let items = vector
            .borrow(|x| x.clone())
            .iter()
            .map(|x| self.visit(x))
            .collect();
        self.vectors.pop();
        items
    }

    fn visit_value(&mut self, value: &SteelVal) -> core::result::Result<ExprKind, SteelErr> {
        match value {
            BoolV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                BooleanLiteral(*x),
            )))),
            NumV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                RealLiteral::Float((*x).into()).into(),
            )))),
            IntV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                RealLiteral::Int(IntLiteral::Small(*x)).into(),
            )))),

            BigNum(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                RealLiteral::Int(IntLiteral::Big(Box::new(x.unwrap()))).into(),
            )))),
            VectorV(lst) => {
                let items: core::result::Result<ThinVec<ExprKind>, _> =
                    lst.iter().map(|x| self.visit(x)).collect();
                Ok(ExprKind::Vector(Vector {
                    args: items?,
                    bytes: false,
                    span: Span::default(),
                }))
            }
            MutableVector(v) => {
                let items = self.visit_mutable_vector(v);
                Ok(ExprKind::Vector(Vector {
                    args: items?,
                    bytes: false,
                    span: Span::default(),
                }))
            }
            FlatVector(v) => {
                let items: core::result::Result<ThinVec<ExprKind>, _> =
                    v.iter().map(|x| self.visit(x)).collect();
                Ok(ExprKind::Vector(Vector {
                    args: items?,
                    bytes: false,
                    span: Span::default(),
                }))
            }
            Void => stop!(Generic => "Can't convert from Void to expression!"),
            StringV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                StringLiteral(x.as_str().into()),
            )))),
            FuncV(_) => stop!(Generic => "Can't convert from Function to expression!"),

            KeywordV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(Keyword(
                crate::rvals::keyword_spelling(x).into(),
            ))))),
            SymbolV(x) if crate::rvals::keyword_argument_symbol(x).is_some() => {
                Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(Keyword(
                    crate::rvals::keyword_argument_symbol(x).unwrap().into(),
                )))))
            }

            SymbolV(x) => {
                let mut syn = SyntaxObject::default(Identifier(x.as_str().into()));
                syn.scopes = self.scopes.clone();
                Ok(ExprKind::Atom(Atom::new(syn)))
            }

            // TODO: Change the implementation here to respect quotes correctly
            SyntaxObject(s) => self.visit_syntax_object(s),
            Custom(_) => {
                // TODO: if the returned object is a custom type, check
                // to see if its a Syntax struct to replace the span with
                stop!(Generic => "Can't convert from Custom Type to expression!")
            }
            ListV(l) => {
                if let Some(data) = self.visit_data_list(l) {
                    return data;
                }

                // Rooted - things operate as normal
                if self.qq_depth == 0 {
                    let maybe_special_form = l.first().and_then(|x| {
                        x.as_symbol()
                            .or_else(|| x.as_syntax_object().and_then(|x| x.syntax.as_symbol()))
                    });

                    // dbg!(&maybe_special_form);

                    match maybe_special_form {
                        Some(x) if x.as_str() == "quote" => {
                            if self.quoted {
                                let items: core::result::Result<ThinVec<ExprKind>, _> =
                                    l.iter().map(|x| self.visit(x)).collect();

                                return Ok(ExprKind::List(List::new(items?)));
                            }

                            self.quoted = true;

                            let return_value = Ok(l
                                .into_iter()
                                .map(|x| self.visit(x))
                                .collect::<core::result::Result<ThinVec<_>, _>>()?
                                .try_into()?);

                            // dbg!(&return_value);

                            self.quoted = false;

                            return return_value;
                        }
                        // Keep a procedural macro's definition as a list, like written code,
                        // so the kernel can define it
                        Some(x)
                            if x.as_str() == "define-syntax"
                                // In quoted data it's just data
                                && (self.quoted
                                    || self.in_transformer
                                    || !l.get(2).is_some_and(is_syntax_rules)) =>
                        {
                            let in_transformer = core::mem::replace(&mut self.in_transformer, true);
                            let items: core::result::Result<ThinVec<ExprKind>, _> =
                                l.iter().map(|x| self.visit(x)).collect();
                            self.in_transformer = in_transformer;

                            return Ok(ExprKind::List(List::new(items?)));
                        } // "quasiquote" => {
                        //     self.qq_depth += 1;
                        // }

                        // Empty list, just return as a quoted list
                        // None => {
                        // return Ok(ExprKind::empty());
                        // }
                        _ => {}
                    }
                }

                if self.force_hir {
                    let items: core::result::Result<ThinVec<ExprKind>, _> =
                        l.iter().map(|x| self.visit(x)).collect();

                    return Ok(ExprKind::List(List::new(items?)));
                }

                // Code stays a list, like written code, so its head means what it's bound to
                // where it's expanded, not what it's spelled like
                let items = l
                    .into_iter()
                    .map(|x| self.visit(x))
                    .collect::<core::result::Result<ThinVec<_>, _>>()?;
                Ok(ExprKind::List(List::new(items)))

                // If we're not quoted, we need to just return this pushed down to an ast
                // let items: core::result::Result<Vec<ExprKind>, &'static str> =
                // l.iter().map(|x| self.visit(x)).collect();

                // Ok(ExprKind::List(List::new(items?)))
            }
            CharV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                CharacterLiteral(*x),
            )))),
            Pair(p) => {
                let (items, improper) = crate::rvals::improper_list_elements(p);
                let items: core::result::Result<ThinVec<ExprKind>, _> =
                    items.iter().map(|x| self.visit(x)).collect();
                Ok(ExprKind::List(List::new_maybe_improper(items?, improper)))
            }
            unknown => {
                stop!(Generic => "Unable to convert from value to expression: {:?}", unknown)
            }
        }
    }
}

#[cold]
fn complex_to_literal(v: &SteelComplex) -> Result<NumberLiteral, &'static str> {
    let val_to_real = |real_val: &SteelVal| -> Result<RealLiteral, &'static str> {
        let l = match real_val {
            NumV(n) => (*n).into(),
            IntV(n) => (*n).into(),
            Rational(n) => (*n).into(),
            BigNum(n) => IntLiteral::Big(Box::new(n.as_ref().clone())).into(),
            BigRational(n) => RealLiteral::Rational(
                IntLiteral::Big(Box::new(n.numer().clone())),
                IntLiteral::Big(Box::new(n.denom().clone())),
            ),
            _ => return Err("SteelVal not a valid real number"),
        };
        Ok(l)
    };
    let re = val_to_real(&v.re)?;
    let im = val_to_real(&v.im)?;
    Ok(NumberLiteral::Complex(re, im))
}

/// Sometimes you want to execute a list
/// as if it was an expression
impl TryFrom<&SteelVal> for ExprKind {
    type Error = &'static str;
    fn try_from(r: &SteelVal) -> core::result::Result<Self, Self::Error> {
        fn inner_try_from(
            r: &SteelVal,
            depth: usize,
        ) -> core::result::Result<ExprKind, &'static str> {
            if depth > 64 {
                return Err("Unable to convert steel val to exprkind - depth was too large!");
            }

            match r {
                BoolV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    BooleanLiteral(*x),
                )))),
                NumV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    RealLiteral::Float((*x).into()).into(),
                )))),
                IntV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    RealLiteral::Int(IntLiteral::Small(*x)).into(),
                )))),
                Rational(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    RealLiteral::Rational(
                        IntLiteral::Small(*x.numer() as isize),
                        IntLiteral::Small(*x.denom() as isize),
                    )
                    .into(),
                )))),
                BigRational(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    RealLiteral::Rational(
                        IntLiteral::Big(Box::new(x.numer().clone())),
                        IntLiteral::Big(Box::new(x.denom().clone())),
                    )
                    .into(),
                )))),
                BigNum(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    RealLiteral::Int(IntLiteral::Big(Box::new(x.unwrap()))).into(),
                )))),
                Complex(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    complex_to_literal(x)?.into(),
                )))),
                VectorV(lst) => {
                    let items: core::result::Result<ThinVec<ExprKind>, &'static str> =
                        lst.iter().map(|x| inner_try_from(x, depth + 1)).collect();
                    Ok(ExprKind::Vector(Vector {
                        args: items?,
                        bytes: false,
                        span: Span::default(),
                    }))
                }
                FlatVector(lst) => {
                    let items: core::result::Result<ThinVec<ExprKind>, &'static str> =
                        lst.iter().map(|x| inner_try_from(x, depth + 1)).collect();
                    Ok(ExprKind::Vector(Vector {
                        args: items?,
                        bytes: false,
                        span: Span::default(),
                    }))
                }
                Void => Err("Can't convert from Void to expression!"),
                StringV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    StringLiteral(x.as_str().into()),
                )))),
                FuncV(_) => Err("Can't convert from Function to expression!"),
                KeywordV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(Keyword(
                    crate::rvals::keyword_spelling(x).into(),
                ))))),
                SymbolV(x) if crate::rvals::keyword_argument_symbol(x).is_some() => {
                    Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(Keyword(
                        crate::rvals::keyword_argument_symbol(x).unwrap().into(),
                    )))))
                }
                SymbolV(x) => {
                    let syn = SyntaxObject::default(Identifier(x.as_str().into()));
                    Ok(ExprKind::Atom(Atom::new(syn)))
                }
                SyntaxObject(s) => s
                    .to_exprkind()
                    .map_err(|_| "Unable to convert syntax object back to exprkind"),
                Custom(_) => {
                    // TODO: if the returned object is a custom type, check
                    // to see if its a Syntax struct to replace the span with
                    Err("Can't convert from Custom Type to expression!")
                }
                ListV(l) => {
                    let items: core::result::Result<ThinVec<ExprKind>, &'static str> =
                        l.iter().map(|x| inner_try_from(x, depth + 1)).collect();

                    Ok(ExprKind::List(List::new(items?)))
                }
                CharV(x) => Ok(ExprKind::Atom(Atom::new(SyntaxObject::default(
                    CharacterLiteral(*x),
                )))),

                Pair(p) => {
                    let (items, improper) = crate::rvals::improper_list_elements(p);
                    let items: core::result::Result<ThinVec<ExprKind>, &'static str> =
                        items.iter().map(|x| inner_try_from(x, depth + 1)).collect();
                    Ok(ExprKind::List(List::new_maybe_improper(items?, improper)))
                }

                PortV(_) => Err("Can't convert from port to expression!"),
                Closure(_) => Err("Can't convert from bytecode closure to expression"),
                HashMapV(_) => Err("Can't convert from hashmap to expression!"),
                HashSetV(_) => Err("Can't convert from hashset to expression!"),
                IterV(_) => Err("Can't convert from iterator to expression!"),
                FutureFunc(_) => Err("Can't convert from future function to expression!"),
                FutureV(_) => Err("Can't convert future to expression!"),
                BoxedFunction(_) => Err("Can't convert from boxed function to expression!"),
                ContinuationFunction(_) => Err("Can't convert from continuation to expression!"),
                MutFunc(_) => Err("Can't convert from function to expression!"),
                BuiltIn(_) => Err("Can't convert from function to expression!"),
                ReducerV(_) => Err("Can't convert from reducer to expression!"),
                MutableVector(v) => {
                    let items: core::result::Result<ThinVec<ExprKind>, &'static str> = v
                        .borrow(|x| x.clone())
                        .iter()
                        .map(|x| inner_try_from(x, depth + 1))
                        .collect();
                    Ok(ExprKind::Vector(Vector {
                        args: items?,
                        bytes: false,
                        span: Span::default(),
                    }))
                }
                CustomStruct(_) => Err("Can't convert from struct to expression!"),
                MutableStruct(_) => Err("Can't convert from struct to expression!"),
                BoxedIterator(_) => Err("Can't convert from boxed iterator to expression!"),
                Boxed(_) => Err("Can't convert from boxed steel val to expression!"),
                Reference(_) => Err("Can't convert from opaque reference type to expression!"),
                HeapAllocated(_) => Err("Can't convert from heap allocated value to expression!"),
                ByteVector(_) => Err("Can't convert from bytevector to expression!"),
            }
        }

        inner_try_from(r, 0)
    }
}
