use crate::{
    parser::{ParseError, SyntaxObject},
    tokens::{Datum, NumberLiteral, ParenMod, RealLiteral},
};
use alloc::{
    boxed::Box,
    format,
    string::{String, ToString},
    vec,
    vec::Vec,
};

use core::{convert::TryFrom, fmt::Write};
use thin_vec::ThinVec;

use crate::pretty::Doc;
use crate::tokens::IntLiteral;
use core::fmt;
use core::ops::Deref;
use serde::{Deserialize, Serialize};

use thin_vec::thin_vec;

use super::{interner::InternedString, parser::SyntaxObjectId, span::Span};

// Hacking around thin vec serde with no_std
// there might be a better way to do this and it can be cleaned up later
mod thin_vec_serde {
    use core::{fmt, marker::PhantomData};
    use serde::{
        de::{SeqAccess, Visitor},
        Deserialize, Deserializer, Serialize, Serializer,
    };
    use thin_vec::ThinVec;

    pub fn serialize<T: Serialize, S: Serializer>(
        values: &ThinVec<T>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        serializer.collect_seq(values.iter())
    }

    struct Elements<T>(PhantomData<T>);

    impl<'de, T: Deserialize<'de>> Visitor<'de> for Elements<T> {
        type Value = ThinVec<T>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a sequence")
        }

        fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
            let mut values = ThinVec::with_capacity(seq.size_hint().unwrap_or(0).min(4096));
            while let Some(value) = seq.next_element()? {
                values.push(value);
            }
            Ok(values)
        }
    }

    pub fn deserialize<'de, T: Deserialize<'de>, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<ThinVec<T>, D::Error> {
        deserializer.deserialize_seq(Elements(PhantomData))
    }
}

// TODO: Have this macro share the implementation crate wide
macro_rules! define_symbols {
    ($($name:tt => $str:expr,) * ) => {
        $(
            pub static $name: crate::interner::Lazy<InternedString> = crate::interner::Lazy::new(|| $str.into());
        )*
    };
}

define_symbols! {
    UNREADABLE_MODULE_GET => "##__module-get",
    STANDARD_MODULE_GET => "%module-get%",
    PROTO_HASH_GET => "%proto-hash-get%",
    PROVIDE => "provide",
    DATUM_SYNTAX => "#%join-identifiers",
    SYNTAX_SPAN => "#%syntax-span",
    IF => "if",
    DEFINE => "define",
    LET => "let",
    QUOTE =>"quote",
    RETURN => "return!",
    REQUIRE => "require",
    SET => "set!",
    PLAIN_LET => "%plain-let",
    LAMBDA => "lambda",
    LAMBDA_SYMBOL => "λ",
    LAMBDA_FN => "fn",
    PLAIN_LAMBDA => "#%plain-lambda",
    DEFINE_DEFN => "defn",
    PLAIN_DEFINE => "#%define",
    ELLIPSIS => "...",
    BEGIN => "begin",
    DOC_MACRO => "@doc",
    REQUIRE_BUILTIN => "require-builtin",
    REQUIRE_DYLIB => "#%require-dylib",
    STRUCT_KEYWORD => "struct",
    UNQUOTE => "unquote",
    UNQUOTE_COMMA => "#%unquote-comma",
    UNQUOTE_SPLICING => "unquote-splicing",
    QUASIQUOTE => "quasiquote",
    RAW_QUOTE => "#%quote",
    QUASISYNTAX => "quasisyntax",
    UNSYNTAX => "unsyntax",
    UNSYNTAX_SPLICING => "unsyntax-splicing",
    SYNTAX_QUOTE => "syntax",
    DEFINE_SYNTAX => "define-syntax",
    SYNTAX_RULES => "syntax-rules",
    SYNTAX_CASE => "syntax-case",
}

pub trait AstTools {
    #[cfg(feature = "std")]
    fn pretty_print(&self);
    fn pretty_print_log(&self);
}

impl AstTools for Vec<ExprKind> {
    #[cfg(feature = "std")]
    fn pretty_print(&self) {
        println!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
    fn pretty_print_log(&self) {
        log::info!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
}

impl AstTools for Vec<&ExprKind> {
    #[cfg(feature = "std")]
    fn pretty_print(&self) {
        println!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
    fn pretty_print_log(&self) {
        log::info!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
}

impl AstTools for &mut Vec<ExprKind> {
    #[cfg(feature = "std")]
    fn pretty_print(&self) {
        println!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
    fn pretty_print_log(&self) {
        log::info!("{}", self.iter().map(|x| x.to_pretty(60)).join("\n\n"))
    }
}

pub trait IteratorExtensions: Iterator {
    fn join(&mut self, sep: &str) -> String
    where
        Self::Item: core::fmt::Display,
    {
        match self.next() {
            None => String::new(),
            Some(first_elt) => {
                // estimate lower bound of capacity needed
                let (lower, _) = self.size_hint();
                let mut result = String::with_capacity(sep.len() * lower);
                write!(&mut result, "{}", first_elt).unwrap();
                self.for_each(|elt| {
                    result.push_str(sep);
                    write!(&mut result, "{}", elt).unwrap();
                });
                result
            }
        }
    }
}

impl<T> IteratorExtensions for T where T: Iterator {}

#[derive(Debug, Serialize, Deserialize)]
pub enum ExprKind {
    Atom(Atom),
    If(Box<If>),
    Let(Box<Let>),
    Define(Box<Define>),
    LambdaFunction(Box<LambdaFunction>),
    Begin(Box<Begin>),
    Return(Box<Return>),
    Quote(Box<Quote>),
    Macro(Box<Macro>),
    SyntaxRules(Box<SyntaxRules>),
    List(List),
    Set(Box<Set>),
    Require(Box<Require>),
    Vector(Vector),
}

// Cloning and comparing recurse on nesting depth, and macros can generate code nested deeper
// than the stack allows
impl Clone for ExprKind {
    fn clone(&self) -> Self {
        crate::visitors::with_stack(|| match self {
            ExprKind::Atom(x) => ExprKind::Atom(x.clone()),
            ExprKind::If(x) => ExprKind::If(x.clone()),
            ExprKind::Let(x) => ExprKind::Let(x.clone()),
            ExprKind::Define(x) => ExprKind::Define(x.clone()),
            ExprKind::LambdaFunction(x) => ExprKind::LambdaFunction(x.clone()),
            ExprKind::Begin(x) => ExprKind::Begin(x.clone()),
            ExprKind::Return(x) => ExprKind::Return(x.clone()),
            ExprKind::Quote(x) => ExprKind::Quote(x.clone()),
            ExprKind::Macro(x) => ExprKind::Macro(x.clone()),
            ExprKind::SyntaxRules(x) => ExprKind::SyntaxRules(x.clone()),
            ExprKind::List(x) => ExprKind::List(x.clone()),
            ExprKind::Set(x) => ExprKind::Set(x.clone()),
            ExprKind::Require(x) => ExprKind::Require(x.clone()),
            ExprKind::Vector(x) => ExprKind::Vector(x.clone()),
        })
    }
}

impl PartialEq for ExprKind {
    fn eq(&self, other: &Self) -> bool {
        crate::visitors::with_stack(|| match (self, other) {
            (ExprKind::Atom(l), ExprKind::Atom(r)) => l == r,
            (ExprKind::If(l), ExprKind::If(r)) => l == r,
            (ExprKind::Let(l), ExprKind::Let(r)) => l == r,
            (ExprKind::Define(l), ExprKind::Define(r)) => l == r,
            (ExprKind::LambdaFunction(l), ExprKind::LambdaFunction(r)) => l == r,
            (ExprKind::Begin(l), ExprKind::Begin(r)) => l == r,
            (ExprKind::Return(l), ExprKind::Return(r)) => l == r,
            (ExprKind::Quote(l), ExprKind::Quote(r)) => l == r,
            (ExprKind::Macro(l), ExprKind::Macro(r)) => l == r,
            (ExprKind::SyntaxRules(l), ExprKind::SyntaxRules(r)) => l == r,
            (ExprKind::List(l), ExprKind::List(r)) => l == r,
            (ExprKind::Set(l), ExprKind::Set(r)) => l == r,
            (ExprKind::Require(l), ExprKind::Require(r)) => l == r,
            (ExprKind::Vector(l), ExprKind::Vector(r)) => l == r,
            _ => false,
        })
    }
}

impl Default for ExprKind {
    fn default() -> Self {
        ExprKind::List(List::new(ThinVec::new()))
    }
}

// Drops expressions without recursing. The default drop recurses on nesting depth, and macros
// can generate code nested deeper than the stack allows.
pub fn drop_deep(exprs: impl IntoIterator<Item = ExprKind>) {
    // Most trees are small enough to not allocate
    type Stack = smallvec::SmallVec<[ExprKind; 16]>;

    fn push(stack: &mut Stack, expr: ExprKind) {
        if !matches!(expr, ExprKind::Atom(_)) {
            stack.push(expr);
        }
    }

    fn push_all(stack: &mut Stack, exprs: impl IntoIterator<Item = ExprKind>) {
        exprs.into_iter().for_each(|x| push(stack, x));
    }

    let mut stack = Stack::new();
    push_all(&mut stack, exprs);

    // Take the children out of each expression before dropping it
    while let Some(mut expr) = stack.pop() {
        let take = |expr: &mut ExprKind| core::mem::replace(expr, ExprKind::hole());

        match &mut expr {
            ExprKind::Atom(_) => {}
            ExprKind::If(f) => {
                push(&mut stack, take(&mut f.test_expr));
                push(&mut stack, take(&mut f.then_expr));
                push(&mut stack, take(&mut f.else_expr));
            }
            ExprKind::Let(l) => {
                for (binder, value) in core::mem::take(&mut l.bindings) {
                    push(&mut stack, binder);
                    push(&mut stack, value);
                }
                push(&mut stack, take(&mut l.body_expr));
            }
            ExprKind::Define(d) => {
                push(&mut stack, take(&mut d.name));
                push(&mut stack, take(&mut d.body));
            }
            ExprKind::LambdaFunction(l) => {
                push_all(&mut stack, core::mem::take(&mut l.args));
                push(&mut stack, take(&mut l.body));
            }
            ExprKind::Begin(b) => push_all(&mut stack, core::mem::take(&mut b.exprs)),
            ExprKind::Return(r) => push(&mut stack, take(&mut r.expr)),
            ExprKind::Quote(q) => push(&mut stack, take(&mut q.expr)),
            ExprKind::Macro(m) => {
                push(&mut stack, take(&mut m.name));
                push_syntax_rules(&mut stack, &mut m.syntax_rules);
            }
            ExprKind::SyntaxRules(s) => push_syntax_rules(&mut stack, s),
            ExprKind::List(l) => push_all(&mut stack, core::mem::take(&mut l.args)),
            ExprKind::Set(s) => {
                push(&mut stack, take(&mut s.variable));
                push(&mut stack, take(&mut s.expr));
            }
            ExprKind::Require(r) => push_all(&mut stack, core::mem::take(&mut r.modules)),
            ExprKind::Vector(v) => push_all(&mut stack, core::mem::take(&mut v.args)),
        }
    }

    fn push_syntax_rules(stack: &mut Stack, s: &mut SyntaxRules) {
        push_all(stack, core::mem::take(&mut s.syntax));
        for pattern in core::mem::take(&mut s.patterns) {
            push(stack, pattern.pattern);
            push(stack, pattern.body);
        }
    }
}

#[test]
fn check_size() {
    println!("ExprKind: {}", core::mem::size_of::<ExprKind>());
    println!("SyntaxRules: {}", core::mem::size_of::<SyntaxRules>());
    println!("Macro: {}", core::mem::size_of::<Macro>());
    println!("List: {}", core::mem::size_of::<List>());
    println!("Atom: {}", core::mem::size_of::<Atom>());
    println!("Require: {}", core::mem::size_of::<Require>());
    println!("Vector: {}", core::mem::size_of::<Vector>());
}

#[macro_export]
macro_rules! expr_list {
    () => { $crate::ast::ExprKind::List($crate::ast::List::new(vec![])) };

    ( $($x:expr),* ) => {{
        $crate::ast::ExprKind::List($crate::ast::List::new(thin_vec![$(
            $x,
        ) *]))
    }};

    ( $($x:expr ,)* ) => {{
        $crate::ast::ExprKind::List($crate::ast::List::new(thin_vec![$($x, )*]))
    }};
}

impl ExprKind {
    pub fn span(&self) -> Span {
        match self {
            ExprKind::Atom(expr) => expr.syn.span,
            ExprKind::If(expr) => expr.location.span,
            ExprKind::Let(expr) => expr.location.span,
            ExprKind::Define(expr) => expr.location.span,
            ExprKind::LambdaFunction(expr) => expr.location.span,
            ExprKind::Begin(expr) => expr.location.span,
            ExprKind::Return(expr) => expr.location.span,
            ExprKind::Quote(expr) => expr.location.span,
            ExprKind::Macro(expr) => expr.location.span,
            ExprKind::SyntaxRules(expr) => expr.location.span,
            ExprKind::List(expr) => expr.location,
            ExprKind::Set(expr) => expr.location.span,
            ExprKind::Require(expr) => expr.location.span,
            ExprKind::Vector(vec) => vec.span,
        }
    }

    pub fn to_string_literal(&self) -> Option<String> {
        if let ExprKind::Atom(a) = self {
            if let Datum::StringLiteral(s) = &a.syn.ty {
                Some(s.resolve().to_string())
            } else {
                None
            }
        } else {
            None
        }
    }

    pub fn into_lambda_function(self) -> Option<Box<LambdaFunction>> {
        if let ExprKind::LambdaFunction(func) = self {
            Some(func)
        } else {
            None
        }
    }

    pub fn quoted_list() -> ExprKind {
        ExprKind::Quote(Box::new(Quote::new(
            Self::empty(),
            SyntaxObject::default(Datum::Quote),
        )))
    }

    pub fn empty() -> ExprKind {
        ExprKind::List(List::new(ThinVec::new()))
    }

    /// An empty list with no syntax object id of its own, to leave where an
    /// expression is taken out of something about to be dropped. `empty` takes a
    /// fresh id each time.
    pub fn hole() -> ExprKind {
        ExprKind::List(List {
            args: ThinVec::new(),
            syntax_object_id: 0,
            improper: false,
            location: Span::default(),
            scopes: crate::scopes::ScopeSetId::EMPTY,
        })
    }

    pub fn integer_literal(value: isize, span: Span) -> ExprKind {
        ExprKind::Atom(crate::ast::Atom::new(SyntaxObject::new(
            IntLiteral::Small(value).into(),
            span,
        )))
    }

    pub fn atom<T: Into<InternedString>>(name: T) -> ExprKind {
        ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Identifier(
            name.into(),
        ))))
    }

    pub fn ident(name: &str) -> ExprKind {
        ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Identifier(
            name.into(),
        ))))
    }

    pub fn ident_with_span(name: &str, span: Span) -> ExprKind {
        ExprKind::Atom(Atom::new(SyntaxObject::new(
            Datum::Identifier(name.into()),
            span,
        )))
    }

    pub fn string_lit(input: String) -> ExprKind {
        ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::StringLiteral(
            input.into(),
        ))))
    }

    pub fn bool_lit(b: bool) -> ExprKind {
        ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::BooleanLiteral(b))))
    }

    pub fn default_if(test: ExprKind, then: ExprKind, els: ExprKind) -> ExprKind {
        ExprKind::If(Box::new(If::new(
            test,
            then,
            els,
            SyntaxObject::default(Datum::If),
        )))
    }

    pub fn into_atom_syntax_object(self) -> Option<SyntaxObject> {
        match self {
            Self::Atom(Atom { syn }) => Some(syn),
            _ => None,
        }
    }

    pub fn atom_syntax_object(&self) -> Option<&SyntaxObject> {
        match self {
            Self::Atom(Atom { syn }) => Some(syn),
            _ => None,
        }
    }

    pub fn atom_syntax_object_mut(&mut self) -> Option<&mut SyntaxObject> {
        match self {
            Self::Atom(Atom { syn }) => Some(syn),
            _ => None,
        }
    }

    pub fn define_syntax_ident(&self) -> bool {
        matches!(
            self,
            Self::Atom(Atom {
                syn: SyntaxObject {
                    ty: Datum::DefineSyntax,
                    ..
                },
            })
        )
    }

    pub fn atom_identifier_mut(&mut self) -> Option<&mut InternedString> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Identifier(s),
                        ..
                    },
            }) => Some(s),
            _ => None,
        }
    }

    pub fn lambda_function(&self) -> Option<&LambdaFunction> {
        match self {
            Self::LambdaFunction(l) => Some(l),
            _ => None,
        }
    }

    pub fn atom_identifier_or_else<E, F: FnOnce() -> E>(
        &self,
        err: F,
    ) -> core::result::Result<&InternedString, E> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Identifier(s),
                        ..
                    },
            }) => Ok(s),
            _ => Err(err()),
        }
    }

    pub fn atom_identifier(&self) -> Option<&InternedString> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Identifier(s),
                        ..
                    },
            }) => Some(s),
            _ => None,
        }
    }

    pub fn atom_keyword(&self) -> Option<&InternedString> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Keyword(s),
                        ..
                    },
            }) => Some(s),

            Self::Quote(q) => q.expr.atom_keyword(),

            _ => None,
        }
    }

    pub fn int_literal(&self) -> Option<isize> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Number(n),
                        ..
                    },
            }) => match n.resolve() {
                NumberLiteral::Real(RealLiteral::Int(IntLiteral::Small(n))) => Some(n),
                _ => None,
            },
            _ => None,
        }
    }

    pub fn string_literal(&self) -> Option<&str> {
        match self {
            Self::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::StringLiteral(s),
                        ..
                    },
            }) => Some(s.resolve()),
            _ => None,
        }
    }

    pub fn list(&self) -> Option<&List> {
        if let ExprKind::List(l) = self {
            Some(l)
        } else {
            None
        }
    }

    pub fn list_mut(&mut self) -> Option<&mut List> {
        if let ExprKind::List(l) = self {
            Some(l)
        } else {
            None
        }
    }

    pub fn list_or_else<E, F: FnOnce() -> E>(&self, err: F) -> core::result::Result<&List, E> {
        match self {
            Self::List(l) => Ok(l),
            _ => Err(err()),
        }
    }

    pub fn list_mut_or_else<E, F: FnOnce() -> E>(
        &mut self,
        err: F,
    ) -> core::result::Result<&mut List, E> {
        match self {
            Self::List(l) => Ok(l),
            _ => Err(err()),
        }
    }

    pub fn into_list_or_else<E, F: FnOnce() -> E>(self, err: F) -> core::result::Result<List, E> {
        match self {
            Self::List(l) => Ok(l),
            _ => Err(err()),
        }
    }

    pub fn into_list(self) -> List {
        if let ExprKind::List(l) = self {
            l
        } else {
            panic!("Attempted to coerce a non list to a list");
        }
    }

    pub fn unwrap_function(self) -> Option<Box<LambdaFunction>> {
        if let ExprKind::LambdaFunction(l) = self {
            Some(l)
        } else {
            None
        }
    }

    pub fn get_list(&self) -> Option<&List> {
        if let ExprKind::List(l) = self {
            Some(l)
        } else {
            None
        }
    }

    pub fn update_string_in_atom(&mut self, ident: InternedString) {
        if let ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Identifier(ref mut s),
                    ..
                },
        }) = self
        {
            *s = ident;
        }
    }
}

pub trait ToDoc {
    fn to_doc(&self) -> Doc<'_>;
}

impl ToDoc for ExprKind {
    fn to_doc(&self) -> Doc<'_> {
        match self {
            ExprKind::Atom(a) => a.to_doc(),
            ExprKind::If(i) => i.to_doc(),
            ExprKind::Define(d) => d.to_doc(),
            ExprKind::LambdaFunction(l) => l.to_doc(),
            ExprKind::Begin(b) => b.to_doc(),
            ExprKind::Return(r) => r.to_doc(),
            ExprKind::Let(l) => l.to_doc(),
            ExprKind::Quote(q) => q.to_doc(),
            ExprKind::Macro(m) => m.to_doc(),
            ExprKind::SyntaxRules(s) => s.to_doc(),
            ExprKind::List(l) => l.to_doc(),
            ExprKind::Set(s) => s.to_doc(),
            ExprKind::Require(r) => r.to_doc(),
            ExprKind::Vector(v) => v.to_doc(),
        }
    }
}

impl ExprKind {
    pub fn to_pretty(&self, width: usize) -> String {
        self.to_doc().pretty(width)
    }
}

impl fmt::Display for ExprKind {
    // Printing recurses on nesting depth
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        crate::visitors::with_stack(|| match self {
            ExprKind::Atom(a) => write!(f, "{a}"),
            ExprKind::If(i) => write!(f, "{i}"),
            ExprKind::Define(d) => write!(f, "{d}"),
            ExprKind::LambdaFunction(l) => write!(f, "{l}"),
            ExprKind::Begin(b) => write!(f, "{b}"),
            ExprKind::Return(r) => write!(f, "{r}"),
            ExprKind::Let(l) => write!(f, "{l}"),
            ExprKind::Quote(q) => write!(f, "{q}"),
            ExprKind::Macro(m) => write!(f, "{m}"),
            ExprKind::SyntaxRules(s) => write!(f, "{s}"),
            ExprKind::List(l) => write!(f, "{l}"),
            ExprKind::Set(s) => write!(f, "{s}"),
            ExprKind::Require(r) => write!(f, "{r}"),
            ExprKind::Vector(v) => write!(f, "{v}"),
        })
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Atom {
    pub syn: SyntaxObject,
}

impl Atom {
    pub fn new(syn: SyntaxObject) -> Self {
        Atom { syn }
    }

    pub fn ident(&self) -> Option<&InternedString> {
        if let Datum::Identifier(ref ident) = self.syn.ty {
            Some(ident)
        } else {
            None
        }
    }

    pub fn ident_mut(&mut self) -> Option<&mut InternedString> {
        if let Datum::Identifier(ref mut ident) = self.syn.ty {
            Some(ident)
        } else {
            None
        }
    }

    pub fn byte(&self) -> Option<u8> {
        // TODO: accept more literals e.g. `3+0i`, `3/3`, etc.
        let Datum::Number(number) = &self.syn.ty else {
            return None;
        };

        match number.resolve() {
            NumberLiteral::Real(RealLiteral::Int(int)) => match int {
                IntLiteral::Small(int) => u8::try_from(int).ok(),
                IntLiteral::Big(bigint) => u8::try_from(*bigint).ok(),
            },
            _ => None,
        }
    }
}

impl fmt::Display for Atom {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.syn.ty)
    }
}

impl ToDoc for Atom {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text(self.syn.ty.to_string())
    }
}

impl From<Atom> for ExprKind {
    fn from(val: Atom) -> Self {
        ExprKind::Atom(val)
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Let {
    pub bindings: Vec<(ExprKind, ExprKind)>,
    pub body_expr: ExprKind,
    pub location: SyntaxObject,
    #[serde(
        serialize_with = "crate::parser::write_syntax_id",
        deserialize_with = "crate::parser::read_syntax_id"
    )]
    pub syntax_object_id: u32,
}

impl Let {
    pub fn new(
        bindings: Vec<(ExprKind, ExprKind)>,
        body_expr: ExprKind,
        location: SyntaxObject,
    ) -> Self {
        Let {
            bindings,
            body_expr,
            location,
            syntax_object_id: SyntaxObjectId::fresh().0,
        }
    }

    pub fn local_bindings(&self) -> impl Iterator<Item = &'_ ExprKind> {
        self.bindings.iter().map(|x| &x.0)
    }

    pub fn expression_arguments(&self) -> impl Iterator<Item = &'_ ExprKind> {
        self.bindings.iter().map(|x| &x.1)
    }
}

impl fmt::Display for Let {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "(%plain-let ({}) {})",
            self.bindings
                .iter()
                .map(|x| format!("({} {})", x.0, x.1))
                .join(" "),
            self.body_expr
        )
    }
}

impl ToDoc for Let {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(%plain-let")
            .append(Doc::space())
            .append(Doc::text("("))
            .append(
                Doc::intersperse(
                    self.bindings.iter().map(|x| {
                        Doc::text("(")
                            .append(x.0.to_doc())
                            .append(Doc::space())
                            .append(x.1.to_doc())
                            .append(Doc::text(")"))
                    }),
                    Doc::line(),
                )
                .nest(2)
                .group(),
            )
            .append(Doc::text(")"))
            .append(Doc::line())
            .append(self.body_expr.to_doc())
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl From<Let> for ExprKind {
    fn from(val: Let) -> Self {
        ExprKind::Let(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Set {
    pub variable: ExprKind,
    pub expr: ExprKind,
    pub location: SyntaxObject,
}

impl Set {
    pub fn new(variable: ExprKind, expr: ExprKind, location: SyntaxObject) -> Self {
        Set {
            variable,
            expr,
            location,
        }
    }
}

impl fmt::Display for Set {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(set! {} {})", self.variable, self.expr)
    }
}

impl ToDoc for Set {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(set!")
            .append(Doc::space())
            .append(self.variable.to_doc())
            .append(Doc::line())
            .append(self.expr.to_doc())
            .append(Doc::text(")"))
            .nest(2)
            .group()
    }
}

impl From<Set> for ExprKind {
    fn from(val: Set) -> Self {
        ExprKind::Set(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct If {
    pub test_expr: ExprKind,
    pub then_expr: ExprKind,
    pub else_expr: ExprKind,
    pub location: SyntaxObject,
}

impl ToDoc for If {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(if")
            .append(Doc::space())
            .append(self.test_expr.to_doc())
            .append(Doc::line())
            .append(self.then_expr.to_doc())
            .append(Doc::line())
            .append(self.else_expr.to_doc())
            .append(Doc::text(")"))
            .nest(2)
            .group()
    }
}

impl fmt::Display for If {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "(if {} {} {})",
            self.test_expr, self.then_expr, self.else_expr
        )
    }
}

impl If {
    pub fn new(
        test_expr: ExprKind,
        then_expr: ExprKind,
        else_expr: ExprKind,
        location: SyntaxObject,
    ) -> Self {
        If {
            test_expr,
            then_expr,
            else_expr,
            location,
        }
    }
}

impl From<If> for ExprKind {
    fn from(val: If) -> Self {
        ExprKind::If(Box::new(val))
    }
}

// Define normal
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Define {
    // This could either be name + args
    pub name: ExprKind,
    pub body: ExprKind,
    pub location: SyntaxObject,
}

impl fmt::Display for Define {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(define {} {})", self.name, self.body)
    }
}

impl ToDoc for Define {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(define")
            .append(Doc::space())
            .append(self.name.to_doc())
            .append(Doc::line())
            .append(self.body.to_doc())
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl Define {
    pub fn new(name: ExprKind, body: ExprKind, location: SyntaxObject) -> Self {
        Define {
            name,
            body,
            location,
        }
    }

    pub fn is_an_alias_definition(&self) -> Option<SyntaxObjectId> {
        if let Some(atom) = self.body.atom_syntax_object() {
            if let Datum::Identifier(_) = atom.ty {
                return Some(atom.syntax_object_id);
            }
        }

        None
    }

    pub fn name_id(&self) -> Option<SyntaxObjectId> {
        self.name.atom_syntax_object().map(|x| x.syntax_object_id)
    }
}

impl From<Define> for ExprKind {
    fn from(val: Define) -> Self {
        ExprKind::Define(Box::new(val))
    }
}

#[derive(Debug, Serialize, Deserialize)]
pub struct LambdaFunction {
    #[serde(with = "thin_vec_serde")]
    pub args: ThinVec<ExprKind>,
    pub body: ExprKind,
    pub location: SyntaxObject,
    pub rest: bool,
    #[serde(
        serialize_with = "crate::parser::write_syntax_id",
        deserialize_with = "crate::parser::read_syntax_id"
    )]
    pub syntax_object_id: u32,
    // Helpful for the optimizer and the LSP
    // to resolve keyword args ahead of time.
    pub kwargs: bool,
}

impl Clone for LambdaFunction {
    fn clone(&self) -> Self {
        Self {
            args: self.args.clone(),
            body: self.body.clone(),
            location: self.location.clone(),
            rest: self.rest,
            syntax_object_id: SyntaxObjectId::fresh().0,
            kwargs: self.kwargs,
        }
    }
}

impl PartialEq for LambdaFunction {
    fn eq(&self, other: &Self) -> bool {
        self.args == other.args
            && self.body == other.body
            && self.location == other.location
            && self.rest == other.rest
    }
}

impl fmt::Display for LambdaFunction {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "(lambda ({}) {})",
            self.args.iter().map(|x| x.to_string()).join(" "),
            self.body
        )
    }
}

impl ToDoc for LambdaFunction {
    fn to_doc(&self) -> Doc<'_> {
        if self.rest && self.args.len() == 1 {
            Doc::text("(λ")
                .append(Doc::space())
                .append(self.args.first().unwrap().to_doc())
                .append(Doc::line())
                .append(self.body.to_doc())
                .append(Doc::text(")"))
                .nest(2)
        } else {
            Doc::text("(λ")
                .append(Doc::space())
                .append(Doc::text("("))
                .append(
                    Doc::intersperse(self.args.iter().map(|x| x.to_doc()), Doc::line())
                        .nest(2)
                        .group(),
                )
                .append(Doc::text(")"))
                .append(Doc::line())
                .append(self.body.to_doc())
                .append(Doc::text(")"))
                .nest(2)
        }
    }
}

impl LambdaFunction {
    pub fn new(args: ThinVec<ExprKind>, body: ExprKind, location: SyntaxObject) -> Self {
        LambdaFunction {
            args,
            body,
            location,
            rest: false,
            syntax_object_id: SyntaxObjectId::fresh().0,
            kwargs: false,
        }
    }

    pub fn new_with_rest_arg(
        args: ThinVec<ExprKind>,
        body: ExprKind,
        location: SyntaxObject,
    ) -> Self {
        LambdaFunction {
            args,
            body,
            location,
            rest: true,
            syntax_object_id: SyntaxObjectId::fresh().0,
            kwargs: false,
        }
    }

    pub fn new_maybe_rest(
        args: ThinVec<ExprKind>,
        body: ExprKind,
        location: SyntaxObject,
        rest: bool,
    ) -> Self {
        LambdaFunction {
            args,
            body,
            location,
            rest,
            syntax_object_id: SyntaxObjectId::fresh().0,
            kwargs: false,
        }
    }

    pub fn arguments(&self) -> Option<Vec<&InternedString>> {
        self.args.iter().map(|x| x.atom_identifier()).collect()
    }

    pub fn arguments_mut(&mut self) -> impl Iterator<Item = &mut InternedString> {
        self.args.iter_mut().filter_map(|x| x.atom_identifier_mut())
    }

    pub fn syntax_objects_arguments_mut(&mut self) -> impl Iterator<Item = &mut SyntaxObject> {
        self.args
            .iter_mut()
            .filter_map(|x| x.atom_syntax_object_mut())
    }
}

impl From<LambdaFunction> for ExprKind {
    fn from(val: LambdaFunction) -> Self {
        ExprKind::LambdaFunction(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Begin {
    pub exprs: Vec<ExprKind>,
    pub location: SyntaxObject,
}

impl fmt::Display for Begin {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(begin {})", self.exprs.iter().join(" "))
    }
}

impl ToDoc for Begin {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(begin")
            .append(Doc::line())
            .nest(5)
            .append(
                Doc::intersperse(self.exprs.iter().map(|x| x.to_doc()), Doc::line())
                    .nest(5)
                    .group(),
            )
            .append(Doc::text(")"))
            .nest(1)
            .group()
    }
}

impl Begin {
    pub fn new(exprs: Vec<ExprKind>, location: SyntaxObject) -> Self {
        Begin { exprs, location }
    }
}

impl From<Begin> for ExprKind {
    fn from(val: Begin) -> Self {
        ExprKind::Begin(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Return {
    pub expr: ExprKind,
    pub location: SyntaxObject,
}

impl Return {
    pub fn new(expr: ExprKind, location: SyntaxObject) -> Self {
        Return { expr, location }
    }
}

impl ToDoc for Return {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(return")
            .append(Doc::line())
            .append(self.expr.to_doc())
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl fmt::Display for Return {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(return! {})", self.expr)
    }
}

impl From<Return> for ExprKind {
    fn from(val: Return) -> Self {
        ExprKind::Return(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Require {
    pub modules: Vec<ExprKind>,
    pub location: SyntaxObject,
}

impl Require {
    pub fn new(modules: Vec<ExprKind>, location: SyntaxObject) -> Self {
        Require { modules, location }
    }
}

impl ToDoc for Require {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(require")
            .append(Doc::line())
            .append(
                Doc::intersperse(self.modules.iter().map(|x| x.to_doc()), Doc::line())
                    .nest(2)
                    .group(),
            )
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl fmt::Display for Require {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(require {})", self.modules.iter().join(" "))
    }
}

impl From<Require> for ExprKind {
    fn from(val: Require) -> Self {
        ExprKind::Require(Box::new(val))
    }
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
pub struct Vector {
    #[serde(with = "thin_vec_serde")]
    pub args: ThinVec<ExprKind>,
    pub bytes: bool,
    pub span: Span,
}

impl Vector {
    fn prefix(&self) -> ParenMod {
        if self.bytes {
            ParenMod::Bytes
        } else {
            ParenMod::Vector
        }
    }

    pub fn as_bytes(&self) -> impl Iterator<Item = u8> + '_ {
        self.args.iter().flat_map(move |expr| {
            let byte = if let ExprKind::Atom(atom) = expr {
                atom.byte()
            } else {
                None
            };

            debug_assert!(!(self.bytes && byte.is_none()));

            byte
        })
    }
}

impl fmt::Display for Vector {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}(", self.prefix())?;

        if let Some((first, rest)) = self.args.split_first() {
            write!(f, "{first}")?;

            for arg in rest {
                write!(f, " {arg}")?;
            }
        }

        write!(f, ")")
    }
}

impl ToDoc for Vector {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text(self.prefix().as_str())
            .append(Doc::text("("))
            .append(
                Doc::intersperse(self.args.iter().map(ToDoc::to_doc), Doc::line())
                    .nest(1)
                    .group(),
            )
            .append(Doc::text(")"))
            .nest(2)
            .group()
    }
}

impl From<Vector> for ExprKind {
    fn from(value: Vector) -> Self {
        ExprKind::Vector(value)
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct List {
    #[serde(with = "thin_vec_serde")]
    pub args: ThinVec<ExprKind>,
    #[serde(
        serialize_with = "crate::parser::write_syntax_id",
        deserialize_with = "crate::parser::read_syntax_id"
    )]
    pub syntax_object_id: u32,
    pub improper: bool,
    // TODO: Attach the span from the parser - just the offset
    // of the open and close parens
    pub location: Span,
    // Scopes of the list itself, which `datum->syntax` can use as context
    #[serde(default)]
    pub scopes: crate::scopes::ScopeSetId,
}

// Dropping recurses once per level of nesting, so deep lists drop on a grown stack
impl Drop for List {
    fn drop(&mut self) {
        if self.args.iter().any(|x| !matches!(x, ExprKind::Atom(_))) {
            let args = core::mem::take(&mut self.args);
            crate::visitors::with_stack(|| drop(args));
        }
    }
}

impl PartialEq for List {
    fn eq(&self, other: &Self) -> bool {
        self.args == other.args
            && self.improper == other.improper
            && self.location == other.location
    }
}

impl List {
    pub fn empty() -> Self {
        Self::new(ThinVec::new())
    }

    /// Moves the elements out, since `List` has a `Drop`
    pub fn into_args(mut self) -> ThinVec<ExprKind> {
        core::mem::take(&mut self.args)
    }

    pub fn new(args: ThinVec<ExprKind>) -> Self {
        List {
            args,
            syntax_object_id: SyntaxObjectId::fresh().0 as _,
            improper: false,
            location: Span::default(),
            scopes: crate::scopes::ScopeSetId::EMPTY,
        }
    }

    pub fn new_maybe_improper(args: ThinVec<ExprKind>, improper: bool) -> Self {
        List {
            args,
            syntax_object_id: SyntaxObjectId::fresh().0 as _,
            improper,
            location: Span::default(),
            scopes: crate::scopes::ScopeSetId::EMPTY,
        }
    }

    pub fn with_spans(args: ThinVec<ExprKind>, open: Span, close: Span) -> Self {
        List {
            args,
            improper: false,
            location: Span::merge(open, close),
            syntax_object_id: SyntaxObjectId::fresh().0 as _,
            scopes: crate::scopes::ScopeSetId::EMPTY,
        }
    }

    pub fn make_improper(&mut self) {
        let Some(last) = self.args.pop() else {
            debug_assert!(false);

            self.improper = true;

            return;
        };

        let ExprKind::List(l) = last else {
            self.args.push(last);

            self.improper = true;

            return;
        };

        let improper = l.improper;
        self.args.extend(l.into_args());
        self.improper = improper;
    }

    pub fn is_empty(&self) -> bool {
        self.args.is_empty()
    }

    pub fn rest_mut(&mut self) -> Option<&mut [ExprKind]> {
        self.args.split_first_mut().map(|x| x.1)
    }

    pub fn args_proper(self, ty: Datum<&str>) -> Result<ThinVec<ExprKind>, ParseError> {
        if self.improper {
            return Err(ParseError::SyntaxError(
                format!("{} expression requires a proper list", ty),
                self.location,
                None,
            ));
        }

        Ok(self.into_args())
    }

    pub fn first_ident_mut(&mut self) -> Option<&mut InternedString> {
        if let Some(ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Identifier(s),
                    ..
                },
        })) = self.args.first_mut()
        {
            Some(s)
        } else {
            None
        }
    }

    /// The core form this list's head is spelled as, if any, without asking what binds it.
    /// Before expansion that's what the head means, as the reader made it.
    pub fn head_form(&self) -> Option<CoreForm> {
        match self.args.first() {
            Some(ExprKind::Atom(a)) => CoreForm::of(&a.syn.ty),
            _ => None,
        }
    }

    pub fn is_require(&self) -> bool {
        self.head_form() == Some(CoreForm::Require)
    }

    pub fn is_begin(&self) -> bool {
        self.head_form() == Some(CoreForm::Begin)
    }

    pub fn is_define_syntax(&self) -> bool {
        self.head_form() == Some(CoreForm::DefineSyntax) && self.has_define_syntax_shape()
    }

    // `(define-syntax name transformer)`, or a procedural macro
    // `(define-syntax (name stx) body ...)` with any number of body forms
    fn has_define_syntax_shape(&self) -> bool {
        self.args.len() == 3
            || self.args.len() > 3 && matches!(self.args.get(1), Some(ExprKind::List(_)))
    }

    pub fn is_syntax_rules(&self) -> bool {
        self.head_form() == Some(CoreForm::SyntaxRules) && self.args.len() > 2
    }

    pub fn is_quote(&self) -> bool {
        self.head_form() == Some(CoreForm::Quote)
    }

    pub fn first_ident(&self) -> Option<&InternedString> {
        if let Some(ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Identifier(s),
                    ..
                },
        })) = self.args.first()
        {
            Some(s)
        } else {
            None
        }
    }

    pub fn second_ident(&self) -> Option<&InternedString> {
        if let Some(ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Identifier(s),
                    ..
                },
        })) = self.args.get(1)
        {
            Some(s)
        } else {
            None
        }
    }

    pub fn third_ident(&self) -> Option<&InternedString> {
        if let Some(ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Identifier(s),
                    ..
                },
        })) = self.args.get(2)
        {
            Some(s)
        } else {
            None
        }
    }

    pub fn is_anonymous_function_call(&self) -> bool {
        matches!(self.args.first(), Some(ExprKind::LambdaFunction(_)))
    }

    pub fn is_a_builtin_expr(&self) -> bool {
        matches!(self.first_ident(), Some(func) if *func == *UNREADABLE_MODULE_GET || *func == *STANDARD_MODULE_GET)
    }

    pub fn first_func_mut(&mut self) -> Option<&mut LambdaFunction> {
        if let Some(ExprKind::LambdaFunction(l)) = self.args.first_mut() {
            Some(l)
        } else {
            None
        }
    }

    pub fn first_func(&self) -> Option<&LambdaFunction> {
        if let Some(ExprKind::LambdaFunction(l)) = self.args.first() {
            Some(l)
        } else {
            None
        }
    }

    pub fn split_improper(&self) -> Option<(&[ExprKind], &ExprKind)> {
        if self.improper {
            self.args.split_last().map(|(last, rest)| (rest, last))
        } else {
            None
        }
    }
}

impl ToDoc for List {
    fn to_doc(&self) -> Doc<'_> {
        if let Some(func) = self.first_func().filter(|_| !self.improper) {
            let mut args_iter = self.args.iter();
            args_iter.next();

            let bindings = func.args.iter().zip(args_iter);

            Doc::text("(let")
                .append(Doc::space())
                .append(Doc::text("("))
                .append(
                    Doc::intersperse(
                        bindings.map(|x| {
                            Doc::text("(")
                                .append(x.0.to_doc())
                                .append(Doc::space())
                                .append(x.1.to_doc())
                                .append(Doc::text(")"))
                        }),
                        Doc::line(),
                    )
                    .nest(2)
                    .group(),
                )
                .append(Doc::text(")"))
                .append(Doc::line())
                .append(func.body.to_doc())
                .append(Doc::text(")"))
                .nest(2)
        } else {
            let args = if let Some((car, cdr)) = self.split_improper() {
                let iter = car
                    .iter()
                    .map(ToDoc::to_doc)
                    .chain(core::iter::once(Doc::text(".")))
                    .chain(core::iter::once(cdr.to_doc()));

                Doc::intersperse(iter, Doc::line())
            } else {
                Doc::intersperse(self.args.iter().map(ToDoc::to_doc), Doc::line())
            };

            Doc::text("(")
                .append(args.nest(1).group())
                .append(Doc::text(")"))
                .nest(2)
                .group()
        }
    }
}

impl fmt::Display for List {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let Some((car, cdr)) = self.split_improper() else {
            return write!(f, "({})", self.args.iter().join(" "));
        };

        write!(f, "(")?;

        for arg in car {
            write!(f, "{} ", arg)?;
        }

        write!(f, ". {})", cdr)
    }
}

impl From<List> for ExprKind {
    fn from(val: List) -> Self {
        ExprKind::List(val)
    }
}

impl Deref for List {
    type Target = [ExprKind];

    fn deref(&self) -> &[ExprKind] {
        &self.args
    }
}

// and we'll implement IntoIterator
impl IntoIterator for List {
    type Item = ExprKind;
    // type IntoIter = alloc::vec::IntoIter<Self::Item>;
    type IntoIter = thin_vec::IntoIter<Self::Item>;

    fn into_iter(self) -> Self::IntoIter {
        self.into_args().into_iter()
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Quote {
    pub expr: ExprKind,
    pub location: SyntaxObject,
}

impl Quote {
    pub fn new(expr: ExprKind, location: SyntaxObject) -> Self {
        Quote { expr, location }
    }
}

impl ToDoc for Quote {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(quote")
            .append(Doc::line())
            .append(self.expr.to_doc())
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl fmt::Display for Quote {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(quote {})", self.expr)
    }
}

impl From<Quote> for ExprKind {
    fn from(val: Quote) -> Self {
        ExprKind::Quote(Box::new(val))
    }
}

// TODO figure out how many fields a macro has
// put it into here nicely
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Macro {
    pub name: Box<ExprKind>,
    pub syntax_rules: Box<SyntaxRules>,
    pub location: SyntaxObject,
}

impl fmt::Display for Macro {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "(define-syntax {} {})", self.name, self.syntax_rules)
    }
}

impl ToDoc for Macro {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(define-syntax")
            .append(Doc::line())
            .append(self.name.to_doc())
            .append(Doc::line())
            .append(self.syntax_rules.to_doc())
            .append(Doc::text(")"))
            .nest(1)
            .group()
    }
}

impl Macro {
    pub fn new(name: ExprKind, syntax_rules: Box<SyntaxRules>, location: SyntaxObject) -> Self {
        Macro {
            name: Box::new(name),
            syntax_rules,
            location,
        }
    }
}

impl From<Macro> for ExprKind {
    fn from(val: Macro) -> Self {
        ExprKind::Macro(Box::new(val))
    }
}

// TODO figure out a good mapping immediately to a macro that can be interpreted
// by the expander
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct SyntaxRules {
    #[serde(with = "thin_vec_serde")]
    pub syntax: ThinVec<ExprKind>,
    #[serde(with = "thin_vec_serde")]
    pub patterns: ThinVec<PatternPair>,
    pub location: SyntaxObject,
}

impl SyntaxRules {
    pub fn new(
        syntax: ThinVec<ExprKind>,
        patterns: ThinVec<PatternPair>,
        location: SyntaxObject,
    ) -> Self {
        SyntaxRules {
            syntax,
            patterns,
            location,
        }
    }
}

impl fmt::Display for SyntaxRules {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "(syntax-rules ({}) {})",
            self.syntax.iter().map(|x| x.to_string()).join(" "),
            self.patterns.iter().map(|x| x.to_string()).join("\n")
        )
    }
}

impl ToDoc for SyntaxRules {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("(syntax-rules")
            .append(Doc::line())
            .append(Doc::text("("))
            .append(
                Doc::intersperse(self.syntax.iter().map(|x| x.to_doc()), Doc::line())
                    .nest(1)
                    .group(),
            )
            .append(Doc::text(")"))
            .append(Doc::line())
            .append(
                Doc::intersperse(self.patterns.iter().map(|x| x.to_doc()), Doc::line())
                    .nest(2)
                    .group(),
            )
            .append(Doc::text(")"))
            .nest(2)
    }
}

impl From<SyntaxRules> for ExprKind {
    fn from(val: SyntaxRules) -> Self {
        ExprKind::SyntaxRules(Box::new(val))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct PatternPair {
    pub pattern: ExprKind,
    pub body: ExprKind,
}

impl PatternPair {
    pub fn new(pattern: ExprKind, body: ExprKind) -> Result<Self, ParseError> {
        if let Some(list) = pattern.list() {
            if list.is_empty() {
                return Err(ParseError::SyntaxError(
                    "syntax-rules expects a non empty list for the pattern".to_string(),
                    list.location,
                    None,
                ));
            }
        } else {
            return Err(ParseError::SyntaxError(
                "syntax-rules expects a list for the pattern".to_string(),
                pattern.span(),
                None,
            ));
        }

        Ok(PatternPair { pattern, body })
    }
}

impl ToDoc for PatternPair {
    fn to_doc(&self) -> Doc<'_> {
        Doc::text("[")
            .append(self.pattern.to_doc())
            .append(Doc::line())
            .append(self.body.to_doc())
            .append(Doc::text("]"))
            .nest(1)
            .group()
    }
}

impl fmt::Display for PatternPair {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "[{}\n{}]", self.pattern, self.body)
    }
}

#[inline]
pub(crate) fn parse_if<I>(
    mut value_iter: I,
    syn: SyntaxObject,
) -> core::result::Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    // let mut value_iter = value.into_iter();
    value_iter.next();

    let ret_value = If::new(
        value_iter.next().ok_or_else(|| {
            ParseError::SyntaxError(
                "if expects a test condition, found none".to_string(),
                syn.span,
                None,
            )
        })?,
        value_iter.next().ok_or_else(|| {
            ParseError::SyntaxError(
                "if expects a then condition, found none".to_string(),
                syn.span,
                None,
            )
        })?,
        // Replace else condition with just a void if its not found!
        value_iter
            .next()
            .unwrap_or_else(|| ExprKind::ident("#%prim.void")),
        //     ok_or_else(|| {
        //     ParseError::SyntaxError(
        //         "if expects an else condition, found none".to_string(),
        //         syn.span,
        //         None,
        //     )
        // })?,
        syn.clone(),
    )
    .into();

    if value_iter.next().is_some() {
        Err(ParseError::SyntaxError(
            "if takes only 3 expressions".to_string(),
            syn.span,
            None,
        ))
    } else {
        Ok(ret_value)
    }
}

#[inline]
pub(crate) fn parse_define<I>(
    mut value_iter: I,
    syn: SyntaxObject,
) -> core::result::Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    value_iter.next();

    match value_iter.next().ok_or_else(|| {
        ParseError::SyntaxError(
            "define expects an identifier, found none".to_string(),
            syn.span,
            None,
        )
    })? {
        // TODO maybe add implicit begin here
        // maybe do it later, not sure
        ExprKind::List(l) => {
            let name_ref = l.args.first().ok_or_else(|| {
                ParseError::SyntaxError(
                    "define expected a function name, found none".to_string(),
                    syn.span,
                    None,
                )
            })?;

            if let ExprKind::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::Identifier(datum_syntax),
                        ..
                    },
            }) = name_ref
            {
                if *datum_syntax == *DATUM_SYNTAX {
                    return Ok(ExprKind::Define(Box::new(Define::new(
                        ExprKind::List(List::new(l.into_args())),
                        {
                            let v = value_iter.next().ok_or_else(|| {
                                ParseError::SyntaxError(
                                    "define statement expected a body, found none".to_string(),
                                    syn.span,
                                    None,
                                )
                            })?;
                            if value_iter.next().is_some() {
                                return Err(ParseError::SyntaxError(
                                    "Define expected only one expression after the identifier"
                                        .to_string(),
                                    syn.span,
                                    None,
                                ));
                            }
                            v
                        },
                        syn,
                    ))));
                }
            }

            // A curried signature, `((f a) b)`, is the define macro's to take apart
            let found_inner_name = Some(name_ref.clone());

            let rest = l.improper;
            let mut args = l.into_args().into_iter();

            let name = args.next().ok_or_else(|| {
                ParseError::SyntaxError(
                    "define expected a function name, found none".to_string(),
                    syn.span,
                    None,
                )
            })?;
            if let Some(inner) = &found_inner_name {
                let datum =
                    matches!(inner, ExprKind::List(l) if l.first_ident() == Some(&DATUM_SYNTAX));
                if !datum {
                    must_be_identifier("the name of a function", inner, syn.span)?;
                }
            }

            let args: ThinVec<_> = args.collect();

            let body_exprs: Vec<_> = value_iter.collect();

            if body_exprs.is_empty() {
                return Err(ParseError::SyntaxError(
                    "Function body cannot be empty".to_string(),
                    syn.span,
                    None,
                ));
            }

            let body = if body_exprs.len() == 1 {
                body_exprs[0].clone()
            } else {
                ExprKind::Begin(Box::new(Begin::new(
                    body_exprs,
                    SyntaxObject::default(Datum::Begin),
                )))
            };

            parameters_are_valid(&args, syn.span)?;

            let lambda = ExprKind::LambdaFunction(Box::new(LambdaFunction::new_maybe_rest(
                args,
                body,
                SyntaxObject::new(Datum::Lambda, syn.span),
                rest,
            )));

            Ok(ExprKind::Define(Box::new(Define::new(name, lambda, syn))))
        }
        ExprKind::Atom(a) => Ok(ExprKind::Define(Box::new(Define::new(
            {
                let name = ExprKind::Atom(a);
                must_be_identifier("what define names", &name, syn.span)?;
                name
            },
            {
                let v = value_iter.next().ok_or_else(|| {
                    ParseError::SyntaxError(
                        "define statement expected a body, found none".to_string(),
                        syn.span,
                        None,
                    )
                })?;
                if value_iter.next().is_some() {
                    return Err(ParseError::SyntaxError(
                        "Define expected only one expression after the identifier".to_string(),
                        syn.span,
                        None,
                    ));
                }
                v
            },
            syn,
        )))),

        _ => Err(ParseError::SyntaxError(
            "Define expects either an identifier or a list with the function name and arguments"
                .to_string(),
            syn.span,
            None,
        )),
    }
}

#[inline]
pub(crate) fn parse_new_let<I>(
    mut value_iter: I,
    syn: SyntaxObject,
) -> core::result::Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    value_iter.next();

    let let_pairs = if let ExprKind::List(l) = value_iter.next().ok_or_else(|| {
        ParseError::SyntaxError(
            "let expected a list of variable bindings pairs in the second position, found none"
                .to_string(),
            syn.span,
            None,
        )
    })? {
        l.into_args()
    } else {
        return Err(ParseError::SyntaxError(
            "let expects a list of variable bindings pairs in the second position".to_string(),
            syn.span,
            None,
        ));
    };

    let body_exprs: Vec<_> = value_iter.collect();

    if body_exprs.is_empty() {
        return Err(ParseError::SyntaxError(
            "let expects an expression, found none".to_string(),
            syn.span,
            None,
        ));
    }

    let body = if body_exprs.len() == 1 {
        body_exprs[0].clone()
    } else {
        ExprKind::Begin(Box::new(Begin::new(
            body_exprs,
            SyntaxObject::default(Datum::Begin),
        )))
    };

    let mut pairs = Vec::with_capacity(let_pairs.len());

    for pair in let_pairs {
        if let ExprKind::List(l) = pair {
            let pair = l.into_args();

            if pair.len() != 2 {
                return Err(ParseError::SyntaxError(
                    format!("let expected a list of variable binding pairs, found a pair with length {}",
                    pair.len()),
                    syn.span, None
                ));
            }

            let mut iter = pair.into_iter();

            let identifier = iter.next().unwrap();
            let application_arg = iter.next().unwrap();
            must_be_identifier("what let binds", &identifier, syn.span)?;
            pairs.push((identifier, application_arg))
        } else {
            return Err(ParseError::SyntaxError(
                "let expected a list of variable binding pairs".to_string(),
                syn.span,
                None,
            ));
        }
    }

    Ok(ExprKind::Let(Let::new(pairs, body, syn).into()))
}

#[inline]
fn parse_named_let<I>(
    mut value_iter: I,
    syn: SyntaxObject,
    name: ExprKind,
) -> core::result::Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    let pairs = if let ExprKind::List(l) = value_iter.next().ok_or_else(|| {
        ParseError::SyntaxError(
            "named let expects a list of argument id and init expr pairs, found none".to_string(),
            syn.span,
            None,
        )
    })? {
        l.into_args()
    } else {
        return Err(ParseError::SyntaxError(
            "named let expects a list of variable bindings pairs in the second position"
                .to_string(),
            syn.span,
            None,
        ));
    };

    let body_exprs: Vec<_> = value_iter.collect();

    if body_exprs.is_empty() {
        return Err(ParseError::SyntaxError(
            "let expects an expression, found none".to_string(),
            syn.span,
            None,
        ));
    }

    let body = if body_exprs.len() == 1 {
        body_exprs[0].clone()
    } else {
        ExprKind::Begin(Box::new(Begin::new(
            body_exprs,
            SyntaxObject::default(Datum::Begin),
        )))
    };

    let mut arguments = ThinVec::with_capacity(pairs.len());

    // insert args at the end
    // put the function in the inside
    let mut application_args = Vec::with_capacity(pairs.len());

    for pair in pairs {
        if let ExprKind::List(l) = pair {
            let pair = l.into_args();

            if pair.len() != 2 {
                return Err(ParseError::SyntaxError(
                    format!("let expected a list of variable binding pairs, found a pair with length {}",
                    pair.len()),
                    syn.span, None
                ));
            }

            let identifier = pair[0].clone();
            let application_arg = pair[1].clone();
            let at = written_or(&identifier, syn.span);
            must_be_identifier("what let binds", &identifier, at)?;
            not_bound_twice(&arguments, &identifier, at)?;

            arguments.push(identifier);
            application_args.push(application_arg);
        } else {
            return Err(ParseError::SyntaxError(
                "let expected a list of variable binding pairs".to_string(),
                syn.span,
                None,
            ));
        }
    }

    // Give each generated form its own keyword with the let's span, like written syntax
    let at = |ty| SyntaxObject::new(ty, syn.span);

    // This is the body of the define
    let function: ExprKind = LambdaFunction::new(arguments, body, at(Datum::Lambda)).into();

    let define: ExprKind = Define::new(name.clone(), function, at(Datum::Define)).into();

    // Evaluate the application args first, into temporaries. Their own scope keeps the body's
    // identifiers from referring to them.
    let temporaries = crate::scopes::Scope::fresh();
    let temporary = |x: usize| {
        let mut temporary = ExprKind::ident(&format!("%named-let-arg{}", x));
        if let ExprKind::Atom(a) = &mut temporary {
            a.syn.scopes = a.syn.scopes.add(temporaries);
        }
        temporary
    };

    let mut fake_application_args = application_args
        .iter()
        .enumerate()
        .map(|(x, _)| temporary(x))
        .collect();

    let application: ExprKind = {
        let mut application = thin_vec![name];
        application.append(&mut fake_application_args);
        List::new(application).into()
    };

    let begin = ExprKind::Begin(Box::new(Begin::new(
        vec![define, application],
        at(Datum::Begin),
    )));

    let eval_application_args = ExprKind::Let(Box::new(Let::new(
        application_args
            .into_iter()
            .enumerate()
            .map(|x| (temporary(x.0), x.1))
            .collect(),
        begin,
        syn.clone(),
    )));

    // Wrap the whole thing inside of an empty function application, to create a new scope

    Ok(List::new(thin_vec![LambdaFunction::new(
        thin_vec![],
        eval_application_args,
        at(Datum::Lambda),
    )
    .into()])
    .into())
}

#[inline]
pub(crate) fn parse_let<I>(
    mut value_iter: I,
    mut syn: SyntaxObject,
) -> core::result::Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    value_iter.next();

    let let_pairs = match value_iter.next().ok_or_else(|| {
        ParseError::SyntaxError(
            "let expected a list of variable bindings pairs in the second position, found none"
                .to_string(),
            syn.span,
            None,
        )
    })? {
        // Standard let
        ExprKind::List(l) => l.into_args(),
        // Named let
        name @ ExprKind::Atom(_) => {
            must_be_identifier("the name of a let", &name, written_or(&name, syn.span))?;
            return parse_named_let(value_iter, syn, name);
        }
        _ => {
            return Err(ParseError::SyntaxError(
                "let expects a list of variable bindings pairs in the second position".to_string(),
                syn.span,
                None,
            ));
        }
    };

    let body_exprs: Vec<_> = value_iter.collect();

    if body_exprs.is_empty() {
        return Err(ParseError::SyntaxError(
            "let expects an expression, found none".to_string(),
            syn.span,
            None,
        ));
    }

    let body = if body_exprs.len() == 1 {
        body_exprs[0].clone()
    } else {
        ExprKind::Begin(Box::new(Begin::new(
            body_exprs,
            SyntaxObject::default(Datum::Begin),
        )))
    };

    let mut arguments = ThinVec::with_capacity(let_pairs.len());

    // insert args at the end
    // put the function in the inside
    let mut application_args = ThinVec::with_capacity(let_pairs.len());

    for pair in let_pairs {
        if let ExprKind::List(l) = pair {
            let pair = l.into_args();

            if pair.len() != 2 {
                return Err(ParseError::SyntaxError(
                    format!("let expected a list of variable binding pairs, found a pair with length {}",
                    pair.len()),
                    syn.span, None
                ));
            }

            let identifier = pair[0].clone();
            let application_arg = pair[1].clone();
            let at = written_or(&identifier, syn.span);
            must_be_identifier("what let binds", &identifier, at)?;
            not_bound_twice(&arguments, &identifier, at)?;

            arguments.push(identifier);
            application_args.push(application_arg);
        } else {
            return Err(ParseError::SyntaxError(
                "let expected a list of variable binding pairs".to_string(),
                syn.span,
                None,
            ));
        }
    }

    // Since we've converted it, we should turn it into a lambda
    syn.ty = Datum::Lambda;

    let mut function: ThinVec<ExprKind> =
        thin_vec![LambdaFunction::new(arguments, body, syn).into()];

    function.append(&mut application_args);

    Ok(ExprKind::List(List::new(function)))
}

#[inline]
pub(crate) fn parse_single_argument<I>(
    mut value_iter: I,
    syn: SyntaxObject,
    name: &'static str,
    constructor: fn(ExprKind, SyntaxObject) -> ExprKind,
) -> Result<ExprKind, ParseError>
where
    I: Iterator<Item = ExprKind>,
{
    value_iter.next();

    let func = value_iter.next().ok_or_else(|| {
        ParseError::ArityMismatch(
            format!("{name} expected one argument, found none"),
            syn.span,
            None,
        )
    })?;

    if value_iter.next().is_some() {
        Err(ParseError::SyntaxError(
            format!("{name} expects only one argument"),
            syn.span,
            None,
        ))
    } else {
        Ok(constructor(func, syn))
    }
}

/// A core form, as the head of a list names it
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum CoreForm {
    If,
    Define,
    Let,
    PlainLet,
    Quote,
    Return,
    Require,
    Set,
    Begin,
    Lambda,
    DefineSyntax,
    SyntaxRules,
}

impl Datum<InternedString> {
    /// `...`, as the reader leaves it or as a known ellipsis. Whether the name means the
    /// ellipsis where it's written is up to the expander.
    pub fn is_ellipsis(&self) -> bool {
        match self {
            Datum::Ellipses => true,
            Datum::Identifier(ident) => *ident == *ELLIPSIS,
            _ => false,
        }
    }
}

impl CoreForm {
    /// The core form a list's head names by itself, if any: a keyword (what the compiler writes
    /// for a core form, and a lowered form's location), or an identifier spelled as one. An
    /// identifier only names it where no local of that name binds it, which the caller checks.
    pub fn of(head: &Datum<InternedString>) -> Option<CoreForm> {
        Some(match head {
            Datum::If => CoreForm::If,
            Datum::Define => CoreForm::Define,
            Datum::Let => CoreForm::Let,
            Datum::TestLet => CoreForm::PlainLet,
            Datum::Quote => CoreForm::Quote,
            Datum::Return => CoreForm::Return,
            Datum::Require => CoreForm::Require,
            Datum::Set => CoreForm::Set,
            Datum::Begin => CoreForm::Begin,
            Datum::Lambda => CoreForm::Lambda,
            Datum::DefineSyntax => CoreForm::DefineSyntax,
            Datum::SyntaxRules => CoreForm::SyntaxRules,
            Datum::Identifier(name) => return CoreForm::named(*name),
            _ => return None,
        })
    }

    /// The core form an identifier with this name names
    pub fn named(name: InternedString) -> Option<CoreForm> {
        Some(match name {
            x if x == *IF => CoreForm::If,
            x if x == *PLAIN_DEFINE => CoreForm::Define,
            x if x == *LET => CoreForm::Let,
            x if x == *PLAIN_LET => CoreForm::PlainLet,
            x if x == *QUOTE => CoreForm::Quote,
            x if x == *RETURN => CoreForm::Return,
            x if x == *REQUIRE => CoreForm::Require,
            x if x == *SET => CoreForm::Set,
            x if x == *BEGIN => CoreForm::Begin,
            x if x == *LAMBDA || x == *LAMBDA_FN || x == *LAMBDA_SYMBOL || x == *PLAIN_LAMBDA => {
                CoreForm::Lambda
            }
            x if x == *DEFINE_SYNTAX => CoreForm::DefineSyntax,
            x if x == *SYNTAX_RULES => CoreForm::SyntaxRules,
            _ => return None,
        })
    }

    /// Whether a name is one of `define`'s spellings: the core form `#%define`, or the
    /// `define` and `defn` macros over it. For code that looks at definitions before they're
    /// expanded.
    pub fn is_define_spelling(name: InternedString) -> bool {
        name == *DEFINE || name == *DEFINE_DEFN || name == *PLAIN_DEFINE
    }

    /// Whether a name is spelled like a core form, so a definition of it hides that form
    pub fn is_core_spelling(name: InternedString) -> bool {
        CoreForm::named(name).is_some() || CoreForm::is_define_spelling(name)
    }

    /// The core form a list headed by this name is, if nothing binds the name. A `define`
    /// is the core form, except a curried one, `(define ((f a) b) ...)`, which is the
    /// `define` macro's to take apart.
    pub fn named_head(name: InternedString, l: &List) -> Option<CoreForm> {
        CoreForm::named_with(name, &l.args)
    }

    /// `named_head` for a list's items
    pub fn named_with(name: InternedString, items: &[ExprKind]) -> Option<CoreForm> {
        CoreForm::named(name).or_else(|| {
            // A name joined from identifiers, `(#%join-identifiers a b)`, isn't a signature
            let curried = matches!(items.get(1), Some(ExprKind::List(signature))
                if matches!(signature.args.first(), Some(ExprKind::List(inner))
                    if inner.first_ident() != Some(&*DATUM_SYNTAX)));
            (CoreForm::is_define_spelling(name) && !curried).then_some(CoreForm::Define)
        })
    }

    /// Whether a head is `define` before expansion: the keyword, or one of its spellings
    pub fn is_define_head(ty: &Datum<InternedString>) -> bool {
        match ty {
            Datum::Define => true,
            Datum::Identifier(name) => CoreForm::is_define_spelling(*name),
            _ => false,
        }
    }

    /// The name a define's target defines: the name, or the head of its signature, looking
    /// through a curried signature's `((f a) b)`
    pub fn define_target(target: &ExprKind) -> Option<&ExprKind> {
        let mut target = target;
        while let ExprKind::List(signature) = target {
            if signature.first_ident() == Some(&*DATUM_SYNTAX) {
                break;
            }
            target = signature.args.first()?;
        }
        Some(target)
    }

    /// `named`, for a name that may not be interned
    pub fn named_str(name: &str) -> Option<CoreForm> {
        // Resolving the constants interns them, so a name that's theirs is found
        [
            &*IF,
            &*PLAIN_DEFINE,
            &*LET,
            &*PLAIN_LET,
            &*QUOTE,
            &*RETURN,
            &*REQUIRE,
            &*SET,
            &*BEGIN,
            &*LAMBDA,
            &*LAMBDA_FN,
            &*LAMBDA_SYMBOL,
            &*PLAIN_LAMBDA,
            &*DEFINE_SYNTAX,
            &*SYNTAX_RULES,
        ]
        .into_iter()
        .find(|x| x.resolve() == name)
        .and_then(|x| CoreForm::named(*x))
    }

    /// The keyword the lexer makes for this form
    pub fn keyword<S>(self) -> Datum<S> {
        match self {
            CoreForm::If => Datum::If,
            CoreForm::Define => Datum::Define,
            CoreForm::Let => Datum::Let,
            CoreForm::PlainLet => Datum::TestLet,
            CoreForm::Quote => Datum::Quote,
            CoreForm::Return => Datum::Return,
            CoreForm::Require => Datum::Require,
            CoreForm::Set => Datum::Set,
            CoreForm::Begin => Datum::Begin,
            CoreForm::Lambda => Datum::Lambda,
            CoreForm::DefineSyntax => Datum::DefineSyntax,
            CoreForm::SyntaxRules => Datum::SyntaxRules,
        }
    }

    /// Whether an atom names this form by itself: its keyword, or an identifier spelled as it.
    /// Where something could bind the name, that's for the caller to rule out.
    pub fn is(self, ty: &Datum<InternedString>) -> bool {
        CoreForm::of(ty) == Some(self)
    }

    /// Whether this is one of the forms that define macros, which are only built from a list
    /// while reading
    pub fn defines_macros(self) -> bool {
        matches!(self, CoreForm::DefineSyntax | CoreForm::SyntaxRules)
    }
}

/// Builds a core form from a list whose head, `head`, names it. `list` is the whole list, the
/// head included.
pub fn lower_core_form(
    form: CoreForm,
    head: Atom,
    list: ThinVec<ExprKind>,
) -> Result<ExprKind, ParseError> {
    // The form's location says which form it is, whatever its head was spelled
    let mut head = head;
    head.syn.ty = form.keyword();
    let syn = head.syn.clone();
    match form {
        CoreForm::If => parse_if(list.into_iter(), syn),
        CoreForm::Define => parse_define(list.into_iter(), syn),
        CoreForm::Let => parse_let(list.into_iter(), syn),
        // TODO: Deprecate
        CoreForm::PlainLet => parse_new_let(list.into_iter(), syn),
        CoreForm::Quote => parse_single_argument(list.into_iter(), syn, "quote", |expr, syn| {
            Quote::new(expr, syn).into()
        }),
        CoreForm::Return => parse_single_argument(list.into_iter(), syn, "return!", |expr, syn| {
            Return::new(expr, syn).into()
        }),
        CoreForm::Require => parse_require(&head, list),
        CoreForm::Set => parse_set(&head, list),
        CoreForm::Begin => parse_begin(head, list),
        CoreForm::Lambda => parse_lambda(head, list),
        CoreForm::DefineSyntax => parse_define_syntax_rules(syn, list),
        CoreForm::SyntaxRules => parse_syntax_rules(syn, list),
    }
}

// `(define-syntax name (syntax-rules ...))`, its syntax-rules already built
fn parse_define_syntax_rules(
    syn: SyntaxObject,
    value: ThinVec<ExprKind>,
) -> Result<ExprKind, ParseError> {
    if value.len() < 3 {
        return Err(ParseError::SyntaxError(
            format!("define-syntax expects 2 arguments - the name of the macro and the syntax-rules, found {}", value.len()), syn.span, None
        ));
    }

    let mut value_iter = value.into_iter();
    value_iter.next();

    let name = value_iter.next().unwrap();

    let syntax = value_iter.next();

    let syntax_rules = if let Some(ExprKind::SyntaxRules(s)) = syntax {
        s
    } else {
        return Err(ParseError::SyntaxError(
            "define-syntax expected a syntax-rules object".to_string(),
            syn.span,
            None,
        ));
    };

    Ok(ExprKind::Macro(Box::new(Macro::new(
        name,
        syntax_rules,
        syn,
    ))))
}

// `(syntax-rules (literal ...) [pattern template] ...)`
fn parse_syntax_rules(syn: SyntaxObject, value: ThinVec<ExprKind>) -> Result<ExprKind, ParseError> {
    if value.len() < 3 {
        return Err(ParseError::SyntaxError(
            format!("syntax-rules expects a list of introduced syntax, and at least one pattern-body pair, found {} arguments", value.len()), syn.span, None
        ));
    }

    let mut value_iter = value.into_iter();
    value_iter.next();

    let syntax_vec = if let Some(ExprKind::List(l)) = value_iter.next() {
        l.into_args()
    } else {
        return Err(ParseError::SyntaxError(
            "syntax-rules expects a list of new syntax forms used in the macro".to_string(),
            syn.span,
            None,
        ));
    };

    let mut pairs = ThinVec::new();
    let rest: Vec<_> = value_iter.collect();

    for pair in rest {
        if let ExprKind::List(l) = pair {
            if l.args.len() != 2 {
                return Err(ParseError::SyntaxError(
                    "syntax-rules requires only one pattern to one body".to_string(),
                    syn.span,
                    None,
                ));
            }

            let mut pair_iter = l.into_args().into_iter();
            let pair_object =
                PatternPair::new(pair_iter.next().unwrap(), pair_iter.next().unwrap())?;
            pairs.push(pair_object);
        } else {
            return Err(ParseError::SyntaxError(
                "syntax-rules requires pattern to expressions to be in a list".to_string(),
                syn.span,
                None,
            ));
        }
    }

    Ok(ExprKind::SyntaxRules(Box::new(SyntaxRules::new(
        syntax_vec, pairs, syn,
    ))))
}

impl TryFrom<ThinVec<ExprKind>> for ExprKind {
    type Error = ParseError;
    fn try_from(value: ThinVec<ExprKind>) -> core::result::Result<Self, Self::Error> {
        let form = match value.first() {
            Some(ExprKind::Atom(a)) => match a.syn.ty {
                Datum::Identifier(name) => CoreForm::named_with(name, &value),
                ref other => CoreForm::of(other),
            }
            .map(|form| (form, a.clone())),
            _ => None,
        };
        match form {
            Some((form, head)) => lower_core_form(form, head, value),
            None => Ok(ExprKind::List(List::new(value))),
        }
    }
}

fn is_identifier(expr: &ExprKind) -> bool {
    matches!(expr, ExprKind::Atom(atom) if matches!(atom.syn.ty, Datum::Identifier(_)))
}

fn is_keyword(expr: &ExprKind) -> bool {
    matches!(expr, ExprKind::Atom(atom) if matches!(atom.syn.ty, Datum::Keyword(_)))
}

fn not_an_identifier(what: &str, found: &ExprKind, span: Span) -> ParseError {
    ParseError::SyntaxError(
        format!("{} has to be an identifier, found: {}", what, found),
        span,
        None,
    )
}

// Where an expression is written, or else `fallback`
fn written_or(expr: &ExprKind, fallback: Span) -> Span {
    match expr.span() {
        span if span == Span::default() => fallback,
        span => span,
    }
}

// A let binding a name it already binds, the same name with the same scopes
fn not_bound_twice(bound: &[ExprKind], binder: &ExprKind, span: Span) -> Result<(), ParseError> {
    let Some(syn) = binder.atom_syntax_object() else {
        return Ok(());
    };
    let twice = bound.iter().any(|x| {
        x.atom_syntax_object()
            .is_some_and(|x| x.ty == syn.ty && x.scopes == syn.scopes)
    });
    if twice {
        return Err(ParseError::SyntaxError(
            format!("let: duplicate identifier: {}", binder),
            span,
            None,
        ));
    }
    Ok(())
}

fn must_be_identifier(what: &str, name: &ExprKind, span: Span) -> Result<(), ParseError> {
    if is_identifier(name) {
        Ok(())
    } else {
        Err(not_an_identifier(what, name, span))
    }
}

fn parameters_are_valid(args: &[ExprKind], span: Span) -> Result<(), ParseError> {
    for (index, arg) in args.iter().enumerate() {
        let valid = match arg {
            ExprKind::List(l) => l.args.first().is_some_and(is_identifier),
            _ if is_keyword(arg) => args.get(index + 1).is_some_and(|next| !is_keyword(next)),
            _ => is_identifier(arg),
        };

        if !valid {
            return Err(not_an_identifier("a function's parameter", arg, span));
        }
    }

    Ok(())
}

pub fn parse_lambda(a: Atom, value: ThinVec<ExprKind>) -> Result<ExprKind, ParseError> {
    let syn = a.syn;
    if value.len() < 3 {
        return Err(ParseError::SyntaxError(
            format!(
                "lambda expected at least 2 arguments - the bindings list and one or more expressions, found {} instead",
                value.len()
            ),
            syn.span, None
        ));
    }
    let mut value_iter = value.into_iter();
    value_iter.next();
    let arguments = value_iter.next();
    match arguments {
        Some(ExprKind::List(l)) => {
            let rest = l.improper;
            let args = l.into_args();

            parameters_are_valid(&args, syn.span)?;

            let body_exprs: Vec<_> = value_iter.collect();

            let body = if body_exprs.len() == 1 {
                body_exprs.into_iter().next().unwrap()
            } else {
                ExprKind::Begin(Box::new(Begin::new(
                    body_exprs,
                    SyntaxObject::default(Datum::Begin),
                )))
            };

            Ok(ExprKind::LambdaFunction(Box::new(
                LambdaFunction::new_maybe_rest(args, body, syn, rest),
            )))
        }
        Some(ExprKind::Atom(a)) => {
            parameters_are_valid(core::slice::from_ref(&ExprKind::Atom(a.clone())), syn.span)?;

            let body_exprs: Vec<_> = value_iter.collect();

            let body = if body_exprs.len() == 1 {
                body_exprs.into_iter().next().unwrap()
            } else {
                ExprKind::Begin(Box::new(Begin::new(
                    body_exprs,
                    SyntaxObject::default(Datum::Begin),
                )))
            };

            // (lambda x ...) => x is a rest arg, becomes a list at run time
            Ok(ExprKind::LambdaFunction(Box::new(
                LambdaFunction::new_with_rest_arg(thin_vec![ExprKind::Atom(a)], body, syn),
            )))
        }
        _ => {
            // TODO -> handle case like
            // (lambda x 10) <- where x is immediately bound to be a rest arg
            // This should be fairly trivial in this case since we can just put the
            // first thing into a vec for the lambda node
            Err(ParseError::SyntaxError(
                format!("lambda function expected a list of identifiers, found: {arguments:?}"),
                syn.span,
                None,
            ))
        }
    }
}

pub(crate) fn parse_set(a: &Atom, value: ThinVec<ExprKind>) -> Result<ExprKind, ParseError> {
    let syn = a.syn.clone();
    if value.len() != 3 {
        return Err(ParseError::ArityMismatch(
            "set! expects an identifier and an expression".to_string(),
            syn.span,
            None,
        ));
    }
    let mut value_iter = value.into_iter();
    value_iter.next();
    let identifier = value_iter.next().unwrap();
    let expression = value_iter.next().unwrap();
    Ok(ExprKind::Set(Box::new(Set::new(
        identifier, expression, syn,
    ))))
}

pub(crate) fn parse_require(a: &Atom, value: ThinVec<ExprKind>) -> Result<ExprKind, ParseError> {
    let syn = a.syn.clone();
    if value.len() < 2 {
        return Err(ParseError::ArityMismatch(
            "require expects at least one identifier or string".to_string(),
            syn.span,
            None,
        ));
    }
    let mut value_iter = value.into_iter();
    value_iter.next();
    let expressions = value_iter
        .map(|x| {
            match &x {
                ExprKind::Atom(_) | ExprKind::List(_) => Ok(x),
                _ => Err(ParseError::SyntaxError(
                    "require expects atoms".to_string(),
                    syn.span,
                    None,
                )),
            }

            // if let ExprKind::Atom(a) = x {
            //     Ok(a)
            // } else {

            // }
        })
        .collect::<Result<Vec<_>, ParseError>>()?;
    Ok(ExprKind::Require(Box::new(Require::new(expressions, syn))))
}

pub(crate) fn parse_begin(a: Atom, value: ThinVec<ExprKind>) -> Result<ExprKind, ParseError> {
    let syn = a.syn;
    let mut value_iter = value.into_iter();
    value_iter.next();
    Ok(ExprKind::Begin(Box::new(Begin::new(
        value_iter.collect(),
        syn,
    ))))
}

#[cfg(test)]
mod display_tests {

    use super::*;
    use crate::parser::{Parser, Result, SourceId};

    fn parse(expr: &str) -> ExprKind {
        let a: Result<Vec<ExprKind>> = Parser::new(expr, SourceId::none()).collect();

        a.unwrap()[0].clone()
    }

    #[test]
    fn display_lambda_quote() {
        let expression = "(lambda (x) (quote x))";
        let parsed_expr = parse(expression);
        let expected = "(lambda (x) (quote x))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_list() {
        let expression = "(list 1 2 3 4)";
        let parsed_expr = parse(expression);
        let expected = "(list 1 2 3 4)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_lambda() {
        let expression = "(lambda (x) (+ x 10))";
        let parsed_expr = parse(expression);
        let expected = "(lambda (x) (+ x 10))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_set() {
        let expression = "(set! x 10)";
        let parsed_expr = parse(expression);
        let expected = "(set! x 10)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_panic() {
        let expression = "(panic! 12345)";
        let parsed_expr = parse(expression);
        let expected = "(panic! 12345)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_begin() {
        let expression = "(begin 1 2 3 4 5)";
        let parsed_expr = parse(expression);
        let expected = "(begin 1 2 3 4 5)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_define_normal() {
        let expression = "(define a 10)";
        let parsed_expr = parse(expression);
        let expected = "(define a 10)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_define_function() {
        let expression = "(define (applesauce x y z) (+ x y z))";
        let parsed_expr = parse(expression);
        let expected = "(define applesauce (lambda (x y z) (+ x y z)))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_let() {
        let expression = "(let ((x 10)) (+ x 10))";
        let parsed_expr = parse(expression);
        let expected = "((lambda (x) (+ x 10)) 10)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_apply() {
        let expression = "(apply + (list 1 2 3 4))";
        let parsed_expr = parse(expression);
        let expected = "(apply + (list 1 2 3 4))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_transduce() {
        let expression = "(transduce 1 2 3 4)";
        let parsed_expr = parse(expression);
        let expected = "(transduce 1 2 3 4)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_execute_two_args() {
        let expression = "(execute 1 2)";
        let parsed_expr = parse(expression);
        let expected = "(execute 1 2)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_execute_three_args() {
        let expression = "(execute 1 2 3)";
        let parsed_expr = parse(expression);
        let expected = "(execute 1 2 3)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_if() {
        let expression = "(if 1 2 3)";
        let parsed_expr = parse(expression);
        let expected = "(if 1 2 3)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_quote() {
        let expression = "'(1 2 3 4)";
        let parsed_expr = parse(expression);
        let expected = "(quote (1 2 3 4))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_read() {
        let expression = "(read '(1 2 3 4))";
        let parsed_expr = parse(expression);
        let expected = "(read (quote (1 2 3 4)))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_return() {
        let expression = "(return! 10)";
        let parsed_expr = parse(expression);
        let expected = "(return! 10)";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_struct() {
        let expression = "(struct Apple (a b c))";
        let parsed_expr = parse(expression);
        let expected = "(struct Apple (a b c))";
        assert_eq!(parsed_expr.to_string(), expected);
    }

    #[test]
    fn display_eval() {
        let expression = "(eval 'a)";
        let parsed_expr = parse(expression);
        let expected = "(eval (quote a))";
        assert_eq!(parsed_expr.to_string(), expected);
    }
}

// Without `stacker`, dropping a tree this deep overflows the native stack
#[cfg(all(test, feature = "stacker"))]
mod deep_drop_tests {
    use super::*;

    #[test]
    fn deeply_nested_lists_drop() {
        let mut nested = ExprKind::atom("x");
        for _ in 0..100_000 {
            nested = ExprKind::List(List::new(core::iter::once(nested).collect()));
        }
        drop(nested);
    }
}

#[cfg(test)]
mod pretty_print_tests {
    use super::*;
    use crate::parser::{Parser, Result, SourceId};

    fn parse(expr: &str) -> ExprKind {
        let a: Result<Vec<ExprKind>> = Parser::new(expr, SourceId::none()).collect();

        a.unwrap()[0].clone()
    }

    #[test]
    fn pretty_set() {
        let expression = r#"
            (define test-function
                (lambda (a b c)
                    (begin
                        (set! bananas 10)
                        (if applesauce 100 #f)
                        (if applesauce 100 (if applesauce 100 #f)))))"#;
        let parsed_expr = parse(expression);
        let _output = parsed_expr.to_pretty(45);

        assert!(true)
    }
}
