use crate::interner::InternedString;
use crate::lexer;
use crate::parser::SourceId;
use crate::span::Span;
use alloc::borrow::Cow;
use alloc::boxed::Box;
use core::fmt::{self, Display};
use core::ops;
use core::str::FromStr;
use num_bigint::BigInt;
use num_rational::Rational32;
use num_traits::Signed;
use ordered_float::OrderedFloat;
use serde::{Deserialize, Serialize};
use TokenType::*;

#[derive(Copy, Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum Paren {
    Round,
    Square,
    Curly,
}

#[derive(Copy, Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum ParenMod {
    Vector,
    Bytes,
}

impl ParenMod {
    pub(crate) fn as_str(&self) -> &'static str {
        match self {
            ParenMod::Vector => "#",
            ParenMod::Bytes => "#u8",
        }
    }
}

impl Display for ParenMod {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.as_str().fmt(f)
    }
}

impl Paren {
    pub fn open(&self) -> char {
        match self {
            Paren::Round => '(',
            Paren::Square => '[',
            Paren::Curly => '{',
        }
    }

    pub fn close(&self) -> char {
        match self {
            Paren::Round => ')',
            Paren::Square => ']',
            Paren::Curly => '}',
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum TokenType<S> {
    OpenParen(Paren, Option<ParenMod>),
    CloseParen(Paren),
    QuoteTick,
    QuasiQuote,
    Unquote,
    UnquoteSplice,
    QuoteSyntax,
    QuasiQuoteSyntax,
    UnquoteSyntax,
    UnquoteSpliceSyntax,
    CharacterLiteral(char),
    DatumComment,
    Comment,
    BooleanLiteral(bool),
    Identifier(S),
    Keyword(S),
    Number(InternedNumber),
    StringLiteral(InternedString),
    Dot,
}

impl<T> TokenType<T> {
    pub fn identifier_mut(&mut self) -> Option<&mut T> {
        if let Self::Identifier(i) = self {
            Some(i)
        } else {
            None
        }
    }

    pub fn identifier(&self) -> Option<&T> {
        if let Self::Identifier(i) = self {
            Some(i)
        } else {
            None
        }
    }
}

#[cfg(feature = "std")]
mod number_interner {
    use super::NumberLiteral;
    use core::sync::atomic::{AtomicU32, Ordering};
    use dashmap::DashMap;
    use std::sync::LazyLock;

    #[derive(Default)]
    struct NumberLiteralInterner {
        keys: DashMap<NumberLiteral, u32>,
        values: DashMap<u32, NumberLiteral>,
        key: AtomicU32,
    }

    crate::process_state! {
        #[state(ByValue)]
        static NUMBER_INTERNER: LazyLock<NumberLiteralInterner> =
            LazyLock::new(NumberLiteralInterner::default);
    }

    pub fn add(n: NumberLiteral) -> u32 {
        if let Some(value) = NUMBER_INTERNER.keys.get(&n) {
            return *value;
        }

        let value = NUMBER_INTERNER.key.fetch_add(1, Ordering::Acquire);
        crate::shared_table(|| {
            NUMBER_INTERNER.keys.insert(n.clone(), value);
            NUMBER_INTERNER.values.insert(value, n);
        });
        value
    }

    pub fn resolve(key: u32) -> NumberLiteral {
        NUMBER_INTERNER.values.get(&key).unwrap().clone()
    }
}

#[cfg(not(feature = "std"))]
mod number_interner {
    use super::NumberLiteral;
    use alloc::vec::Vec;
    use hashbrown::HashMap;
    use rustc_hash::FxBuildHasher;
    use spin::Mutex;

    struct NumberLiteralInterner {
        keys: HashMap<NumberLiteral, u32, FxBuildHasher>,
        values: Vec<NumberLiteral>,
    }

    crate::process_state! {
        #[state(ByValue)]
        static NUMBER_INTERNER: Mutex<NumberLiteralInterner> = Mutex::new(NumberLiteralInterner {
            keys: HashMap::with_hasher(FxBuildHasher),
            values: Vec::new(),
        });
    }

    pub fn add(n: NumberLiteral) -> u32 {
        let mut interner = NUMBER_INTERNER.lock();
        if let Some(value) = interner.keys.get(&n) {
            return *value;
        }

        let value = interner.values.len() as u32;
        crate::shared_table(|| {
            interner.keys.insert(n.clone(), value);
            interner.values.push(n);
        });
        value
    }

    pub fn resolve(key: u32) -> NumberLiteral {
        NUMBER_INTERNER.lock().values[key as usize].clone()
    }
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub struct InternedNumber(u32);

impl core::fmt::Display for InternedNumber {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.resolve())
    }
}

impl InternedNumber {
    pub fn resolve(&self) -> NumberLiteral {
        number_interner::resolve(self.0)
    }
}

impl From<NumberLiteral> for InternedNumber {
    fn from(value: NumberLiteral) -> Self {
        InternedNumber(number_interner::add(value))
    }
}

impl Serialize for InternedNumber {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        self.resolve().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for InternedNumber {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let key = <NumberLiteral>::deserialize(deserializer)?;

        Ok(InternedNumber::from(key))
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, PartialOrd, Hash, Eq)]
pub enum NumberLiteral {
    Real(RealLiteral),
    Complex(RealLiteral, RealLiteral),
    Polar(RealLiteral, RealLiteral),
}

impl Display for NumberLiteral {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            NumberLiteral::Real(r) => r.fmt(f),
            NumberLiteral::Complex(re, im) => {
                if im.is_negative() || !im.is_finite() {
                    write!(f, "{re}{im}i")
                } else {
                    write!(f, "{re}+{im}i")
                }
            }
            NumberLiteral::Polar(r, theta) => {
                write!(f, "{r}@{theta}")
            }
        }
    }
}

impl<S> From<NumberLiteral> for TokenType<S> {
    fn from(n: NumberLiteral) -> Self {
        TokenType::Number(n.into())
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, PartialOrd, Hash, Eq)]
pub enum RealLiteral {
    Int(IntLiteral),
    Rational(IntLiteral, IntLiteral),
    Float(OrderedFloat<f64>),
}

impl RealLiteral {
    fn is_negative(&self) -> bool {
        match self {
            RealLiteral::Int(i) => i.is_negative(),
            RealLiteral::Rational(n, _) => n.is_negative(),
            RealLiteral::Float(f) => f.is_sign_negative(),
        }
    }

    fn is_finite(&self) -> bool {
        match self {
            RealLiteral::Int(_) => true,
            RealLiteral::Rational(_, _) => true,
            RealLiteral::Float(f) => f.is_finite(),
        }
    }
}

impl From<RealLiteral> for NumberLiteral {
    fn from(value: RealLiteral) -> Self {
        NumberLiteral::Real(value)
    }
}

impl<S> From<RealLiteral> for TokenType<S> {
    fn from(value: RealLiteral) -> Self {
        NumberLiteral::Real(value).into()
    }
}

impl From<f64> for RealLiteral {
    fn from(value: f64) -> RealLiteral {
        RealLiteral::Float(value.into())
    }
}

impl From<isize> for RealLiteral {
    fn from(value: isize) -> RealLiteral {
        RealLiteral::Int(IntLiteral::Small(value))
    }
}

impl From<Rational32> for RealLiteral {
    fn from(value: Rational32) -> RealLiteral {
        RealLiteral::Rational(
            (*value.numer() as isize).into(),
            (*value.denom() as isize).into(),
        )
    }
}

impl Display for RealLiteral {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RealLiteral::Int(i) => i.fmt(f),
            RealLiteral::Rational(n, d) => write!(f, "{n}/{d}"),
            RealLiteral::Float(x) => {
                if x.is_nan() {
                    write!(f, "{}", lexer::NAN)
                } else if x.is_infinite() && x.is_sign_negative() {
                    write!(f, "{}", lexer::NEG_INFINITY)
                } else if x.is_infinite() {
                    write!(f, "{}", lexer::INFINITY)
                } else {
                    write!(f, "{x:?}")
                }
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum IntLiteral {
    Small(isize),
    Big(Box<BigInt>),
}

impl IntLiteral {
    pub fn from_str_radix(src: &str, radix: u32) -> Option<IntLiteral> {
        match isize::from_str_radix(src, radix) {
            Ok(n) => Some(IntLiteral::Small(n)),
            Err(_) => crate::bignum::parse_int(src, radix).map(|n| IntLiteral::Big(Box::new(n))),
        }
    }

    fn is_negative(&self) -> bool {
        match self {
            IntLiteral::Small(i) => i.is_negative(),
            IntLiteral::Big(i) => i.is_negative(),
        }
    }

    pub fn is_zero(&self) -> bool {
        match self {
            IntLiteral::Small(i) => *i == 0,
            IntLiteral::Big(i) => **i == BigInt::ZERO,
        }
    }
}

impl FromStr for IntLiteral {
    type Err = <num_bigint::BigInt as FromStr>::Err;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        s.parse::<isize>().map(IntLiteral::Small).or_else(|_| {
            s.parse::<num_bigint::BigInt>()
                .map(|b| IntLiteral::Big(Box::new(b)))
        })
    }
}

impl Display for IntLiteral {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Small(s) => write!(f, "{s}"),
            Self::Big(b) => f.write_str(&crate::bignum::int_to_string(b, 10)),
        }
    }
}

impl<S> From<IntLiteral> for TokenType<S> {
    fn from(value: IntLiteral) -> Self {
        RealLiteral::Int(value).into()
    }
}

impl From<IntLiteral> for RealLiteral {
    fn from(value: IntLiteral) -> Self {
        RealLiteral::Int(value)
    }
}

impl From<IntLiteral> for BigInt {
    fn from(v: IntLiteral) -> BigInt {
        match v {
            IntLiteral::Small(x) => x.into(),
            IntLiteral::Big(x) => *x,
        }
    }
}

impl From<isize> for IntLiteral {
    fn from(value: isize) -> Self {
        IntLiteral::Small(value)
    }
}

impl From<BigInt> for IntLiteral {
    fn from(value: BigInt) -> Self {
        IntLiteral::Big(Box::new(value))
    }
}

impl<'a> TokenType<Cow<'a, str>> {
    pub fn open_span(mut span: Span, paren_mod: Option<ParenMod>) -> Span {
        let offset = match paren_mod {
            Some(ParenMod::Vector) => 1,
            Some(ParenMod::Bytes) => 3,
            None => 0,
        };

        span.start += offset;

        span
    }

    pub fn to_owned<T: From<Cow<'a, str>>>(self) -> TokenType<T> {
        match self {
            TokenType::Identifier(i) => TokenType::Identifier(i.into()),
            TokenType::Keyword(i) => TokenType::Keyword(i.into()),
            OpenParen(p, m) => OpenParen(p, m),
            CloseParen(p) => CloseParen(p),
            CharacterLiteral(x) => CharacterLiteral(x),
            BooleanLiteral(x) => BooleanLiteral(x),
            Number(x) => Number(x),
            StringLiteral(x) => StringLiteral(x),
            QuoteTick => QuoteTick,
            Unquote => Unquote,
            QuasiQuote => QuasiQuote,
            UnquoteSplice => UnquoteSplice,
            Comment => Comment,
            DatumComment => DatumComment,
            QuasiQuoteSyntax => QuasiQuoteSyntax,
            UnquoteSyntax => UnquoteSyntax,
            QuoteSyntax => QuoteSyntax,
            UnquoteSpliceSyntax => UnquoteSpliceSyntax,
            Dot => Dot,
        }
    }

    pub fn map<T>(self, mut func: impl FnMut(Cow<'a, str>) -> T) -> TokenType<T> {
        match self {
            TokenType::Identifier(i) => TokenType::Identifier(func(i)),
            TokenType::Keyword(i) => TokenType::Keyword(func(i)),
            OpenParen(p, m) => OpenParen(p, m),
            CloseParen(p) => CloseParen(p),
            CharacterLiteral(x) => CharacterLiteral(x),
            BooleanLiteral(x) => BooleanLiteral(x),
            Number(x) => Number(x),
            StringLiteral(x) => StringLiteral(x),
            QuoteTick => QuoteTick,
            Unquote => Unquote,
            QuasiQuote => QuasiQuote,
            UnquoteSplice => UnquoteSplice,
            Comment => Comment,
            DatumComment => DatumComment,
            QuasiQuoteSyntax => QuasiQuoteSyntax,
            UnquoteSyntax => UnquoteSyntax,
            QuoteSyntax => QuoteSyntax,
            UnquoteSpliceSyntax => UnquoteSpliceSyntax,
            Dot => Dot,
        }
    }
}

fn character_special_display(c: char, f: &mut fmt::Formatter) -> fmt::Result {
    match c {
        ' ' => write!(f, "#\\space"),
        '\0' => write!(f, "#\\null"),
        '\t' => write!(f, "#\\tab"),
        '\n' => write!(f, "#\\newline"),
        '\r' => write!(f, "#\\return"),
        _ => {
            let escape = c.escape_debug();
            if escape.len() <= 2 {
                // char does not need escaping
                write!(f, "#\\{}", c)
            } else {
                // escape char as #\uNNNN
                write!(f, "#\\u{:04x}", c as u32)
            }
        }
    }
}

impl<T: Display> fmt::Display for TokenType<T> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            OpenParen(p, m) => {
                if let Some(m) = m {
                    m.fmt(f)?;
                }

                write!(f, "{}", p.open())
            }
            CloseParen(p) => write!(f, "{}", p.close()),
            CharacterLiteral(x) => character_special_display(*x, f),
            BooleanLiteral(x) => write!(f, "#{x}"),
            Identifier(x) => write!(f, "{x}"),
            Number(x) => write!(f, "{x}"),
            StringLiteral(x) => write!(f, "\"{x}\""),
            Keyword(x) => write!(f, "{x}"),
            QuoteTick => write!(f, "'"),
            Unquote => write!(f, ","),
            QuasiQuote => write!(f, "`"),
            UnquoteSplice => write!(f, ",@"),
            QuoteSyntax => write!(f, "#'"),
            QuasiQuoteSyntax => write!(f, "#`"),
            UnquoteSyntax => write!(f, "#,"),
            UnquoteSpliceSyntax => write!(f, "#,@"),
            DatumComment => write!(f, "#;"),
            Comment => write!(f, ""),
            Dot => write!(f, "."),
        }
    }
}

/// What an atom of syntax is. The lexer's `TokenType` also has the reader's punctuation, which
/// is never an atom.
///
/// The core form variants (`If` to `Require`) mark a head known to be that core form: one the
/// compiler wrote, or one the expander resolved (an identifier spelled as a core form that nothing
/// binds there). The reader only makes identifiers.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum Datum<S> {
    If,
    Define,
    Let,
    TestLet,
    Return,
    Begin,
    Lambda,
    Quote,
    SyntaxRules,
    DefineSyntax,
    Ellipses,
    Set,
    Require,
    CharacterLiteral(char),
    BooleanLiteral(bool),
    Identifier(S),
    Keyword(S),
    Number(InternedNumber),
    StringLiteral(InternedString),
}

impl<T> Datum<T> {
    pub fn identifier_mut(&mut self) -> Option<&mut T> {
        if let Self::Identifier(i) = self {
            Some(i)
        } else {
            None
        }
    }

    pub fn identifier(&self) -> Option<&T> {
        if let Self::Identifier(i) = self {
            Some(i)
        } else {
            None
        }
    }
}

impl<S> From<NumberLiteral> for Datum<S> {
    fn from(n: NumberLiteral) -> Self {
        Datum::Number(n.into())
    }
}

impl<S> From<RealLiteral> for Datum<S> {
    fn from(value: RealLiteral) -> Self {
        NumberLiteral::Real(value).into()
    }
}

impl<S> From<IntLiteral> for Datum<S> {
    fn from(value: IntLiteral) -> Self {
        RealLiteral::Int(value).into()
    }
}

impl<S> TokenType<S> {
    /// The atom this token reads as, or `None` for punctuation
    pub fn into_datum(self) -> Option<Datum<S>> {
        Some(match self {
            CharacterLiteral(c) => Datum::CharacterLiteral(c),
            BooleanLiteral(b) => Datum::BooleanLiteral(b),
            Identifier(s) => Datum::Identifier(s),
            Keyword(s) => Datum::Keyword(s),
            Number(n) => Datum::Number(n),
            StringLiteral(s) => Datum::StringLiteral(s),
            OpenParen(..) | CloseParen(_) | QuoteTick | QuasiQuote | Unquote | UnquoteSplice
            | QuoteSyntax | QuasiQuoteSyntax | UnquoteSyntax | UnquoteSpliceSyntax
            | DatumComment | Comment | Dot => return None,
        })
    }
}

impl<S: From<&'static str>> From<Datum<S>> for TokenType<S> {
    fn from(datum: Datum<S>) -> Self {
        match datum {
            Datum::Ellipses => Identifier(S::from("...")),
            Datum::CharacterLiteral(c) => CharacterLiteral(c),
            Datum::BooleanLiteral(b) => BooleanLiteral(b),
            Datum::Identifier(s) => Identifier(s),
            Datum::Keyword(s) => Keyword(s),
            Datum::Number(n) => Number(n),
            Datum::StringLiteral(s) => StringLiteral(s),
            // A core form is read as its name
            keyword => Identifier(S::from(keyword.core_name().unwrap())),
        }
    }
}

impl<S> Datum<S> {
    /// The name a core form's keyword is written as
    pub fn core_name(&self) -> Option<&'static str> {
        Some(match self {
            Datum::If => "if",
            Datum::Define => "define",
            Datum::Let => "let",
            Datum::TestLet => "%plain-let",
            Datum::Return => "return!",
            Datum::Begin => "begin",
            Datum::Lambda => "lambda",
            Datum::Quote => "quote",
            Datum::DefineSyntax => "define-syntax",
            Datum::SyntaxRules => "syntax-rules",
            Datum::Set => "set!",
            Datum::Require => "require",
            _ => return None,
        })
    }
}

impl<T: Display> fmt::Display for Datum<T> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Datum::CharacterLiteral(x) => character_special_display(*x, f),
            Datum::BooleanLiteral(x) => write!(f, "#{x}"),
            Datum::Identifier(x) => write!(f, "{x}"),
            Datum::Number(x) => write!(f, "{x}"),
            Datum::StringLiteral(x) => write!(f, "\"{x}\""),
            Datum::Keyword(x) => write!(f, "{x}"),
            Datum::Ellipses => write!(f, "..."),
            keyword => write!(f, "{}", keyword.core_name().unwrap()),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct TokenLike<'a, TY> {
    pub ty: TY,
    pub source: &'a str,
    pub span: Span,
}

impl<'a, TY> TokenLike<'a, TY> {
    pub const fn new(
        ty: TY,
        source: &'a str,
        range: ops::Range<u32>,
        source_id: Option<SourceId>,
    ) -> Self {
        Self {
            ty,
            source,
            span: Span::new(range.start, range.end, source_id),
        }
    }
}

pub type Token<'a, T> = TokenLike<'a, TokenType<T>>;

impl<'a, T> Token<'a, T> {
    pub fn typ(&self) -> &TokenType<T> {
        &self.ty
    }

    pub const fn span(&self) -> Span {
        self.span
    }

    pub const fn range(&self) -> ops::Range<u32> {
        self.span.start()..self.span.end()
    }

    pub const fn source(&self) -> &'a str {
        self.source
    }
}

impl<T> From<Token<'_, T>> for Span {
    fn from(token: Token<'_, T>) -> Self {
        token.span()
    }
}

impl<T> From<&Token<'_, T>> for Span {
    fn from(token: &Token<'_, T>) -> Self {
        token.span()
    }
}

impl<T> From<Token<'_, T>> for ops::Range<u32> {
    fn from(token: Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> From<&Token<'_, T>> for ops::Range<u32> {
    fn from(token: &Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> From<Token<'_, T>> for (u32, u32) {
    fn from(token: Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> From<&Token<'_, T>> for (u32, u32) {
    fn from(token: &Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> From<Token<'_, T>> for [u32; 2] {
    fn from(token: Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> From<&Token<'_, T>> for [u32; 2] {
    fn from(token: &Token<'_, T>) -> Self {
        token.span().into()
    }
}

impl<T> Display for Token<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} @ {:?}", self.source, self.span)
    }
}
