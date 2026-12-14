use crate::rvals::{PrimitiveAsRef, RestArgsIter, Result, SteelString, SteelVal};
use crate::steel_vm::{builtin::BuiltInModule, vm::VmCore};
use crate::stop;

pub fn symbol_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/symbols");
    module
        .register_native_fn_definition(CONCAT_SYMBOLS_INTERNED_DEFINITION)
        .register_native_fn_definition(SYMBOL_TO_STRING_DEFINITION)
        .register_native_fn_definition(SYMBOL_EQUALS_DEFINITION)
        .register_native_fn_definition(KEYWORDP_DEFINITION)
        .register_native_fn_definition(KEYWORD_TO_STRING_DEFINITION)
        .register_native_fn_definition(STRING_TO_KEYWORD_DEFINITION)
        .register_native_fn_definition(KEYWORD_LESS_DEFINITION);
    module
}

/// Returns true if the value is a keyword, like `'#:k`. A keyword isn't a symbol.
///
/// (keyword? value) -> boolean?
///
/// # Examples
/// ```scheme
/// > (keyword? '#:k)
/// #true
/// > (keyword? (string->symbol "#:k"))
/// #false
/// ```
#[steel_derive::function(name = "keyword?", constant = true, args(Any), raises = Never)]
pub fn keywordp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::KeywordV(_))
}

/// The name of a keyword, without its `#:`.
///
/// (keyword->string keyword) -> string?
///
/// # Examples
/// ```scheme
/// > (keyword->string '#:apple)
/// "apple"
/// ```
#[steel_derive::function(name = "keyword->string", constant = true)]
pub fn keyword_to_string(value: &SteelVal) -> Result<SteelVal> {
    match value {
        SteelVal::KeywordV(name) => Ok(SteelVal::StringV(name.clone())),
        other => stop!(TypeMismatch => "keyword->string: contract violation, expected: keyword?, given: {}", other),
    }
}

/// The keyword with a name, which is written with `#:` before it.
///
/// (string->keyword string) -> keyword?
///
/// # Examples
/// ```scheme
/// > (string->keyword "apple")
/// '#:apple
/// ```
#[steel_derive::function(name = "string->keyword", constant = true)]
pub fn string_to_keyword(value: &SteelVal) -> Result<SteelVal> {
    match value {
        SteelVal::StringV(name) => Ok(SteelVal::KeywordV(name.clone())),
        other => stop!(TypeMismatch => "string->keyword: contract violation, expected: string?, given: {}", other),
    }
}

/// Whether keywords are in order by their names.
///
/// (keyword<? keyword1 keyword2 ...) -> boolean?
///
/// # Examples
/// ```scheme
/// > (keyword<? '#:a '#:b)
/// #true
/// ```
#[steel_derive::function(name = "keyword<?", constant = true)]
pub fn keyword_less(mut iter: RestArgsIter<'_, &SteelVal>) -> Result<SteelVal> {
    let mut previous: Option<SteelString> = None;
    let mut ordered = true;
    for value in iter.by_ref() {
        let name = match value? {
            SteelVal::KeywordV(name) => name.clone(),
            other => stop!(TypeMismatch => "keyword<?: contract violation, expected: keyword?, given: {}", other),
        };
        if let Some(previous) = &previous {
            ordered &= previous.as_str() < name.as_str();
        }
        previous = Some(name);
    }
    if previous.is_none() {
        stop!(ArityMismatch => "keyword<?: expected at least one argument");
    }
    Ok(SteelVal::BoolV(ordered))
}

pub struct SteelSymbol<'a>(&'a SteelString);

impl<'a> PrimitiveAsRef<'a> for SteelSymbol<'a> {
    fn primitive_as_ref(val: &'a SteelVal) -> Result<Self> {
        if let SteelVal::SymbolV(sym) = val {
            Ok(SteelSymbol(sym))
        } else {
            stop!(ConversionError => format!("Cannot convert steel value: {} to steel symbol", val))
        }
    }

    fn maybe_primitive_as_ref(val: &'a SteelVal) -> Option<Self> {
        if let SteelVal::SymbolV(sym) = val {
            Some(SteelSymbol(sym))
        } else {
            None
        }
    }
}

/// Compares one or more symbols for pointer‐identity equality.
///
/// (symbol=? sym1 sym2 …) -> bool?
///
/// * `sym1` : symbol? — the first symbol to compare
/// * `sym2` : symbol? — the next symbol to compare, and so on
///
/// Returns `#t` if all provided symbols share the same memory pointer,
/// `#f` otherwise. At least one argument is required.
///
/// # Examples
/// ```scheme
/// > (define a 'foo)
/// > (define b 'foo)
/// > (symbol=? a b)
/// => #t
/// > (symbol=? 'a 'b)
/// => #f
/// > (symbol=? 'x 'x 'x)
/// => #t
/// ```
#[steel_derive::function(name = "symbol=?", constant = false, returns = Bool)]
pub fn symbol_equals(mut iter: RestArgsIter<SteelSymbol<'_>>) -> Result<SteelVal> {
    let Some(mut prev) = iter.next().transpose()? else {
        stop!(ArityMismatch => "expected at least one argument");
    };

    for item in iter {
        let item = item?;
        if crate::gc::Shared::ptr_eq(&**item.0, &**prev.0) {
            prev = item;
        } else {
            return Ok(SteelVal::BoolV(false));
        }
    }

    Ok(SteelVal::BoolV(true))
}

/// Concatenates zero or more symbols into a new symbol.
///
/// (concat-symbols sym1 sym2 …) -> symbol?
///
/// * `sym1` : symbol? — the first symbol to append
/// * `sym2` : symbol? — the next symbol to append, and so on
///
/// # Examples
/// ```scheme
/// > (concat-symbols 'he 'llo)
/// => 'hello
/// > (concat-symbols)
/// => '
/// ```
#[steel_derive::context(
    name = "concat-symbols",
    arity = AtLeast(0),
    returns = Symbol,
    args(rest = Symbol),
    raises = BadArgs
)]
fn concat_symbols_interned(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(concat_symbols(args).and_then(|symbol| ctx.intern_symbols(symbol)))
}

fn concat_symbols(args: &[SteelVal]) -> Result<SteelVal> {
    let mut new_symbol = String::new();

    for arg in args {
        if let SteelVal::SymbolV(quoted_value) = arg {
            new_symbol.push_str(quoted_value.as_ref());
        } else {
            let error_message = format!("concat-symbol expected only symbols, found {args:?}");
            stop!(TypeMismatch => error_message);
        }
    }

    Ok(SteelVal::SymbolV(new_symbol.into()))
}

/// Converts a symbol or quoted list into its string representation.
///
/// (symbol->string sym) -> string?
///
/// * `sym` : symbol? | list? — a symbol or quoted list to convert
///
/// # Examples
/// ```scheme
/// > (symbol->string 'foo)
/// "foo"
///
/// > (symbol->string '(a b c))
/// "(a b c)"
///
/// > (symbol->string 123)
/// Error: symbol->string expected a symbol, found 123
/// ```
#[steel_derive::native(
    name = "symbol->string",
    arity = Exact(1),
    returns = String,
    args(Symbol | List),
    raises = BadArgs
)]
fn symbol_to_string(args: &[SteelVal]) -> Result<SteelVal> {
    match &args[0] {
        // A keyword argument is named by its keyword
        SteelVal::SymbolV(quoted_value) => {
            match crate::rvals::keyword_argument_symbol(quoted_value) {
                Some(keyword) => Ok(SteelVal::StringV(keyword.into())),
                None => Ok(SteelVal::StringV(quoted_value.clone())),
            }
        }
        SteelVal::ListV(_) => Ok(SteelVal::StringV(
            format!("{:?}", &args[0]).trim_start_matches('\'').into(),
        )),
        _ => {
            let error_message = format!("symbol->string expected a symbol, found {}", &args[0]);
            stop!(TypeMismatch => error_message)
        }
    }
}

#[cfg(test)]
mod symbol_tests {
    use super::*;
    use crate::rvals::SteelVal::*;

    #[test]
    fn concat_symbols_normal() {
        let args = vec![
            SymbolV("foo".into()),
            SymbolV("bar".into()),
            SymbolV("baz".into()),
        ];
        let result = concat_symbols(&args);
        let expected = SymbolV("foobarbaz".into());
        assert_eq!(result.unwrap(), expected);
    }

    #[test]
    fn symbol_to_string_normal() {
        let args = vec![SymbolV("foo".into())];
        let result = symbol_to_string(&args);
        let expected = StringV("foo".into());
        assert_eq!(result.unwrap(), expected);
    }
}
