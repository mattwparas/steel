use crate::builtin_stop;
use crate::rvals::SteelString;
use crate::steel_vm::vm::VmCore;
use crate::values::lists::List;
use crate::values::HashMap;
use crate::{
    gc::Gc,
    rerrs::SteelErr,
    rvals::{FromSteelVal, IntoSteelVal, Result, SteelVal},
};
use core::convert::{TryFrom, TryInto};
use serde_json::{Map, Number, Value};
use steel_derive::function;

/// Deserializes a JSON string into a Steel value.
///
/// (string->jsexpr json) -> any/c
///
/// * json : string?
///
/// # Examples
/// ```scheme
/// (string->jsexpr "{\"foo\": [3]}") ;; => '#hash((foo . (3)))
/// ```
#[steel_derive::context(name = "string->jsexpr", arity = Exact(1), args(String))]
pub fn string_to_jsexpr_interned(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let SteelVal::StringV(value) = &args[0] else {
        builtin_stop!(TypeMismatch => "string->jsexpr expected a string, found: {}", &args[0]);
    };
    Some(string_to_jsexpr(value).and_then(|value| ctx.intern_symbols(value)))
}

pub fn string_to_jsexpr(value: &SteelString) -> Result<SteelVal> {
    // let unescaped = unescape(&value);
    let unescaped = value;
    let res: core::result::Result<Value, _> = serde_json::from_str(unescaped.as_str());

    match res {
        Ok(res) => res.try_into(),
        Err(e) => stop!(Generic => format!("string->jsexpr failed: {e}")),
    }
}

/// Serializes a Steel value into a string.
///
/// (value->jsexpr-string any/c) -> string?
///
/// # Examples
/// ```scheme
/// (value->jsexpr-string `(,(hash "foo" #t))) ;; => "[{\"foo\":true}]"
/// ```
#[function(name = "value->jsexpr-string", returns = String)]
pub fn serialize_val_to_string(value: SteelVal) -> Result<SteelVal> {
    let serde_value: Value = value.try_into()?;
    let serialized_value = serde_value.to_string();
    Ok(SteelVal::StringV(serialized_value.into()))
}

// required to parse each string
#[allow(unused)]
fn unescape(s: &str) -> String {
    let mut result = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(ch) = chars.next() {
        result.push(if ch != '\\' {
            ch
        } else {
            match chars.next() {
                // Some('u') => {
                //     let value = chars
                //         .by_ref()
                //         .take(4)
                //         .fold(0, |acc, c| acc * 16 + c.to_digit(16).unwrap());
                //     char::from_u32(value).unwrap()
                // }
                Some('b') => '\x08',
                Some('f') => '\x0c',
                Some('n') => '\n',
                Some('r') => '\r',
                Some('t') => '\t',
                Some(ch) => ch,
                _ => panic!("Malformed escape"),
            }
        })
    }
    result
}

impl TryFrom<Map<String, Value>> for SteelVal {
    type Error = SteelErr;
    fn try_from(map: Map<String, Value>) -> core::result::Result<Self, Self::Error> {
        let mut hm = HashMap::new();
        for (key, value) in map {
            hm.insert(SteelVal::SymbolV(key.into()), value.try_into()?);
        }
        Ok(SteelVal::HashMapV(Gc::new(hm).into()))
    }
}

impl TryFrom<Value> for SteelVal {
    type Error = SteelErr;
    fn try_from(val: Value) -> core::result::Result<Self, Self::Error> {
        match val {
            Value::Null => Ok(SteelVal::Void),
            Value::Bool(t) => Ok(SteelVal::BoolV(t)),
            Value::Number(n) => <SteelVal>::try_from(n),
            Value::String(s) => Ok(SteelVal::StringV(s.into())),
            Value::Array(v) => Ok(SteelVal::ListV(
                v.into_iter()
                    .map(<SteelVal>::try_from)
                    .collect::<Result<List<SteelVal>>>()?,
            )),
            Value::Object(m) => m.try_into(),
        }
    }
}

// TODO
impl TryFrom<Number> for SteelVal {
    type Error = SteelErr;
    fn try_from(n: Number) -> core::result::Result<Self, Self::Error> {
        let result = n.as_f64().unwrap();
        Ok(SteelVal::NumV(result))
    }
}

impl IntoSteelVal for Value {
    fn into_steelval(self) -> Result<SteelVal> {
        self.try_into()
    }
}

impl FromSteelVal for Value {
    fn from_steelval(val: &SteelVal) -> Result<Self> {
        val.clone().try_into()
    }
}

// Attempt to serialize to json?
// It would be better to straight implement the deserialize method
// Honestly... this is not great
impl TryFrom<SteelVal> for Value {
    type Error = SteelErr;
    fn try_from(val: SteelVal) -> core::result::Result<Self, Self::Error> {
        to_json(val, 0)
    }
}

// Deeper than this, converting (and dropping the `Value`, and printing it) would
// overflow the native stack
const JSON_DEPTH: usize = 512;

fn to_json(val: SteelVal, depth: usize) -> Result<Value> {
    if depth > JSON_DEPTH {
        stop!(ConversionError => "value nested more than {} deep can't be made into JSON", JSON_DEPTH);
    }
    // Shared parts are converted each time they're reached, so a small value can make a
    // lot of JSON
    crate::limits::check_now_and_then("making JSON")?;
    let inner = |x: SteelVal| to_json(x, depth + 1);
    {
        match val {
            SteelVal::BoolV(b) => Ok(Value::Bool(b)),
            SteelVal::NumV(n) => match Number::from_f64(n) {
                Some(n) => Ok(Value::Number(n)),
                None => {
                    stop!(ConversionError => format!("{n} cannot be represented as a JSON number"))
                }
            },
            SteelVal::IntV(n) => Ok(Value::Number(Number::from(n))),
            SteelVal::CharV(c) => Ok(Value::String(c.to_string())),
            // SteelVal::Pair(_) => Ok(Value::Array(
            //     SteelVal::iter(val)
            //         .map(inner)
            //         .collect::<Result<Vec<_>>>()?,
            // )),
            SteelVal::ListV(l) => Ok(Value::Array(
                l.into_iter()
                    .map(inner)
                    .collect::<Result<Vec<_>>>()?,
            )),
            SteelVal::VectorV(v) => Ok(Value::Array(
                v.iter()
                    .map(|x| inner(x.clone()))
                    .collect::<Result<Vec<_>>>()?,
            )),
            SteelVal::Void => Ok(Value::Null),
            SteelVal::StringV(s) => Ok(Value::String(s.to_string())),
            SteelVal::FuncV(_) => stop!(Generic => "function not serializable"),
            // SteelVal::LambdaV(_) => stop!(Generic => "function not serializable"),
            // SteelVal::MacroV(_) => stop!(Generic => "macro not serializable"),
            SteelVal::SymbolV(s) => Ok(Value::String(s.to_string())),
            SteelVal::Custom(_) => stop!(Generic => "generic struct not serializable"),
            SteelVal::HashMapV(hm) => {
                let mut map: Map<String, Value> = Map::new();
                for (key, value) in hm.iter() {
                    map.insert(key.clone().try_into()?, inner(value.clone())?);
                }
                Ok(Value::Object(map))
            }
            SteelVal::HashSetV(hs) => Ok(Value::Array(
                hs.iter()
                    .map(|x| inner(x.clone()))
                    .collect::<Result<Vec<_>>>()?,
            )),
            // SteelVal::StructV(_) => stop!(Generic => "built in struct not serializable yet"),
            _ => stop!(Generic => "type not serializable"),
            // SteelVal::StructClosureV(_, _) => {}
            // SteelVal::PortV(_) => {}
            // SteelVal::Closure(_) => {}
            // SteelVal::IterV(_) => {}
            // SteelVal::FutureFunc(_) => {}
            // SteelVal::FutureV(_) => {}
        }

        // unimplemented!()
    }
}

#[cfg(test)]
mod json_tests {
    use super::*;

    use crate::rvals::SteelVal::*;

    use steel_imbl::generic_hashmap as hashmap;

    #[test]
    fn test_string_to_jsexpr() {
        let json_expr = r#"{"a":"applesauce","b":"bananas"}"#;

        let result = string_to_jsexpr(&json_expr.into());

        let expected = SteelVal::HashMapV(
            Gc::new(hashmap! {
                SymbolV("a".into()) => StringV("applesauce".into()),
                SymbolV("b".into()) => StringV("bananas".into())
            })
            .into(),
        );

        assert_eq!(result.unwrap(), expected);
    }

    #[test]
    fn test_non_finite_float_to_jsexpr_is_an_error() {
        for n in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
            let result = std::panic::catch_unwind(|| serialize_val_to_string(NumV(n)));
            assert!(
                matches!(result, Ok(Err(_))),
                "expected an error converting {n} to json"
            );
        }
    }
}
