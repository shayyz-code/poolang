//! Operators and indexing (reference §4): pure functions from values to a
//! value or a diagnostic.
//!
//! Integer arithmetic is checked: overflow is E0402 and division or
//! remainder by zero is E0403. Float arithmetic follows IEEE 754, and float
//! `%` is the truncated remainder, which takes the sign of the dividend.
//! Operands of different types are E0401, with a hint that names the
//! explicit conversion. Hints quote an operand's name when it is a plain
//! binding, and a placeholder such as `x` otherwise.

use super::Outcome;
use super::display::write_json_string;
use super::value::{EqualityError, RangeValue, Value};
use crate::diag::{Code, Diagnostic, Span, codes};
use crate::syntax::ast::{BinOp, UnOp};
use std::borrow::Cow;

/// The longest map key quoted in a message, in chars.
const QUOTED_KEY_CHARS: usize = 40;

/// The longest name, such as a binding or a function, that a diagnostic
/// repeats in full, in chars.
const SHOWN_NAME_CHARS: usize = 40;

/// The longest module path that a diagnostic repeats in full, in chars.
const SHOWN_PATH_CHARS: usize = 80;

/// `text` for a diagnostic: in full if it has at most `max` chars,
/// otherwise its first `max` chars and `...`. A script's names can be as
/// long as the script, and a diagnostic must stay short.
pub(crate) fn clip(text: &str, max: usize) -> Cow<'_, str> {
    match text.char_indices().nth(max) {
        None => Cow::Borrowed(text),
        Some((end, _)) => Cow::Owned(format!("{}...", text.get(..end).unwrap_or_default())),
    }
}

/// A name for a diagnostic message (see [`clip`]).
pub(crate) fn shown(name: &str) -> Cow<'_, str> {
    clip(name, SHOWN_NAME_CHARS)
}

/// A module path for a diagnostic message (see [`clip`]).
pub(crate) fn shown_path(path: &str) -> Cow<'_, str> {
    clip(path, SHOWN_PATH_CHARS)
}

/// `name` if it is short enough to repeat in a hint that shows code. Hints
/// use a placeholder such as `x` instead of a longer name.
pub(crate) fn hint_name(name: &str) -> Option<&str> {
    (name.chars().nth(SHOWN_NAME_CHARS).is_none()).then_some(name)
}

/// The hint for a value used where a `bool` is required.
pub(crate) const CONDITION_HINT: &str = "compare explicitly, e.g. `x != null` or `v.len() > 0`";

/// A boxed diagnostic with a span and a hint.
pub(crate) fn error(code: Code, message: String, span: Span, hint: String) -> Box<Diagnostic> {
    Box::new(
        Diagnostic::new(code, message)
            .with_span(span)
            .with_hint(hint),
    )
}

/// Where a binary operator is applied, for diagnostics.
pub(crate) struct OpSite<'a> {
    /// The whole operation, such as `a + b`.
    pub(crate) span: Span,
    /// The left operand's name, if it is a plain binding.
    pub(crate) lhs: Option<&'a str>,
    /// The right operand's name, if it is a plain binding.
    pub(crate) rhs: Option<&'a str>,
}

/// Applies an arithmetic (`+ - * / %`), comparison (`< <= > >=`) or
/// equality (`== !=`) operator. `&&`, `||` and `??` short-circuit, so the
/// evaluator applies them itself.
pub(crate) fn binary(op: BinOp, lhs: &Value, rhs: &Value, site: &OpSite) -> Outcome<Value> {
    match op {
        BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem => {
            arithmetic(op, lhs, rhs, site)
        }
        BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => compare(op, lhs, rhs, site),
        BinOp::Eq | BinOp::Ne => match lhs.equals(rhs) {
            Ok(equal) => Ok(Value::Bool(equal == (op == BinOp::Eq))),
            Err(failure) => Err(equality_error(failure, op, site)),
        },
        // The evaluator applies these itself and never passes them.
        BinOp::And | BinOp::Or | BinOp::Coalesce => Err(mismatch(op, lhs, rhs, site)),
    }
}

fn arithmetic(op: BinOp, lhs: &Value, rhs: &Value, site: &OpSite) -> Outcome<Value> {
    match (lhs, rhs) {
        (Value::Int(a), Value::Int(b)) => int_arithmetic(op, *a, *b, site.span).map(Value::Int),
        (Value::Float(a), Value::Float(b)) => Ok(Value::Float(match op {
            BinOp::Add => a + b,
            BinOp::Sub => a - b,
            BinOp::Mul => a * b,
            BinOp::Div => a / b,
            _ => a % b,
        })),
        (Value::Str(a), Value::Str(b)) if op == BinOp::Add => {
            let mut joined = String::with_capacity(a.len().saturating_add(b.len()));
            joined.push_str(a);
            joined.push_str(b);
            Ok(Value::from(joined))
        }
        _ => Err(mismatch(op, lhs, rhs, site)),
    }
}

fn int_arithmetic(op: BinOp, a: i64, b: i64, span: Span) -> Outcome<i64> {
    if b == 0 && matches!(op, BinOp::Div | BinOp::Rem) {
        return Err(division_by_zero(op, a, span));
    }
    let result = match op {
        BinOp::Add => a.checked_add(b),
        BinOp::Sub => a.checked_sub(b),
        BinOp::Mul => a.checked_mul(b),
        BinOp::Div => a.checked_div(b),
        // `i64::MIN % -1` is 0, which fits; only the division overflows.
        _ => Some(a.wrapping_rem(b)),
    };
    match result {
        Some(value) => Ok(value),
        None => Err(overflow(&format!("{a} {} {b}", op.symbol()), span)),
    }
}

#[cold]
fn division_by_zero(op: BinOp, a: i64, span: Span) -> Box<Diagnostic> {
    let what = if op == BinOp::Div {
        "division"
    } else {
        "remainder"
    };
    error(
        codes::DIVISION_BY_ZERO,
        format!("integer {what} by zero: `{a} {} 0`", op.symbol()),
        span,
        "check that the divisor is not `0` before dividing".to_string(),
    )
}

#[cold]
fn overflow(operation: &str, span: Span) -> Box<Diagnostic> {
    error(
        codes::INTEGER_OVERFLOW,
        format!("integer overflow: the result of `{operation}` does not fit in an `int`"),
        span,
        "an `int` holds -9223372036854775808 to 9223372036854775807; use `float` for larger \
         values, e.g. `x.to_float()`"
            .to_string(),
    )
}

fn compare(op: BinOp, lhs: &Value, rhs: &Value, site: &OpSite) -> Outcome<Value> {
    let result = match (lhs, rhs) {
        (Value::Int(a), Value::Int(b)) => ordered(op, a, b),
        // The byte order of UTF-8 is code point order.
        (Value::Str(a), Value::Str(b)) => ordered(op, a, b),
        (Value::Float(a), Value::Float(b)) => match op {
            BinOp::Lt => a < b,
            BinOp::Le => a <= b,
            BinOp::Gt => a > b,
            _ => a >= b,
        },
        _ => return Err(mismatch(op, lhs, rhs, site)),
    };
    Ok(Value::Bool(result))
}

fn ordered<T: Ord + ?Sized>(op: BinOp, a: &T, b: &T) -> bool {
    match op {
        BinOp::Lt => a < b,
        BinOp::Le => a <= b,
        BinOp::Gt => a > b,
        _ => a >= b,
    }
}

/// E0401 for an arithmetic or comparison operator on the wrong types.
#[cold]
fn mismatch(op: BinOp, lhs: &Value, rhs: &Value, site: &OpSite) -> Box<Diagnostic> {
    let symbol = op.symbol();
    let hint = match (lhs, rhs) {
        (Value::Int(_), Value::Float(_)) => to_float_hint(site.lhs),
        (Value::Float(_), Value::Int(_)) => to_float_hint(site.rhs),
        (Value::Str(_), Value::Int(_) | Value::Float(_)) if op == BinOp::Add => {
            to_str_hint(site.rhs)
        }
        (Value::Int(_) | Value::Float(_), Value::Str(_)) if op == BinOp::Add => {
            to_str_hint(site.lhs)
        }
        (Value::Str(_), Value::Int(_) | Value::Float(_))
        | (Value::Int(_) | Value::Float(_), Value::Str(_)) => {
            "convert explicitly, e.g. `s.to_int()` or `n.to_str()`".to_string()
        }
        _ => match op {
            BinOp::Add => "`+` adds two `int`s or two `float`s, or joins two `str`s".to_string(),
            BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                format!("`{symbol}` compares two `int`s, two `float`s or two `str`s")
            }
            _ => format!("`{symbol}` needs two `int`s or two `float`s"),
        },
    };
    error(
        codes::TYPE_MISMATCH,
        format!(
            "cannot apply `{symbol}` to `{}` and `{}`",
            lhs.type_name(),
            rhs.type_name()
        ),
        site.span,
        hint,
    )
}

fn to_float_hint(name: Option<&str>) -> String {
    format!("convert explicitly: `{}.to_float()`", name.unwrap_or("x"))
}

fn to_str_hint(name: Option<&str>) -> String {
    format!("convert explicitly: `{}.to_str()`", name.unwrap_or("n"))
}

/// E0401 or E0420 for an `==` or `!=` that cannot compare its operands.
#[cold]
fn equality_error(failure: EqualityError, op: BinOp, site: &OpSite) -> Box<Diagnostic> {
    let symbol = op.symbol();
    match failure {
        EqualityError::Functions => error(
            codes::FUNCTION_COMPARISON,
            format!("`{symbol}` cannot compare a function value"),
            site.span,
            "compare something the functions return instead".to_string(),
        ),
        EqualityError::TypeMismatch { left, right } => {
            let hint = match (left, right) {
                ("int", "float") => to_float_hint(site.lhs),
                ("float", "int") => to_float_hint(site.rhs),
                ("str", "int" | "float") | ("int" | "float", "str") => {
                    "convert explicitly, e.g. `s.to_int()` or `n.to_str()`".to_string()
                }
                _ => format!(
                    "`{symbol}` compares two values of the same type, or any value with `null`"
                ),
            };
            error(
                codes::TYPE_MISMATCH,
                format!("`{symbol}` cannot compare `{left}` with `{right}`"),
                site.span,
                hint,
            )
        }
    }
}

/// Applies `-` or `!`. `span` is the whole expression.
pub(crate) fn unary(op: UnOp, operand: &Value, span: Span) -> Outcome<Value> {
    match (op, operand) {
        (UnOp::Neg, Value::Int(value)) => match value.checked_neg() {
            Some(negated) => Ok(Value::Int(negated)),
            None => Err(overflow(&format!("-({value})"), span)),
        },
        (UnOp::Neg, Value::Float(value)) => Ok(Value::Float(-value)),
        (UnOp::Not, Value::Bool(value)) => Ok(Value::Bool(!value)),
        (UnOp::Neg, other) => Err(error(
            codes::TYPE_MISMATCH,
            format!("cannot negate {}", a_type(other)),
            span,
            "`-` applies to `int` and `float` values".to_string(),
        )),
        (UnOp::Not, other) => Err(error(
            codes::TYPE_MISMATCH,
            format!("`!` needs a `bool`, not {}", a_type(other)),
            span,
            CONDITION_HINT.to_string(),
        )),
    }
}

/// `start..end`, which needs two `int`s. `span` is the whole expression.
pub(crate) fn range(start: &Value, end: &Value, span: Span) -> Outcome<Value> {
    match (start, end) {
        (Value::Int(start), Value::Int(end)) => Ok(Value::Range(RangeValue::new(*start, *end))),
        _ => Err(range_error(start, end, span)),
    }
}

#[cold]
fn range_error(start: &Value, end: &Value, span: Span) -> Box<Diagnostic> {
    let hint = if matches!(start, Value::Float(_)) || matches!(end, Value::Float(_)) {
        "convert explicitly: `x.to_int()`"
    } else {
        "a range needs `int` bounds, such as `0..n`"
    };
    error(
        codes::TYPE_MISMATCH,
        format!(
            "cannot make a range from `{}` and `{}`",
            start.type_name(),
            end.type_name()
        ),
        span,
        hint.to_string(),
    )
}

/// Where an index is applied, for diagnostics.
pub(crate) struct IndexSite<'a> {
    /// The indexed value, such as `v` in `v[i]`.
    pub(crate) target: Span,
    /// The index, such as `i` in `v[i]`.
    pub(crate) key: Span,
    /// The indexed value's name, if it is a plain binding.
    pub(crate) name: Option<&'a str>,
}

/// `target[key]` (§4.5): a vec element by `int` position, or a map value by
/// existing `str` key.
pub(crate) fn index(target: &Value, key: &Value, site: &IndexSite) -> Outcome<Value> {
    match target {
        Value::Vec(items) => {
            let position = vec_position(key, items.len(), site)?;
            match items.get(position) {
                Some(item) => Ok(item.clone()),
                None => Err(out_of_range(key, items.len(), site)),
            }
        }
        Value::Map(map) => {
            let key = map_key(key, site)?;
            match map.get(key) {
                Some(value) => Ok(value.clone()),
                None => Err(missing_key(key, site)),
            }
        }
        _ => Err(not_indexable(target, key, site)),
    }
}

/// Checks that `target[key] = ...` can store a value: an existing vec
/// position, or any `str` key of a map.
pub(crate) fn check_store(target: &Value, key: &Value, site: &IndexSite) -> Outcome<()> {
    match target {
        Value::Vec(items) => vec_position(key, items.len(), site).map(|_| ()),
        Value::Map(_) => map_key(key, site).map(|_| ()),
        _ => Err(not_indexable(target, key, site)),
    }
}

/// The position that `key` names in a vec of `len` elements.
pub(crate) fn vec_position(key: &Value, len: usize, site: &IndexSite) -> Outcome<usize> {
    match key {
        Value::Int(position) => match usize::try_from(*position) {
            Ok(position) if position < len => Ok(position),
            _ => Err(out_of_range(key, len, site)),
        },
        _ => Err(bad_vec_index(key, site)),
    }
}

#[cold]
fn bad_vec_index(key: &Value, site: &IndexSite) -> Box<Diagnostic> {
    let name = site.name.unwrap_or("v");
    let hint = match key {
        Value::Range(range) => format!("use `{name}.slice({}, {})`", range.start(), range.end()),
        Value::Float(_) => "convert explicitly: `i.to_int()`".to_string(),
        _ => format!("index a vec with an `int` position, such as `{name}[0]`"),
    };
    error(
        codes::INVALID_INDEX,
        format!("a vec index must be an `int`, not {}", a_type(key)),
        site.key,
        hint,
    )
}

/// The key that `key` names in a map: it must be a `str`.
pub(crate) fn map_key<'v>(key: &'v Value, site: &IndexSite) -> Outcome<&'v str> {
    match key {
        Value::Str(key) => Ok(key),
        _ => Err(bad_map_key(key, site)),
    }
}

#[cold]
fn bad_map_key(key: &Value, site: &IndexSite) -> Box<Diagnostic> {
    let hint = if matches!(key, Value::Int(_) | Value::Float(_)) {
        "convert explicitly: `k.to_str()`".to_string()
    } else {
        format!(
            "index a map with a `str` key, such as `{}[\"name\"]`",
            site.name.unwrap_or("m")
        )
    };
    error(
        codes::INVALID_INDEX,
        format!("a map key must be a `str`, not {}", a_type(key)),
        site.key,
        hint,
    )
}

/// E0404 for the position `key` in a vec of `len` elements.
#[cold]
pub(crate) fn out_of_range(key: &Value, len: usize, site: &IndexSite) -> Box<Diagnostic> {
    let position = match key {
        Value::Int(position) => *position,
        _ => 0,
    };
    let name = site.name.unwrap_or("v");
    let hint = if position < 0 {
        format!(
            "negative indices are not supported; the last element is `{name}[{name}.len() - 1]`"
        )
    } else if len == 0 {
        format!(
            "the vec is empty; check `{name}.len() > 0` first, or use `{name}.get({position})` \
             to get `null`"
        )
    } else {
        format!(
            "valid indices are 0 to {}; use `{name}.get({position})` to get `null` instead",
            len - 1
        )
    };
    error(
        codes::INDEX_OUT_OF_RANGE,
        format!("index {position} is out of range for a vec of length {len}"),
        site.key,
        hint,
    )
}

/// E0405 for a map key that does not exist.
#[cold]
pub(crate) fn missing_key(key: &str, site: &IndexSite) -> Box<Diagnostic> {
    let name = site.name.unwrap_or("m");
    let quoted = quote_key(key);
    error(
        codes::MISSING_KEY,
        format!("key {quoted} is not in the map"),
        site.key,
        format!("check `{name}.has({quoted})` first, or use `{name}.get({quoted}) ?? default`"),
    )
}

/// E0406 or E0413 for indexing a value that has no elements.
#[cold]
pub(crate) fn not_indexable(target: &Value, key: &Value, site: &IndexSite) -> Box<Diagnostic> {
    match target {
        Value::Null => null_access(site.name, "indexed", site.target),
        Value::Str(_) => {
            let position = match key {
                Value::Int(position) => position.to_string(),
                _ => "i".to_string(),
            };
            error(
                codes::INVALID_INDEX,
                "a `str` cannot be indexed".to_string(),
                site.target,
                format!("use `{}.chars()[{position}]`", site.name.unwrap_or("s")),
            )
        }
        Value::Range(_) => error(
            codes::INVALID_INDEX,
            "a `range` cannot be indexed".to_string(),
            site.target,
            format!(
                "convert it first: `{}.to_vec()[i]`",
                site.name.unwrap_or("r")
            ),
        ),
        _ => error(
            codes::INVALID_INDEX,
            format!("{} cannot be indexed", a_type(target)),
            site.target,
            "only a `vec` or a `map` can be indexed".to_string(),
        ),
    }
}

/// E0413 for using `null` as a collection: `what` says how, such as
/// `"indexed"`.
#[cold]
pub(crate) fn null_access(name: Option<&str>, what: &str, span: Span) -> Box<Diagnostic> {
    match name {
        Some(name) => error(
            codes::NULL_ACCESS,
            format!("`{name}` is `null`, so it cannot be {what}"),
            span,
            format!("check `{name} != null` first, or give a default with `{name} ?? fallback`"),
        ),
        None => error(
            codes::NULL_ACCESS,
            format!("`null` cannot be {what}"),
            span,
            "check the value with `!= null` first, or give a default with `??`".to_string(),
        ),
    }
}

/// A type with its article, for messages: "an `int`", "a `str`", "`null`"
/// or "a function".
pub(crate) fn a_type(value: &Value) -> &'static str {
    match value {
        Value::Null => "`null`",
        Value::Bool(_) => "a `bool`",
        Value::Int(_) => "an `int`",
        Value::Float(_) => "a `float`",
        Value::Str(_) => "a `str`",
        Value::Vec(_) => "a `vec`",
        Value::Map(_) => "a `map`",
        Value::Range(_) => "a `range`",
        Value::Func(_) => "a function",
    }
}

/// A map key as a JSON string for a message, cut after
/// [`QUOTED_KEY_CHARS`] chars.
pub(crate) fn quote_key(key: &str) -> String {
    let mut quoted = String::new();
    let cut = key.chars().count() > QUOTED_KEY_CHARS;
    let shown: String = key.chars().take(QUOTED_KEY_CHARS).collect();
    // Writing to a `String` cannot fail.
    let _ = write_json_string(&mut quoted, &shown);
    if cut {
        quoted.pop();
        quoted.push_str("...\"");
    }
    quoted
}
