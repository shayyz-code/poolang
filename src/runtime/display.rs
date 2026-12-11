//! The display form of values (reference §7.1).
//!
//! The form is deterministic: maps print in insertion order and floats in
//! one canonical form. Nested values are walked with an explicit stack, so a
//! deeply nested value cannot overflow the Rust stack. Every writer goes
//! through [`fmt::Write`], so a caller can stop a long display early by
//! returning an error from its writer.

use super::value::{Entries, OrderedMap, RangeValue, Value};
use crate::diag::is_unsafe_to_print;
use std::fmt::{self, Write};

/// A collection being written: the elements still to write, and whether
/// the next one is the first.
enum Open<'a> {
    Vec(std::slice::Iter<'a, Value>, bool),
    Map(Entries<'a>, bool),
}

/// Writes the display form of `value`. Strings inside collections are
/// JSON-quoted; a top-level string is quoted only if `quote_top` is set.
pub(crate) fn write_value(out: &mut impl Write, value: &Value, quote_top: bool) -> fmt::Result {
    walk(out, Some(value), Vec::new(), quote_top)
}

/// Writes a map's display form, such as `{"a": 1}`.
pub(crate) fn write_map(out: &mut impl Write, map: &OrderedMap) -> fmt::Result {
    out.write_char('{')?;
    walk(out, None, vec![Open::Map(map.entries(), true)], false)
}

/// Writes `next`, if any, then the rest of every collection in `open`,
/// innermost first.
fn walk<'a>(
    out: &mut impl Write,
    mut next: Option<&'a Value>,
    mut open: Vec<Open<'a>>,
    quote_top: bool,
) -> fmt::Result {
    loop {
        if let Some(value) = next.take() {
            match value {
                Value::Vec(items) => {
                    out.write_char('[')?;
                    open.push(Open::Vec(items.iter(), true));
                }
                Value::Map(map) => {
                    out.write_char('{')?;
                    open.push(Open::Map(map.entries(), true));
                }
                Value::Str(text) if quote_top || !open.is_empty() => write_json_string(out, text)?,
                scalar => write_scalar(out, scalar)?,
            }
        }
        let Some(top) = open.last_mut() else {
            return Ok(());
        };
        match top {
            Open::Vec(items, first) => match items.next() {
                Some(item) => {
                    if !*first {
                        out.write_str(", ")?;
                    }
                    *first = false;
                    next = Some(item);
                }
                None => {
                    out.write_char(']')?;
                    open.pop();
                }
            },
            Open::Map(entries, first) => match entries.next() {
                Some((key, item)) => {
                    if !*first {
                        out.write_str(", ")?;
                    }
                    *first = false;
                    write_json_string(out, key)?;
                    out.write_str(": ")?;
                    next = Some(item);
                }
                None => {
                    out.write_char('}')?;
                    open.pop();
                }
            },
        }
    }
}

/// Writes a value that has no elements.
fn write_scalar(out: &mut impl Write, value: &Value) -> fmt::Result {
    match value {
        Value::Null => out.write_str("null"),
        Value::Bool(value) => write!(out, "{value}"),
        Value::Int(value) => write!(out, "{value}"),
        Value::Float(value) => write_float(out, *value),
        Value::Str(text) => out.write_str(text),
        Value::Range(range) => write_range(out, range),
        Value::Func(func) => write!(out, "<poof {}>", func.name()),
        // Collections are written by `write_value`.
        Value::Vec(_) => out.write_str("[...]"),
        Value::Map(_) => out.write_str("{...}"),
    }
}

/// Writes a float in its canonical form: the shortest digits that read back
/// as the same float, as plain decimal with at least one fractional digit
/// when `1e-7 <= |x| < 1e21` (`0.0000001`, `2.5`, `100000000000000000000.0`),
/// and otherwise as an exponent with a lowercase `e` and no `+` (`1e21`,
/// `1.5e-8`). Zero is `0.0` or `-0.0`; the others are `inf`, `-inf` and
/// `NaN`.
pub(crate) fn write_float(out: &mut impl Write, value: f64) -> fmt::Result {
    if value.is_nan() {
        return out.write_str("NaN");
    }
    if value.is_infinite() {
        return out.write_str(if value > 0.0 { "inf" } else { "-inf" });
    }
    if value == 0.0 {
        return out.write_str(if value.is_sign_negative() {
            "-0.0"
        } else {
            "0.0"
        });
    }
    if (1e-7..1e21).contains(&value.abs()) {
        let plain = value.to_string();
        out.write_str(&plain)?;
        if !plain.contains('.') {
            out.write_str(".0")?;
        }
        Ok(())
    } else {
        write!(out, "{value:e}")
    }
}

/// Writes a range: `0..5`, `(0..10).step(2)`, `(0..5).rev()` or
/// `(0..10).step(2).rev()`.
pub(crate) fn write_range(out: &mut impl Write, range: &RangeValue) -> fmt::Result {
    let stepped = range.step() != 1;
    if !stepped && !range.is_reversed() {
        return write!(out, "{}..{}", range.start(), range.end());
    }
    write!(out, "({}..{})", range.start(), range.end())?;
    if stepped {
        write!(out, ".step({})", range.step())?;
    }
    if range.is_reversed() {
        out.write_str(".rev()")?;
    }
    Ok(())
}

/// Writes `text` as a JSON string literal. `"` and `\` are escaped, as are
/// `\n`, `\r`, `\t`, `\b` and `\f`; the other C0 controls, DEL, C1 controls
/// and bidirectional formatting characters become `\uXXXX`. Everything else,
/// including other non-ASCII text, is written as is.
pub(crate) fn write_json_string(out: &mut impl Write, text: &str) -> fmt::Result {
    out.write_char('"')?;
    for ch in text.chars() {
        match ch {
            '"' => out.write_str("\\\"")?,
            '\\' => out.write_str("\\\\")?,
            '\n' => out.write_str("\\n")?,
            '\r' => out.write_str("\\r")?,
            '\t' => out.write_str("\\t")?,
            '\u{8}' => out.write_str("\\b")?,
            '\u{c}' => out.write_str("\\f")?,
            _ if is_unsafe_to_print(ch) => write!(out, "\\u{:04x}", u32::from(ch))?,
            _ => out.write_char(ch)?,
        }
    }
    out.write_char('"')
}
