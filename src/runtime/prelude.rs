//! The prelude (reference §7.1): `print`, `println`, `type_of` and `fail`,
//! which every script can call without `use`.
//!
//! Prelude functions are values like `poof` functions: `poo p = print;`
//! binds one, and it displays as `<poof print>`. A binding of the same name
//! in a nested scope shadows it.

use super::Outcome;
use super::display;
use super::output::OutputSink;
use super::value::Value;
use crate::diag::{Diagnostic, Span, codes, is_unsafe_to_print, push_unicode_escape};
use std::fmt::{self, Write as _};

/// The longest `fail` message kept, in bytes after escaping. Longer messages
/// are cut and end with `...`.
const MAX_FAIL_MESSAGE_BYTES: usize = 1000;

/// A prelude function.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Prelude {
    Print,
    Println,
    TypeOf,
    Fail,
}

impl Prelude {
    /// Every prelude function.
    pub(crate) const ALL: [Prelude; 4] = [
        Prelude::Print,
        Prelude::Println,
        Prelude::TypeOf,
        Prelude::Fail,
    ];

    /// The prelude function called `name`, if there is one.
    pub(crate) fn from_name(name: &str) -> Option<Prelude> {
        match name {
            "print" => Some(Prelude::Print),
            "println" => Some(Prelude::Println),
            "type_of" => Some(Prelude::TypeOf),
            "fail" => Some(Prelude::Fail),
            _ => None,
        }
    }

    /// The function's name.
    pub(crate) const fn name(self) -> &'static str {
        match self {
            Prelude::Print => "print",
            Prelude::Println => "println",
            Prelude::TypeOf => "type_of",
            Prelude::Fail => "fail",
        }
    }

    /// The parameter names, or `None` if the function takes any number of
    /// arguments.
    pub(crate) const fn params(self) -> Option<&'static [&'static str]> {
        match self {
            Prelude::Print | Prelude::Println => None,
            Prelude::TypeOf => Some(&["x"]),
            Prelude::Fail => Some(&["message"]),
        }
    }

    /// Calls the function with arguments whose number already matches
    /// [`params`](Prelude::params). `span` is the call.
    pub(crate) fn call(
        self,
        args: &[Value],
        sink: &mut dyn OutputSink,
        span: Span,
    ) -> Outcome<Value> {
        match self {
            Prelude::Print | Prelude::Println => {
                let mut text = String::new();
                for (position, arg) in args.iter().enumerate() {
                    if position > 0 {
                        text.push(' ');
                    }
                    // Writing to a `String` cannot fail.
                    let _ = write!(text, "{arg}");
                }
                if self == Prelude::Println {
                    text.push('\n');
                }
                if !text.is_empty() {
                    sink.write(&text);
                }
                Ok(Value::Null)
            }
            Prelude::TypeOf => Ok(Value::from(args.first().map_or("null", Value::type_name))),
            Prelude::Fail => Err(Box::new(fail(args.first(), span))),
        }
    }
}

/// The E0418 diagnostic for `fail(message)`. The message is the display
/// form of the argument, with characters that are unsafe to print escaped
/// and text beyond [`MAX_FAIL_MESSAGE_BYTES`] cut.
fn fail(message: Option<&Value>, span: Span) -> Diagnostic {
    let mut text = FailText::default();
    if let Some(message) = message {
        // An error only means the text was cut.
        let _ = display::write_value(&mut text, message, false);
    }
    let mut shown = text.text;
    if text.cut {
        shown.push_str("...");
    }
    if shown.is_empty() {
        shown.push_str("the script called `fail` with an empty message");
    }
    Diagnostic::new(codes::SCRIPT_FAILED, shown).with_span(span)
}

/// Collects a `fail` message: escapes unsafe characters and stops with an
/// error once the text reaches [`MAX_FAIL_MESSAGE_BYTES`].
#[derive(Default)]
struct FailText {
    text: String,
    cut: bool,
}

impl fmt::Write for FailText {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        for ch in text.chars() {
            if self.text.len() >= MAX_FAIL_MESSAGE_BYTES {
                self.cut = true;
                return Err(fmt::Error);
            }
            if is_unsafe_to_print(ch) {
                push_unicode_escape(&mut self.text, ch);
            } else {
                self.text.push(ch);
            }
        }
        Ok(())
    }
}
