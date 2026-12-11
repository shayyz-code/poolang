//! Diagnostics for the v0.2 core: source spans, error codes and rendering.
//!
//! Every failure in the v0.2 pipeline is a [`Diagnostic`]: a [`Code`] from
//! the [`codes`] catalogue, a message, an optional [`Span`] and an optional
//! hint. A diagnostic renders for people with [`Diagnostic::render`] and for
//! programs (and the LLM that wrote the script) with [`Diagnostic::to_json`].
//! The contract is §11 of `docs/src/reference/language.md`.
//!
//! Spans hold byte offsets into the source. Rendering converts them to 1-based
//! lines and columns, counting columns in chars (Unicode scalar values). No
//! function here panics, whatever offsets or source it is given, and neither
//! rendering lets a control or bidirectional formatting character from the
//! script reach the output raw.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

use std::borrow::Cow;
use std::fmt;

/// The byte-order mark that a source file may start with.
pub(crate) const BOM: char = '\u{FEFF}';

/// The most chars of a source line that [`Diagnostic::render`] shows.
const SNIPPET_CHARS: usize = 120;

/// A range of source text as byte offsets, `start` inclusive and `end`
/// exclusive. An empty span (`start == end`) points between two characters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    pub start: u32,
    pub end: u32,
}

impl Span {
    /// The span from `start` up to, but not including, `end`.
    pub const fn new(start: u32, end: u32) -> Span {
        Span { start, end }
    }

    /// An empty span at `at`, such as the position of a missing `;`.
    pub const fn point(at: u32) -> Span {
        Span { start: at, end: at }
    }

    /// The smallest span that covers both `self` and `other`.
    pub fn to(self, other: Span) -> Span {
        Span {
            start: self.start.min(other.start),
            end: self.end.max(other.end),
        }
    }
}

/// Converts byte offsets into 1-based line and column numbers.
///
/// Lines end at `\n` (so `\r\n` is one line break). Columns count chars, and
/// a leading byte-order mark does not count as a column.
///
/// ```
/// use poo::diag::LineIndex;
///
/// let src = "poo x = 1;\npoo é = 2;";
/// let index = LineIndex::new(src);
/// // Byte 17 is the space after `é`, which is two bytes but one column.
/// assert_eq!(index.line_col(src, 17), (2, 6));
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LineIndex {
    /// Byte offset of the first character of each line.
    line_starts: Vec<u32>,
}

impl LineIndex {
    /// Indexes the line starts of `src`.
    pub fn new(src: &str) -> LineIndex {
        let mut line_starts = vec![0];
        line_starts.extend(
            src.bytes()
                .enumerate()
                .filter(|&(_, byte)| byte == b'\n')
                .map(|(at, _)| to_u32(at.saturating_add(1))),
        );
        LineIndex { line_starts }
    }

    /// The 1-based `(line, column)` of byte `offset` in `src`, which must be
    /// the text this index was built from.
    ///
    /// The column counts chars. An offset past the end is clamped to the end
    /// of `src`, and an offset inside a multi-byte char is moved back to the
    /// start of that char, so every offset has a position.
    pub fn line_col(&self, src: &str, offset: u32) -> (u32, u32) {
        let offset = clamp_offset(src, offset);
        let line = self.line_of(offset);
        let start = self.line_text_start(src, line).min(offset);
        let column = src
            .get(start..offset)
            .map_or(0, |text| text.chars().count());
        (
            to_u32(line.saturating_add(1)),
            to_u32(column.saturating_add(1)),
        )
    }

    /// The 0-based line that contains byte `offset`.
    fn line_of(&self, offset: usize) -> usize {
        self.line_starts
            .partition_point(|&start| start as usize <= offset)
            .saturating_sub(1)
    }

    /// Byte offset where the visible text of 0-based `line` starts, skipping
    /// a leading byte-order mark on the first line.
    fn line_text_start(&self, src: &str, line: usize) -> usize {
        if line == 0 && src.starts_with(BOM) {
            return BOM.len_utf8();
        }
        self.line_starts
            .get(line)
            .map_or(0, |&start| (start as usize).min(src.len()))
    }

    /// Byte offset of the end of 0-based `line`, before its `\n` or `\r\n`.
    fn line_text_end(&self, src: &str, line: usize) -> usize {
        let next = self
            .line_starts
            .get(line.saturating_add(1))
            .map_or(src.len(), |&start| (start as usize).min(src.len()));
        let mut end = next;
        if src.get(..end).is_some_and(|text| text.ends_with('\n')) {
            end -= 1;
            if src.get(..end).is_some_and(|text| text.ends_with('\r')) {
                end -= 1;
            }
        }
        end
    }
}

/// Converts a length or offset to `u32`, saturating at `u32::MAX`.
pub(crate) fn to_u32(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

/// Clamps `offset` to `src` and moves it back to the nearest char boundary.
fn clamp_offset(src: &str, offset: u32) -> usize {
    let mut offset = usize::try_from(offset).unwrap_or(usize::MAX).min(src.len());
    while offset > 0 && !src.is_char_boundary(offset) {
        offset -= 1;
    }
    offset
}

/// Characters that must never reach a terminal raw: C0 controls, DEL, C1
/// controls, and the bidirectional formatting characters that can reorder or
/// hide text (the "Trojan Source" characters). Every renderer escapes them.
pub(crate) const fn is_unsafe_to_print(ch: char) -> bool {
    matches!(
        ch,
        '\u{0}'..='\u{1f}'
            | '\u{7f}'..='\u{9f}'
            | '\u{61c}'
            | '\u{200e}'
            | '\u{200f}'
            | '\u{202a}'..='\u{202e}'
            | '\u{2066}'..='\u{2069}'
    )
}

/// Appends `ch` as a `\u{...}` escape, such as `\u{1b}`.
pub(crate) fn push_unicode_escape(out: &mut String, ch: char) {
    out.push_str(&format!("\\u{{{:x}}}", u32::from(ch)));
}

/// `text` with every character that is unsafe to print written as a
/// `\u{...}` escape.
fn printable(text: &str) -> Cow<'_, str> {
    if !text.chars().any(is_unsafe_to_print) {
        return Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(text.len());
    for ch in text.chars() {
        if is_unsafe_to_print(ch) {
            push_unicode_escape(&mut out, ch);
        } else {
            out.push(ch);
        }
    }
    Cow::Owned(out)
}

/// The broad category of a diagnostic, given by the first two digits of its
/// code.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Kind {
    /// E01xx: bad characters, literals, escapes, unterminated strings or
    /// comments.
    Lex,
    /// E02xx: unexpected tokens, slip words and operators, missing `;`,
    /// nesting too deep.
    Parse,
    /// E03xx: static checks before execution.
    Check,
    /// E04xx: errors during execution.
    Runtime,
    /// E05xx: an exceeded budget or a host interrupt.
    Budget,
    /// E06xx: an ungranted tool.
    Capability,
    /// E07xx: a host tool failed or returned an invalid value.
    Host,
    /// E08xx: CLI, I/O and engine errors.
    Io,
}

impl Kind {
    /// The name used in the `kind` field of the JSON form.
    pub const fn as_str(self) -> &'static str {
        match self {
            Kind::Lex => "lex",
            Kind::Parse => "parse",
            Kind::Check => "check",
            Kind::Runtime => "runtime",
            Kind::Budget => "budget",
            Kind::Capability => "capability",
            Kind::Host => "host",
            Kind::Io => "io",
        }
    }
}

impl fmt::Display for Kind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// A diagnostic code: `E` followed by four digits, such as `E0102`.
///
/// Codes exist only as the constants in [`codes`], which are checked when the
/// crate compiles, so every code is well formed and has a [`Kind`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Code(&'static str);

impl Code {
    /// The code as text, such as `"E0102"`.
    pub const fn as_str(self) -> &'static str {
        self.0
    }

    /// The kind given by the code's range: `E01` is [`Kind::Lex`], `E02` is
    /// [`Kind::Parse`], and so on up to `E08`, which is [`Kind::Io`].
    pub const fn kind(self) -> Kind {
        match range_kind(self.0) {
            Some(kind) => kind,
            // Not reachable: `codes::ALL` is checked at compile time.
            None => Kind::Host,
        }
    }
}

impl fmt::Display for Code {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}

/// The kind of a well-formed code (`E01xx` to `E08xx`), or `None`.
const fn range_kind(code: &str) -> Option<Kind> {
    let [b'E', b'0', range, tens, ones] = *code.as_bytes() else {
        return None;
    };
    if !tens.is_ascii_digit() || !ones.is_ascii_digit() {
        return None;
    }
    match range {
        b'1' => Some(Kind::Lex),
        b'2' => Some(Kind::Parse),
        b'3' => Some(Kind::Check),
        b'4' => Some(Kind::Runtime),
        b'5' => Some(Kind::Budget),
        b'6' => Some(Kind::Capability),
        b'7' => Some(Kind::Host),
        b'8' => Some(Kind::Io),
        _ => None,
    }
}

/// Defines each catalogue constant and [`codes::ALL`] from one list, so a new
/// code is a single entry and cannot be left out of `ALL`.
macro_rules! catalogue {
    ($($(#[$meta:meta])* $name:ident = $code:literal;)*) => {
        $(
            $(#[$meta])*
            pub const $name: Code = Code($code);
        )*

        /// Every code in the catalogue, in numeric order.
        pub const ALL: &[Code] = &[$($name),*];
    };
}

/// The catalogue of diagnostic codes.
///
/// The first two digits give the [`Kind`]; the last two number the codes in
/// that range. A code keeps its meaning once released, so retire a code
/// instead of reusing it. To add one, add an entry to the list below.
pub mod codes {
    use super::Code;

    catalogue! {
        /// E0101: a character that cannot start a token, such as `@`, `#`, a
        /// single `&` or `|`, a typographic character such as `→` or `“`, a
        /// control character, or whitespace other than space, tab, CR and LF.
        UNEXPECTED_CHARACTER = "E0101";
        /// E0102: a string literal with no closing quote. The span is the
        /// opening quote.
        UNTERMINATED_STRING = "E0102";
        /// E0103: a backslash escape that §1.9 does not list, such as `\q` or
        /// `\x41`.
        INVALID_ESCAPE = "E0103";
        /// E0104: a `/*` comment with no closing `*/`. The span is the `/*`.
        UNTERMINATED_BLOCK_COMMENT = "E0104";
        /// E0105: a number literal out of range: an integer above
        /// `9223372036854775807`, or a float that overflows to infinity, such
        /// as `1e999`.
        NUMBER_OUT_OF_RANGE = "E0105";
        /// E0106: a malformed number literal: a leading zero (`007`), a
        /// leading, trailing or doubled `_` separator, a `.` without a digit
        /// on both sides (`1.`, `.5`), an exponent without digits (`1e`), or a
        /// suffix such as `0x1F`, `1.0f` or `10px`.
        MALFORMED_NUMBER = "E0106";
        /// E0107: an identifier that contains a non-ASCII letter.
        NON_ASCII_IDENTIFIER = "E0107";
        /// E0108: an invalid `\u` escape: a lone surrogate, a code point above
        /// `U+10FFFF`, or missing or malformed hex digits.
        INVALID_UNICODE_ESCAPE = "E0108";
        /// E0201: an operator that PooLang does not have and that models
        /// predictably write: `++ -- ** === !== => <: >> ..= ...`.
        SLIP_OPERATOR = "E0201";
        /// E0202: a token the grammar does not allow where it appears, such as
        /// `poo = 1;`, a missing `)`, an unclosed `{`, a stray `;`, a keyword
        /// used as a name, or `vec` without an element type.
        UNEXPECTED_TOKEN = "E0202";
        /// E0203: a statement that does not end with `;`. The span is the empty
        /// point just after the statement.
        MISSING_SEMICOLON = "E0203";
        /// E0204: a slip word from §1.5, such as `let`, `elif`, `and` or `None`,
        /// where the parser reads a name, an expression or an operator.
        SLIP_WORD = "E0204";
        /// E0205: a slip type name from §1.6, such as `string`, `void` or
        /// `list`, in a type annotation.
        SLIP_TYPE_NAME = "E0205";
        /// E0206: `struct`, `impl`, `self` or `Self`, which are reserved for
        /// structs in v0.3.
        RESERVED_KEYWORD = "E0206";
        /// E0207: a chain of non-associative operators, such as `a < b < c`,
        /// `a == b == c` or `a..b..c`.
        NON_ASSOCIATIVE_CHAIN = "E0207";
        /// E0208: blocks, brackets, unary operators and operator chains nested
        /// more than `MAX_NESTING` levels deep.
        NESTING_TOO_DEEP = "E0208";
        /// E0209: an assignment to something other than a binding or an element
        /// of one, such as `f() = 1;` or `a.b = 1;`.
        INVALID_ASSIGNMENT_TARGET = "E0209";
        /// E0210: `poof` outside the top level, or `use` outside the top level
        /// or after another statement.
        MISPLACED_DECLARATION = "E0210";
        /// E0211: `break` or `continue` outside a loop.
        LOOP_CONTROL_OUTSIDE_LOOP = "E0211";
        /// E0212: the same key twice in one map literal.
        DUPLICATE_MAP_KEY = "E0212";
        /// E0213: `?` after an expression, as in the ternary `c ? a : b` or
        /// optional chaining `a?.b`.
        TERNARY_OPERATOR = "E0213";
        /// E0214: an assignment where an expression is expected, such as
        /// `poo a = b = 1;` or `if x = 1 { }`.
        ASSIGNMENT_IN_EXPRESSION = "E0214";
        /// E0215: a name in a type annotation that is not a type, such as `foo`
        /// or `Int`.
        UNKNOWN_TYPE = "E0215";

        /// E0301: a read of, or assignment to, a name with no binding in scope.
        UNDECLARED_NAME = "E0301";
        /// E0302: a declaration of a name that already exists in the same scope.
        REDECLARED_NAME = "E0302";
        /// E0303: an assignment to a binding that is not `mut`, including a
        /// compound assignment and an assignment to an element or key.
        ASSIGN_TO_IMMUTABLE = "E0303";
        /// E0304: a mutating method call, such as `v.push(x)`, on a binding
        /// that is not `mut` or on an element of one.
        MUTATE_IMMUTABLE = "E0304";
        /// E0305: a function body that assigns to or changes a top-level binding.
        FUNCTION_CHANGES_TOP_LEVEL = "E0305";
        /// E0306: a type name such as `map` declared as a binding, parameter or function.
        TYPE_NAME_AS_NAME = "E0306";
        /// E0307: a `use` or path that names an unknown module or item.
        UNKNOWN_MODULE_ITEM = "E0307";
        /// E0308: a call to a named function with the wrong number of arguments.
        WRONG_ARITY = "E0308";
        /// E0309: a `map` type whose key type is not `str`.
        NON_STR_MAP_KEY = "E0309";

        /// E0401: an operator applied to operand types it does not accept, such as `1 + 1.0`.
        TYPE_MISMATCH = "E0401";
        /// E0402: integer arithmetic that overflows `int`.
        INTEGER_OVERFLOW = "E0402";
        /// E0403: integer division or remainder by zero.
        DIVISION_BY_ZERO = "E0403";
        /// E0404: an index or slice bound outside the vec or string.
        INDEX_OUT_OF_RANGE = "E0404";
        /// E0405: a map index with a key that does not exist.
        MISSING_KEY = "E0405";
        /// E0406: an index of the wrong type, or on a value that cannot be indexed.
        INVALID_INDEX = "E0406";
        /// E0407: an `if` or `while` condition, or a `&&` or `||` operand, that is not `bool`.
        CONDITION_NOT_BOOL = "E0407";
        /// E0408: a `for` loop over a value that is not a range, vec or map.
        NOT_ITERABLE = "E0408";
        /// E0409: a value that does not match its binding, parameter or return annotation.
        ANNOTATION_MISMATCH = "E0409";
        /// E0410: a function with a non-null return type that ends without `return`.
        MISSING_RETURN = "E0410";
        /// E0411: a call to a method that the receiver's type does not have.
        UNKNOWN_METHOD = "E0411";
        /// E0412: an invalid method argument: the wrong count, type or value,
        /// such as `.step(0)`.
        INVALID_ARGUMENT = "E0412";
        /// E0413: a method call on, or an index of, `null`.
        NULL_ACCESS = "E0413";
        /// E0414: a call of a value that is not a function.
        NOT_CALLABLE = "E0414";
        /// E0415: a call of a function value with the wrong number of arguments.
        DYNAMIC_ARITY = "E0415";
        /// E0416: a conversion that fails, such as `"x".to_int()` or `inf.to_int()`.
        CONVERSION_FAILED = "E0416";
        /// E0417: a read of a top-level binding before the script has initialized it.
        UNINITIALIZED = "E0417";
        /// E0418: the script called `fail(message)`.
        SCRIPT_FAILED = "E0418";
        /// E0419: a field access `a.b` without a call; PooLang values have no fields.
        FIELD_ACCESS = "E0419";
        /// E0420: a comparison of function values.
        FUNCTION_COMPARISON = "E0420";
        /// E0421: invalid JSON for `std::json::parse`, or a value `stringify` cannot encode.
        JSON_ERROR = "E0421";

        /// E0501: the run exceeded its step budget.
        STEP_LIMIT = "E0501";
        /// E0502: the run exceeded its call-depth budget.
        DEPTH_LIMIT = "E0502";
        /// E0503: the run exceeded its allocation budget.
        ALLOCATION_LIMIT = "E0503";
        /// E0504: the run passed its wall-clock deadline.
        DEADLINE = "E0504";
        /// E0505: the host interrupted the run.
        INTERRUPTED = "E0505";

        /// E0601: a use of a `tools::` function that the host has not granted.
        UNGRANTED_TOOL = "E0601";

        /// E0701: a host tool returned an error.
        TOOL_FAILED = "E0701";
        /// E0702: a host tool returned a value that is not valid JSON data.
        TOOL_BAD_VALUE = "E0702";

        /// E0801: a source of `u32::MAX` bytes (just under 4 GiB) or more,
        /// which `u32` spans cannot address.
        SOURCE_TOO_LARGE = "E0801";
        /// E0802: a script file that cannot be read.
        UNREADABLE_FILE = "E0802";
        /// E0803: a script file that is not valid UTF-8.
        INVALID_UTF8 = "E0803";
        /// E0804: invalid command-line usage, such as an unknown flag.
        BAD_USAGE = "E0804";
        /// E0805: the engine could not start a run, for example because the
        /// system refused to create the engine thread.
        ENGINE_UNAVAILABLE = "E0805";
        /// E0806: the engine stopped unexpectedly, which is a bug in PooLang.
        INTERNAL_ERROR = "E0806";
        /// E0807: the script's output could not be written, for example
        /// because the disk is full.
        OUTPUT_FAILED = "E0807";
    }

    // Fails the build if a code is not `E` followed by four digits in the
    // ranges E01 to E08, or if the codes are out of order or repeated.
    const _: () = assert!(super::is_valid_catalogue(ALL));
}

/// Whether every code is well formed and the codes are in strictly
/// increasing order, which also rules out duplicates. Runs at compile time on
/// `codes::ALL`.
const fn is_valid_catalogue(mut codes: &[Code]) -> bool {
    let mut previous = 0;
    while let [first, rest @ ..] = codes {
        if range_kind(first.0).is_none() || code_number(first.0) <= previous {
            return false;
        }
        previous = code_number(first.0);
        codes = rest;
    }
    true
}

/// The digits of a code as a number, such as 102 for `E0102`.
const fn code_number(code: &str) -> u32 {
    let mut value = 0;
    let mut bytes = code.as_bytes();
    while let [byte, rest @ ..] = bytes {
        if byte.is_ascii_digit() && value < 100_000 {
            value = value * 10 + (*byte - b'0') as u32;
        }
        bytes = rest;
    }
    value
}

/// An error report for the script author: what went wrong, where, and how to
/// fix it.
///
/// ```
/// use poo::diag::{codes, Diagnostic, Span};
///
/// let src = "poo s = \"abc";
/// let diagnostic = Diagnostic::new(codes::UNTERMINATED_STRING, "unterminated string literal")
///     .with_span(Span::new(8, 9))
///     .with_hint("close the string with `\"`");
///
/// assert_eq!(diagnostic.to_string(), "error[E0102]: unterminated string literal");
/// assert_eq!(
///     diagnostic.render(src, "script.poo"),
///     "error[E0102]: unterminated string literal\n \
///      --> script.poo:1:9\n  \
///      |\n\
///      1 | poo s = \"abc\n  \
///      |         ^\n  \
///      = hint: close the string with `\"`"
/// );
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub code: Code,
    /// What was found and what was expected, quoting the script's code.
    pub message: String,
    /// Where in the source; `None` only for host and I/O errors.
    pub span: Option<Span>,
    /// One actionable sentence that says how to fix the problem.
    pub hint: Option<String>,
}

impl Diagnostic {
    /// A diagnostic with no span and no hint.
    pub fn new(code: Code, message: impl Into<String>) -> Diagnostic {
        Diagnostic {
            code,
            message: message.into(),
            span: None,
            hint: None,
        }
    }

    /// Sets the span.
    pub fn with_span(mut self, span: Span) -> Diagnostic {
        self.span = Some(span);
        self
    }

    /// Sets the hint.
    pub fn with_hint(mut self, hint: impl Into<String>) -> Diagnostic {
        self.hint = Some(hint.into());
        self
    }

    /// The kind given by the code's range.
    pub fn kind(&self) -> Kind {
        self.code.kind()
    }

    /// The human-readable form, without a trailing newline:
    ///
    /// ```text
    /// error[E0102]: unterminated string literal
    ///  --> script.poo:3:9
    ///   |
    /// 3 | poo s = "abc
    ///   |         ^
    ///   = hint: close the string with `"`
    /// ```
    ///
    /// `src` is the source the span refers to and `path` names it. The carets
    /// cover the span on its first line, with at least one `^`. A line longer
    /// than 120 chars is cut to a window around the span, with `...` at each
    /// cut end. Without a span, the location and snippet lines are left out;
    /// without a hint, the hint line is.
    ///
    /// Control and bidirectional formatting characters in the message, hint
    /// and path are written as `\u{...}` escapes, and in the source line as
    /// control pictures (`␀`, `␛`) or `�`. Carets assume one terminal column
    /// per char, so they drift under wide (CJK or emoji) characters.
    pub fn render(&self, src: &str, path: &str) -> String {
        let mut out = self.to_string();
        let mut pad = String::from(" ");
        if let Some(span) = self.span {
            let index = LineIndex::new(src);
            let (line_number, column) = index.line_col(src, span.start);
            let gutter = line_number.to_string();
            pad = " ".repeat(gutter.len());
            let snippet = Snippet::new(src, &index, span);
            out.push_str(&format!(
                "\n{pad}--> {}:{line_number}:{column}",
                printable(path)
            ));
            out.push_str(&format!("\n{pad} |"));
            if snippet.text.is_empty() {
                out.push_str(&format!("\n{gutter} |"));
            } else {
                out.push_str(&format!("\n{gutter} | {}", snippet.text));
            }
            out.push_str(&format!(
                "\n{pad} | {}{}",
                snippet.indent,
                "^".repeat(snippet.carets)
            ));
        }
        if let Some(hint) = &self.hint {
            out.push_str(&format!("\n{pad} = hint: {}", printable(hint)));
        }
        out
    }

    /// The machine-readable form, one line of JSON in the
    /// `poo.diagnostic/v1` schema:
    ///
    /// ```text
    /// {"schema":"poo.diagnostic/v1","code":"E0102","kind":"lex","message":"...",
    ///  "span":{"line":1,"col":5,"end_line":1,"end_col":9},"hint":null}
    /// ```
    ///
    /// Lines and columns are 1-based, columns count chars, and `end_line` and
    /// `end_col` give the position just after the span. `span` and `hint` are
    /// `null` when absent. `src` is the source the span refers to. Control and
    /// bidirectional formatting characters are written as `\uXXXX` escapes.
    pub fn to_json(&self, src: &str) -> String {
        let mut out = String::from(r#"{"schema":"poo.diagnostic/v1","code":"#);
        push_json_string(&mut out, self.code.as_str());
        out.push_str(r#","kind":"#);
        push_json_string(&mut out, self.kind().as_str());
        out.push_str(r#","message":"#);
        push_json_string(&mut out, &self.message);
        out.push_str(r#","span":"#);
        match self.span {
            Some(span) => {
                let index = LineIndex::new(src);
                let (line, col) = index.line_col(src, span.start);
                let (end_line, end_col) = index.line_col(src, span.end.max(span.start));
                out.push_str(&format!(
                    r#"{{"line":{line},"col":{col},"end_line":{end_line},"end_col":{end_col}}}"#
                ));
            }
            None => out.push_str("null"),
        }
        out.push_str(r#","hint":"#);
        match &self.hint {
            Some(hint) => push_json_string(&mut out, hint),
            None => out.push_str("null"),
        }
        out.push('}');
        out
    }
}

/// One line: `error[E0102]: unterminated string literal`, with characters
/// that are unsafe to print escaped.
impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "error[{}]: {}", self.code, printable(&self.message))
    }
}

impl std::error::Error for Diagnostic {}

/// The source line under a span, prepared for [`Diagnostic::render`].
struct Snippet {
    /// The visible part of the line, with `...` where it was cut.
    text: String,
    /// What goes before the carets: spaces, or tabs under tabs.
    indent: String,
    /// The number of `^`, at least one.
    carets: usize,
}

impl Snippet {
    fn new(src: &str, index: &LineIndex, span: Span) -> Snippet {
        let start = clamp_offset(src, span.start);
        let end = clamp_offset(src, span.end.max(span.start));
        let line = index.line_of(start);
        let text_start = index.line_text_start(src, line).min(start);
        let text_end = index.line_text_end(src, line).max(text_start);
        let line_text = src.get(text_start..text_end).unwrap_or("");
        let before = src.get(text_start..start).unwrap_or("");

        let line_len = line_text.chars().count();
        let span_column = before.chars().count();
        let span_len = src
            .get(start..end.min(text_end).max(start))
            .map_or(0, |covered| covered.chars().count())
            .max(1);

        // Show the whole line if it fits; otherwise a window that starts a
        // little before the span.
        let (shown_from, shown_to) = if line_len <= SNIPPET_CHARS {
            (0, line_len)
        } else {
            let from = span_column
                .saturating_sub(SNIPPET_CHARS / 4)
                .min(line_len - SNIPPET_CHARS);
            (from, from + SNIPPET_CHARS)
        };
        let cut_start = shown_from > 0;
        let cut_end = shown_to < line_len;

        let mut text = String::new();
        let mut indent = String::new();
        if cut_start {
            text.push_str("...");
            indent.push_str("   ");
        }
        text.extend(
            line_text
                .chars()
                .skip(shown_from)
                .take(shown_to - shown_from)
                .map(visible_char),
        );
        if cut_end {
            text.push_str("...");
        }
        indent.extend(
            before
                .chars()
                .skip(shown_from)
                .map(|ch| if ch == '\t' { '\t' } else { ' ' }),
        );
        let carets = span_len.min(shown_to.saturating_sub(span_column)).max(1);
        Snippet {
            text,
            indent,
            carets,
        }
    }
}

/// Maps a character of a source snippet to one that is safe to print: C0
/// controls other than tab become their control pictures (`␀`, `␛`, …), DEL
/// becomes `␡`, and the other unsafe characters become `�`. Each character
/// maps to exactly one, so the carets stay aligned.
fn visible_char(ch: char) -> char {
    match ch {
        '\t' => '\t',
        '\u{0}'..='\u{1f}' => char::from_u32(0x2400 + u32::from(ch)).unwrap_or('\u{FFFD}'),
        '\u{7f}' => '\u{2421}',
        _ if is_unsafe_to_print(ch) => '\u{FFFD}',
        _ => ch,
    }
}

/// Appends `text` as a JSON string literal.
fn push_json_string(out: &mut String, text: &str) {
    out.push('"');
    for ch in text.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            '\u{8}' => out.push_str("\\b"),
            '\u{c}' => out.push_str("\\f"),
            // Control characters must be escaped in JSON. DEL, C1 controls and
            // bidirectional formatting characters are escaped so that printing
            // the JSON cannot drive a terminal, and U+2028 and U+2029 because
            // they end lines in JavaScript. All are in the BMP.
            _ if is_unsafe_to_print(ch) || ch == '\u{2028}' || ch == '\u{2029}' => {
                out.push_str(&format!("\\u{:04x}", u32::from(ch)));
            }
            _ => out.push(ch),
        }
    }
    out.push('"');
}
