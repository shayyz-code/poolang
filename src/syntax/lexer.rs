//! The v0.2 lexer (reference §1): turns source text into [`Token`]s.
//!
//! The lexer is one loop with no recursion, so no input can exhaust the stack.
//! It stops at the first error and returns it as a [`Diagnostic`] whose span
//! covers the offending text and whose message quotes it.

use super::token::{Token, TokenKind};
use crate::diag::{BOM, Diagnostic, Span, codes, is_unsafe_to_print, push_unicode_escape, to_u32};

/// The most chars of source text that a message quotes.
const QUOTE_CHARS: usize = 40;

/// The most chars of an unterminated string or comment that its message
/// quotes.
const OPENING_CHARS: usize = 20;

/// Slip operators (§1.10) and the hint for each. The hints for `++` and `--`
/// are built from the operand instead.
const SLIP_OPERATORS: [(&str, &str); 8] = [
    ("**", "use `std::math::pow(base, exponent)` for powers"),
    (
        "===",
        "write `==`; PooLang equality never converts between types",
    ),
    (
        "!==",
        "write `!=`; PooLang equality never converts between types",
    ),
    (
        "=>",
        "PooLang has no arrow functions; declare a named function with \
         `poof name(x: T) -> R { ... }`",
    ),
    ("<:", "bind and assign with `=`, such as `poo x = 1;`"),
    (
        ">>",
        "write a return type with `->`, such as `poof f() -> int { ... }`",
    ),
    (
        "..=",
        "ranges exclude their end; write `a..(b + 1)` to include `b`",
    ),
    (
        "...",
        "ranges are written `a..b`; PooLang has no `...` operator",
    ),
];

/// Typographic characters that models write in place of ASCII punctuation,
/// with the ASCII to write instead.
const TYPOGRAPHIC: [(char, &str); 12] = [
    ('\u{2192}', "->"),
    ('\u{2212}', "-"),
    ('\u{2264}', "<="),
    ('\u{2265}', ">="),
    ('\u{2260}', "!="),
    ('\u{d7}', "*"),
    ('\u{f7}', "/"),
    ('\u{2026}', ".."),
    ('\u{201c}', "\""),
    ('\u{201d}', "\""),
    ('\u{2018}', "'"),
    ('\u{2019}', "'"),
];

const VALID_ESCAPES: &str = "valid escapes are `\\n`, `\\t`, `\\r`, `\\\\`, `\\\"`, `\\'`, \
     `\\/`, `\\0`, `\\b`, `\\f`, `\\u{...}` and `\\uXXXX`; write `\\\\` for a literal backslash";

const BRACED_ESCAPE_HINT: &str =
    "write 1 to 6 hex digits between braces, such as `\\u{e9}` or `\\u{1F600}`";

/// Splits `src` into tokens. The last token is always [`TokenKind::Eof`],
/// with an empty span at the end of the input.
///
/// A leading byte-order mark is skipped. Spans are `u32` byte offsets into
/// `src`, so a source of `u32::MAX` bytes (just under 4 GiB) or more is
/// rejected with E0801 before lexing. Otherwise the first lexical error is
/// returned as a diagnostic: an E01xx code, or E0201 for a slip operator such
/// as `++`.
///
/// ```
/// use poo::syntax::{lex, TokenKind};
///
/// let tokens = lex("poo x = 1;").unwrap();
/// let kinds: Vec<TokenKind> = tokens.into_iter().map(|token| token.kind).collect();
/// assert_eq!(
///     kinds,
///     [
///         TokenKind::Poo,
///         TokenKind::Ident("x".to_string()),
///         TokenKind::Eq,
///         TokenKind::Int(1),
///         TokenKind::Semi,
///         TokenKind::Eof,
///     ]
/// );
///
/// let error = lex("x++;").unwrap_err();
/// assert_eq!(error.to_string(), "error[E0201]: `++` is not a PooLang operator");
/// ```
pub fn lex(src: &str) -> Result<Vec<Token>, Diagnostic> {
    check_size(src.len())?;
    Lexer {
        src,
        bytes: src.as_bytes(),
        pos: 0,
        tokens: Vec::new(),
    }
    .run()
}

/// E0801 if a source of `len` bytes is too large for `u32` spans.
fn check_size(len: usize) -> Result<(), Diagnostic> {
    if to_u32(len) < u32::MAX {
        return Ok(());
    }
    Err(Diagnostic::new(
        codes::SOURCE_TOO_LARGE,
        format!(
            "the source is {len} bytes, more than the {} bytes a script may have",
            u32::MAX - 1
        ),
    )
    .with_hint("split the work into smaller scripts"))
}

struct Lexer<'a> {
    src: &'a str,
    bytes: &'a [u8],
    /// Byte offset of the next unread character, always on a char boundary.
    pos: usize,
    tokens: Vec<Token>,
}

impl<'a> Lexer<'a> {
    fn run(mut self) -> Result<Vec<Token>, Diagnostic> {
        if self.src.starts_with(BOM) {
            self.pos = BOM.len_utf8();
        }
        loop {
            self.skip_trivia()?;
            let start = self.pos;
            let Some(byte) = self.peek() else {
                break;
            };
            let kind = match byte {
                b'a'..=b'z' | b'A'..=b'Z' | b'_' => self.identifier(start)?,
                b'0'..=b'9' => self.number(start)?,
                b'"' | b'\'' => self.string(start, char::from(byte))?,
                _ if byte.is_ascii() => self.punctuation(start, byte)?,
                _ => return Err(self.non_ascii(start)),
            };
            let span = self.span(start, self.pos);
            self.tokens.push(Token { kind, span });
        }
        let end = to_u32(self.src.len());
        self.tokens.push(Token {
            kind: TokenKind::Eof,
            span: Span::point(end),
        });
        Ok(self.tokens)
    }

    // -- Reading -----------------------------------------------------------

    fn peek(&self) -> Option<u8> {
        self.byte_at(self.pos)
    }

    fn byte_at(&self, at: usize) -> Option<u8> {
        self.bytes.get(at).copied()
    }

    fn char_at(&self, at: usize) -> Option<char> {
        self.src.get(at..)?.chars().next()
    }

    /// The source text from `start` to `end`, or `""` if that is not a valid
    /// range of `src`.
    fn text(&self, start: usize, end: usize) -> &'a str {
        self.src.get(start..end).unwrap_or("")
    }

    fn span(&self, start: usize, end: usize) -> Span {
        Span::new(to_u32(start), to_u32(end))
    }

    fn eat_while(&mut self, accept: impl Fn(u8) -> bool) {
        while self.peek().is_some_and(&accept) {
            self.pos += 1;
        }
    }

    /// Quotes the start of the unterminated string or comment at `start`:
    /// its first line, at most `OPENING_CHARS` chars, with `...` if more
    /// follows.
    fn opening(&self, start: usize) -> String {
        let rest = self.src.get(start..).unwrap_or("").trim_end();
        let first_line = rest.split(['\n', '\r']).next().unwrap_or("");
        let mut shown: String = first_line.chars().take(OPENING_CHARS).collect();
        if shown.len() < rest.len() {
            shown.push_str("...");
        }
        quote(&shown)
    }

    // -- Whitespace and comments -------------------------------------------

    /// Skips whitespace and comments (§1.1, §1.2).
    fn skip_trivia(&mut self) -> Result<(), Diagnostic> {
        loop {
            match (self.peek(), self.byte_at(self.pos + 1)) {
                (Some(b' ' | b'\t' | b'\r' | b'\n'), _) => self.pos += 1,
                (Some(b'/'), Some(b'/')) => {
                    let rest = self.bytes.get(self.pos..).unwrap_or_default();
                    let line_end = rest.iter().position(|&byte| byte == b'\n');
                    self.pos += line_end.unwrap_or(rest.len());
                }
                (Some(b'/'), Some(b'*')) => {
                    let start = self.pos;
                    let body = self.bytes.get(start + 2..).unwrap_or_default();
                    match body.windows(2).position(|pair| pair == b"*/") {
                        Some(close) => self.pos = start + 2 + close + 2,
                        None => {
                            return Err(Diagnostic::new(
                                codes::UNTERMINATED_BLOCK_COMMENT,
                                format!("unterminated block comment {}", self.opening(start)),
                            )
                            .with_span(self.span(start, start + 2))
                            .with_hint("close the comment with `*/`; block comments do not nest"));
                        }
                    }
                }
                _ => return Ok(()),
            }
        }
    }

    // -- Identifiers and keywords ------------------------------------------

    /// Reads an identifier or keyword (§1.3, §1.4).
    fn identifier(&mut self, start: usize) -> Result<TokenKind, Diagnostic> {
        self.eat_while(|byte| byte.is_ascii_alphanumeric() || byte == b'_');
        if let Some(next) = self.char_at(self.pos)
            && !next.is_ascii()
            && next.is_alphanumeric()
        {
            return Err(self.non_ascii_identifier(start, next));
        }
        let text = self.text(start, self.pos);
        Ok(TokenKind::keyword(text).unwrap_or_else(|| TokenKind::Ident(text.to_string())))
    }

    /// The error for a non-ASCII character outside a string or comment.
    fn non_ascii(&self, start: usize) -> Diagnostic {
        match self.char_at(start) {
            Some(ch) if ch.is_alphabetic() => self.non_ascii_identifier(start, ch),
            Some(ch) => self.unexpected_character(start, ch),
            None => Diagnostic::new(codes::UNEXPECTED_CHARACTER, "unexpected byte")
                .with_span(self.span(start, start + 1)),
        }
    }

    /// E0107 for the identifier-like word at `start`, which contains the
    /// non-ASCII letter `letter`.
    fn non_ascii_identifier(&self, start: usize, letter: char) -> Diagnostic {
        let rest = self.src.get(start..).unwrap_or("");
        let len: usize = rest
            .chars()
            .take_while(|&ch| is_word_char(ch))
            .map(char::len_utf8)
            .sum();
        let end = start + len;
        Diagnostic::new(
            codes::NON_ASCII_IDENTIFIER,
            format!(
                "identifier {} contains the non-ASCII character {}",
                quote(self.text(start, end)),
                quote(letter.encode_utf8(&mut [0; 4]))
            ),
        )
        .with_span(self.span(start, end))
        .with_hint("identifiers are ASCII only: use `a`-`z`, `A`-`Z`, `0`-`9` and `_`")
    }

    /// E0101 for `ch` at `start`.
    fn unexpected_character(&self, start: usize, ch: char) -> Diagnostic {
        let shown = quote(ch.encode_utf8(&mut [0; 4]));
        let message = if ch.is_ascii_graphic() {
            format!("unexpected character {shown}")
        } else {
            format!("unexpected character {shown} (U+{:04X})", u32::from(ch))
        };
        let diagnostic = Diagnostic::new(codes::UNEXPECTED_CHARACTER, message)
            .with_span(self.span(start, start + ch.len_utf8()));
        match character_hint(ch) {
            Some(hint) => diagnostic.with_hint(hint),
            None => diagnostic,
        }
    }

    // -- Numbers -------------------------------------------------------------

    /// Reads an integer or float literal (§1.7, §1.8).
    fn number(&mut self, start: usize) -> Result<TokenKind, Diagnostic> {
        let digit_or_separator = |byte: u8| byte.is_ascii_digit() || byte == b'_';
        self.eat_while(digit_or_separator);
        let int_end = self.pos;

        let mut is_float = false;
        let mut trailing_dot = false;
        if self.peek() == Some(b'.') {
            match self.byte_at(self.pos + 1) {
                Some(b'0'..=b'9') => {
                    self.pos += 1;
                    self.eat_while(digit_or_separator);
                    is_float = true;
                }
                // `1..5` is a range; `1.abs()` and `1._x` are member access.
                Some(byte) if byte == b'.' || byte == b'_' || byte.is_ascii_alphabetic() => {}
                _ => {
                    self.pos += 1;
                    trailing_dot = true;
                }
            }
        }

        // `e` followed by a letter is a suffix (`1else`), not an exponent.
        let mut exponent_digits = None;
        if !trailing_dot
            && matches!(self.peek(), Some(b'e' | b'E'))
            && !self
                .byte_at(self.pos + 1)
                .is_some_and(|byte| byte.is_ascii_alphabetic())
        {
            self.pos += 1;
            if matches!(self.peek(), Some(b'+' | b'-')) {
                self.pos += 1;
            }
            let digits_start = self.pos;
            self.eat_while(digit_or_separator);
            exponent_digits = Some(self.text(digits_start, self.pos));
            is_float = true;
        }

        // A suffix is any run of letters, digits and `_` right after the
        // number, including non-ASCII letters such as the `µ` of `10µs`.
        let number_end = self.pos;
        if !trailing_dot {
            while let Some(ch) = self.char_at(self.pos)
                && (ch.is_alphanumeric() || ch == '_')
            {
                self.pos += ch.len_utf8();
            }
        }
        let literal = self.text(start, self.pos);
        let number = self.text(start, number_end);
        let int_part = self.text(start, int_end);
        let suffix = self.text(number_end, self.pos);
        let span = self.span(start, self.pos);
        let malformed = |message: String, hint: String| {
            Diagnostic::new(codes::MALFORMED_NUMBER, message)
                .with_span(span)
                .with_hint(hint)
        };

        if int_part.starts_with('0') && int_part.bytes().filter(u8::is_ascii_digit).count() > 1 {
            return Err(malformed(
                format!("number literal {} has a leading zero", quote(literal)),
                format!(
                    "write {}; PooLang has no octal literals",
                    quote(&suggest_number(number))
                ),
            ));
        }
        if trailing_dot {
            return Err(malformed(
                format!(
                    "number literal {} needs a digit after the `.`",
                    quote(literal)
                ),
                format!(
                    "write {}",
                    quote(&format!("{}.0", suggest_number(int_part)))
                ),
            ));
        }
        if exponent_digits.is_some_and(|digits| !digits.bytes().any(|byte| byte.is_ascii_digit())) {
            return Err(malformed(
                format!(
                    "the exponent of number literal {} has no digits",
                    quote(number)
                ),
                "write digits after the `e`, such as `1e3` or `2.5e-4`".to_string(),
            ));
        }
        let suggestion = suggest_number(number);
        if suggestion != number {
            return Err(malformed(
                format!(
                    "number literal {} has a misplaced `_` separator",
                    quote(number)
                ),
                format!(
                    "`_` may only separate two digits: write {}",
                    quote(&suggestion)
                ),
            ));
        }
        if !suffix.is_empty() {
            return Err(Self::number_suffix(
                int_part, is_float, number, suffix, literal, span,
            ));
        }

        if is_float {
            let digits: String = number.chars().filter(|&ch| ch != '_').collect();
            return match digits.parse::<f64>() {
                Ok(value) if value.is_finite() => Ok(TokenKind::Float(value)),
                Ok(_) => Err(Diagnostic::new(
                    codes::NUMBER_OUT_OF_RANGE,
                    format!("float literal {} is too large for `float`", quote(number)),
                )
                .with_span(span)
                .with_hint("the largest finite `float` is `1.7976931348623157e308`")),
                Err(_) => Err(malformed(
                    format!("number literal {} is not a valid float", quote(number)),
                    "write a float such as `2.5` or `1e3`".to_string(),
                )),
            };
        }
        parse_decimal(number).map(TokenKind::Int).ok_or_else(|| {
            let digits: String = number.chars().filter(|&ch| ch != '_').collect();
            let hint = if digits == "9223372036854775808" {
                "the largest `int` is `9223372036854775807`; \
                 for `-9223372036854775808` use `std::math::INT_MIN`"
            } else {
                "the largest `int` is `9223372036854775807`; \
                 add `.0` to make it a float if an approximate value is enough"
            };
            Diagnostic::new(
                codes::NUMBER_OUT_OF_RANGE,
                format!("integer literal {} is too large for `int`", quote(number)),
            )
            .with_span(span)
            .with_hint(hint)
        })
    }

    /// E0106 for letters right after a number: `0x1F`, `1.0f`, `10px`.
    fn number_suffix(
        int_part: &str,
        is_float: bool,
        number: &str,
        suffix: &str,
        literal: &str,
        span: Span,
    ) -> Diagnostic {
        let radix = match suffix.as_bytes().first() {
            Some(b'x' | b'X') => Some(("hexadecimal", 16)),
            Some(b'o' | b'O') => Some(("octal", 8)),
            Some(b'b' | b'B') => Some(("binary", 2)),
            _ => None,
        };
        let (message, hint) = match radix {
            Some((name, radix)) if int_part == "0" && !is_float => {
                let digits = suffix.get(1..).unwrap_or("");
                let hint = match parse_radix(digits, radix) {
                    Some(value) => format!(
                        "write the decimal value `{value}`; PooLang number literals are decimal only"
                    ),
                    None => "write the value in decimal; PooLang number literals are decimal only"
                        .to_string(),
                };
                (
                    format!("{name} literal {} is not supported", quote(literal)),
                    hint,
                )
            }
            _ => (
                format!(
                    "number literal {} is followed by {}",
                    quote(number),
                    quote(suffix)
                ),
                format!(
                    "PooLang numbers have no type suffixes; write {}, \
                     or add an operator, e.g. {}",
                    quote(number),
                    quote(&format!("{number} * {suffix}"))
                ),
            ),
        };
        Diagnostic::new(codes::MALFORMED_NUMBER, message)
            .with_span(span)
            .with_hint(hint)
    }

    /// E0106 for a `.` directly followed by a digit, as in `.5` or `pair.0`.
    fn leading_dot(&mut self, start: usize) -> Diagnostic {
        self.pos = start + 1;
        self.eat_while(|byte| byte.is_ascii_digit() || byte == b'_');
        let literal = self.text(start, self.pos);
        let digits = suggest_number(self.text(start + 1, self.pos));
        let after_value = self.tokens.last().is_some_and(|token| {
            token.span.end == to_u32(start)
                && matches!(
                    token.kind,
                    TokenKind::Ident(_)
                        | TokenKind::Str(_)
                        | TokenKind::Int(_)
                        | TokenKind::Float(_)
                        | TokenKind::SelfValue
                        | TokenKind::RParen
                        | TokenKind::RBracket
                        | TokenKind::RBrace
                )
        });
        let diagnostic = if after_value {
            Diagnostic::new(
                codes::MALFORMED_NUMBER,
                format!("unexpected {} after a value", quote(literal)),
            )
            .with_hint(format!(
                "PooLang has no tuples or numbered fields; index a vec with `[{digits}]`"
            ))
        } else {
            Diagnostic::new(
                codes::MALFORMED_NUMBER,
                format!(
                    "number literal {} needs a digit before the `.`",
                    quote(literal)
                ),
            )
            .with_hint(format!(
                "write {}",
                quote(&suggest_number(&format!("0{literal}")))
            ))
        };
        diagnostic.with_span(self.span(start, self.pos))
    }

    // -- Strings -------------------------------------------------------------

    /// Reads a string literal that starts with `quote_char` (§1.9).
    fn string(&mut self, start: usize, quote_char: char) -> Result<TokenKind, Diagnostic> {
        self.pos = start + 1;
        let mut value = String::new();
        loop {
            // Copy the run of plain text up to the next quote, backslash or CR.
            let rest = self.bytes.get(self.pos..).unwrap_or_default();
            let run = rest
                .iter()
                .position(|&byte| char::from(byte) == quote_char || byte == b'\\' || byte == b'\r')
                .unwrap_or(rest.len());
            value.push_str(self.text(self.pos, self.pos + run));
            self.pos += run;

            match self.peek() {
                None => return Err(self.unterminated_string(start, quote_char)),
                Some(b'\\') => self.escape(start, quote_char, &mut value)?,
                Some(b'\r') => {
                    // `\r\n` in a string is a line break, stored as `\n`.
                    if self.byte_at(self.pos + 1) == Some(b'\n') {
                        self.pos += 2;
                        value.push('\n');
                    } else {
                        self.pos += 1;
                        value.push('\r');
                    }
                }
                Some(_) => {
                    self.pos += 1;
                    return Ok(TokenKind::Str(value));
                }
            }
        }
    }

    fn unterminated_string(&self, start: usize, quote_char: char) -> Diagnostic {
        Diagnostic::new(
            codes::UNTERMINATED_STRING,
            format!("unterminated string literal {}", self.opening(start)),
        )
        .with_span(self.span(start, start + 1))
        .with_hint(format!("close the string with `{quote_char}`"))
    }

    /// Reads the escape that starts with the backslash at `self.pos`.
    fn escape(
        &mut self,
        string_start: usize,
        quote_char: char,
        value: &mut String,
    ) -> Result<(), Diagnostic> {
        let start = self.pos;
        let Some(ch) = self.char_at(start + 1) else {
            return Err(self.unterminated_string(string_start, quote_char));
        };
        self.pos = start + 1 + ch.len_utf8();
        let unescaped = match ch {
            'n' => '\n',
            't' => '\t',
            'r' => '\r',
            '\\' => '\\',
            '"' => '"',
            '\'' => '\'',
            '/' => '/',
            '0' => '\0',
            'b' => '\u{8}',
            'f' => '\u{c}',
            'u' => return self.unicode_escape(start, string_start, quote_char, value),
            _ => return Err(self.invalid_escape(start, ch)),
        };
        value.push(unescaped);
        Ok(())
    }

    /// E0103 for the backslash at `start` followed by `ch`.
    fn invalid_escape(&self, start: usize, ch: char) -> Diagnostic {
        if ch == '\n' || ch == '\r' {
            return Diagnostic::new(
                codes::INVALID_ESCAPE,
                "a backslash before a line break is not a valid escape",
            )
            .with_span(self.span(start, start + 1))
            .with_hint("strings may span lines, so remove the `\\`; write `\\n` for a newline");
        }
        if ch == 'x' {
            let hex_end = (start + 2..start + 4)
                .take_while(|&at| {
                    self.byte_at(at)
                        .is_some_and(|byte| byte.is_ascii_hexdigit())
                })
                .last()
                .map_or(start + 2, |at| at + 1);
            let digits = self.text(start + 2, hex_end);
            if digits.len() == 2 {
                return Diagnostic::new(
                    codes::INVALID_ESCAPE,
                    format!(
                        "invalid escape {} in a string literal",
                        quote(self.text(start, hex_end))
                    ),
                )
                .with_span(self.span(start, hex_end))
                .with_hint(format!(
                    "PooLang has no `\\x` escapes; write `\\u{{{digits}}}`"
                ));
            }
        }
        Diagnostic::new(
            codes::INVALID_ESCAPE,
            format!(
                "invalid escape {} in a string literal",
                quote(self.text(start, self.pos))
            ),
        )
        .with_span(self.span(start, self.pos))
        .with_hint(VALID_ESCAPES)
    }

    /// Reads a `\u{X…}` or `\uXXXX` escape. `start` is the backslash and
    /// `self.pos` is just after the `u`.
    fn unicode_escape(
        &mut self,
        start: usize,
        string_start: usize,
        quote_char: char,
        value: &mut String,
    ) -> Result<(), Diagnostic> {
        if self.peek() == Some(b'{') {
            self.pos += 1;
            let digits_start = self.pos;
            self.eat_while(|byte| byte.is_ascii_hexdigit());
            let digits = self.text(digits_start, self.pos);
            match self.char_at(self.pos) {
                None => return Err(self.unterminated_string(string_start, quote_char)),
                Some('}') => self.pos += 1,
                Some(other) => {
                    let end = self.pos + other.len_utf8();
                    return Err(self.unicode_error(
                        start,
                        end,
                        format!(
                            "invalid Unicode escape {}: expected 1 to 6 hex digits and then `}}`",
                            quote(self.text(start, end))
                        ),
                        BRACED_ESCAPE_HINT,
                    ));
                }
            }
            let escape = quote(self.text(start, self.pos));
            if digits.is_empty() || digits.len() > 6 {
                return Err(self.unicode_error(
                    start,
                    self.pos,
                    format!("Unicode escape {escape} must have 1 to 6 hex digits"),
                    BRACED_ESCAPE_HINT,
                ));
            }
            let code = parse_radix(digits, 16).unwrap_or(i64::MAX);
            if (0xD800..=0xDFFF).contains(&code) {
                return Err(self.unicode_error(
                    start,
                    self.pos,
                    format!("Unicode escape {escape} is a UTF-16 surrogate, not a character"),
                    "write the character's own code point instead of a surrogate, \
                     such as `\\u{1F600}`",
                ));
            }
            return match u32::try_from(code).ok().and_then(char::from_u32) {
                Some(ch) => {
                    value.push(ch);
                    Ok(())
                }
                None => Err(self.unicode_error(
                    start,
                    self.pos,
                    format!("Unicode escape {escape} is above U+10FFFF, the largest code point"),
                    "use a code point from `\\u{0}` to `\\u{10FFFF}`",
                )),
            };
        }

        // The JSON form: exactly four hex digits.
        let digits_start = self.pos;
        while self.pos < digits_start + 4
            && self.peek().is_some_and(|byte| byte.is_ascii_hexdigit())
        {
            self.pos += 1;
        }
        let digits = self.text(digits_start, self.pos);
        let escape = quote(self.text(start, self.pos));
        if digits.len() < 4 {
            if self.peek().is_none() {
                return Err(self.unterminated_string(string_start, quote_char));
            }
            let hint = if digits.is_empty() {
                "write 4 hex digits, such as `\\u00e9`, or braces, such as `\\u{e9}`".to_string()
            } else {
                format!("write `\\u{{{digits}}}` or pad it to 4 digits: `\\u{digits:0>4}`")
            };
            return Err(self.unicode_error(
                start,
                self.pos,
                format!("Unicode escape {escape} needs exactly 4 hex digits"),
                &hint,
            ));
        }
        let code = parse_radix(digits, 16).unwrap_or(0);
        if (0xDC00..=0xDFFF).contains(&code) {
            return Err(self.unicode_error(
                start,
                self.pos,
                format!(
                    "Unicode escape {escape} is a low surrogate with no high surrogate before it"
                ),
                "a surrogate pair is a high surrogate `\\uD800`-`\\uDBFF` followed by a low one; \
                 or write the character as `\\u{...}`, such as `\\u{1F600}`",
            ));
        }
        let code = if (0xD800..=0xDBFF).contains(&code) {
            let Some(low) = self.low_surrogate_at(self.pos) else {
                return Err(self.unicode_error(
                    start,
                    self.pos,
                    format!(
                        "Unicode escape {escape} is a high surrogate with no low surrogate after it"
                    ),
                    "follow it with a low surrogate `\\uDC00`-`\\uDFFF`, \
                     or write the character as `\\u{...}`, such as `\\u{1F600}`",
                ));
            };
            self.pos += 6;
            0x1_0000 + ((code - 0xD800) << 10) + (low - 0xDC00)
        } else {
            code
        };
        match u32::try_from(code).ok().and_then(char::from_u32) {
            Some(ch) => {
                value.push(ch);
                Ok(())
            }
            None => Err(self.unicode_error(
                start,
                self.pos,
                format!("Unicode escape {escape} is not a valid character"),
                BRACED_ESCAPE_HINT,
            )),
        }
    }

    /// The value of a `\uDC00`-`\uDFFF` escape at `at`, if there is one.
    fn low_surrogate_at(&self, at: usize) -> Option<i64> {
        if self.byte_at(at)? != b'\\' || self.byte_at(at + 1)? != b'u' {
            return None;
        }
        let digits = self.src.get(at + 2..at + 6)?;
        if !digits.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return None;
        }
        parse_radix(digits, 16).filter(|code| (0xDC00..=0xDFFF).contains(code))
    }

    fn unicode_error(&self, start: usize, end: usize, message: String, hint: &str) -> Diagnostic {
        Diagnostic::new(codes::INVALID_UNICODE_ESCAPE, message)
            .with_span(self.span(start, end))
            .with_hint(hint)
    }

    // -- Punctuation ---------------------------------------------------------

    /// Reads punctuation by longest match, rejecting slip operators (§1.10).
    fn punctuation(&mut self, start: usize, byte: u8) -> Result<TokenKind, Diagnostic> {
        use TokenKind as T;
        let next = self.byte_at(start + 1);
        let third = self.byte_at(start + 2);
        let (kind, len) = match (byte, next, third) {
            (b'(', ..) => (T::LParen, 1),
            (b')', ..) => (T::RParen, 1),
            (b'[', ..) => (T::LBracket, 1),
            (b']', ..) => (T::RBracket, 1),
            (b'{', ..) => (T::LBrace, 1),
            (b'}', ..) => (T::RBrace, 1),
            (b',', ..) => (T::Comma, 1),
            (b';', ..) => (T::Semi, 1),
            (b':', Some(b':'), _) => (T::ColonColon, 2),
            (b':', ..) => (T::Colon, 1),
            (b'?', Some(b'?'), _) => (T::QuestionQuestion, 2),
            (b'?', ..) => (T::Question, 1),
            (b'.', Some(b'.'), Some(b'.')) => return Err(self.slip_operator(start, "...")),
            (b'.', Some(b'.'), Some(b'=')) => return Err(self.slip_operator(start, "..=")),
            (b'.', Some(b'.'), _) => (T::DotDot, 2),
            (b'.', Some(b'0'..=b'9'), _) => return Err(self.leading_dot(start)),
            (b'.', ..) => (T::Dot, 1),
            (b'-', Some(b'>'), _) => (T::Arrow, 2),
            (b'-', Some(b'='), _) => (T::MinusEq, 2),
            (b'-', Some(b'-'), _) => return Err(self.slip_operator(start, "--")),
            (b'-', ..) => (T::Minus, 1),
            (b'+', Some(b'='), _) => (T::PlusEq, 2),
            (b'+', Some(b'+'), _) => return Err(self.slip_operator(start, "++")),
            (b'+', ..) => (T::Plus, 1),
            (b'*', Some(b'='), _) => (T::StarEq, 2),
            (b'*', Some(b'*'), _) => return Err(self.slip_operator(start, "**")),
            (b'*', ..) => (T::Star, 1),
            (b'/', Some(b'='), _) => (T::SlashEq, 2),
            (b'/', ..) => (T::Slash, 1),
            (b'%', Some(b'='), _) => (T::PercentEq, 2),
            (b'%', ..) => (T::Percent, 1),
            (b'!', Some(b'='), Some(b'=')) => return Err(self.slip_operator(start, "!==")),
            (b'!', Some(b'='), _) => (T::BangEq, 2),
            (b'!', ..) => (T::Bang, 1),
            (b'=', Some(b'='), Some(b'=')) => return Err(self.slip_operator(start, "===")),
            (b'=', Some(b'='), _) => (T::EqEq, 2),
            (b'=', Some(b'>'), _) => return Err(self.slip_operator(start, "=>")),
            (b'=', ..) => (T::Eq, 1),
            (b'<', Some(b':'), _) => return Err(self.slip_operator(start, "<:")),
            (b'<', Some(b'='), _) => (T::LtEq, 2),
            (b'<', ..) => (T::Lt, 1),
            (b'>', Some(b'>'), _) => return Err(self.slip_operator(start, ">>")),
            (b'>', Some(b'='), _) => (T::GtEq, 2),
            (b'>', ..) => (T::Gt, 1),
            (b'&', Some(b'&'), _) => (T::AndAnd, 2),
            (b'|', Some(b'|'), _) => (T::OrOr, 2),
            _ => return Err(self.unexpected_character(start, char::from(byte))),
        };
        self.pos = start + len;
        Ok(kind)
    }

    /// E0201 for the slip operator `token` at `start`.
    fn slip_operator(&self, start: usize, token: &str) -> Diagnostic {
        let end = start + token.len();
        let hint = match token {
            "++" => Some(format!(
                "write `{} += 1;` to add one",
                self.operand(start, end)
            )),
            "--" => Some(format!(
                "write `{} -= 1;` to subtract one",
                self.operand(start, end)
            )),
            _ => SLIP_OPERATORS
                .iter()
                .find(|(slip, _)| *slip == token)
                .map(|(_, hint)| (*hint).to_string()),
        };
        let diagnostic = Diagnostic::new(
            codes::SLIP_OPERATOR,
            format!("`{token}` is not a PooLang operator"),
        )
        .with_span(self.span(start, end));
        match hint {
            Some(hint) => diagnostic.with_hint(hint),
            None => diagnostic,
        }
    }

    /// The name that `++` or `--` at `start..end` applies to: the identifier
    /// just before it (`count++`) or just after it (`++count`), else `x`.
    fn operand(&self, start: usize, end: usize) -> String {
        if let Some(Token {
            kind: TokenKind::Ident(name),
            span,
        }) = self.tokens.last()
            && span.end == to_u32(start)
        {
            return short_name(name);
        }
        let after = self.src.get(end..).unwrap_or("");
        let len = after
            .bytes()
            .take_while(|byte| byte.is_ascii_alphanumeric() || *byte == b'_')
            .count();
        match after.get(..len) {
            Some(name)
                if name.starts_with(|ch: char| ch.is_ascii_alphabetic() || ch == '_')
                    && TokenKind::keyword(name).is_none() =>
            {
                short_name(name)
            }
            _ => "x".to_string(),
        }
    }
}

/// `name`, or `x` if it is too long to repeat in a hint.
fn short_name(name: &str) -> String {
    if name.len() <= QUOTE_CHARS {
        name.to_string()
    } else {
        "x".to_string()
    }
}

/// Parses decimal digits with `_` separators, or `None` on overflow.
fn parse_decimal(text: &str) -> Option<i64> {
    parse_radix(text, 10)
}

/// Parses `text` in `radix`, skipping `_`. `None` if it is empty, has a digit
/// that is not valid in `radix`, or does not fit in `i64`.
fn parse_radix(text: &str, radix: u32) -> Option<i64> {
    let mut digits = text.chars().filter(|&ch| ch != '_').peekable();
    digits.peek()?;
    digits.try_fold(0_i64, |value, ch| {
        let digit = i64::from(ch.to_digit(radix)?);
        value.checked_mul(i64::from(radix))?.checked_add(digit)
    })
}

/// `number` with leading zeros removed and every `_` that is not between two
/// digits dropped: the literal the author most likely meant.
fn suggest_number(number: &str) -> String {
    let int_len = number
        .find(|ch: char| !(ch.is_ascii_digit() || ch == '_'))
        .unwrap_or(number.len());
    let (int_part, rest) = number.split_at_checked(int_len).unwrap_or((number, ""));
    let trimmed = int_part.trim_start_matches(['0', '_']);
    let int_part = if trimmed.is_empty() && !int_part.is_empty() {
        "0"
    } else {
        trimmed
    };

    let mut out = String::with_capacity(number.len());
    let mut previous = None;
    let mut chars = int_part.chars().chain(rest.chars()).peekable();
    while let Some(ch) = chars.next() {
        let separates_digits = previous.is_some_and(|prev: char| prev.is_ascii_digit())
            && chars.peek().is_some_and(char::is_ascii_digit);
        if ch == '_' && !separates_digits {
            continue;
        }
        out.push(ch);
        previous = Some(ch);
    }
    out
}

/// A character that is part of an identifier-like word, for the span of
/// E0107: ASCII identifier characters and visible non-ASCII characters.
fn is_word_char(ch: char) -> bool {
    ch.is_ascii_alphanumeric() || ch == '_' || (!ch.is_ascii() && !is_invisible(ch))
}

/// Characters that are unsafe to print, whitespace other than space, and
/// zero-width characters: anything a reader could not see in a message.
fn is_invisible(ch: char) -> bool {
    is_unsafe_to_print(ch)
        || ch.is_control()
        || (ch.is_whitespace() && ch != ' ')
        || matches!(
            ch,
            '\u{ad}' | '\u{200b}'..='\u{200d}' | '\u{2028}' | '\u{2029}' | '\u{2060}'..='\u{2064}' | BOM
        )
}

/// Quotes source text for a message: in backticks, with invisible
/// characters escaped and anything after `QUOTE_CHARS` chars elided.
pub(super) fn quote(text: &str) -> String {
    let mut shown = String::new();
    for (count, ch) in text.chars().enumerate() {
        if count == QUOTE_CHARS {
            shown.push_str("...");
            break;
        }
        match ch {
            '\0' => shown.push_str("\\0"),
            '\t' => shown.push_str("\\t"),
            '\n' => shown.push_str("\\n"),
            '\r' => shown.push_str("\\r"),
            _ if is_invisible(ch) => push_unicode_escape(&mut shown, ch),
            _ => shown.push(ch),
        }
    }
    if shown.contains('`') {
        format!("`` {shown} ``")
    } else {
        format!("`{shown}`")
    }
}

/// A fix for a character that cannot start a token, if there is a likely one.
fn character_hint(ch: char) -> Option<String> {
    if let Some((_, ascii)) = TYPOGRAPHIC
        .iter()
        .find(|(typographic, _)| *typographic == ch)
    {
        return Some(format!("write the ASCII `{ascii}` instead"));
    }
    let hint = match ch {
        '#' => "comments start with `//`, or use `/* ... */`",
        '&' => "write `&&` for logical and; PooLang has no bitwise operators",
        '|' => "write `||` for logical or; PooLang has no bitwise operators",
        '~' => "write `!` for logical not; PooLang has no bitwise operators",
        '^' => "PooLang has no bitwise operators; use `std::math::pow` for powers",
        '`' => "write strings with `\"` or `'`; there are no template literals",
        '\\' => "a backslash is only valid inside a string literal",
        BOM => "a byte-order mark is only allowed at the very start of the file; remove it",
        _ if ch.is_whitespace() => {
            "only space, tab, CR and LF count as whitespace; replace it with a plain space"
        }
        _ if is_invisible(ch) => "remove this invisible character",
        _ => return None,
    };
    Some(hint.to_string())
}

#[cfg(test)]
mod tests {
    use super::check_size;
    use crate::diag::codes;

    // `lex` cannot be called with 4 GiB in a test, so the limit is checked on
    // lengths.
    #[test]
    fn spec_lexer_e0801_rejects_a_source_of_u32_max_bytes() {
        let limit = usize::try_from(u32::MAX).unwrap_or(usize::MAX);

        assert_eq!(check_size(limit - 1), Ok(()));
        for len in [limit, usize::MAX] {
            let error = check_size(len).err();
            assert_eq!(
                error.as_ref().map(|error| error.code),
                Some(codes::SOURCE_TOO_LARGE)
            );
            assert_eq!(error.as_ref().and_then(|error| error.span), None);
            assert!(
                error
                    .as_ref()
                    .is_some_and(|error| error.message.contains("4294967294 bytes")),
                "{error:?}"
            );
        }
    }
}
