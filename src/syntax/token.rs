//! Tokens produced by the v0.2 lexer.

use crate::diag::Span;

/// A token and the source text it covers.
#[derive(Debug, Clone, PartialEq)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

/// Every kind of v0.2 token (reference §1.3–§1.10).
///
/// Slip words such as `let` and `elif` are plain [`TokenKind::Ident`]s; the
/// parser reports them. Slip operators such as `++` never become tokens.
#[derive(Debug, Clone, PartialEq)]
pub enum TokenKind {
    /// An ASCII identifier, such as `total` or `_`.
    Ident(String),
    /// An integer literal. A leading `-` is a separate [`TokenKind::Minus`].
    Int(i64),
    /// A float literal, such as `2.5` or `1e3`.
    Float(f64),
    /// A string literal's value, with escapes already applied.
    Str(String),

    // Keywords
    Poo,
    Poof,
    Mut,
    If,
    Else,
    While,
    For,
    In,
    Break,
    Continue,
    Return,
    Use,
    Struct,
    Impl,
    /// `self`
    SelfValue,
    /// `Self`
    SelfType,
    True,
    False,
    Null,

    // Punctuation
    /// `(`
    LParen,
    /// `)`
    RParen,
    /// `[`
    LBracket,
    /// `]`
    RBracket,
    /// `{`
    LBrace,
    /// `}`
    RBrace,
    /// `,`
    Comma,
    /// `;`
    Semi,
    /// `:`
    Colon,
    /// `::`
    ColonColon,
    /// `.`
    Dot,
    /// `..`
    DotDot,
    /// `->`
    Arrow,
    /// `?`
    Question,
    /// `=`
    Eq,
    /// `+=`
    PlusEq,
    /// `-=`
    MinusEq,
    /// `*=`
    StarEq,
    /// `/=`
    SlashEq,
    /// `%=`
    PercentEq,
    /// `+`
    Plus,
    /// `-`
    Minus,
    /// `*`
    Star,
    /// `/`
    Slash,
    /// `%`
    Percent,
    /// `!`
    Bang,
    /// `&&`
    AndAnd,
    /// `||`
    OrOr,
    /// `??`
    QuestionQuestion,
    /// `==`
    EqEq,
    /// `!=`
    BangEq,
    /// `<`
    Lt,
    /// `<=`
    LtEq,
    /// `>`
    Gt,
    /// `>=`
    GtEq,

    /// The end of the input: always the last token, with an empty span at the
    /// end of the source.
    Eof,
}

/// The most chars of an identifier or string that [`TokenKind::describe`]
/// quotes.
const DESCRIBE_CHARS: usize = 32;

impl TokenKind {
    /// How a message names this token, such as "`;`", "keyword `poof`",
    /// "identifier `foo`", "integer `42`", "string \"hi\"" or "end of input".
    /// Identifiers and strings longer than 32 chars are cut, with `...`.
    pub fn describe(&self) -> String {
        match self {
            TokenKind::Ident(name) => {
                let shown: String = name.chars().take(DESCRIBE_CHARS).collect();
                if shown.len() < name.len() {
                    format!("identifier `{shown}...`")
                } else {
                    format!("identifier `{shown}`")
                }
            }
            TokenKind::Int(value) => format!("integer `{value}`"),
            TokenKind::Float(value) => format!("float `{value:?}`"),
            TokenKind::Str(value) => {
                let shown: String = value.chars().take(DESCRIBE_CHARS).collect();
                if shown.len() < value.len() {
                    format!("string {shown:?}...")
                } else {
                    format!("string {shown:?}")
                }
            }
            TokenKind::Eof => "end of input".to_string(),
            other => match other.spelling() {
                Spelling::Keyword(word) => format!("keyword `{word}`"),
                Spelling::Punctuation(symbol) => format!("`{symbol}`"),
                Spelling::Varies => "a token".to_string(),
            },
        }
    }

    /// The keyword that `text` spells, if any.
    pub(crate) fn keyword(text: &str) -> Option<TokenKind> {
        let kind = match text {
            "poo" => TokenKind::Poo,
            "poof" => TokenKind::Poof,
            "mut" => TokenKind::Mut,
            "if" => TokenKind::If,
            "else" => TokenKind::Else,
            "while" => TokenKind::While,
            "for" => TokenKind::For,
            "in" => TokenKind::In,
            "break" => TokenKind::Break,
            "continue" => TokenKind::Continue,
            "return" => TokenKind::Return,
            "use" => TokenKind::Use,
            "struct" => TokenKind::Struct,
            "impl" => TokenKind::Impl,
            "self" => TokenKind::SelfValue,
            "Self" => TokenKind::SelfType,
            "true" => TokenKind::True,
            "false" => TokenKind::False,
            "null" => TokenKind::Null,
            _ => return None,
        };
        Some(kind)
    }

    /// The spelling of a keyword token, such as `"poof"`, or `None` for any
    /// other token.
    pub(crate) fn keyword_text(&self) -> Option<&'static str> {
        match self.spelling() {
            Spelling::Keyword(word) => Some(word),
            Spelling::Punctuation(_) | Spelling::Varies => None,
        }
    }

    /// How the token is spelled in source. The match is exhaustive, so a new
    /// token kind must be classified here.
    fn spelling(&self) -> Spelling {
        match self {
            TokenKind::Ident(_)
            | TokenKind::Int(_)
            | TokenKind::Float(_)
            | TokenKind::Str(_)
            | TokenKind::Eof => Spelling::Varies,
            TokenKind::Poo => Spelling::Keyword("poo"),
            TokenKind::Poof => Spelling::Keyword("poof"),
            TokenKind::Mut => Spelling::Keyword("mut"),
            TokenKind::If => Spelling::Keyword("if"),
            TokenKind::Else => Spelling::Keyword("else"),
            TokenKind::While => Spelling::Keyword("while"),
            TokenKind::For => Spelling::Keyword("for"),
            TokenKind::In => Spelling::Keyword("in"),
            TokenKind::Break => Spelling::Keyword("break"),
            TokenKind::Continue => Spelling::Keyword("continue"),
            TokenKind::Return => Spelling::Keyword("return"),
            TokenKind::Use => Spelling::Keyword("use"),
            TokenKind::Struct => Spelling::Keyword("struct"),
            TokenKind::Impl => Spelling::Keyword("impl"),
            TokenKind::SelfValue => Spelling::Keyword("self"),
            TokenKind::SelfType => Spelling::Keyword("Self"),
            TokenKind::True => Spelling::Keyword("true"),
            TokenKind::False => Spelling::Keyword("false"),
            TokenKind::Null => Spelling::Keyword("null"),
            TokenKind::LParen => Spelling::Punctuation("("),
            TokenKind::RParen => Spelling::Punctuation(")"),
            TokenKind::LBracket => Spelling::Punctuation("["),
            TokenKind::RBracket => Spelling::Punctuation("]"),
            TokenKind::LBrace => Spelling::Punctuation("{"),
            TokenKind::RBrace => Spelling::Punctuation("}"),
            TokenKind::Comma => Spelling::Punctuation(","),
            TokenKind::Semi => Spelling::Punctuation(";"),
            TokenKind::Colon => Spelling::Punctuation(":"),
            TokenKind::ColonColon => Spelling::Punctuation("::"),
            TokenKind::Dot => Spelling::Punctuation("."),
            TokenKind::DotDot => Spelling::Punctuation(".."),
            TokenKind::Arrow => Spelling::Punctuation("->"),
            TokenKind::Question => Spelling::Punctuation("?"),
            TokenKind::Eq => Spelling::Punctuation("="),
            TokenKind::PlusEq => Spelling::Punctuation("+="),
            TokenKind::MinusEq => Spelling::Punctuation("-="),
            TokenKind::StarEq => Spelling::Punctuation("*="),
            TokenKind::SlashEq => Spelling::Punctuation("/="),
            TokenKind::PercentEq => Spelling::Punctuation("%="),
            TokenKind::Plus => Spelling::Punctuation("+"),
            TokenKind::Minus => Spelling::Punctuation("-"),
            TokenKind::Star => Spelling::Punctuation("*"),
            TokenKind::Slash => Spelling::Punctuation("/"),
            TokenKind::Percent => Spelling::Punctuation("%"),
            TokenKind::Bang => Spelling::Punctuation("!"),
            TokenKind::AndAnd => Spelling::Punctuation("&&"),
            TokenKind::OrOr => Spelling::Punctuation("||"),
            TokenKind::QuestionQuestion => Spelling::Punctuation("??"),
            TokenKind::EqEq => Spelling::Punctuation("=="),
            TokenKind::BangEq => Spelling::Punctuation("!="),
            TokenKind::Lt => Spelling::Punctuation("<"),
            TokenKind::LtEq => Spelling::Punctuation("<="),
            TokenKind::Gt => Spelling::Punctuation(">"),
            TokenKind::GtEq => Spelling::Punctuation(">="),
        }
    }
}

/// The source spelling of a token kind.
enum Spelling {
    Keyword(&'static str),
    Punctuation(&'static str),
    /// Identifiers, literals and the end of input.
    Varies,
}
