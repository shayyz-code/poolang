//! The v0.2 parser (reference §3–§9): turns source text into a [`Program`].
//!
//! Statements are parsed by recursive descent. Binary operators use the
//! precedence levels of §4.1 with an explicit operator stack, so a long
//! chain such as `a + b + c + ...` does not recurse. The parser stops at the
//! first error and returns it as a [`Diagnostic`]: an E02xx code from the
//! parser, or the lexer's E01xx or E0201.
//!
//! # Nesting
//!
//! Untrusted input must not exhaust the stack, neither here nor in a later
//! pass that walks the tree recursively. Each block, `else if`, unary
//! operator, type parameter list, and sub-expression in parentheses,
//! brackets, a map value or an argument list opens one level of nesting.
//! Each operator, call, index or method applied to an expression makes its
//! tree one level taller. When the open levels plus the height of the tree
//! being built exceed [`MAX_NESTING`], the parser reports E0208 instead of
//! going deeper, so its recursion and the depth of the tree are bounded.

use super::ast::{
    AssignOp, BinOp, Block, Else, Expr, ExprKind, FnDecl, Ident, MapKey, Param, Place, Program,
    Stmt, StmtKind, Type, TypeKind, UnOp, UseDecl,
};
use super::lexer::{lex, quote};
use super::token::{Token, TokenKind};
use crate::diag::{Diagnostic, LineIndex, Span, codes};
use std::collections::HashSet;

/// The deepest nesting the parser accepts, counting open blocks, brackets
/// and unary operators plus the height of operator and postfix chains. See
/// the module documentation.
pub const MAX_NESTING: u32 = 128;

/// Parses a whole script into a [`Program`].
///
/// The source is lexed first, so a lexical error is returned as is. Spans in
/// the tree and in a diagnostic are byte offsets into `src`.
///
/// ```
/// use poo::syntax::parse;
///
/// let program = parse("poo x = 1 + 2 * 3;").unwrap();
/// assert_eq!(program.sexpr(), "(poo x (+ 1 (* 2 3)))");
///
/// let error = parse("poo x = 1").unwrap_err();
/// assert_eq!(error.to_string(), "error[E0203]: expected `;` after statement");
/// assert_eq!(error.hint.as_deref(), Some("add `;`"));
/// ```
pub fn parse(src: &str) -> Result<Program, Diagnostic> {
    let tokens = lex(src)?;
    Parser::new(src, tokens).program().map_err(|error| *error)
}

/// Parser results box the diagnostic, which keeps every `Result` small and
/// the parser's stack frames with it.
type PResult<T> = Result<T, Box<Diagnostic>>;

fn fail<T>(error: Diagnostic) -> PResult<T> {
    Err(Box::new(error))
}

const BINDING_HINT: &str = "write `poo x = ...;` (add `mut` to reassign: `poo mut x = ...;`)";
const FUNCTION_HINT: &str = "declare functions with `poof name(a: T) -> R { ... }`";
const EXCEPTION_HINT: &str = "v0.2 has no exceptions; use `fail(\"message\")` to abort";

/// Slip words (§1.5) and their hints.
const SLIP_WORDS: [(&str, &str); 32] = [
    ("let", BINDING_HINT),
    ("var", BINDING_HINT),
    ("const", BINDING_HINT),
    ("fn", FUNCTION_HINT),
    ("def", FUNCTION_HINT),
    ("func", FUNCTION_HINT),
    ("function", FUNCTION_HINT),
    ("lambda", FUNCTION_HINT),
    ("elif", "write `else if`"),
    ("and", "use `&&`"),
    ("or", "use `||`"),
    ("not", "use `!`"),
    ("None", "use `null`"),
    ("nil", "use `null`"),
    ("undefined", "use `null`"),
    ("True", "use `true` / `false`"),
    ("False", "use `true` / `false`"),
    (
        "class",
        "v0.2 has no classes; use a map such as `{x: 1.0, y: 2.0}`",
    ),
    ("import", "write `use std::module::{a, b};`"),
    ("from", "write `use std::module::{a, b};`"),
    ("match", "use `if` / `else if` chains"),
    ("switch", "use `if` / `else if` chains"),
    ("loop", "write `while true { ... }`"),
    ("try", EXCEPTION_HINT),
    ("catch", EXCEPTION_HINT),
    ("throw", EXCEPTION_HINT),
    ("raise", EXCEPTION_HINT),
    ("pub", "v0.2 has no visibility modifiers; remove `pub`"),
    ("trait", "v0.2 has no traits or inheritance"),
    ("inherits", "v0.2 has no traits or inheritance"),
    ("step", "write `(a..b).step(n)`"),
    ("otherwise", "use `??`"),
];

/// Slip words that models write between two operands, such as `x and y` or
/// `0..10 step 2`. After a complete expression they get their slip hint
/// instead of "expected `;`".
const OPERATOR_SLIP_WORDS: [&str; 5] = ["and", "or", "not", "otherwise", "step"];

/// Slip type names (§1.6) and their hints. They are matched ignoring ASCII
/// case, so `String` gets the hint for `string`.
const SLIP_TYPES: [(&str, &str); 8] = [
    ("string", "write `str`"),
    ("char", "write `str`; a character is a one-character `str`"),
    (
        "void",
        "omit the return type; a function without `->` returns `null`",
    ),
    ("i64", "write `int`"),
    ("f64", "write `float`"),
    ("list", "write `vec[T]`, such as `vec[int]`"),
    ("dict", "write `map[str, V]`, such as `map[str, int]`"),
    ("array", "write `vec[T]`, such as `vec[int]`"),
];

/// Names that models use for a function type, which v0.2 does not have.
const FUNCTION_TYPE_NAMES: [&str; 7] = [
    "fn", "func", "function", "lambda", "Function", "callable", "Callable",
];

const TYPE_LIST_HINT: &str = "the types are `int`, `float`, `bool`, `str`, `null`, `any`, \
                              `range`, `vec[T]`, `map[str, V]` and `T?`";

const FUNCTION_TYPE_HINT: &str = "there is no function type annotation; use `any`";

/// The §1.4 hint for `struct`, `impl`, `self` and `Self`.
const RESERVED_HINT: &str = "structs are planned for v0.3; use a map such as `{x: 1.0, y: 2.0}`";

/// The longest suggested rewrite that a chain hint quotes in full.
const CHAIN_HINT_CHARS: usize = 40;

/// Where a slip word was found, which decides the message.
#[derive(Clone, Copy)]
enum SlipAt {
    /// Where a binding, parameter, function, loop variable or module name
    /// belongs.
    Name,
    /// Where an expression or a statement starts.
    Expression,
    /// After a complete expression, where an operator could follow.
    Operator,
    /// Where a type annotation belongs.
    Type,
}

/// What a complete expression is followed by, for the error when the next
/// token is not the expected one.
#[derive(Clone, Copy, PartialEq, Eq)]
enum After {
    /// The end of a statement, where `;` belongs.
    Statement,
    /// An `if` or `while` condition, followed by `{`.
    Condition,
    /// A call argument, followed by `,` or `)`.
    Argument,
    /// The collection in a `for` header, followed by `{`.
    Header,
    /// Anything else.
    Other,
}

/// What E0208 blames.
#[derive(Clone, Copy)]
enum Deep {
    /// Blocks, brackets and operators in general.
    Nesting,
    /// A long `else if` ladder.
    Ladder,
    /// A long chain of binary operators.
    Operators,
    /// A long chain of calls, indexes, methods and fields.
    Calls,
}

/// A binary operator or `..`.
#[derive(Clone, Copy)]
enum Infix {
    Binary(BinOp),
    Range,
}

impl Infix {
    fn symbol(self) -> &'static str {
        match self {
            Infix::Binary(op) => op.symbol(),
            Infix::Range => "..",
        }
    }
}

/// The precedence level of `..` in §4.1.
const RANGE_LEVEL: u8 = 6;

/// The operator `kind` spells and its §4.1 precedence level, from 1 (`??`)
/// to 8 (`*`, `/`, `%`).
fn infix(kind: &TokenKind) -> Option<(Infix, u8)> {
    use TokenKind as T;
    let found = match kind {
        T::QuestionQuestion => (Infix::Binary(BinOp::Coalesce), 1),
        T::OrOr => (Infix::Binary(BinOp::Or), 2),
        T::AndAnd => (Infix::Binary(BinOp::And), 3),
        T::EqEq => (Infix::Binary(BinOp::Eq), 4),
        T::BangEq => (Infix::Binary(BinOp::Ne), 4),
        T::Lt => (Infix::Binary(BinOp::Lt), 5),
        T::LtEq => (Infix::Binary(BinOp::Le), 5),
        T::Gt => (Infix::Binary(BinOp::Gt), 5),
        T::GtEq => (Infix::Binary(BinOp::Ge), 5),
        T::DotDot => (Infix::Range, RANGE_LEVEL),
        T::Plus => (Infix::Binary(BinOp::Add), 7),
        T::Minus => (Infix::Binary(BinOp::Sub), 7),
        T::Star => (Infix::Binary(BinOp::Mul), 8),
        T::Slash => (Infix::Binary(BinOp::Div), 8),
        T::Percent => (Infix::Binary(BinOp::Rem), 8),
        _ => return None,
    };
    Some(found)
}

/// Equality, comparison and `..` do not chain (§4.1).
fn is_non_associative(level: u8) -> bool {
    (4..=RANGE_LEVEL).contains(&level)
}

fn assign_op(kind: &TokenKind) -> Option<AssignOp> {
    let op = match kind {
        TokenKind::Eq => AssignOp::Set,
        TokenKind::PlusEq => AssignOp::Add,
        TokenKind::MinusEq => AssignOp::Sub,
        TokenKind::StarEq => AssignOp::Mul,
        TokenKind::SlashEq => AssignOp::Div,
        TokenKind::PercentEq => AssignOp::Rem,
        _ => return None,
    };
    Some(op)
}

/// A pair of delimiters around a list.
struct Delimiters {
    open: &'static str,
    close: &'static str,
    close_kind: TokenKind,
}

const PARENS: Delimiters = Delimiters {
    open: "(",
    close: ")",
    close_kind: TokenKind::RParen,
};

const BRACKETS: Delimiters = Delimiters {
    open: "[",
    close: "]",
    close_kind: TokenKind::RBracket,
};

const BRACES: Delimiters = Delimiters {
    open: "{",
    close: "}",
    close_kind: TokenKind::RBrace,
};

/// An expression and the height of its tree, which counts towards
/// [`MAX_NESTING`]. The expression is boxed, ready to become a child node,
/// which also keeps the parser's stack frames small.
struct Parsed {
    expr: Box<Expr>,
    height: u32,
}

/// The expressions of a comma-separated list, their greatest tree height,
/// and the span of the closing delimiter.
struct List {
    items: Vec<Expr>,
    height: u32,
    close: Span,
}

/// The prefix operator `kind` spells.
fn prefix(kind: &TokenKind) -> Option<UnOp> {
    match kind {
        TokenKind::Bang => Some(UnOp::Not),
        TokenKind::Minus => Some(UnOp::Neg),
        _ => None,
    }
}

struct Parser<'a> {
    src: &'a str,
    tokens: Vec<Token>,
    /// Index of the next token. It never moves past the final `Eof`.
    pos: usize,
    /// End of the last consumed token, where a missing `;` is reported.
    prev_end: u32,
    /// Open levels of nesting; see the module documentation.
    depth: u32,
    /// Loops around the current statement, for `break` and `continue`.
    loops: u32,
    /// Whether a `use` may still appear: only before every other top-level
    /// statement.
    uses_allowed: bool,
    /// The opening `{` of each block around the current statement.
    blocks: Vec<Span>,
    /// The `else if`s around the current statement in its own block, to
    /// explain E0208 for a long ladder.
    ladder: u32,
    /// Returned by [`Parser::token`] if `pos` is ever out of range.
    eof: Token,
}

impl<'a> Parser<'a> {
    fn new(src: &'a str, tokens: Vec<Token>) -> Self {
        let end = u32::try_from(src.len()).unwrap_or(u32::MAX);
        Parser {
            src,
            tokens,
            pos: 0,
            prev_end: 0,
            depth: 0,
            loops: 0,
            uses_allowed: true,
            blocks: Vec::new(),
            ladder: 0,
            eof: Token {
                kind: TokenKind::Eof,
                span: Span::point(end),
            },
        }
    }

    // -- Tokens --------------------------------------------------------------

    fn token(&self) -> &Token {
        self.tokens.get(self.pos).unwrap_or(&self.eof)
    }

    fn peek(&self) -> &TokenKind {
        &self.token().kind
    }

    fn peek_second(&self) -> &TokenKind {
        self.peek_nth(1)
    }

    /// The kind of the token `n` after the next one.
    fn peek_nth(&self, n: usize) -> &TokenKind {
        self.tokens
            .get(self.pos.saturating_add(n))
            .map_or(&self.eof.kind, |token| &token.kind)
    }

    fn span(&self) -> Span {
        self.token().span
    }

    fn at(&self, kind: &TokenKind) -> bool {
        self.peek() == kind
    }

    /// Consumes the next token and returns its span. At the end of input it
    /// stays on `Eof`.
    fn bump(&mut self) -> Span {
        let span = self.span();
        if !self.at(&TokenKind::Eof) {
            self.pos = self.pos.saturating_add(1);
        }
        self.prev_end = span.end;
        span
    }

    fn eat(&mut self, kind: &TokenKind) -> Option<Span> {
        self.at(kind).then(|| self.bump())
    }

    /// The source text under `span`, or `""` if it is out of range.
    fn text(&self, span: Span) -> &'a str {
        self.src
            .get(span.start as usize..span.end as usize)
            .unwrap_or("")
    }

    // -- Nesting -------------------------------------------------------------

    fn enter(&mut self, at: Span) -> PResult<()> {
        self.depth = self.depth.saturating_add(1);
        if self.depth > MAX_NESTING {
            return fail(self.too_deep(at, Deep::Nesting));
        }
        Ok(())
    }

    fn leave(&mut self) {
        self.depth = self.depth.saturating_sub(1);
    }

    /// Checks a new node of tree height `height`, built at `at`, which is
    /// part of a `chain` of operators or of calls.
    fn check_height(&self, height: u32, at: Span, chain: Deep) -> PResult<()> {
        if self.depth.saturating_add(height) > MAX_NESTING {
            // Blame the chain only if it is most of the nesting.
            let deep = if height > self.depth {
                chain
            } else {
                Deep::Nesting
            };
            return fail(self.too_deep(at, deep));
        }
        Ok(())
    }

    /// E0208 at `at`. A long `else if` ladder, operator chain or call chain
    /// gets its own message and a hint for rewriting it.
    fn too_deep(&self, at: Span, deep: Deep) -> Diagnostic {
        let deep = if self.ladder.saturating_mul(2) > self.depth {
            Deep::Ladder
        } else {
            deep
        };
        let limit =
            format!("each one nests a level, and code can nest at most {MAX_NESTING} levels");
        let (message, hint) = match deep {
            Deep::Nesting => (
                format!(
                    "this code nests more than {MAX_NESTING} levels of blocks, brackets and \
                     operators"
                ),
                "split it into smaller `poo` bindings or functions",
            ),
            Deep::Ladder => (
                format!("this `if` has too many `else if` branches: {limit}"),
                "look the value up in a map instead, such as `m.get(k) ?? default`, or split \
                 the branches into functions",
            ),
            Deep::Operators => (
                format!("this expression chains too many operators: {limit}"),
                "build the value in steps, such as `poo part = a + b;`, and join many strings \
                 with `parts.join(\"\")`",
            ),
            Deep::Calls => (
                format!("this expression chains too many calls, indexes and methods: {limit}"),
                "build the value in steps, such as `poo trimmed = s.trim();`",
            ),
        };
        Diagnostic::new(codes::NESTING_TOO_DEEP, message)
            .with_span(at)
            .with_hint(hint)
    }

    // -- Errors --------------------------------------------------------------

    /// E0202 "expected X, found Y" at the next token, or E0206 if that token
    /// is reserved for v0.3.
    fn unexpected(&self, expected: &str) -> Diagnostic {
        let token = self.token();
        if let Some(error) = reserved(token) {
            return error;
        }
        Diagnostic::new(
            codes::UNEXPECTED_TOKEN,
            format!("expected {expected}, found {}", token.kind.describe()),
        )
        .with_span(token.span)
    }

    /// [`Parser::unexpected`] with a hint, unless the token is reserved and
    /// already has the v0.3 hint.
    fn unexpected_hint(&self, expected: &str, hint: impl Into<String>) -> Diagnostic {
        let error = self.unexpected(expected);
        if error.code == codes::UNEXPECTED_TOKEN {
            error.with_hint(hint)
        } else {
            error
        }
    }

    fn missing_semicolon(&self) -> Diagnostic {
        Diagnostic::new(codes::MISSING_SEMICOLON, "expected `;` after statement")
            .with_span(Span::point(self.prev_end))
            .with_hint("add `;`")
    }

    /// The error for a complete expression followed by something other than
    /// `expected`. A v0.3 keyword, slip operators such as `and`, a `?`, an
    /// assignment and `in` get their own diagnostics; at the end of a
    /// statement anything else is a missing `;`.
    fn after_expression(&self, expected: &str, after: After) -> Diagnostic {
        let token = self.token();
        if let Some(error) = reserved(token) {
            return error;
        }
        if let TokenKind::Ident(word) = &token.kind
            && OPERATOR_SLIP_WORDS.contains(&word.as_str())
            && let Some(error) = slip_word(word, token.span, SlipAt::Operator)
        {
            return error;
        }
        let nothing_open = matches!(after, After::Statement | After::Condition | After::Header);
        match &token.kind {
            TokenKind::RParen | TokenKind::RBracket if nothing_open => {
                return self.unbalanced_closer();
            }
            TokenKind::If if self.conditional_expression_follows() => {
                return self.unexpected_hint(
                    expected,
                    "`if` is a statement, not an expression, and there is no `a if c else b`; \
                     use `if`/`else` blocks, such as `if c { y = a; } else { y = b; }`",
                );
            }
            TokenKind::Question => return self.question_mark(),
            TokenKind::In => {
                return self.unexpected_hint(
                    expected,
                    "`in` only appears in `for x in items`; to test membership, use \
                     `items.contains(x)` or `m.has(k)`",
                );
            }
            kind if assign_op(kind).is_some() => return self.assignment_in_expression(after),
            _ => {}
        }
        if after == After::Statement {
            return self.missing_semicolon();
        }
        self.unexpected(expected)
    }

    /// E0202 for a `)`, `]` or `}` that closes nothing.
    fn unbalanced_closer(&self) -> Diagnostic {
        let token = self.token();
        let (close, open) = match token.kind {
            TokenKind::RParen => (")", "("),
            TokenKind::RBracket => ("]", "["),
            _ => ("}", "{"),
        };
        Diagnostic::new(
            codes::UNEXPECTED_TOKEN,
            format!("unexpected `{close}`: there is no open `{open}` for it to close"),
        )
        .with_span(token.span)
        .with_hint("remove it, or check that the brackets balance")
    }

    /// Whether the `if` at the current token, on the same line as the
    /// expression before it, is followed by `else` before any `{` or `;`:
    /// Python's `a if c else b`.
    fn conditional_expression_follows(&self) -> bool {
        let gap = Span::new(self.prev_end, self.span().start);
        if self.text(gap).contains('\n') {
            return false;
        }
        for token in self.tokens.iter().skip(self.pos.saturating_add(1)) {
            match token.kind {
                TokenKind::Else => return true,
                TokenKind::LBrace | TokenKind::Semi | TokenKind::Eof => return false,
                _ => {}
            }
        }
        false
    }

    /// E0213 for `?` after an expression.
    fn question_mark(&self) -> Diagnostic {
        let hint = if self.peek_second() == &TokenKind::Dot {
            "there is no optional chaining; use `x ?? default`, or check `x != null` first"
        } else {
            "use `if`/`else`, such as `poo mut y = b; if c { y = a; }`"
        };
        Diagnostic::new(codes::TERNARY_OPERATOR, "PooLang has no `?` operator")
            .with_span(self.span())
            .with_hint(hint)
    }

    /// E0214 for an assignment operator where an expression continues.
    fn assignment_in_expression(&self, after: After) -> Diagnostic {
        let token = self.token();
        let hint = match after {
            After::Condition if token.kind == TokenKind::Eq => {
                "use `==` to compare, such as `if x == 1 { ... }`"
            }
            After::Argument => {
                "pass arguments by position, such as `f(1)`; there are no named arguments"
            }
            _ => "assign in a separate statement first, then use the variable",
        };
        Diagnostic::new(
            codes::ASSIGNMENT_IN_EXPRESSION,
            "assignment is a statement, not an expression",
        )
        .with_span(token.span)
        .with_hint(hint)
    }

    // -- Statements ----------------------------------------------------------

    fn program(mut self) -> PResult<Program> {
        let mut stmts = Vec::new();
        while !self.at(&TokenKind::Eof) {
            let stmt = self.statement(true)?;
            if !matches!(stmt.kind, StmtKind::Use(_)) {
                self.uses_allowed = false;
            }
            stmts.push(stmt);
        }
        Ok(Program { stmts })
    }

    fn statement(&mut self, top_level: bool) -> PResult<Stmt> {
        match self.peek() {
            TokenKind::Use => self.use_stmt(top_level),
            TokenKind::Poo => self.let_stmt(),
            TokenKind::Poof => self.fn_stmt(top_level),
            TokenKind::If => self.if_stmt(),
            TokenKind::While => self.while_stmt(),
            TokenKind::For => self.for_stmt(),
            TokenKind::Break | TokenKind::Continue => self.loop_control(),
            TokenKind::Return => self.return_stmt(),
            TokenKind::LBrace => self.block_stmt(),
            TokenKind::Semi | TokenKind::Else | TokenKind::Mut => fail(self.not_a_statement()),
            TokenKind::RParen | TokenKind::RBracket | TokenKind::RBrace => {
                fail(self.unbalanced_closer())
            }
            _ => self.expression_stmt(),
        }
    }

    fn block_stmt(&mut self) -> PResult<Stmt> {
        let block = self.block()?;
        Ok(Stmt {
            span: block.span,
            kind: StmtKind::Block(block),
        })
    }

    /// The error for `;`, `else` or `mut` at the start of a statement.
    fn not_a_statement(&self) -> Diagnostic {
        let hint = match self.peek() {
            TokenKind::Semi => {
                let after_block = self
                    .pos
                    .checked_sub(1)
                    .and_then(|previous| self.tokens.get(previous))
                    .is_some_and(|token| token.kind == TokenKind::RBrace);
                if after_block {
                    "remove this `;`: block statements such as `if`, `while`, `for` and `poof` \
                     do not end with `;`"
                } else {
                    "remove the extra `;`"
                }
            }
            TokenKind::Else => "`else` must directly follow the `}` of an `if` block",
            _ => "declare a mutable binding with `poo mut x = ...;`",
        };
        self.unexpected_hint("a statement", hint)
    }

    /// Consumes the `;` that ends a statement.
    fn semicolon(&mut self) -> PResult<Span> {
        match self.eat(&TokenKind::Semi) {
            Some(span) => Ok(span),
            None => fail(self.after_expression("`;`", After::Statement)),
        }
    }

    /// An expression statement or an assignment.
    fn expression_stmt(&mut self) -> PResult<Stmt> {
        let target = self.expression()?;
        let Some(op) = assign_op(self.peek()) else {
            let end = self.semicolon()?;
            return Ok(Stmt {
                span: target.span.to(end),
                kind: StmtKind::Expr(target),
            });
        };
        self.bump();
        let target = self.place(target)?;
        let value = self.expression()?;
        let end = self.semicolon()?;
        Ok(Stmt {
            span: target.span.to(end),
            kind: StmtKind::Assign { target, op, value },
        })
    }

    /// Turns the left side of an assignment into a [`Place`], or reports
    /// E0209.
    fn place(&self, target: Expr) -> PResult<Place> {
        if !is_place(&target) || self.has_parentheses(&target) {
            return fail(self.invalid_target(&target));
        }
        let span = target.span;
        let mut indices = Vec::new();
        let mut current = target;
        loop {
            match current.kind {
                ExprKind::Ident(name) => {
                    indices.reverse();
                    return Ok(Place {
                        root: Ident {
                            name,
                            span: current.span,
                        },
                        indices,
                        span,
                    });
                }
                ExprKind::Index { target, index } => {
                    indices.push(*index);
                    current = *target;
                }
                // `is_place` has checked the shape, so this is not reached.
                _ => return fail(self.invalid_target(&current)),
            }
        }
    }

    /// Whether a place such as `(x)` or `(v)[0]` is written with
    /// parentheses, which an assignment target does not allow.
    fn has_parentheses(&self, target: &Expr) -> bool {
        let mut current = target;
        loop {
            let text = self.text(current.span);
            match &current.kind {
                ExprKind::Ident(name) => return text != name,
                ExprKind::Index { target, .. } if text.ends_with(']') => current = target,
                _ => return true,
            }
        }
    }

    fn invalid_target(&self, target: &Expr) -> Diagnostic {
        let error = Diagnostic::new(
            codes::INVALID_ASSIGNMENT_TARGET,
            format!("cannot assign to {}", quote(self.text(target.span))),
        )
        .with_span(target.span);
        if let Some(rewrite) = self.indexed_rewrite(target) {
            return error.with_hint(format!(
                "maps use `m[\"key\"]`, so write {}",
                quote(&format!("{rewrite} = ...;"))
            ));
        }
        if is_place(target) {
            return error.with_hint(
                "remove the parentheses: assign to a binding or an element of one, such as \
                 `x = ...;` or `v[i] = ...;`",
            );
        }
        error.with_hint(
            "assign to a binding or an element of one, such as `x = ...;` or `v[i] = ...;`",
        )
    }

    /// `config.db.host` written with indexes, `config["db"]["host"]`, if the
    /// target is a chain of fields and indexes on a name with at least one
    /// field.
    fn indexed_rewrite(&self, target: &Expr) -> Option<String> {
        let mut steps = Vec::new();
        let mut current = target;
        let root = loop {
            match &current.kind {
                ExprKind::Ident(name) => break name,
                ExprKind::Field { target, name } => {
                    steps.push(format!("[\"{}\"]", name.name));
                    current = target;
                }
                ExprKind::Index { target, index } => {
                    steps.push(format!("[{}]", self.text(index.span)));
                    current = target;
                }
                _ => return None,
            }
        };
        if !has_field(target) {
            return None;
        }
        steps.reverse();
        Some(format!("{root}{}", steps.concat()))
    }

    fn let_stmt(&mut self) -> PResult<Stmt> {
        let start = self.bump();
        let mutable = self.eat(&TokenKind::Mut).is_some();
        let name = self.name("a binding name after `poo`")?;
        let ty = match self.eat(&TokenKind::Colon) {
            Some(_) => Some(self.ty()?),
            None => None,
        };
        if self.eat(&TokenKind::Eq).is_none() {
            return fail(self.binding_without_value(&name, mutable, ty.as_ref()));
        }
        let value = self.expression()?;
        if self.at(&TokenKind::Comma) {
            return fail(self.binding_list(&name));
        }
        let end = self.semicolon()?;
        Ok(Stmt {
            span: start.to(end),
            kind: StmtKind::Let {
                name,
                mutable,
                ty,
                value,
            },
        })
    }

    /// The error for `poo x = 1, y = 2;`.
    fn binding_list(&self, first: &Ident) -> Diagnostic {
        let second = match self.peek_second() {
            TokenKind::Ident(name) => name.as_str(),
            _ => "y",
        };
        let example = format!("poo {} = ...; poo {second} = ...;", first.name);
        self.unexpected_hint(
            "`;` after the binding",
            format!(
                "declare one binding per statement, such as {}",
                quote(&example)
            ),
        )
    }

    fn binding_without_value(&self, name: &Ident, mutable: bool, ty: Option<&Type>) -> Diagnostic {
        let mutable = if mutable { "mut " } else { "" };
        let Some(ty) = ty else {
            let expected = "`=` or `:` after the name";
            return match self.peek() {
                TokenKind::Semi | TokenKind::Eof => {
                    let example = format!("poo {mutable}{} = null;", name.name);
                    self.unexpected_hint(
                        expected,
                        format!("every binding needs a value, such as {}", quote(&example)),
                    )
                }
                TokenKind::Ident(word) if is_type_name(word) => {
                    let example = format!("poo {mutable}{}: {word} = ...;", name.name);
                    self.unexpected_hint(
                        expected,
                        format!("annotate the type after `:`, such as {}", quote(&example)),
                    )
                }
                _ => self.unexpected(expected),
            };
        };
        let example = format!("poo {mutable}{}: {ty} = ...;", name.name);
        self.unexpected_hint(
            "`=` after the type",
            format!("every binding needs a value, such as {}", quote(&example)),
        )
    }

    /// `message`, adding where the innermost open block starts: a missing
    /// `}` above often leaves a declaration inside a block.
    fn inside_block(&self, message: &str) -> String {
        match self.blocks.last() {
            Some(open) => {
                let (line, _) = LineIndex::new(self.src).line_col(self.src, open.start);
                format!("{message}, but this one is inside the block that opens at line {line}")
            }
            None => message.to_string(),
        }
    }

    fn fn_stmt(&mut self, top_level: bool) -> PResult<Stmt> {
        if !top_level {
            let message = self
                .inside_block("`poof` declarations are only allowed at the top level of a script");
            return fail(
                Diagnostic::new(codes::MISPLACED_DECLARATION, message)
                    .with_span(self.span())
                    .with_hint("declare functions at the top level"),
            );
        }
        let start = self.bump();
        if self.at(&TokenKind::LParen) {
            return fail(self.unexpected_hint(
                "a function name after `poof`",
                "there are no anonymous functions; name the function, such as \
                 `poof add(a: int, b: int) -> int { ... }`",
            ));
        }
        let name = self.name("a function name after `poof`")?;
        let Some(open) = self.eat(&TokenKind::LParen) else {
            return fail(self.unexpected("`(` after the function name"));
        };
        let params = self.params(open)?;
        let ret = match self.eat(&TokenKind::Arrow) {
            Some(_) => Some(self.ty()?),
            None => None,
        };
        if !self.at(&TokenKind::LBrace) {
            let expected = "`{` to start the function body";
            return fail(if ret.is_none() && self.at(&TokenKind::Colon) {
                self.unexpected_hint(
                    expected,
                    "write the return type after `->`, such as `poof f() -> int { ... }`",
                )
            } else {
                self.unexpected(expected)
            });
        }
        let body = self.block()?;
        Ok(Stmt {
            span: start.to(body.span),
            kind: StmtKind::Fn(FnDecl {
                name,
                params,
                ret,
                body,
            }),
        })
    }

    /// The parameters after `(` up to and including `)`.
    fn params(&mut self, open: Span) -> PResult<Vec<Param>> {
        let mut params = Vec::new();
        loop {
            match self.peek() {
                TokenKind::RParen => break,
                TokenKind::Eof => return fail(unclosed(open, &PARENS)),
                _ => {}
            }
            params.push(self.param()?);
            let expected = "`,` or `)` after the parameter";
            match self.peek() {
                TokenKind::Comma => {
                    self.bump();
                }
                TokenKind::RParen => break,
                TokenKind::Eof => return fail(unclosed(open, &PARENS)),
                TokenKind::Eq => {
                    return fail(self.unexpected_hint(
                        expected,
                        "there are no default parameter values; pass every argument at the call",
                    ));
                }
                _ => return fail(self.unexpected(expected)),
            }
        }
        self.bump();
        Ok(params)
    }

    fn param(&mut self) -> PResult<Param> {
        let mutable = self.eat(&TokenKind::Mut).is_some();
        let name = self.name("a parameter name")?;
        if self.eat(&TokenKind::Colon).is_none() {
            let typed = |ty: &str| quote(&format!("{}: {ty}", name.name));
            return fail(self.unexpected_hint(
                &format!("`:` and a type after parameter {}", quote(&name.name)),
                format!(
                    "parameter types are required: write {}, such as {} or {}",
                    typed("T"),
                    typed("int"),
                    typed("any")
                ),
            ));
        }
        let ty = self.ty()?;
        Ok(Param { name, mutable, ty })
    }

    fn use_stmt(&mut self, top_level: bool) -> PResult<Stmt> {
        let start = self.span();
        let misplaced = if !top_level {
            Some(self.inside_block("`use` is only allowed at the top level of a script"))
        } else if !self.uses_allowed {
            Some("`use` must come before every other statement".to_string())
        } else {
            None
        };
        if let Some(message) = misplaced {
            return fail(
                Diagnostic::new(codes::MISPLACED_DECLARATION, message)
                    .with_span(start)
                    .with_hint("move it to the top of the script, before any other statement"),
            );
        }
        self.bump();
        let mut path = vec![self.name("a module name after `use`")?];
        let mut items = None;
        while self.eat(&TokenKind::ColonColon).is_some() {
            let expected = "a name or `{` after `::`";
            match self.peek() {
                TokenKind::LBrace => {
                    items = Some(self.use_list()?);
                    break;
                }
                TokenKind::Star => {
                    return fail(self.unexpected_hint(
                        expected,
                        "there is no `*` import; list the items, such as \
                         `use std::math::{sqrt, PI};`",
                    ));
                }
                TokenKind::LParen => {
                    return fail(self.unexpected_hint(
                        expected,
                        "list several items in braces, such as `use std::{a, b};`",
                    ));
                }
                _ => path.push(self.path_segment(expected)?),
            }
        }
        if items.is_none() && path.len() < 2 {
            return fail(self.unexpected_hint(
                "`::` and an item name",
                "name an item of the module, such as `use std::math::sqrt;` or `use std::json;`",
            ));
        }
        if matches!(self.peek(), TokenKind::Ident(word) if word == "as") {
            return fail(self.unexpected_hint(
                "`;`",
                "there is no renaming in `use`; refer to the item by its own name",
            ));
        }
        let end = self.semicolon()?;
        Ok(Stmt {
            span: start.to(end),
            kind: StmtKind::Use(UseDecl { path, items }),
        })
    }

    /// The items of `use a::{b, c}`, from `{` up to and including `}`.
    fn use_list(&mut self) -> PResult<Vec<Ident>> {
        let open = self.bump();
        let mut items = Vec::new();
        loop {
            match self.peek() {
                TokenKind::RBrace if !items.is_empty() => break,
                TokenKind::RBrace => {
                    return fail(self.unexpected_hint(
                        "an item name in the `use` list",
                        "list at least one item, such as `use std::math::{sqrt};`",
                    ));
                }
                TokenKind::Eof => return fail(unclosed(open, &BRACES)),
                _ => {}
            }
            items.push(self.path_segment("an item name in the `use` list")?);
            match self.peek() {
                TokenKind::Comma => {
                    self.bump();
                }
                TokenKind::RBrace => break,
                TokenKind::Eof => return fail(unclosed(open, &BRACES)),
                _ => return fail(self.unexpected("`,` or `}` in the `use` list")),
            }
        }
        self.bump();
        Ok(items)
    }

    fn if_stmt(&mut self) -> PResult<Stmt> {
        let start = self.bump();
        let cond = self.condition("if")?;
        let then_block = self.block()?;
        let else_branch = self.else_branch()?;
        let end = match else_branch.as_deref() {
            None => then_block.span,
            Some(Else::Block(block)) => block.span,
            Some(Else::If(stmt)) => stmt.span,
        };
        Ok(Stmt {
            span: start.to(end),
            kind: StmtKind::If {
                cond,
                then_block,
                else_branch,
            },
        })
    }

    /// `else { ... }`, `else if ...`, or nothing. `elif` is E0204.
    fn else_branch(&mut self) -> PResult<Option<Box<Else>>> {
        if self.eat(&TokenKind::Else).is_none() {
            let token = self.token();
            if let TokenKind::Ident(word) = &token.kind
                && word == "elif"
                && let Some(error) = slip_word(word, token.span, SlipAt::Expression)
            {
                return fail(error);
            }
            return Ok(None);
        }
        match self.peek() {
            TokenKind::If => self.else_if(),
            TokenKind::LBrace => Ok(Some(Box::new(Else::Block(self.block()?)))),
            _ => fail(self.unexpected_hint(
                "`{` or `if` after `else`",
                "write `else { ... }` or `else if cond { ... }`",
            )),
        }
    }

    /// `else if`: each one nests one level deeper.
    fn else_if(&mut self) -> PResult<Option<Box<Else>>> {
        let at = self.span();
        self.ladder = self.ladder.saturating_add(1);
        self.enter(at)?;
        let nested = self.if_stmt();
        self.leave();
        self.ladder = self.ladder.saturating_sub(1);
        Ok(Some(Box::new(Else::If(nested?))))
    }

    /// The condition of an `if` or `while`, which a `{` must follow. A `{`
    /// that begins an operand starts a map literal (§6), unless what
    /// follows cannot be a map: then the condition is missing.
    fn condition(&mut self, keyword: &str) -> PResult<Expr> {
        let example = format!("`{keyword} x > 0 {{ ... }}`");
        if self.at(&TokenKind::LBrace) && !self.map_follows() {
            return fail(self.unexpected_hint(
                &format!("a condition after `{keyword}`"),
                format!("write the condition before the block, such as {example}"),
            ));
        }
        let cond = self.expression()?;
        if !self.at(&TokenKind::LBrace) {
            let error = self.after_expression(
                &format!("`{{` after the `{keyword}` condition"),
                After::Condition,
            );
            return fail(
                if error.code == codes::UNEXPECTED_TOKEN && error.hint.is_none() {
                    error.with_hint(format!("put the body in braces, such as {example}"))
                } else {
                    error
                },
            );
        }
        Ok(cond)
    }

    fn while_stmt(&mut self) -> PResult<Stmt> {
        let start = self.bump();
        let cond = self.condition("while")?;
        let body = self.loop_body()?;
        Ok(Stmt {
            span: start.to(body.span),
            kind: StmtKind::While { cond, body },
        })
    }

    fn for_stmt(&mut self) -> PResult<Stmt> {
        let start = self.bump();
        let (var, iter) = self.for_header()?;
        let body = self.loop_body()?;
        Ok(Stmt {
            span: start.to(body.span),
            kind: StmtKind::For { var, iter, body },
        })
    }

    /// `x in items` after `for`, up to the `{` of the body. It is a separate
    /// function so that its frame is not on the stack while the body is
    /// parsed.
    fn for_header(&mut self) -> PResult<(Ident, Expr)> {
        let expected = "a loop variable after `for`";
        match self.peek() {
            TokenKind::LParen => {
                return fail(self.unexpected_hint(
                    expected,
                    "write `for i in 0..n { ... }` or `for x in items { ... }`; there is no \
                     C-style `for` and no destructuring",
                ));
            }
            TokenKind::In => {
                return fail(self.unexpected_hint(
                    expected,
                    "name the loop variable, such as `for x in items { ... }`",
                ));
            }
            _ => {}
        }
        let var = self.name(expected)?;
        if self.eat(&TokenKind::In).is_none() {
            return fail(self.unexpected_hint(
                "keyword `in` after the loop variable",
                "write `for x in items { ... }`",
            ));
        }
        if self.at(&TokenKind::LBrace) && !self.map_follows() {
            return fail(self.unexpected_hint(
                "a collection after `in`",
                "write what to loop over before the block, such as `for x in items { ... }`",
            ));
        }
        let iter = self.expression()?;
        if !self.at(&TokenKind::LBrace) {
            let error = self.after_expression("`{` after the `for` header", After::Header);
            return fail(
                if error.code == codes::UNEXPECTED_TOKEN && error.hint.is_none() {
                    error.with_hint("put the body in braces, such as `for x in items { ... }`")
                } else {
                    error
                },
            );
        }
        Ok((var, iter))
    }

    fn loop_body(&mut self) -> PResult<Block> {
        self.loops = self.loops.saturating_add(1);
        let body = self.block();
        self.loops = self.loops.saturating_sub(1);
        body
    }

    fn loop_control(&mut self) -> PResult<Stmt> {
        let is_break = self.at(&TokenKind::Break);
        let word = if is_break { "break" } else { "continue" };
        if self.loops == 0 {
            return fail(Diagnostic::new(
                codes::LOOP_CONTROL_OUTSIDE_LOOP,
                format!("`{word}` is only allowed inside a loop"),
            )
            .with_span(self.span())
            .with_hint(format!(
                "use `{word}` inside the body of a `while` or `for` loop; to leave a function or \
                 end the script, use `return`"
            )));
        }
        let start = self.bump();
        let end = self.semicolon()?;
        Ok(Stmt {
            span: start.to(end),
            kind: if is_break {
                StmtKind::Break
            } else {
                StmtKind::Continue
            },
        })
    }

    fn return_stmt(&mut self) -> PResult<Stmt> {
        let start = self.bump();
        if let Some(end) = self.eat(&TokenKind::Semi) {
            return Ok(Stmt {
                span: start.to(end),
                kind: StmtKind::Return(None),
            });
        }
        if matches!(self.peek(), TokenKind::RBrace | TokenKind::Eof) {
            return fail(self.missing_semicolon());
        }
        let value = self.expression()?;
        if self.at(&TokenKind::Comma) {
            return fail(self.unexpected_hint(
                "`;` after the return value",
                "a function returns one value; return several in a vec, such as \
                 `return [a, b];`",
            ));
        }
        let end = self.semicolon()?;
        Ok(Stmt {
            span: start.to(end),
            kind: StmtKind::Return(Some(value)),
        })
    }

    fn block(&mut self) -> PResult<Block> {
        let open = self.span();
        if self.eat(&TokenKind::LBrace).is_none() {
            return fail(self.unexpected("`{`"));
        }
        self.enter(open)?;
        self.blocks.push(open);
        let ladder = std::mem::take(&mut self.ladder);
        let mut stmts = Vec::new();
        loop {
            match self.peek() {
                TokenKind::RBrace => break,
                TokenKind::Eof => return fail(unclosed(open, &BRACES)),
                _ => stmts.push(self.statement(false)?),
            }
        }
        let close = self.bump();
        self.ladder = ladder;
        self.blocks.pop();
        self.leave();
        Ok(Block {
            stmts,
            span: open.to(close),
        })
    }

    // -- Names ---------------------------------------------------------------

    /// A binding, parameter, function, loop variable or module name. Slip
    /// words and keywords are rejected.
    fn name(&mut self, expected: &str) -> PResult<Ident> {
        let token = self.token();
        match &token.kind {
            TokenKind::Ident(word) => {
                if let Some(error) = slip_word(word, token.span, SlipAt::Name) {
                    return fail(error);
                }
                let ident = Ident {
                    name: word.clone(),
                    span: token.span,
                };
                self.bump();
                Ok(ident)
            }
            TokenKind::LParen | TokenKind::LBracket | TokenKind::LBrace => {
                fail(self.unexpected_hint(
                    expected,
                    "there is no destructuring in v0.2; bind each value separately, such as \
                     `poo first = pair[0];`",
                ))
            }
            kind => match kind.keyword_text() {
                Some(word) => fail(self.unexpected_hint(
                    expected,
                    format!("`{word}` is a keyword; pick another name"),
                )),
                None => fail(self.unexpected(expected)),
            },
        }
    }

    /// A name after `::` or in a `use` list. Slip words are allowed, as they
    /// are for method names after `.`.
    fn path_segment(&mut self, expected: &str) -> PResult<Ident> {
        let token = self.token();
        let TokenKind::Ident(name) = &token.kind else {
            return fail(self.unexpected(expected));
        };
        let ident = Ident {
            name: name.clone(),
            span: token.span,
        };
        self.bump();
        Ok(ident)
    }

    // -- Types ---------------------------------------------------------------

    fn ty(&mut self) -> PResult<Type> {
        let base = self.base_type()?;
        let ty = match self.eat(&TokenKind::Question) {
            Some(question) => Type {
                span: base.span.to(question),
                kind: TypeKind::Optional(Box::new(base)),
            },
            None => base,
        };
        if matches!(
            self.peek(),
            TokenKind::Question | TokenKind::QuestionQuestion
        ) {
            return fail(self.extra_question_mark(&ty));
        }
        Ok(ty)
    }

    /// The error for `int??` or `int? ?`.
    fn extra_question_mark(&self, ty: &Type) -> Diagnostic {
        let optional = match &ty.kind {
            TypeKind::Optional(_) => ty.to_string(),
            _ => format!("{ty}?"),
        };
        self.unexpected_hint(
            "the end of the type",
            format!("one `?` makes a type optional: write {}", quote(&optional)),
        )
    }

    fn base_type(&mut self) -> PResult<Type> {
        let start = self.span();
        let name = match self.peek() {
            TokenKind::Null => {
                self.bump();
                return Ok(Type {
                    kind: TypeKind::Null,
                    span: start,
                });
            }
            TokenKind::Ident(name) => name.clone(),
            TokenKind::Poof => {
                return fail(
                    Diagnostic::new(codes::UNKNOWN_TYPE, "`poof` is not a type")
                        .with_span(start)
                        .with_hint(FUNCTION_TYPE_HINT),
                );
            }
            _ => return fail(self.unexpected_hint("a type", TYPE_LIST_HINT)),
        };
        let kind = match name.as_str() {
            "int" => TypeKind::Int,
            "float" => TypeKind::Float,
            "bool" => TypeKind::Bool,
            "str" => TypeKind::Str,
            "any" => TypeKind::Any,
            "range" => TypeKind::Range,
            "vec" => return self.vec_type(),
            "map" => return self.map_type(),
            _ => return fail(type_name_error(&name, start)),
        };
        self.bump();
        Ok(Type { kind, span: start })
    }

    fn vec_type(&mut self) -> PResult<Type> {
        let start = self.bump();
        let Some(open) = self.eat(&TokenKind::LBracket) else {
            let hint = if self.at(&TokenKind::Lt) {
                "type parameters use brackets: write `vec[int]`"
            } else {
                "write `vec[any]`"
            };
            return fail(self.unexpected_hint("`[` after `vec`", hint));
        };
        self.enter(open)?;
        let element = self.ty()?;
        let Some(close) = self.eat(&TokenKind::RBracket) else {
            return fail(self.unexpected_hint(
                "`]` after the element type",
                "`vec` takes one element type, such as `vec[int]`",
            ));
        };
        self.leave();
        Ok(Type {
            kind: TypeKind::Vec(Box::new(element)),
            span: start.to(close),
        })
    }

    fn map_type(&mut self) -> PResult<Type> {
        let start = self.bump();
        let hint = "write `map[str, V]`, such as `map[str, int]`";
        let Some(open) = self.eat(&TokenKind::LBracket) else {
            let hint = if self.at(&TokenKind::Lt) {
                "type parameters use brackets: write `map[str, int]`"
            } else {
                "write `map[str, any]`"
            };
            return fail(self.unexpected_hint("`[` after `map`", hint));
        };
        self.enter(open)?;
        let key = self.ty()?;
        if self.eat(&TokenKind::Comma).is_none() {
            return fail(self.unexpected_hint("`,` and the value type", hint));
        }
        let value = self.ty()?;
        let Some(close) = self.eat(&TokenKind::RBracket) else {
            return fail(self.unexpected_hint("`]` after the value type", hint));
        };
        self.leave();
        Ok(Type {
            kind: TypeKind::Map {
                key: Box::new(key),
                value: Box::new(value),
            },
            span: start.to(close),
        })
    }

    // -- Expressions ---------------------------------------------------------
    //
    // The functions that recurse (`nested` down to `parenthesized`,
    // `vec_literal`, `map_literal`, `call`, `index` and `member`) keep their
    // frames small: they hand node building and error reporting to helpers
    // that are not on the stack while the recursion goes deeper. In a debug
    // build that keeps the deepest accepted nesting well inside a 2 MiB
    // thread stack.

    /// A full expression, one level of nesting deeper than its context.
    fn expression(&mut self) -> PResult<Expr> {
        let parsed = self.nested()?;
        Ok(*parsed.expr)
    }

    fn nested(&mut self) -> PResult<Parsed> {
        let at = self.span();
        self.enter(at)?;
        let parsed = self.binary_above(0);
        self.leave();
        parsed
    }

    /// The binary operators of §4.1 above precedence level `min_level`,
    /// between unary operands: `0` reads a whole expression. Operators wait
    /// on an explicit stack until one of lower or equal precedence arrives,
    /// so even a long or mixed chain costs no recursion.
    fn binary_above(&mut self, min_level: u8) -> PResult<Parsed> {
        let mut operands = vec![self.unary()?];
        let mut operators: Vec<(Infix, u8, Span)> = Vec::new();
        while let Some((op, level)) = infix(self.peek()) {
            if level <= min_level {
                break;
            }
            while let Some(&(_, top_level, _)) = operators.last() {
                if top_level < level {
                    break;
                }
                self.reduce(&mut operands, &mut operators)?;
                if top_level == level && is_non_associative(level) {
                    return self.chain(&operands, op, level);
                }
            }
            let at = self.bump();
            if let Infix::Range = op {
                self.range_end(at)?;
            }
            operators.push((op, level, at));
            operands.push(self.unary()?);
        }
        while !operators.is_empty() {
            self.reduce(&mut operands, &mut operators)?;
        }
        match operands.pop() {
            Some(parsed) => Ok(parsed),
            None => fail(self.unexpected("an expression")),
        }
    }

    /// Applies the operator on top of the stack to the top two operands.
    fn reduce(
        &self,
        operands: &mut Vec<Parsed>,
        operators: &mut Vec<(Infix, u8, Span)>,
    ) -> PResult<()> {
        // The stacks always hold one more operand than operators.
        let (Some((op, _, at)), Some(rhs), Some(lhs)) =
            (operators.pop(), operands.pop(), operands.pop())
        else {
            return fail(self.unexpected("an expression"));
        };
        let height = lhs.height.max(rhs.height);
        let span = lhs.expr.span.to(rhs.expr.span);
        let kind = match op {
            Infix::Binary(op) => ExprKind::Binary {
                op,
                lhs: lhs.expr,
                rhs: rhs.expr,
            },
            Infix::Range => ExprKind::Range {
                start: lhs.expr,
                end: rhs.expr,
            },
        };
        operands.push(self.node(kind, span, height, at)?);
        Ok(())
    }

    /// E0207: the second operator of a non-associative chain, at precedence
    /// `level`, is next, and the chain so far is the last operand. The right
    /// side takes every operator that binds tighter, so the span and the
    /// hint keep its meaning: `0 <= i < n - 1`.
    fn chain<T>(&mut self, operands: &[Parsed], second: Infix, level: u8) -> PResult<T> {
        self.bump();
        let rhs = self.binary_above(level)?;
        match operands.last() {
            Some(lhs) => fail(self.chain_error(&lhs.expr, second, &rhs.expr)),
            None => fail(self.unexpected("an expression")),
        }
    }

    /// The E0207 diagnostic for `lhs second rhs`.
    fn chain_error(&self, lhs: &Expr, second: Infix, rhs: &Expr) -> Diagnostic {
        let span = lhs.span.to(rhs.span);
        let chain = quote(self.text(span));
        let (message, hint) = if let Infix::Range = second {
            (
                format!("{chain} chains `..`, but a range has one start and one end"),
                "write one range such as `a..b`, and use `(a..b).step(n)` to step".to_string(),
            )
        } else {
            (
                format!("{chain} chains comparisons, but comparisons do not chain"),
                self.split_hint(lhs, second, rhs),
            )
        };
        Diagnostic::new(codes::NON_ASSOCIATIVE_CHAIN, message)
            .with_span(span)
            .with_hint(hint)
    }

    /// "split it: `a < b && b < c`", with the user's operands when they are
    /// short.
    fn split_hint(&self, lhs: &Expr, second: Infix, rhs: &Expr) -> String {
        if let ExprKind::Binary {
            op,
            lhs: first,
            rhs: middle,
        } = &lhs.kind
        {
            let middle = self.text(middle.span);
            let rewrite = format!(
                "{} {} {middle} && {middle} {} {}",
                self.text(first.span),
                op.symbol(),
                second.symbol(),
                self.text(rhs.span),
            );
            if rewrite.chars().count() <= CHAIN_HINT_CHARS && !rewrite.contains('\n') {
                return format!("split it: {}", quote(&rewrite));
            }
        }
        "split it: `a < b && b < c`".to_string()
    }

    /// After `..` at `at`: a range needs an end. A `{` that cannot start a
    /// map is the body of a loop, as in `for i in 0.. {`.
    fn range_end(&self, at: Span) -> PResult<()> {
        let missing = match self.peek() {
            TokenKind::Semi
            | TokenKind::Comma
            | TokenKind::RParen
            | TokenKind::RBracket
            | TokenKind::RBrace
            | TokenKind::Eof => true,
            TokenKind::LBrace => !self.map_follows(),
            _ => false,
        };
        if !missing {
            return Ok(());
        }
        let error = Diagnostic::new(
            codes::UNEXPECTED_TOKEN,
            format!(
                "expected the end of the range after `..`, found {}",
                self.peek().describe()
            ),
        )
        .with_span(if self.at(&TokenKind::Eof) {
            at
        } else {
            self.span()
        })
        .with_hint("a range needs an end, such as `0..n`");
        fail(error)
    }

    /// Whether the `{` at the current token starts a map literal: `{}`, a
    /// string key, or a name or keyword followed by `:`.
    fn map_follows(&self) -> bool {
        match self.peek_second() {
            TokenKind::RBrace | TokenKind::Str(_) => true,
            kind if matches!(kind, TokenKind::Ident(_)) || kind.keyword_text().is_some() => {
                self.peek_nth(2) == &TokenKind::Colon
            }
            _ => false,
        }
    }

    /// Prefix `!` and `-` operators, read in a loop, then their operand.
    fn unary(&mut self) -> PResult<Parsed> {
        let mut prefixes = Vec::new();
        while let Some(op) = prefix(self.peek()) {
            let at = self.bump();
            self.enter(at)?;
            prefixes.push((op, at));
        }
        let operand = self.postfix()?;
        self.apply_prefixes(prefixes, operand)
    }

    fn apply_prefixes(
        &mut self,
        mut prefixes: Vec<(UnOp, Span)>,
        mut operand: Parsed,
    ) -> PResult<Parsed> {
        while let Some((op, at)) = prefixes.pop() {
            self.leave();
            let span = at.to(operand.expr.span);
            let kind = ExprKind::Unary {
                op,
                expr: operand.expr,
            };
            operand = self.node(kind, span, operand.height, at)?;
        }
        Ok(operand)
    }

    /// A primary expression followed by calls, indexes, methods and fields.
    fn postfix(&mut self) -> PResult<Parsed> {
        let mut target = self.primary()?;
        loop {
            target = match self.peek() {
                TokenKind::LParen => self.call(target)?,
                TokenKind::LBracket => self.index(target)?,
                TokenKind::Dot => self.member(target)?,
                TokenKind::ColonColon => return fail(self.stray_path_separator()),
                _ => return Ok(target),
            };
        }
    }

    fn stray_path_separator(&self) -> Diagnostic {
        Diagnostic::new(
            codes::UNEXPECTED_TOKEN,
            "`::` can only follow a module name, as in `std::math::sqrt`",
        )
        .with_span(self.span())
        .with_hint("call a module item by its full path, such as `std::math::sqrt(x)`")
    }

    fn call(&mut self, callee: Parsed) -> PResult<Parsed> {
        let open = self.bump();
        let args = self.list(open, &PARENS, After::Argument)?;
        let span = callee.expr.span.to(args.close);
        let height = callee.height.max(args.height);
        let kind = ExprKind::Call {
            callee: callee.expr,
            args: args.items,
        };
        self.node(kind, span, height, open)
    }

    fn index(&mut self, target: Parsed) -> PResult<Parsed> {
        let open = self.bump();
        if matches!(self.peek(), TokenKind::RBracket | TokenKind::Eof) {
            return fail(self.missing_index(open));
        }
        let index = self.nested()?;
        if !self.at(&TokenKind::RBracket) {
            return fail(self.unclosed_index(open));
        }
        let close = self.bump();
        let span = target.expr.span.to(close);
        let height = target.height.max(index.height);
        let kind = ExprKind::Index {
            target: target.expr,
            index: index.expr,
        };
        self.node(kind, span, height, open)
    }

    fn missing_index(&self, open: Span) -> Diagnostic {
        if self.at(&TokenKind::Eof) {
            return unclosed(open, &BRACKETS);
        }
        self.unexpected_hint(
            "an index inside `[]`",
            "write the index, such as `v[0]` or `m[\"key\"]`",
        )
    }

    fn unclosed_index(&self, open: Span) -> Diagnostic {
        let expected = "`]` after the index";
        match self.peek() {
            TokenKind::Eof => unclosed(open, &BRACKETS),
            TokenKind::Colon => {
                self.unexpected_hint(expected, "there is no slice syntax; use `v.slice(a, b)`")
            }
            TokenKind::Comma => self.unexpected_hint(
                expected,
                "an index is one value; write `v[i][j]` for a nested element",
            ),
            _ => self.unclosed_before(open, &BRACKETS, expected, After::Other),
        }
    }

    /// `.name(args)` or `.name`.
    fn member(&mut self, target: Parsed) -> PResult<Parsed> {
        let dot = self.bump();
        let name = self.method_name()?;
        let Some(open) = self.eat(&TokenKind::LParen) else {
            return self.field(target, name, dot);
        };
        let args = self.list(open, &PARENS, After::Argument)?;
        let span = target.expr.span.to(args.close);
        let height = target.height.max(args.height);
        let kind = ExprKind::Method {
            receiver: target.expr,
            name,
            args: args.items,
        };
        self.node(kind, span, height, dot)
    }

    /// The name after `.`. Slip words are allowed: `r.step(2)`.
    fn method_name(&mut self) -> PResult<Ident> {
        let token = self.token();
        let TokenKind::Ident(name) = &token.kind else {
            return fail(self.unexpected("a method name after `.`"));
        };
        let ident = Ident {
            name: name.clone(),
            span: token.span,
        };
        self.bump();
        Ok(ident)
    }

    fn field(&self, target: Parsed, name: Ident, dot: Span) -> PResult<Parsed> {
        let span = target.expr.span.to(name.span);
        let kind = ExprKind::Field {
            target: target.expr,
            name,
        };
        self.node(kind, span, target.height, dot)
    }

    /// Comma-separated expressions after the opening delimiter at `open`, up
    /// to and including the closing one, with an optional trailing comma.
    fn list(&mut self, open: Span, delimiters: &Delimiters, after: After) -> PResult<List> {
        let mut list = List {
            items: Vec::new(),
            height: 0,
            close: open,
        };
        loop {
            if self.at(&delimiters.close_kind) {
                break;
            }
            if self.at(&TokenKind::Eof) {
                return fail(self.unclosed_list(open, delimiters, after));
            }
            let item = self.nested()?;
            list.height = list.height.max(item.height);
            list.items.push(*item.expr);
            if self.eat(&TokenKind::Comma).is_some() {
                continue;
            }
            if self.at(&delimiters.close_kind) {
                break;
            }
            return fail(self.unclosed_list(open, delimiters, after));
        }
        list.close = self.bump();
        Ok(list)
    }

    fn unclosed_list(&self, open: Span, delimiters: &Delimiters, after: After) -> Diagnostic {
        if self.at(&TokenKind::Eof) {
            return unclosed(open, delimiters);
        }
        let expected = format!("`,` or `{}`", delimiters.close);
        self.unclosed_before(open, delimiters, &expected, after)
    }

    /// The error after an expression inside the delimiter opened at `open`
    /// when its closing delimiter does not follow. If nothing more specific
    /// applies, the hint says where the delimiter opened.
    fn unclosed_before(
        &self,
        open: Span,
        delimiters: &Delimiters,
        expected: &str,
        after: After,
    ) -> Diagnostic {
        let error = self.after_expression(expected, after);
        if error.code != codes::UNEXPECTED_TOKEN || error.hint.is_some() {
            return error;
        }
        let (line, column) = LineIndex::new(self.src).line_col(self.src, open.start);
        error.with_hint(format!(
            "add `{}` to close the `{}` at line {line}, column {column}",
            delimiters.close, delimiters.open
        ))
    }

    /// Builds a node whose children have tree height `children`, checking
    /// the nesting limit at `at`.
    fn node(&self, kind: ExprKind, span: Span, children: u32, at: Span) -> PResult<Parsed> {
        let height = children.saturating_add(1);
        let chain = match kind {
            ExprKind::Binary { .. } | ExprKind::Range { .. } => Deep::Operators,
            ExprKind::Call { .. }
            | ExprKind::Method { .. }
            | ExprKind::Index { .. }
            | ExprKind::Field { .. } => Deep::Calls,
            _ => Deep::Nesting,
        };
        self.check_height(height, at, chain)?;
        Ok(Parsed {
            expr: Box::new(Expr { kind, span }),
            height,
        })
    }

    fn primary(&mut self) -> PResult<Parsed> {
        match self.peek() {
            TokenKind::Ident(_) => self.name_or_path(),
            TokenKind::LParen => self.parenthesized(),
            TokenKind::LBracket => self.vec_literal(),
            TokenKind::LBrace => self.map_literal(),
            _ => self.literal(),
        }
    }

    fn literal(&mut self) -> PResult<Parsed> {
        let kind = match self.peek() {
            TokenKind::Int(value) => ExprKind::Int(*value),
            TokenKind::Float(value) => ExprKind::Float(*value),
            TokenKind::Str(value) => ExprKind::Str(value.clone()),
            TokenKind::True => ExprKind::Bool(true),
            TokenKind::False => ExprKind::Bool(false),
            TokenKind::Null => ExprKind::Null,
            _ => return fail(self.not_an_expression()),
        };
        let span = self.bump();
        self.node(kind, span, 0, span)
    }

    fn not_an_expression(&self) -> Diagnostic {
        let expected = "an expression";
        match self.peek() {
            TokenKind::Poof => self.unexpected_hint(
                expected,
                "there are no anonymous functions; declare `poof name(...) { ... }` at the top \
                 level and use `name` as a value",
            ),
            TokenKind::If => self.unexpected_hint(
                expected,
                "`if` is a statement, not an expression; assign in each branch, such as \
                 `if c { x = a; } else { x = b; }`",
            ),
            TokenKind::DotDot => {
                self.unexpected_hint(expected, "a range needs a start, such as `0..n`")
            }
            _ => self.unexpected(expected),
        }
    }

    /// A name, or a module path such as `std::math::sqrt`.
    fn name_or_path(&mut self) -> PResult<Parsed> {
        let token = self.token();
        let TokenKind::Ident(name) = &token.kind else {
            return fail(self.not_an_expression());
        };
        if let Some(error) = slip_word(name, token.span, SlipAt::Expression) {
            return fail(error);
        }
        let first = Ident {
            name: name.clone(),
            span: token.span,
        };
        self.bump();
        if !self.at(&TokenKind::ColonColon) {
            return self.node(ExprKind::Ident(first.name), first.span, 0, first.span);
        }
        let start = first.span;
        let mut segments = vec![first];
        while self.eat(&TokenKind::ColonColon).is_some() {
            segments.push(self.path_segment("a name after `::`")?);
        }
        let span = Span::new(start.start, self.prev_end);
        self.node(ExprKind::Path(segments), span, 0, start)
    }

    fn parenthesized(&mut self) -> PResult<Parsed> {
        let open = self.bump();
        if matches!(self.peek(), TokenKind::RParen | TokenKind::Eof) {
            return fail(self.empty_parentheses(open));
        }
        let mut inner = self.nested()?;
        if !self.at(&TokenKind::RParen) {
            return fail(self.unclosed_parentheses(open));
        }
        let close = self.bump();
        inner.expr.span = open.to(close);
        Ok(inner)
    }

    fn empty_parentheses(&self, open: Span) -> Diagnostic {
        if self.at(&TokenKind::Eof) {
            return unclosed(open, &PARENS);
        }
        self.unexpected_hint(
            "an expression inside `()`",
            "PooLang has no tuples or unit value; use `null`, or a vec such as `[a, b]`",
        )
    }

    fn unclosed_parentheses(&self, open: Span) -> Diagnostic {
        match self.peek() {
            TokenKind::Eof => unclosed(open, &PARENS),
            TokenKind::Comma => {
                self.unexpected_hint("`)`", "PooLang has no tuples; use a vec such as `[a, b]`")
            }
            _ => self.unclosed_before(open, &PARENS, "`)`", After::Other),
        }
    }

    fn vec_literal(&mut self) -> PResult<Parsed> {
        let open = self.bump();
        let list = self.list(open, &BRACKETS, After::Other)?;
        self.node(
            ExprKind::Vec(list.items),
            open.to(list.close),
            list.height,
            open,
        )
    }

    fn map_literal(&mut self) -> PResult<Parsed> {
        let open = self.bump();
        let mut entries = Vec::new();
        let mut seen = HashSet::new();
        let mut height = 0;
        loop {
            if self.at(&TokenKind::RBrace) {
                break;
            }
            if self.at(&TokenKind::Eof) {
                return fail(self.unclosed_map(open));
            }
            let key = self.map_entry_key(&mut seen)?;
            let value = self.nested()?;
            height = height.max(value.height);
            entries.push((key, *value.expr));
            if self.eat(&TokenKind::Comma).is_some() {
                continue;
            }
            if self.at(&TokenKind::RBrace) {
                break;
            }
            return fail(self.unclosed_map(open));
        }
        let close = self.bump();
        self.node(ExprKind::Map(entries), open.to(close), height, open)
    }

    fn unclosed_map(&self, open: Span) -> Diagnostic {
        if self.at(&TokenKind::Eof) {
            return unclosed(open, &BRACES);
        }
        self.unclosed_before(open, &BRACES, "`,` or `}`", After::Other)
    }

    /// A map key that is not in `seen`, and the `:` after it.
    fn map_entry_key(&mut self, seen: &mut HashSet<String>) -> PResult<MapKey> {
        let key = self.map_key()?;
        if !seen.insert(key.name.clone()) {
            return fail(
                Diagnostic::new(
                    codes::DUPLICATE_MAP_KEY,
                    format!("duplicate key {} in a map literal", quote(&key.name)),
                )
                .with_span(key.span)
                .with_hint("each key may appear only once in a map literal; remove or rename one"),
            );
        }
        if self.eat(&TokenKind::Colon).is_none() {
            return fail(self.unexpected_hint(
                "`:` after the map key",
                "write each entry as `key: value`, such as `{name: \"Ada\", age: 36}`",
            ));
        }
        Ok(key)
    }

    /// A map key: a string, or any name, slip word or keyword, including
    /// `self` and the other v0.3 keywords (§5).
    fn map_key(&mut self) -> PResult<MapKey> {
        let token = self.token();
        let name = match &token.kind {
            TokenKind::Str(name) | TokenKind::Ident(name) => name.clone(),
            kind => match kind.keyword_text() {
                Some(word) => word.to_string(),
                None => return fail(self.invalid_map_key()),
            },
        };
        let span = self.bump();
        Ok(MapKey { name, span })
    }

    fn invalid_map_key(&self) -> Diagnostic {
        let expected = "a map key (a name or a string)";
        match self.peek() {
            TokenKind::Int(_) | TokenKind::Float(_) => {
                let rewrite = format!("{{\"{}\": ...}}", self.text(self.span()));
                self.unexpected_hint(
                    expected,
                    format!("map keys are strings, so quote it: {}", quote(&rewrite)),
                )
            }
            _ => self.unexpected(expected),
        }
    }
}

/// Whether a chain of fields and indexes has a field.
fn has_field(expr: &Expr) -> bool {
    let mut current = expr;
    loop {
        match &current.kind {
            ExprKind::Field { .. } => return true,
            ExprKind::Index { target, .. } => current = target,
            _ => return false,
        }
    }
}

/// Whether `expr` is a binding, optionally indexed: `x`, `v[i]`, `m["a"][0]`.
fn is_place(expr: &Expr) -> bool {
    let mut current = expr;
    loop {
        match &current.kind {
            ExprKind::Ident(_) => return true,
            ExprKind::Index { target, .. } => current = target,
            _ => return false,
        }
    }
}

fn is_type_name(name: &str) -> bool {
    matches!(
        name,
        "int" | "float" | "bool" | "str" | "vec" | "map" | "any" | "range"
    )
}

/// E0204 if `word` is a slip word.
fn slip_word(word: &str, span: Span, at: SlipAt) -> Option<Diagnostic> {
    let (_, hint) = SLIP_WORDS.iter().find(|(slip, _)| *slip == word)?;
    let (message, hint) = match at {
        SlipAt::Name => (
            format!("`{word}` is reserved and cannot be used as a name"),
            *hint,
        ),
        SlipAt::Expression => (format!("`{word}` is not a PooLang keyword"), *hint),
        SlipAt::Operator => (format!("`{word}` is not a PooLang operator"), *hint),
        // The table hint for `True` and `False` names values, not a type.
        SlipAt::Type if matches!(word, "True" | "False") => {
            (format!("`{word}` is not a PooLang type"), "write `bool`")
        }
        SlipAt::Type => (format!("`{word}` is not a PooLang type"), *hint),
    };
    Some(
        Diagnostic::new(codes::SLIP_WORD, message)
            .with_span(span)
            .with_hint(hint),
    )
}

/// E0206 if `token` is `struct`, `impl`, `self` or `Self`.
fn reserved(token: &Token) -> Option<Diagnostic> {
    if !matches!(
        token.kind,
        TokenKind::Struct | TokenKind::Impl | TokenKind::SelfValue | TokenKind::SelfType
    ) {
        return None;
    }
    let word = token.kind.keyword_text().unwrap_or("struct");
    Some(
        Diagnostic::new(
            codes::RESERVED_KEYWORD,
            format!("`{word}` is reserved for structs, which are planned for v0.3"),
        )
        .with_span(token.span)
        .with_hint(RESERVED_HINT),
    )
}

/// E0205 for a slip type name, or E0215 for any other name that is not a
/// type.
fn type_name_error(name: &str, span: Span) -> Diagnostic {
    let lower = name.to_ascii_lowercase();
    if let Some((_, hint)) = SLIP_TYPES.iter().find(|(slip, _)| *slip == lower) {
        return Diagnostic::new(
            codes::SLIP_TYPE_NAME,
            format!("{} is not a PooLang type", quote(name)),
        )
        .with_span(span)
        .with_hint(*hint);
    }
    if !FUNCTION_TYPE_NAMES.contains(&name)
        && let Some(error) = slip_word(name, span, SlipAt::Type)
    {
        return error;
    }
    let hint = match lower.as_str() {
        "vec" => "type names are lowercase: write `vec[T]`".to_string(),
        "map" => "type names are lowercase: write `map[str, V]`".to_string(),
        _ if is_type_name(&lower) => format!("type names are lowercase: write `{lower}`"),
        _ if FUNCTION_TYPE_NAMES.contains(&name) => FUNCTION_TYPE_HINT.to_string(),
        _ => TYPE_LIST_HINT.to_string(),
    };
    Diagnostic::new(
        codes::UNKNOWN_TYPE,
        format!("{} is not a type", quote(name)),
    )
    .with_span(span)
    .with_hint(hint)
}

fn unclosed(open: Span, delimiters: &Delimiters) -> Diagnostic {
    Diagnostic::new(
        codes::UNEXPECTED_TOKEN,
        format!(
            "unclosed `{}`: expected `{}` before the end of input",
            delimiters.open, delimiters.close
        ),
    )
    .with_span(open)
    .with_hint(format!("add the missing `{}`", delimiters.close))
}
