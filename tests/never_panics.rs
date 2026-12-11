//! Never-panic harness for the v0.2 lexer, parser, runtime and diagnostics.
//!
//! Untrusted, model-written source must never crash the host, so lexing,
//! parsing and running must return a result or a `Diagnostic` instead of
//! panicking or overflowing the stack on any input. This harness feeds
//! `poo::syntax::lex` and `poo::syntax::parse` with:
//!
//! - every char-boundary prefix of the built-in v0.2 seed programs and of
//!   every `examples/*.poo` and `tests/conformance/**/*.poo` file, except
//!   the conformance cases that wait for the allocation budget (#136),
//! - random edits of those texts,
//! - random sequences of v0.2 tokens, slip operators and statement fragments,
//! - random valid v0.2 programs built from the grammar, and random edits of
//!   them,
//! - random Unicode text, and
//! - pathological inputs (deep nesting of every kind, long operator and
//!   postfix chains, 1 MiB of whitespace, comments, strings, escapes or
//!   tokens, huge literals, non-ASCII text, a BOM, control characters,
//!   unterminated literals).
//!
//! Every input runs inside `catch_unwind` on a worker thread with a 2 MiB
//! stack, the default for a spawned Rust thread. Besides not panicking, the
//! result must be well formed:
//!
//! - tokens end with one `Eof` at the end of the input; spans are in order, in
//!   bounds and on char boundaries; the text between tokens is only
//!   whitespace and comments; and (for inputs up to 64 KiB) each token's text
//!   lexes on its own to the same single token;
//! - `parse` fails exactly when `lex` does, with the same diagnostic; every
//!   span in a parsed tree lies inside the span of its parent; and the
//!   generated valid programs parse;
//! - a diagnostic has a lexer or parser code, a span, a bounded message and
//!   hint, and renders as text and JSON with no control or bidirectional
//!   formatting character from the input (other than line breaks and tabs in
//!   the human form) and with the source line cut to a window;
//! - every program that parses also runs through `poo::runtime::run` with a
//!   budget of 10,000 steps and 32 nested calls, and ends in a value or in a
//!   diagnostic of that form, with any code but E0806 (which reports a panic
//!   on the engine thread). Allocation is not budgeted yet (#136), so a seed
//!   whose program doubles a string in a loop can run out of memory; that is
//!   why the corpus leaves out the cases ignored under #136.
//!
//! Each input up to 64 KiB is also rendered with spans that need clamping and
//! with a message, hint and path full of unsafe characters. A panic or broken
//! invariant fails the test and prints the input, minimized by greedy
//! deletion, with its panic message. Known crashers are listed with their
//! issue in `tests/never_panics/known_crashers.txt`.
//!
//! Run `just fuzz` (or `cargo test --test never_panics -- --nocapture`) to see
//! the summary. Environment variables:
//!
//! - `POO_FUZZ_SEED`: PRNG seed, decimal or `0x` hex (default `DEFAULT_SEED`;
//!   empty means the default).
//! - `POO_FUZZ_ITERS`: random inputs per random generator
//!   (default `DEFAULT_ITERS`).
//! - `POO_FUZZ_INCLUDE_KNOWN=1`: also run generators listed as known crashers,
//!   which is how to confirm a fix. A stack overflow still aborts the process.
//! - `POO_FUZZ_ONLY=<generator>`: run only that generator, for example
//!   `POO_FUZZ_ONLY=huge_whitespace`.

use poo::diag::{Diagnostic, Kind, Span, codes};
use poo::syntax::ast::{Block, Else, Expr, ExprKind, Program, Stmt, StmtKind, Type, TypeKind};
use poo::syntax::{Token, TokenKind, lex, parse};
use std::cell::RefCell;
use std::fmt::Write as _;
use std::panic::{self, AssertUnwindSafe};
use std::path::{Path, PathBuf};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError, Sender};
use std::thread;
use std::time::{Duration, Instant};

const DEFAULT_SEED: u64 = 0xB00C_AFE5_EED0_0117;
const DEFAULT_ITERS: usize = 5_000;
/// The default stack of a spawned Rust thread, where a host is likely to
/// run a script. The parser's nesting limit must hold in it in debug builds.
const WORKER_STACK_BYTES: usize = 2 * 1024 * 1024;
const HANG_TIMEOUT: Duration = Duration::from_secs(30);
const MAX_REPORTED_FAILURES: usize = 10;
const MINIMIZE_BUDGET: Duration = Duration::from_secs(2);
const MINIMIZE_MAX_ATTEMPTS: usize = 5_000;
/// Inputs up to this size are also re-lexed token by token and rendered with
/// spans that need clamping.
const PROBE_LIMIT_BYTES: usize = 64 * 1024;
/// The longest message or hint a diagnostic may have, in chars.
const MAX_MESSAGE_CHARS: usize = 1024;
/// The longest line of a human rendering, in chars: a bounded message, or a
/// source window of 120 chars plus `...` at both ends and the gutter.
const MAX_RENDERED_LINE_CHARS: usize = MAX_MESSAGE_CHARS + 64;
/// The most carets under a span: the width of the source window.
const MAX_CARETS: usize = 120;
const KNOWN_CRASHERS: &str = include_str!("never_panics/known_crashers.txt");

/// Lexes and parses `source` and checks that the results are well formed.
/// Panics, which the harness records as a failure, if an invariant does not
/// hold.
fn check_source(source: &str) {
    let small = source.len() <= PROBE_LIMIT_BYTES;
    let lexed = lex(source);
    match &lexed {
        Ok(tokens) => {
            check_tokens(source, tokens);
            if small {
                check_tokens_relex(source, tokens);
            }
        }
        Err(diagnostic) => check_diagnostic(source, diagnostic),
    }
    // `parse` lexes first, so after a lexical error it can only return that
    // error. Checking that on small inputs saves lexing huge ones twice.
    if lexed.is_ok() || small {
        match (parse(source), lexed) {
            (Ok(program), Ok(_)) => {
                check_program(source, &program);
                check_static_checks(source, &program);
                check_run(source, &program);
            }
            (Err(diagnostic), Ok(_)) => check_diagnostic(source, &diagnostic),
            (Err(diagnostic), Err(lex_error)) => {
                assert_eq!(diagnostic, lex_error, "parse must return the lexer's error");
            }
            (Ok(_), Err(lex_error)) => panic!("parse succeeded but lex failed: {lex_error:?}"),
        }
    }
    if small {
        probe_rendering(source);
    }
}

/// Runs `program` under a small budget. The run must end in a value or in a
/// well-formed diagnostic. A panic on the engine thread comes back as E0806,
/// which fails the check.
fn check_run(source: &str, program: &Program) {
    const RUN_MAX_STEPS: u64 = 10_000;
    const RUN_MAX_DEPTH: u32 = 32;
    let budget = poo::runtime::Budget::default()
        .with_max_steps(RUN_MAX_STEPS)
        .with_max_depth(RUN_MAX_DEPTH);
    let Err(diagnostic) = poo::runtime::run(program, &mut String::new(), &budget) else {
        return;
    };
    assert_ne!(
        diagnostic.code,
        codes::INTERNAL_ERROR,
        "the engine thread panicked: {diagnostic:?}"
    );
    // Only engine errors (E08xx), which are not about the script, have no
    // span.
    match diagnostic.span {
        Some(span) => check_span(source, span, "runtime diagnostic"),
        None => assert_eq!(
            diagnostic.kind(),
            Kind::Io,
            "a runtime diagnostic has no span: {diagnostic:?}"
        ),
    }
    for text in [
        Some(diagnostic.message.as_str()),
        diagnostic.hint.as_deref(),
    ]
    .into_iter()
    .flatten()
    {
        assert!(
            !text.is_empty() && text.chars().count() <= MAX_MESSAGE_CHARS,
            "an empty or long message or hint: {diagnostic:?}"
        );
    }
    check_rendered(&diagnostic.render(source, "fuzz.poo"));
    check_json(&diagnostic.to_json(source));
}

fn source_len(source: &str) -> u32 {
    u32::try_from(source.len()).unwrap_or(u32::MAX)
}

fn check_span(source: &str, span: Span, what: &str) {
    assert!(span.start <= span.end, "{what} span is reversed: {span:?}");
    assert!(
        span.end <= source_len(source),
        "{what} span is past the end of the input: {span:?}"
    );
    assert!(
        source.is_char_boundary(span.start as usize) && source.is_char_boundary(span.end as usize),
        "{what} span splits a char: {span:?}"
    );
}

fn check_tokens(source: &str, tokens: &[Token]) {
    let eof = Token {
        kind: TokenKind::Eof,
        span: Span::point(source_len(source)),
    };
    assert_eq!(tokens.last(), Some(&eof), "the last token must be Eof");
    assert_eq!(
        tokens
            .iter()
            .filter(|token| token.kind == TokenKind::Eof)
            .count(),
        1,
        "there must be exactly one Eof"
    );
    let mut previous_end = if source.starts_with('\u{FEFF}') { 3 } else { 0 };
    for token in tokens {
        check_span(source, token.span, "token");
        assert!(
            token.span.start >= previous_end,
            "token spans overlap or go backwards at {token:?}"
        );
        check_gap(source, previous_end as usize, token.span.start as usize);
        previous_end = token.span.end;
    }
}

/// Checks that `source[start..end]`, the text between two tokens, is only
/// whitespace and comments, so the lexer dropped nothing. A line comment must
/// end at a line break inside the gap or at the end of the input, and a block
/// comment must close inside the gap.
fn check_gap(source: &str, start: usize, end: usize) {
    let gap = &source[start..end];
    let mut rest = gap;
    while !rest.is_empty() {
        if let Some(after) = rest.strip_prefix([' ', '\t', '\r', '\n']) {
            rest = after;
        } else if let Some(body) = rest.strip_prefix("//") {
            match body.find('\n') {
                Some(line_end) => rest = &body[line_end..],
                None => {
                    assert_eq!(
                        end,
                        source.len(),
                        "a token starts inside a line comment at byte {end}"
                    );
                    rest = "";
                }
            }
        } else if let Some(body) = rest.strip_prefix("/*") {
            let close = body
                .find("*/")
                .unwrap_or_else(|| panic!("a token starts inside a block comment at byte {end}"));
            rest = &body[close + 2..];
        } else {
            panic!(
                "the lexer skipped {:?} between tokens at bytes {start}..{end}",
                rest.chars().take(20).collect::<String>()
            );
        }
    }
}

/// Checks that each token's source text lexes on its own to the same token.
fn check_tokens_relex(source: &str, tokens: &[Token]) {
    for token in tokens {
        if token.kind == TokenKind::Eof {
            continue;
        }
        let text = &source[token.span.start as usize..token.span.end as usize];
        let alone = lex(text).unwrap_or_else(|error| {
            panic!("token {token:?} with text {text:?} does not lex on its own: {error:?}")
        });
        let len = source_len(text);
        assert_eq!(
            alone,
            [
                Token {
                    kind: token.kind.clone(),
                    span: Span::new(0, len),
                },
                Token {
                    kind: TokenKind::Eof,
                    span: Span::point(len),
                },
            ],
            "token text {text:?} lexes differently on its own"
        );
    }
}

/// Control characters, DEL, C1 controls and bidirectional formatting
/// characters: none may reach a terminal from the input.
fn is_terminal_unsafe(ch: char) -> bool {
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

/// Checks that a human rendering is safe to print and bounded in width.
fn check_rendered(rendered: &str) {
    if let Some(ch) = rendered
        .chars()
        .find(|&ch| ch != '\n' && ch != '\t' && is_terminal_unsafe(ch))
    {
        panic!(
            "the human rendering contains U+{:04X}: {rendered:?}",
            u32::from(ch)
        );
    }
    for line in rendered.lines() {
        assert!(
            line.chars().count() <= MAX_RENDERED_LINE_CHARS,
            "a rendered line has {} chars",
            line.chars().count()
        );
    }
    let carets = rendered
        .lines()
        .nth(4)
        .map_or(0, |line| line.chars().filter(|&ch| ch == '^').count());
    assert!(carets <= MAX_CARETS, "{carets} carets: {rendered:?}");
}

/// Checks that a JSON rendering contains no character that could drive a
/// terminal or end a JavaScript line.
fn check_json(json: &str) {
    if let Some(ch) = json
        .chars()
        .find(|&ch| is_terminal_unsafe(ch) || ch == '\u{2028}' || ch == '\u{2029}')
    {
        panic!(
            "the JSON rendering contains U+{:04X}: {json}",
            u32::from(ch)
        );
    }
}

fn check_diagnostic(source: &str, diagnostic: &Diagnostic) {
    assert!(
        matches!(diagnostic.kind(), Kind::Lex | Kind::Parse),
        "lexing or parsing returned a {} diagnostic: {diagnostic:?}",
        diagnostic.kind().as_str()
    );
    let span = diagnostic
        .span
        .unwrap_or_else(|| panic!("a syntax diagnostic has no span: {diagnostic:?}"));
    check_span(source, span, "diagnostic");
    assert!(
        !diagnostic.message.is_empty(),
        "empty message: {diagnostic:?}"
    );
    assert!(
        diagnostic.hint.as_deref() != Some(""),
        "empty hint: {diagnostic:?}"
    );
    for text in [
        Some(diagnostic.message.as_str()),
        diagnostic.hint.as_deref(),
    ]
    .into_iter()
    .flatten()
    {
        assert!(
            text.chars().count() <= MAX_MESSAGE_CHARS,
            "a message or hint has {} chars",
            text.chars().count()
        );
    }
    let rendered = diagnostic.render(source, "fuzz.poo");
    assert!(
        rendered.starts_with(&format!("error[{}]: ", diagnostic.code)) && rendered.contains('^'),
        "malformed human rendering: {rendered:?}"
    );
    check_rendered(&rendered);
    let json = diagnostic.to_json(source);
    assert!(
        json.starts_with(r#"{"schema":"poo.diagnostic/v1","code":""#) && json.ends_with('}'),
        "malformed JSON rendering: {json}"
    );
    check_json(&json);
}

/// Checks that every span in `program` is in bounds and inside its parent's
/// span, that statements are in source order, and that the S-expression
/// form renders.
fn check_program(source: &str, program: &Program) {
    let whole = Span::new(0, source_len(source));
    check_stmts(source, whole, &program.stmts);
    if source.len() <= PROBE_LIMIT_BYTES {
        let _ = program.sexpr();
    }
}

/// Runs the static checks on a parsed program, with no tool grants and with
/// grants for the tools the generators use. Each run must give the same
/// result twice, and a failure must be a check or capability diagnostic with
/// a span, a hint, and safe, bounded renderings.
fn check_static_checks(source: &str, program: &Program) {
    use poo::check::{Grants, check};
    let some = Grants::new(["tools::search", "tools::fetch_orders"]);
    for grants in [Grants::none(), some] {
        let result = check(program, &grants);
        assert_eq!(
            result,
            check(program, &grants),
            "the checks are not deterministic"
        );
        let Err(diagnostic) = result else {
            continue;
        };
        assert!(
            matches!(diagnostic.kind(), Kind::Check | Kind::Capability),
            "the checks returned a {} diagnostic: {diagnostic:?}",
            diagnostic.kind().as_str()
        );
        let span = diagnostic
            .span
            .unwrap_or_else(|| panic!("a check diagnostic has no span: {diagnostic:?}"));
        check_span(source, span, "check diagnostic");
        let hint = diagnostic.hint.as_deref().unwrap_or("");
        assert!(
            !diagnostic.message.is_empty() && !hint.is_empty(),
            "a check diagnostic needs a message and a hint: {diagnostic:?}"
        );
        for text in [diagnostic.message.as_str(), hint] {
            assert!(
                text.chars().count() <= MAX_MESSAGE_CHARS,
                "a message or hint has {} chars",
                text.chars().count()
            );
        }
        check_rendered(&diagnostic.render(source, "fuzz.poo"));
        check_json(&diagnostic.to_json(source));
    }
}

fn check_inside(source: &str, parent: Span, span: Span, what: &str) {
    check_span(source, span, what);
    assert!(
        parent.start <= span.start && span.end <= parent.end,
        "{what} span {span:?} is outside its parent {parent:?}"
    );
}

fn check_stmts(source: &str, parent: Span, stmts: &[Stmt]) {
    let mut previous_end = parent.start;
    for stmt in stmts {
        check_inside(source, parent, stmt.span, "statement");
        assert!(
            stmt.span.start >= previous_end,
            "statements overlap or go backwards at {:?}",
            stmt.span
        );
        previous_end = stmt.span.end;
        check_stmt(source, stmt);
    }
}

fn check_block(source: &str, parent: Span, block: &Block) {
    check_inside(source, parent, block.span, "block");
    check_stmts(source, block.span, &block.stmts);
}

fn check_stmt(source: &str, stmt: &Stmt) {
    let at = stmt.span;
    match &stmt.kind {
        StmtKind::Use(decl) => {
            for ident in decl.path.iter().chain(decl.items.iter().flatten()) {
                check_inside(source, at, ident.span, "use name");
            }
        }
        StmtKind::Let {
            name, ty, value, ..
        } => {
            check_inside(source, at, name.span, "binding name");
            if let Some(ty) = ty {
                check_type(source, at, ty);
            }
            check_expr(source, at, value);
        }
        StmtKind::Assign { target, value, .. } => {
            check_inside(source, at, target.span, "assignment target");
            check_inside(source, target.span, target.root.span, "assignment root");
            for index in &target.indices {
                check_expr(source, target.span, index);
            }
            check_expr(source, at, value);
        }
        StmtKind::Expr(expr) => check_expr(source, at, expr),
        StmtKind::If {
            cond,
            then_block,
            else_branch,
        } => {
            check_expr(source, at, cond);
            check_block(source, at, then_block);
            match else_branch.as_deref() {
                Some(Else::Block(block)) => check_block(source, at, block),
                Some(Else::If(nested)) => {
                    check_inside(source, at, nested.span, "else if");
                    assert!(
                        matches!(nested.kind, StmtKind::If { .. }),
                        "`else if` must hold an `if`"
                    );
                    check_stmt(source, nested);
                }
                None => {}
            }
        }
        StmtKind::While { cond, body } => {
            check_expr(source, at, cond);
            check_block(source, at, body);
        }
        StmtKind::For { var, iter, body } => {
            check_inside(source, at, var.span, "loop variable");
            check_expr(source, at, iter);
            check_block(source, at, body);
        }
        StmtKind::Break | StmtKind::Continue | StmtKind::Return(None) => {}
        StmtKind::Return(Some(value)) => check_expr(source, at, value),
        StmtKind::Fn(decl) => {
            check_inside(source, at, decl.name.span, "function name");
            for param in &decl.params {
                check_inside(source, at, param.name.span, "parameter name");
                check_type(source, at, &param.ty);
            }
            if let Some(ret) = &decl.ret {
                check_type(source, at, ret);
            }
            check_block(source, at, &decl.body);
        }
        StmtKind::Block(block) => check_block(source, at, block),
    }
}

fn check_type(source: &str, parent: Span, ty: &Type) {
    check_inside(source, parent, ty.span, "type");
    match &ty.kind {
        TypeKind::Vec(inner) | TypeKind::Optional(inner) => check_type(source, ty.span, inner),
        TypeKind::Map { key, value } => {
            check_type(source, ty.span, key);
            check_type(source, ty.span, value);
        }
        _ => {}
    }
}

fn check_expr(source: &str, parent: Span, expr: &Expr) {
    check_inside(source, parent, expr.span, "expression");
    let at = expr.span;
    match &expr.kind {
        ExprKind::Vec(items) => items.iter().for_each(|item| check_expr(source, at, item)),
        ExprKind::Map(entries) => {
            for (key, value) in entries {
                check_inside(source, at, key.span, "map key");
                check_expr(source, at, value);
            }
        }
        ExprKind::Path(segments) => {
            assert!(segments.len() >= 2, "a path has two or more segments");
            for segment in segments {
                check_inside(source, at, segment.span, "path segment");
            }
        }
        ExprKind::Unary { expr, .. } => check_expr(source, at, expr),
        ExprKind::Binary { lhs, rhs, .. }
        | ExprKind::Range {
            start: lhs,
            end: rhs,
        }
        | ExprKind::Index {
            target: lhs,
            index: rhs,
        } => {
            check_expr(source, at, lhs);
            check_expr(source, at, rhs);
        }
        ExprKind::Call { callee, args } => {
            check_expr(source, at, callee);
            args.iter().for_each(|arg| check_expr(source, at, arg));
        }
        ExprKind::Method {
            receiver,
            name,
            args,
        } => {
            check_expr(source, at, receiver);
            check_inside(source, at, name.span, "method name");
            args.iter().for_each(|arg| check_expr(source, at, arg));
        }
        ExprKind::Field { target, name } => {
            check_expr(source, at, target);
            check_inside(source, at, name.span, "field name");
        }
        ExprKind::Null
        | ExprKind::Bool(_)
        | ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Str(_)
        | ExprKind::Ident(_) => {}
    }
}

/// Renders diagnostics whose spans are reversed, past the end, or inside a
/// multi-byte char, which `LineIndex` and the renderers must clamp, and whose
/// message, hint and path are full of characters that are unsafe to print.
fn probe_rendering(source: &str) {
    let len = source_len(source);
    let spans = [
        Span::new(0, len),
        Span::new(len / 2, len / 2 + 3),
        Span::new(len.saturating_sub(1), len + 7),
        Span::new(len + 1, 0),
        Span::new(u32::MAX, u32::MAX),
    ];
    for span in spans {
        let probe = Diagnostic::new(codes::UNEXPECTED_CHARACTER, "probe \u{1b}[2J\u{202e}\n")
            .with_span(span)
            .with_hint("hint \u{85}\u{9b}31m\u{2066}\u{61c}\t\u{7f}");
        let rendered = probe.render(source, "probe\u{200f}\u{0}.poo");
        assert!(rendered.contains('^'));
        check_rendered(&rendered);
        let json = probe.to_json(source);
        assert!(json.ends_with(r#""hint":"hint \u0085\u009b31m\u2066\u061c\t\u007f"}"#));
        check_json(&json);
    }
}

// ---------------------------------------------------------------------------
// Deterministic PRNG
// ---------------------------------------------------------------------------

/// xorshift64* (Vigna 2014): tiny, fast, and reproducible across platforms.
struct Rng(u64);

impl Rng {
    fn new(seed: u64) -> Self {
        // A zero state would stay zero forever.
        Rng(if seed == 0 {
            0x9E37_79B9_7F4A_7C15
        } else {
            seed
        })
    }

    fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }

    /// Uniform-enough integer in `0..bound` (`bound` must be non-zero).
    fn below(&mut self, bound: usize) -> usize {
        (self.next_u64() % bound as u64) as usize
    }

    /// Integer in `low..=high`.
    fn range(&mut self, low: usize, high: usize) -> usize {
        low + self.below(high - low + 1)
    }

    fn pick<'a, T>(&mut self, items: &'a [T]) -> &'a T {
        &items[self.below(items.len())]
    }
}

/// FNV-1a, used to give each generator its own stream derived from the seed,
/// so skipping one generator does not change the inputs of another.
fn fnv1a(text: &str) -> u64 {
    text.bytes().fold(0xCBF2_9CE4_8422_2325, |hash, byte| {
        (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01B3)
    })
}

// ---------------------------------------------------------------------------
// Configuration
// ---------------------------------------------------------------------------

struct Config {
    seed: u64,
    iters: usize,
    include_known: bool,
    only: Option<String>,
}

impl Config {
    fn from_env() -> Result<Self, String> {
        let seed = match std::env::var("POO_FUZZ_SEED") {
            Ok(raw) if raw.trim().is_empty() => DEFAULT_SEED,
            Ok(raw) => parse_u64(&raw).ok_or(format!("POO_FUZZ_SEED is not a u64: {raw:?}"))?,
            Err(_) => DEFAULT_SEED,
        };
        let iters = match std::env::var("POO_FUZZ_ITERS") {
            Ok(raw) => raw
                .trim()
                .parse()
                .map_err(|_| format!("POO_FUZZ_ITERS is not a usize: {raw:?}"))?,
            Err(_) => DEFAULT_ITERS,
        };
        let include_known = std::env::var("POO_FUZZ_INCLUDE_KNOWN").is_ok_and(|value| value == "1");
        let only = std::env::var("POO_FUZZ_ONLY").ok();
        Ok(Config {
            seed,
            iters,
            include_known,
            only,
        })
    }
}

fn parse_u64(raw: &str) -> Option<u64> {
    let raw = raw.trim();
    match raw.strip_prefix("0x").or_else(|| raw.strip_prefix("0X")) {
        Some(hex) => u64::from_str_radix(&hex.replace('_', ""), 16).ok(),
        None => raw.replace('_', "").parse().ok(),
    }
}

// ---------------------------------------------------------------------------
// Known crashers
// ---------------------------------------------------------------------------

#[derive(Debug)]
enum KnownKind {
    /// Skip every input from this generator (stack overflows cannot be caught).
    Generator,
    /// A caught panic whose message contains this text is reported as known.
    Panic,
}

#[derive(Debug)]
struct KnownEntry {
    kind: KnownKind,
    key: String,
    issue: String,
    description: String,
}

fn parse_known_crashers(text: &str) -> Result<Vec<KnownEntry>, String> {
    let mut entries = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let fields: Vec<&str> = line.splitn(4, '|').map(str::trim).collect();
        let [kind, key, issue, description] = fields[..] else {
            return Err(format!(
                "known_crashers.txt:{}: expected `kind | key | issue | description`",
                index + 1
            ));
        };
        let kind = match kind {
            "generator" => KnownKind::Generator,
            "panic" => KnownKind::Panic,
            other => {
                return Err(format!(
                    "known_crashers.txt:{}: unknown kind {other:?}",
                    index + 1
                ));
            }
        };
        if key.is_empty() || !(issue.starts_with('#') && issue.len() > 1) {
            return Err(format!(
                "known_crashers.txt:{}: key must be non-empty and issue must look like #48 or #TBD",
                index + 1
            ));
        }
        entries.push(KnownEntry {
            kind,
            key: key.to_string(),
            issue: issue.to_string(),
            description: description.to_string(),
        });
    }
    Ok(entries)
}

// ---------------------------------------------------------------------------
// Corpus
// ---------------------------------------------------------------------------

/// v0.2 programs that use every token class, so prefixes and mutations reach
/// the whole lexer rather than stopping at the first v0.1 `<:`.
const V02_SEEDS: &[(&str, &str)] = &[
    (
        "seed:orders",
        r#"use tools::fetch_orders;

poof is_billable(order: map[str, any]) -> bool {
    return order["status"] == "paid" && !(order.get("refunded") ?? false);
}

poo orders: vec[map[str, any]] = fetch_orders({region: "eu", limit: 100});
poo mut totals: map[str, map[str, any]] = {};

for order in orders.filter(is_billable) {
    poo customer: str = order["customer"];
    if !totals.has(customer) {
        totals[customer] = {count: 0, amount: 0.0};
    }
    totals[customer]["count"] += 1;
    totals[customer]["amount"] += order["amount"];
}

return totals;
"#,
    ),
    (
        "seed:literals",
        "// Literals, escapes and comments.\r\n\
         /* a block comment\n   over two lines */\n\
         poo big = 9_223_372_036_854_775_807;\n\
         poo f = [0.5, 1e3, 2.5E-4, 1_000.25, 6.02e2_3];\n\
         poo s = \"tab\\t nl\\n quote\\\" slash\\/ nul\\0 \\b\\f \\u{1F600} \\u00e9 \\uD83D\\uDE00\";\n\
         poo t = 'it\\'s \"fine\"\nacross lines';\n\
         poo r = (0..10).step(2).rev();\n\
         poo n = 1.to_float() / 3.0 - -2.5 % 1.0;\n\
         poo mut i = 0;\n\
         while i < 10 && !(i >= 5 || i == 7) { i += 1; i -= 0; i *= 1; i /= 1; i %= 9; break; }\n\
         if i != 3 { println(i, n ?? null); } else { println(-i); }\n\
         for x in [true, false, null] { continue; }\n\
         return {\"a\": [1, 2], b: {}, 'c': std::json::stringify(f)};\n",
    ),
    (
        "seed:statements",
        r#"use std::math::{sqrt, PI,};
use std::json;

poof norm(mut p: map[str, float], scale: float?) -> float {
    p["x"] *= scale ?? 1.0;
    return sqrt(p["x"] * p["x"] + p["y"] * p["y"]);
}

poof walk(grid: vec[vec[int]], limit: int) {
    for row in grid {
        for cell in row {
            if cell > limit { break; } else if cell == 0 { continue; } else { println(cell); }
        }
    }
}

poo mut seen: map[str, bool] = {if: true, and: false, "two words": true};
poo mut stack: vec[any] = [1, 2.5, "s", null, [], {}];
{
    poo inner = (0..10).step(2).to_vec();
    stack[0] = inner.len() - -1;
}
while stack.len() > 0 && !seen.has("done") {
    poo top = stack.pop() ?? null;
    seen["done"] = top == null || type_of(top) != "int";
}
poo r = json::stringify({point: {x: 3.0, y: 4.0}, n: norm({x: 3.0, y: 4.0}, null)});
return [r, PI, std::math::E, tools::search({q: "x", limit: 1})];
"#,
    ),
];

fn collect_poo_files(dir: &Path, recursive: bool, out: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_dir() {
            if recursive {
                collect_poo_files(&path, recursive, out);
            }
        } else if path.extension().is_some_and(|ext| ext == "poo") {
            out.push(path);
        }
    }
}

/// The v0.2 seeds plus every `.poo` file in `examples/` and
/// `tests/conformance/**`, sorted so the run is deterministic regardless of
/// directory iteration order.
///
/// Conformance cases ignored until the allocation budget lands (#136) are
/// left out: they grow a value without bound, which only that budget stops,
/// so running them would exhaust memory. #136 deletes their `.ignore`
/// files, which brings them back.
fn load_corpus() -> Vec<(String, String)> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut paths = Vec::new();
    collect_poo_files(&root.join("examples"), false, &mut paths);
    collect_poo_files(&root.join("tests").join("conformance"), true, &mut paths);
    paths.retain(|path| !waits_for_allocation_budget(path));
    paths.sort();
    let files = paths.into_iter().filter_map(|path| {
        let text = std::fs::read_to_string(&path).ok()?;
        let name = path
            .strip_prefix(root)
            .unwrap_or(&path)
            .display()
            .to_string();
        Some((name, text))
    });
    V02_SEEDS
        .iter()
        .map(|(name, text)| (name.to_string(), text.to_string()))
        .chain(files)
        .collect()
}

/// Whether the conformance case at `path` is ignored until the allocation
/// budget lands (#136).
fn waits_for_allocation_budget(path: &Path) -> bool {
    std::fs::read_to_string(path.with_extension("ignore")).is_ok_and(|text| text.contains("#136"))
}

// ---------------------------------------------------------------------------
// Generators
// ---------------------------------------------------------------------------

/// v0.2 tokens, slip operators and words, characters that are not tokens, and
/// literals near the edges of the lexical grammar.
const TOKENS: &[&str] = &[
    // Identifiers and keywords.
    "x",
    "total",
    "_",
    "_tmp",
    "poo",
    "poof",
    "mut",
    "if",
    "else",
    "while",
    "for",
    "in",
    "break",
    "continue",
    "return",
    "use",
    "struct",
    "impl",
    "self",
    "Self",
    "true",
    "false",
    "null",
    // Slip words, which the lexer reads as identifiers.
    "let",
    "fn",
    "elif",
    "and",
    "or",
    "not",
    "None",
    "pub",
    "step",
    "otherwise",
    "class",
    "lambda",
    // Slip type names, which the parser rejects in type position.
    "string",
    "void",
    "list",
    // Numbers, valid and not.
    "0",
    "1",
    "42",
    "1_000",
    "9223372036854775807",
    "9223372036854775808",
    "99999999999999999999",
    "007",
    "1__0",
    "1_",
    "2.5",
    "1.",
    ".5",
    "1e3",
    "2.5E-4",
    "1e",
    "1e+",
    "1e_5",
    "1e999",
    "0x1F",
    "0b2",
    "10px",
    "1.0f",
    "10u8",
    "100L",
    "10\u{b5}s",
    "1.7976931348623157e308",
    "1.7976931348623159e308",
    "1e-999",
    "1.to_float",
    "1..5",
    // Strings, valid and not.
    "\"hi\"",
    "'hi'",
    "\"\"",
    "\"a\\tb\"",
    "\"\\u{1F600}\"",
    "\"\\u00e9\"",
    "\"\\uD83D\\uDE00\"",
    "\"\\uD800\"",
    "\"\\uDE00\"",
    "\"\\u{D800}\"",
    "\"\\u{110000}\"",
    "\"\\u{}\"",
    "\"\\u12\"",
    "\"\\q\"",
    "\"\\x41\"",
    "'it\\'s'",
    "\"multi\nline\"",
    "\"crlf\r\nline\"",
    "\"\\",
    "\"",
    "'",
    // Punctuation.
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    ",",
    ";",
    ":",
    "::",
    ".",
    "..",
    "->",
    "?",
    "=",
    "+=",
    "-=",
    "*=",
    "/=",
    "%=",
    "+",
    "-",
    "*",
    "/",
    "%",
    "!",
    "&&",
    "||",
    "??",
    "==",
    "!=",
    "<",
    "<=",
    ">",
    ">=",
    // Slip operators.
    "++",
    "--",
    "**",
    "===",
    "!==",
    "=>",
    "<:",
    ">>",
    "..=",
    "...",
    // Characters that are not tokens, and the typographic characters that
    // models write for operators and quotes.
    "&",
    "|",
    "#",
    "@",
    "$",
    "~",
    "^",
    "`",
    "\\",
    "\u{a0}",
    "\u{201c}",
    "\u{2019}",
    "\u{2192}",
    "\u{2264}",
    "\u{2260}",
    "\u{d7}",
    "\u{2026}",
    // Control and bidirectional formatting characters.
    "\u{1b}",
    "\u{7f}",
    "\u{85}",
    "\u{9b}",
    "\u{61c}",
    "\u{200f}",
    "\u{202e}",
    "\u{2066}",
    // Comments and line breaks.
    "// note\n",
    "/* note */",
    "/**/",
    "/*",
    "*/",
    "\n",
    "\r\n",
    "\t",
];

/// Fragments inserted by the mutator, biased towards lexer edge cases.
const MUTATION_FRAGMENTS: &[&str] = &[
    "\"",
    "'",
    "/",
    "//",
    "/*",
    "*/",
    "\\",
    "\\u",
    "\\u{",
    "\\uD83D",
    "\\uDE00",
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    "0",
    "7",
    "9",
    "_",
    ".",
    "..",
    "::",
    ";",
    ",",
    " ",
    "\n",
    "\r\n",
    "\r",
    "\t",
    "a",
    "e",
    "E",
    "x",
    "=",
    "!",
    "<",
    ">",
    "+",
    "-",
    "*",
    "&",
    "|",
    "?",
    "#",
    "မ",
    "é",
    "😀",
    "\u{0}",
    "\u{a0}",
    "\u{200B}",
    "\u{201C}",
    "\u{FEFF}",
    "poo",
    "poof",
    "return",
    "if",
    "for",
    "use",
    "9223372036854775808",
    "1.5",
    "1e9",
    "1e999",
    "...",
    "f",
    "L",
    "\u{b5}",
    "\u{1b}",
    "\u{7f}",
    "\u{85}",
    "\u{9b}",
    "\u{61c}",
    "\u{200e}",
    "\u{202e}",
    "\u{2066}",
    "\u{2069}",
    "\u{2192}",
    "\u{2212}",
    "\u{2026}",
    "\u{2018}",
];

struct Case {
    generator: &'static str,
    label: String,
    input: String,
}

fn char_prefixes(name: &str, text: &str, out: &mut Vec<Case>) {
    let mut boundaries: Vec<usize> = text.char_indices().map(|(index, _)| index).collect();
    boundaries.push(text.len());
    for end in boundaries {
        out.push(Case {
            generator: "prefixes",
            label: format!("{name}[..{end}]"),
            input: text[..end].to_string(),
        });
    }
}

fn mutate(rng: &mut Rng, text: &str) -> String {
    let mut chars: Vec<char> = text.chars().collect();
    for _ in 0..rng.range(1, 8) {
        let at = rng.below(chars.len() + 1);
        match rng.below(4) {
            0 => {
                let fragment = rng.pick(MUTATION_FRAGMENTS);
                chars.splice(at..at, fragment.chars());
            }
            1 if !chars.is_empty() => {
                let start = at.min(chars.len() - 1);
                let end = (start + rng.range(1, 8)).min(chars.len());
                chars.drain(start..end);
            }
            2 if !chars.is_empty() => {
                let start = at.min(chars.len() - 1);
                let fragment = rng.pick(MUTATION_FRAGMENTS);
                chars.splice(start..=start, fragment.chars());
            }
            _ if !chars.is_empty() => {
                // Duplicate a short range, which tends to build nesting.
                let start = at.min(chars.len() - 1);
                let end = (start + rng.range(1, 16)).min(chars.len());
                let copy: Vec<char> = chars[start..end].to_vec();
                chars.splice(start..start, copy);
            }
            _ => {}
        }
    }
    chars.into_iter().collect()
}

/// v0.2 statement fragments, so token sequences look like real scripts.
const PHRASES: &[&str] = &[
    "poo x = ",
    "poo mut total: int = ",
    "poo v: vec[str] = ",
    "poo m: map[str, any] = ",
    "poof f(a: int, b: vec[str]) -> int {",
    "poof g() {",
    "return ",
    "}",
    "if x > 1 {",
    "} else if x == 2 {",
    "} else {",
    "while i < 3 {",
    "for i in 0..3 {",
    "for k in config {",
    "use std::math::{sqrt, PI};",
    "use tools::search;",
    "f(1, 2)",
    "v.push(1)",
    "(0..10).step(2)",
    "[1, 2][0]",
    "a < b < c",
    "c ? 1 : 2",
    "x and y",
    "poo a = b = 1;",
    "if x = 1 {",
    "a.b = 1;",
    "struct P {",
    "} elif x {",
    "} else {",
    "break;",
    "continue;",
    "f() = 1;",
    "{a: 1, a: 2}",
    "poo s: string = ",
    "{\"k\": 1, s: 'v'}",
    "1 + 2 * 3 % 4",
    "a ?? b",
    "!done && x || y",
    "x += 1;",
    "m[\"k\"] = 2.5e-3;",
    "println(\"total: \", total);",
    ";",
];

fn token_sequence(rng: &mut Rng) -> String {
    let mut out = String::new();
    for _ in 0..rng.range(1, 64) {
        if rng.below(3) == 0 {
            out.push_str(rng.pick(PHRASES));
        } else {
            out.push_str(rng.pick(TOKENS));
        }
        // An empty separator glues tokens together, which exercises longest
        // match (`=` `>` becomes `=>`, `1` `.` `5` becomes `1.5`).
        out.push_str(rng.pick(&[" ", " ", "", "", "\n"]));
    }
    out
}

/// Random scalar values from the whole Unicode range (never surrogates,
/// since a Rust `String` cannot hold them), biased towards ASCII.
fn random_unicode(rng: &mut Rng) -> String {
    let len = rng.range(0, 128);
    let mut out = String::with_capacity(len);
    while out.chars().count() < len {
        let candidate = match rng.below(4) {
            0 => rng.range(0x20, 0x7E) as u32,
            1 => rng.range(0, 0x7F) as u32,
            2 => rng.range(0x80, 0xFFFF) as u32,
            _ => rng.range(0x1_0000, 0x10_FFFF) as u32,
        };
        if let Some(ch) = char::from_u32(candidate) {
            out.push(ch);
        }
    }
    out
}

// ---------------------------------------------------------------------------
// Valid programs from the grammar
// ---------------------------------------------------------------------------

const NAMES: &[&str] = &[
    "a", "b", "x", "i", "n", "total", "items", "point", "result", "_tmp",
];
const MEMBER_NAMES: &[&str] = &["len", "push", "get", "has", "step", "and", "x", "keys"];
const MAP_KEYS: &[&str] = &[
    "a", "\"b c\"", "if", "step", "\"\"", "name", "'q'", "poo", "self", "struct",
];
const LITERALS: &[&str] = &[
    "0",
    "42",
    "9_223_372_036_854_775_807",
    "1.5",
    "2.0e-3",
    "true",
    "false",
    "null",
    "\"text\"",
    "\"esc\\n\\u{1F600}\"",
    "'single'",
    "\"မြန်မာ\"",
];
const CALLEES: &[&str] = &[
    "f",
    "println",
    "std::math::sqrt",
    "tools::search",
    "json::parse",
];
const SIMPLE_TYPES: &[&str] = &["int", "float", "bool", "str", "null", "any", "range"];
const ASSIGN_OPS: &[&str] = &["=", "+=", "-=", "*=", "/=", "%="];
/// The binary operators of §4.1 and their precedence levels.
const BINARY_OPS: &[(&str, u8)] = &[
    ("??", 1),
    ("||", 2),
    ("&&", 3),
    ("==", 4),
    ("!=", 4),
    ("<", 5),
    ("<=", 5),
    (">", 5),
    (">=", 5),
    ("..", 6),
    ("+", 7),
    ("-", 7),
    ("*", 8),
    ("/", 8),
    ("%", 8),
];
/// Levels above the binary operators: unary operators, then postfix
/// operators and primary expressions.
const UNARY_LEVEL: u8 = 9;
const POSTFIX_LEVEL: u8 = 10;

/// Generated expression text and the precedence level of its top operator.
struct Piece {
    text: String,
    level: u8,
    /// A number literal, which needs parentheses before `.`: `(1).len()`.
    number: bool,
}

impl Piece {
    fn atom(text: impl Into<String>) -> Self {
        Piece {
            text: text.into(),
            level: POSTFIX_LEVEL,
            number: false,
        }
    }

    /// The text, in parentheses unless its level is at least `level`.
    fn at_least(self, level: u8) -> String {
        if self.level >= level {
            self.text
        } else {
            format!("({})", self.text)
        }
    }
}

/// Builds random programs that are valid v0.2 syntax: `use` comes first,
/// `poof` only at the top level, `break` and `continue` only in loops, no
/// chained comparisons or ranges, no duplicate map keys, and nesting far
/// below `MAX_NESTING`. Each one must parse.
struct Grammar<'a> {
    rng: &'a mut Rng,
    out: String,
    indent: usize,
}

impl Grammar<'_> {
    fn program(rng: &mut Rng) -> String {
        let mut grammar = Grammar {
            rng,
            out: String::new(),
            indent: 0,
        };
        for _ in 0..grammar.rng.below(3) {
            let decl = grammar.use_decl();
            grammar.line(&decl);
        }
        for _ in 0..grammar.rng.range(1, 6) {
            if grammar.rng.below(4) == 0 {
                grammar.function();
            } else {
                grammar.statement(3, false);
            }
        }
        grammar.out
    }

    fn name(&mut self) -> &'static str {
        self.rng.pick(NAMES)
    }

    fn line(&mut self, text: &str) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(text);
        self.out.push('\n');
    }

    fn use_decl(&mut self) -> String {
        match self.rng.below(3) {
            0 => "use std::json;".to_string(),
            1 => format!("use tools::{};", self.name()),
            _ => {
                let items: Vec<&str> = NAMES.iter().take(self.rng.range(1, 4)).copied().collect();
                let trailing = if self.rng.below(2) == 0 { "," } else { "" };
                format!("use std::math::{{{}{trailing}}};", items.join(", "))
            }
        }
    }

    fn ty(&mut self, depth: usize) -> String {
        let base = match self.rng.below(if depth == 0 { 1 } else { 4 }) {
            0 => self.rng.pick(SIMPLE_TYPES).to_string(),
            1 => format!("vec[{}]", self.ty(depth - 1)),
            2 => format!("map[str, {}]", self.ty(depth - 1)),
            _ => format!("map[{}, {}]", self.ty(depth - 1), self.ty(depth - 1)),
        };
        if self.rng.below(4) == 0 {
            format!("{base}?")
        } else {
            base
        }
    }

    fn function(&mut self) {
        let params: Vec<String> = (0..self.rng.below(4))
            .map(|index| {
                let mutable = if self.rng.below(3) == 0 { "mut " } else { "" };
                format!("{mutable}p{index}: {}", self.ty(2))
            })
            .collect();
        let ret = match self.rng.below(2) {
            0 => String::new(),
            _ => format!(" -> {}", self.ty(2)),
        };
        let header = format!("poof {}({}){ret} {{", self.name(), params.join(", "));
        self.line(&header);
        self.body(3, false);
        self.line("}");
    }

    fn body(&mut self, depth: usize, in_loop: bool) {
        self.indent += 1;
        for _ in 0..self.rng.below(4) {
            self.statement(depth, in_loop);
        }
        self.indent -= 1;
    }

    fn statement(&mut self, depth: usize, in_loop: bool) {
        let choices = if depth == 0 { 4 } else { 9 };
        match self.rng.below(choices) {
            0 => {
                let mutable = if self.rng.below(2) == 0 { "mut " } else { "" };
                let ty = match self.rng.below(2) {
                    0 => String::new(),
                    _ => format!(": {}", self.ty(2)),
                };
                let text = format!("poo {mutable}{}{ty} = {};", self.name(), self.top_expr());
                self.line(&text);
            }
            1 => {
                let place = self.place();
                let op = self.rng.pick(ASSIGN_OPS);
                let text = format!("{place} {op} {};", self.top_expr());
                self.line(&text);
            }
            2 => {
                let text = format!("{};", self.call(2));
                self.line(&text);
            }
            3 => {
                let text = match (in_loop, self.rng.below(4)) {
                    (true, 0) => "break;".to_string(),
                    (true, 1) => "continue;".to_string(),
                    (_, 2) => "return;".to_string(),
                    _ => format!("return {};", self.top_expr()),
                };
                self.line(&text);
            }
            4 | 5 => self.if_stmt(depth, in_loop),
            6 => {
                let head = format!("while {} {{", self.condition());
                self.looped(&head, depth);
            }
            7 => {
                let head = format!("for {} in {} {{", self.name(), self.condition());
                self.looped(&head, depth);
            }
            _ => {
                self.line("{");
                self.body(depth - 1, in_loop);
                self.line("}");
            }
        }
    }

    fn looped(&mut self, head: &str, depth: usize) {
        self.line(head);
        self.body(depth - 1, true);
        self.line("}");
    }

    fn if_stmt(&mut self, depth: usize, in_loop: bool) {
        let head = format!("if {} {{", self.condition());
        self.line(&head);
        self.body(depth - 1, in_loop);
        for _ in 0..self.rng.below(3) {
            let head = format!("}} else if {} {{", self.condition());
            self.line(&head);
            self.body(depth - 1, in_loop);
        }
        if self.rng.below(2) == 0 {
            self.line("} else {");
            self.body(depth - 1, in_loop);
        }
        self.line("}");
    }

    /// An `if`, `while` or `for` head expression. One that starts with `{`
    /// starts with a map literal, and the body is the next `{`.
    fn condition(&mut self) -> String {
        self.top_expr()
    }

    /// An expression of random depth, at most 3, for a statement.
    fn top_expr(&mut self) -> String {
        let depth = self.rng.range(1, 3);
        self.expr(depth).text
    }

    fn place(&mut self) -> String {
        let mut place = self.name().to_string();
        for _ in 0..self.rng.below(3) {
            let index = self.expr(1).text;
            place.push_str(&format!("[{index}]"));
        }
        place
    }

    fn call(&mut self, depth: usize) -> String {
        let callee = self.rng.pick(CALLEES);
        let args = self.list(depth);
        format!("{callee}({args})")
    }

    /// Comma-separated expressions, sometimes with a trailing comma.
    fn list(&mut self, depth: usize) -> String {
        let count = self.rng.below(4);
        let items: Vec<String> = (0..count).map(|_| self.expr(depth).text).collect();
        let trailing = if count > 0 && self.rng.below(4) == 0 {
            ","
        } else {
            ""
        };
        format!("{}{trailing}", items.join(", "))
    }

    fn expr(&mut self, depth: usize) -> Piece {
        if depth == 0 {
            return self.atom(0);
        }
        match self.rng.below(7) {
            0 | 1 => self.atom(depth),
            2 | 3 => {
                let (op, level) = *self.rng.pick(BINARY_OPS);
                let lhs = self.expr(depth - 1);
                let rhs = self.expr(depth - 1);
                // Parentheses keep the tree as generated, and are required
                // where an operator does not chain (levels 4 to 6).
                let lhs_level = if (4..=6).contains(&level) {
                    level + 1
                } else {
                    level
                };
                Piece {
                    text: format!(
                        "{} {op} {}",
                        lhs.at_least(lhs_level),
                        rhs.at_least(level + 1)
                    ),
                    level,
                    number: false,
                }
            }
            4 => {
                // A space after `-` keeps `- -1` from lexing as `--`.
                let op = self.rng.pick(&["- ", "!"]);
                let operand = self.expr(depth - 1).at_least(UNARY_LEVEL);
                Piece {
                    text: format!("{op}{operand}"),
                    level: UNARY_LEVEL,
                    number: false,
                }
            }
            _ => self.postfix(depth),
        }
    }

    fn postfix(&mut self, depth: usize) -> Piece {
        let target = self.expr(depth - 1);
        let base = if target.number {
            format!("({})", target.text)
        } else {
            target.at_least(POSTFIX_LEVEL)
        };
        let text = match self.rng.below(4) {
            0 => format!("{base}[{}]", self.expr(depth - 1).text),
            1 => format!("{base}.{}", self.rng.pick(MEMBER_NAMES)),
            2 => {
                let name = self.rng.pick(MEMBER_NAMES);
                format!("{base}.{name}({})", self.list(depth - 1))
            }
            _ => format!("{base}({})", self.list(depth - 1)),
        };
        Piece::atom(text)
    }

    fn atom(&mut self, depth: usize) -> Piece {
        let choices = if depth == 0 { 3 } else { 6 };
        match self.rng.below(choices) {
            0 => {
                let text = self.rng.pick(LITERALS);
                Piece {
                    text: text.to_string(),
                    level: POSTFIX_LEVEL,
                    number: text.starts_with(|c: char| c.is_ascii_digit()),
                }
            }
            1 => Piece::atom(self.name()),
            2 => Piece::atom(
                *self
                    .rng
                    .pick(&["std::math::PI", "tools::search", "a::b::c"]),
            ),
            3 => Piece::atom(format!("[{}]", self.list(depth - 1))),
            4 => {
                let count = self.rng.below(4);
                let mut keys: Vec<&str> = MAP_KEYS.to_vec();
                let entries: Vec<String> = (0..count)
                    .map(|_| {
                        let key = keys.swap_remove(self.rng.below(keys.len()));
                        format!("{key}: {}", self.expr(depth - 1).text)
                    })
                    .collect();
                Piece::atom(format!("{{{}}}", entries.join(", ")))
            }
            _ => Piece::atom(format!("({})", self.expr(depth - 1).text)),
        }
    }
}

const ONE_MIB: usize = 1024 * 1024;
const NESTING_DEPTH: usize = 10_000;
/// Statements, list items or map entries in the wide inputs, which check
/// that parsing stays linear in their number.
const WIDE_COUNT: usize = 10_000;

fn nested(open: &str, inner: &str, close: &str) -> String {
    format!(
        "poo x = {}{}{};",
        open.repeat(NESTING_DEPTH),
        inner,
        close.repeat(NESTING_DEPTH)
    )
}

fn quoted(body: &str) -> String {
    format!("\"{body}\"")
}

/// One case per pathological shape, each under its own generator name so a
/// single known crasher can be skipped without hiding the others.
fn pathological_cases() -> Vec<Case> {
    let thirty_digits = "123456789012345678901234567890";
    let cases: Vec<(&'static str, String)> = vec![
        ("deep_paren_unclosed", "(".repeat(NESTING_DEPTH)),
        ("deep_paren_balanced", nested("(", "1", ")")),
        ("deep_bracket_unclosed", "[".repeat(NESTING_DEPTH)),
        ("deep_bracket_balanced", nested("[", "1", "]")),
        ("deep_curly_unclosed", "{".repeat(NESTING_DEPTH)),
        ("deep_curly_balanced", nested("{", "", "}")),
        ("deep_if_blocks", "if true {".repeat(NESTING_DEPTH)),
        (
            "deep_unary_not",
            format!("poo x = {}true;", "!".repeat(NESTING_DEPTH)),
        ),
        (
            "deep_unary_minus",
            format!("poo x = {}1;", "- ".repeat(NESTING_DEPTH)),
        ),
        (
            "long_binary_chain",
            format!("poo x = 1{};", " + 1".repeat(NESTING_DEPTH)),
        ),
        (
            "long_mixed_chain",
            format!(
                "poo x = 1{};",
                " * 1 + 1 - 1 / 1 % 1 && 1 || 1 ?? 1".repeat(NESTING_DEPTH / 8)
            ),
        ),
        (
            "long_comparison_chain",
            format!("poo x = 1{};", " < 1".repeat(NESTING_DEPTH)),
        ),
        (
            "long_range_chain",
            format!("poo x = 1{};", "..1".repeat(NESTING_DEPTH)),
        ),
        (
            "deep_unary_mixed",
            format!("poo x = {}1;", "- !".repeat(NESTING_DEPTH)),
        ),
        (
            "deep_paren_operators",
            format!(
                "poo x = {}1{};",
                "1 ?? 1 || 1 && 1 == 1 < 1 .. 1 + 1 * -(".repeat(NESTING_DEPTH),
                ")".repeat(NESTING_DEPTH)
            ),
        ),
        ("deep_call_args", nested("f(", "1", ")")),
        ("deep_method_args", nested("v.m(", "1", ")")),
        ("deep_index_args", nested("v[", "0", "]")),
        ("deep_map_values", nested("{a: ", "1", "}")),
        (
            "long_call_chain",
            format!("poo x = f{};", "(1)".repeat(NESTING_DEPTH)),
        ),
        (
            "long_index_chain",
            format!("poo x = v{};", "[0]".repeat(NESTING_DEPTH)),
        ),
        (
            "long_method_chain",
            format!("poo x = v{};", ".m()".repeat(NESTING_DEPTH)),
        ),
        (
            "long_field_chain",
            format!("poo x = v{};", ".f".repeat(NESTING_DEPTH)),
        ),
        (
            "long_path",
            format!("poo x = a{};", "::b".repeat(NESTING_DEPTH)),
        ),
        (
            "deep_assignment_place",
            format!(
                "v{}0{} = 1;",
                "[v".repeat(NESTING_DEPTH),
                "]".repeat(NESTING_DEPTH)
            ),
        ),
        (
            "deep_blocks_balanced",
            format!("{}{}", "{".repeat(NESTING_DEPTH), "}".repeat(NESTING_DEPTH)),
        ),
        (
            "deep_while_balanced",
            format!(
                "{}break;{}",
                "while true { ".repeat(NESTING_DEPTH),
                "}".repeat(NESTING_DEPTH)
            ),
        ),
        (
            "deep_else_if",
            format!(
                "if a {{ }}{} else {{ }}",
                " else if a { }".repeat(NESTING_DEPTH)
            ),
        ),
        (
            "deep_function_body",
            format!(
                "poof f() {{ {} }}",
                "for x in xs { if x { ".repeat(NESTING_DEPTH / 2)
            ),
        ),
        (
            "deep_vec_type",
            format!(
                "poo x: {}int{} = [];",
                "vec[".repeat(NESTING_DEPTH),
                "]".repeat(NESTING_DEPTH)
            ),
        ),
        (
            "deep_map_type",
            format!(
                "poof f(m: {}int{}) {{ }}",
                "map[str, ".repeat(NESTING_DEPTH),
                "]?".repeat(NESTING_DEPTH)
            ),
        ),
        (
            "many_statements",
            "poo x = [1, {a: 2}];\n".repeat(WIDE_COUNT),
        ),
        ("many_uses", "use a::b;".repeat(WIDE_COUNT)),
        (
            "huge_vec_literal",
            format!("return [{}];", "1,".repeat(WIDE_COUNT)),
        ),
        (
            "huge_map_literal",
            format!(
                "return {{{}}};",
                (0..WIDE_COUNT)
                    .map(|i| format!("k{i}: {i},"))
                    .collect::<String>()
            ),
        ),
        (
            "huge_map_duplicate_key_last",
            format!(
                "return {{{}k0: 0}};",
                (0..WIDE_COUNT)
                    .map(|i| format!("k{i}: {i},"))
                    .collect::<String>()
            ),
        ),
        (
            "huge_call_arguments",
            format!("f({});", "x, ".repeat(WIDE_COUNT)),
        ),
        (
            "huge_whitespace",
            format!("{}return 1;", " ".repeat(ONE_MIB)),
        ),
        (
            "huge_crlf_lines",
            format!("{}x", "\r\n".repeat(ONE_MIB / 2)),
        ),
        (
            "huge_line_comments",
            format!("{}return 1;", "//\n".repeat(ONE_MIB / 3)),
        ),
        (
            "huge_block_comments",
            format!("{}return 1;", "/**/".repeat(ONE_MIB / 4)),
        ),
        (
            "huge_line_comment_body",
            format!("//{}\nreturn 1;", "x".repeat(ONE_MIB)),
        ),
        (
            "huge_block_comment_body",
            format!("/*{}*/return 1;", "x\n".repeat(ONE_MIB / 2)),
        ),
        (
            "huge_unterminated_block_comment",
            format!("/*{}", "/* ".repeat(ONE_MIB / 3)),
        ),
        ("huge_token_run", ";".repeat(ONE_MIB)),
        ("int_literal_30_digits", format!("poo x = {thirty_digits};")),
        (
            "int_literal_30_digits_range",
            format!("for i in {thirty_digits}..1 {{}}"),
        ),
        (
            "float_literal_30_digits",
            format!("poo x = {thirty_digits}.{thirty_digits};"),
        ),
        ("int_literal_1mib", "9".repeat(ONE_MIB)),
        (
            "int_literal_1mib_separators",
            format!("{}1", "1_".repeat(ONE_MIB / 2)),
        ),
        ("float_literal_1mib", format!("0.{}", "1".repeat(ONE_MIB))),
        ("float_exponent_1mib", format!("1e{}", "9".repeat(ONE_MIB))),
        ("leading_zeros_1mib", format!("{}1", "0".repeat(ONE_MIB))),
        (
            "identifier_100k",
            format!("poo {} = 1;", "a".repeat(100_000)),
        ),
        (
            "non_ascii_identifier_100k",
            format!("poo a{} = 1;", "é".repeat(100_000)),
        ),
        (
            "string_1mib",
            format!("poo x = {};", quoted(&"s".repeat(ONE_MIB))),
        ),
        ("string_1mib_escapes", quoted(&"\\n".repeat(ONE_MIB / 2))),
        ("string_1mib_lone_cr", quoted(&"\r".repeat(ONE_MIB))),
        (
            "string_unicode_escapes",
            quoted(&"\\u{1F600}".repeat(100_000)),
        ),
        (
            "string_surrogate_pairs",
            quoted(&"\\uD83D\\uDE00".repeat(50_000)),
        ),
        (
            "unicode_escape_1mib_digits",
            quoted(&format!("\\u{{{}}}", "0".repeat(ONE_MIB))),
        ),
        (
            "unterminated_string_1mib",
            format!("\"{}", "s".repeat(ONE_MIB)),
        ),
        ("unterminated_string_eof", "poo x = \"abc".to_string()),
        (
            "unterminated_string_escape_eof",
            "poo x = \"abc\\".to_string(),
        ),
        ("unterminated_single_quote_eof", "poo x = 'a".to_string()),
        ("unterminated_braced_escape_eof", "\"\\u{12".to_string()),
        ("unterminated_json_escape_eof", "\"\\u12".to_string()),
        (
            "unterminated_surrogate_pair_eof",
            "\"\\uD83D\\u".to_string(),
        ),
        ("unterminated_comment_eof", "/* never closed".to_string()),
        ("lone_quote", "\"".to_string()),
        ("non_ascii_identifier", "poo မြန်မာ = 1;".to_string()),
        ("non_ascii_string", "poo x = \"မြန်မာ 😀\";".to_string()),
        ("nul_and_controls", "poo x = 1;\u{0}\u{1}\u{7F}".to_string()),
        (
            "controls_in_string",
            "poo x = \"\u{0}\u{1}\u{1b}[2J\u{7f}\u{9b}\";".to_string(),
        ),
        ("bom_prefix", "\u{FEFF}poo x = 1;".to_string()),
        ("bom_only", "\u{FEFF}".to_string()),
        ("double_bom", "\u{FEFF}\u{FEFF}".to_string()),
        (
            "slip_operators",
            "++ -- ** === !== => <: >> ..= ...".to_string(),
        ),
        (
            "long_line_error_at_end",
            format!("{}@", "poo x = 1; ".repeat(ONE_MIB / 11)),
        ),
        (
            "long_line_error_in_middle",
            format!("{}@{}", "x ".repeat(ONE_MIB / 4), " y".repeat(ONE_MIB / 4)),
        ),
        (
            "long_line_wide_chars",
            format!("\"{}\" @", "\u{1F600}".repeat(ONE_MIB / 8)),
        ),
        (
            "long_line_unterminated_string",
            format!("poo s = \"{}", "\u{e9}".repeat(ONE_MIB / 2)),
        ),
        (
            "increment_after_long_identifier",
            format!("{}++", "a".repeat(100_000)),
        ),
        (
            "number_suffix_1mib",
            format!("1{}", "\u{b5}".repeat(ONE_MIB / 2)),
        ),
        ("float_overflow", "poo x = 1e999;".to_string()),
        (
            "trojan_source",
            "poo s = \"\u{202e} } \u{2066}\"; \u{202e}// \u{2069}".to_string(),
        ),
        (
            "c1_and_bidi_outside_strings",
            "poo x\u{85}= 1;\u{9b}\u{61c}\u{200e}".to_string(),
        ),
        (
            "typographic_operators",
            "poof f(a: int) \u{2192} int { return a \u{2264} 1; }".to_string(),
        ),
        ("empty", String::new()),
    ];
    cases
        .into_iter()
        .map(|(generator, input)| Case {
            generator,
            label: generator.to_string(),
            input,
        })
        .collect()
}

/// Builds every input. Random generators each draw from their own stream.
fn build_cases(config: &Config, corpus: &[(String, String)]) -> Vec<Case> {
    let mut cases = Vec::new();

    for (name, text) in corpus {
        char_prefixes(name, text, &mut cases);
    }

    if !corpus.is_empty() {
        let mut rng = Rng::new(config.seed ^ fnv1a("mutations"));
        for index in 0..config.iters {
            let (name, text) = rng.pick(corpus);
            cases.push(Case {
                generator: "mutations",
                label: format!("mutation #{index} of {name}"),
                input: mutate(&mut rng, text),
            });
        }
    }

    let mut rng = Rng::new(config.seed ^ fnv1a("tokens"));
    for index in 0..config.iters {
        cases.push(Case {
            generator: "tokens",
            label: format!("token sequence #{index}"),
            input: token_sequence(&mut rng),
        });
    }

    let mut rng = Rng::new(config.seed ^ fnv1a("grammar"));
    let mut programs = Vec::new();
    for index in 0..config.iters / 5 {
        let program = Grammar::program(&mut rng);
        programs.push((format!("program #{index}"), program));
    }
    let mut rng = Rng::new(config.seed ^ fnv1a("grammar_mutations"));
    for index in 0..config.iters / 5 {
        let (name, text) = rng.pick(&programs);
        cases.push(Case {
            generator: "grammar_mutations",
            label: format!("mutation #{index} of {name}"),
            input: mutate(&mut rng, text),
        });
    }
    cases.extend(programs.into_iter().map(|(label, input)| Case {
        generator: "grammar",
        label,
        input,
    }));

    let mut rng = Rng::new(config.seed ^ fnv1a("unicode"));
    for index in 0..config.iters / 4 {
        cases.push(Case {
            generator: "unicode",
            label: format!("unicode #{index}"),
            input: random_unicode(&mut rng),
        });
    }

    cases.extend(pathological_cases());
    cases
}

// ---------------------------------------------------------------------------
// Worker thread
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq)]
enum Outcome {
    Ok,
    Panic { location: String, message: String },
}

thread_local! {
    static LAST_PANIC: RefCell<Option<(String, String)>> = const { RefCell::new(None) };
}

const WORKER_NAME: &str = "never-panics-worker";

/// Records a worker panic instead of printing it, so thousands of expected
/// panics do not flood the output. Panics on other threads still print.
fn quiet_hook(info: &panic::PanicHookInfo<'_>) {
    if thread::current().name() != Some(WORKER_NAME) {
        eprintln!("{info}");
        return;
    }
    let location = info
        .location()
        .map(|location| format!("{}:{}", location.file(), location.line()))
        .unwrap_or_else(|| "<unknown location>".to_string());
    let message = info
        .payload_as_str()
        .unwrap_or("<non-string panic payload>")
        .to_string();
    LAST_PANIC.with(|slot| *slot.borrow_mut() = Some((location, message)));
}

/// A long-lived thread with a fixed stack that checks one input at a time.
struct Worker {
    jobs: Sender<String>,
    results: Receiver<Outcome>,
}

impl Worker {
    fn spawn() -> Self {
        let (jobs, job_rx) = mpsc::channel::<String>();
        let (result_tx, results) = mpsc::channel();
        thread::Builder::new()
            .name(WORKER_NAME.to_string())
            .stack_size(WORKER_STACK_BYTES)
            .spawn(move || {
                for input in job_rx {
                    LAST_PANIC.with(|slot| *slot.borrow_mut() = None);
                    let outcome = match panic::catch_unwind(AssertUnwindSafe(|| {
                        check_source(&input);
                    })) {
                        Ok(()) => Outcome::Ok,
                        Err(_) => {
                            let (location, message) = LAST_PANIC
                                .with(|slot| slot.borrow_mut().take())
                                .unwrap_or_default();
                            Outcome::Panic { location, message }
                        }
                    };
                    if result_tx.send(outcome).is_err() {
                        break;
                    }
                }
            })
            .unwrap_or_else(|error| panic!("failed to spawn the worker thread: {error}"));
        Worker { jobs, results }
    }

    /// Runs one input. `Err` means the worker hung or died.
    fn run(&self, input: &str) -> Result<Outcome, String> {
        self.jobs
            .send(input.to_string())
            .map_err(|_| "worker thread exited".to_string())?;
        match self.results.recv_timeout(HANG_TIMEOUT) {
            Ok(outcome) => Ok(outcome),
            Err(RecvTimeoutError::Timeout) => Err(format!(
                "lexing and parsing did not finish within {HANG_TIMEOUT:?} (possible infinite \
                 loop)"
            )),
            Err(RecvTimeoutError::Disconnected) => Err("worker thread exited".to_string()),
        }
    }
}

// ---------------------------------------------------------------------------
// Minimization and reporting
// ---------------------------------------------------------------------------

/// Shrinks a panicking input while it still panics at the same location.
/// Bounded by `MINIMIZE_BUDGET` and `MINIMIZE_MAX_ATTEMPTS`.
struct Minimizer<'a> {
    worker: &'a Worker,
    location: &'a str,
    started: Instant,
    attempts: usize,
}

impl Minimizer<'_> {
    /// `None` once the budget is spent.
    fn still_fails(&mut self, candidate: &[char]) -> Option<bool> {
        if self.attempts >= MINIMIZE_MAX_ATTEMPTS || self.started.elapsed() > MINIMIZE_BUDGET {
            return None;
        }
        self.attempts += 1;
        let text: String = candidate.iter().collect();
        Some(matches!(
            self.worker.run(&text),
            Ok(Outcome::Panic { location, .. }) if location == self.location
        ))
    }

    /// Greedy chunk deletion with halving chunk sizes.
    fn delete_chunks(&mut self, chars: &mut Vec<char>) -> Option<()> {
        let mut chunk = chars.len().div_ceil(2).max(1);
        loop {
            let mut start = 0;
            while start < chars.len() {
                let end = (start + chunk).min(chars.len());
                let mut candidate = chars.clone();
                candidate.drain(start..end);
                if self.still_fails(&candidate)? {
                    *chars = candidate;
                } else {
                    start += chunk;
                }
            }
            if chunk == 1 {
                return Some(());
            }
            chunk = chunk.div_ceil(2);
        }
    }

    /// Keeps the shortest failing suffix, then the shortest failing prefix.
    /// Chunk deletion alone gets stuck when every smaller deletion breaks the
    /// syntax that leads to the panic.
    fn trim_ends(&mut self, chars: &mut Vec<char>) -> Option<()> {
        for start in (1..chars.len()).rev() {
            if self.still_fails(&chars[start..])? {
                chars.drain(..start);
                break;
            }
        }
        for end in 1..chars.len() {
            if self.still_fails(&chars[..end])? {
                chars.truncate(end);
                break;
            }
        }
        Some(())
    }
}

fn minimize(worker: &Worker, input: &str, location: &str) -> String {
    let mut minimizer = Minimizer {
        worker,
        location,
        started: Instant::now(),
        attempts: 0,
    };
    let mut chars: Vec<char> = input.chars().collect();
    loop {
        let before = chars.len();
        if minimizer.delete_chunks(&mut chars).is_none()
            || minimizer.trim_ends(&mut chars).is_none()
            || chars.len() == before
        {
            break;
        }
    }
    chars.into_iter().collect()
}

fn escaped_preview(text: &str) -> String {
    const LIMIT: usize = 400;
    let count = text.chars().count();
    if count <= LIMIT {
        format!("{text:?}")
    } else {
        let head: String = text.chars().take(LIMIT).collect();
        format!("{head:?}... ({count} chars total)")
    }
}

/// An unknown panic, grouped by its source location.
struct Failure {
    label: String,
    location: String,
    message: String,
    minimized: String,
    minimized_message: String,
    hits: usize,
}

// ---------------------------------------------------------------------------
// The test
// ---------------------------------------------------------------------------

#[test]
fn syntax_never_panics() {
    let started = Instant::now();
    let config = Config::from_env().unwrap_or_else(|error| panic!("{error}"));
    let known = parse_known_crashers(KNOWN_CRASHERS).unwrap_or_else(|error| panic!("{error}"));
    for (name, text) in V02_SEEDS {
        if let Err(error) = parse(text) {
            panic!("{name} must parse cleanly:\n{}", error.render(text, name));
        }
    }
    let corpus = load_corpus();
    let cases = build_cases(&config, &corpus);

    if let Some(only) = &config.only {
        assert!(
            cases.iter().any(|case| case.generator == only.as_str()),
            "POO_FUZZ_ONLY names an unknown generator: {only:?}"
        );
    }

    let skipped_generator = |generator: &str| {
        if config.only.as_deref().is_some_and(|only| only != generator) {
            return true;
        }
        !config.include_known
            && known
                .iter()
                .any(|entry| matches!(entry.kind, KnownKind::Generator) && entry.key == generator)
    };
    let known_panic = |message: &str| {
        known.iter().position(|entry| {
            matches!(entry.kind, KnownKind::Panic) && message.contains(&entry.key)
        })
    };

    let previous_hook = panic::take_hook();
    panic::set_hook(Box::new(quiet_hook));

    let worker = Worker::spawn();
    let mut tried = 0usize;
    let mut skipped = 0usize;
    let mut known_hits = vec![0usize; known.len()];
    let mut failures: Vec<Failure> = Vec::new();
    let mut unreported: Vec<(String, usize)> = Vec::new();
    let mut hang: Option<String> = None;

    for case in &cases {
        if skipped_generator(case.generator) {
            skipped += 1;
            continue;
        }
        tried += 1;
        let (location, message) = match worker.run(&case.input) {
            Ok(Outcome::Ok) => continue,
            Ok(Outcome::Panic { location, message }) => (location, message),
            Err(error) => {
                hang = Some(format!(
                    "[{}] {}: {error}\n  input: {}",
                    case.generator,
                    case.label,
                    escaped_preview(&case.input)
                ));
                break;
            }
        };
        if let Some(index) = known_panic(&message) {
            known_hits[index] += 1;
        } else if let Some(failure) = failures.iter_mut().find(|f| f.location == location) {
            failure.hits += 1;
        } else if let Some(entry) = unreported.iter_mut().find(|(at, _)| *at == location) {
            entry.1 += 1;
        } else if failures.len() < MAX_REPORTED_FAILURES {
            let minimized = minimize(&worker, &case.input, &location);
            let minimized_message = match worker.run(&minimized) {
                Ok(Outcome::Panic { message, .. }) => message,
                _ => message.clone(),
            };
            failures.push(Failure {
                label: format!("[{}] {}", case.generator, case.label),
                location,
                message,
                minimized,
                minimized_message,
                hits: 1,
            });
        } else {
            unreported.push((location, 1));
        }
    }

    panic::set_hook(previous_hook);

    let failure_hits = failures.iter().map(|failure| failure.hits).sum::<usize>()
        + unreported.iter().map(|(_, hits)| hits).sum::<usize>();
    let mut report = String::new();
    let _ = writeln!(
        report,
        "never_panics: seed={:#x} iters={} corpus_texts={} inputs_tried={tried} \
         known_skipped={skipped} known_panics={} failures={failure_hits} elapsed={:.2?}",
        config.seed,
        config.iters,
        corpus.len(),
        known_hits.iter().sum::<usize>(),
        started.elapsed(),
    );
    for (entry, hits) in known.iter().zip(&known_hits) {
        match entry.kind {
            KnownKind::Generator if !config.include_known => {
                let _ = writeln!(
                    report,
                    "  known {} (skipped generator {}): {}",
                    entry.issue, entry.key, entry.description
                );
            }
            KnownKind::Panic if *hits > 0 => {
                let _ = writeln!(
                    report,
                    "  known {} ({hits} panics matching {:?}): {}",
                    entry.issue, entry.key, entry.description
                );
            }
            _ => {}
        }
    }
    println!("{report}");

    if let Some(hang) = hang {
        panic!("the lexer or parser hung, or its worker died:\n{hang}");
    }

    if failure_hits > 0 {
        let mut message = format!(
            "{} distinct panic location(s) in the lexer, parser or diagnostics (seed {:#x}):\n",
            failures.len() + unreported.len(),
            config.seed
        );
        for failure in &failures {
            let _ = writeln!(
                message,
                "\n- {} panicked at {} ({} hit(s))\n  panic: {}\n  minimized input: {}\n  \
                 minimized panic: {}",
                failure.label,
                failure.location,
                failure.hits,
                failure.message,
                escaped_preview(&failure.minimized),
                failure.minimized_message,
            );
        }
        for (location, hits) in &unreported {
            let _ = writeln!(message, "\n- not minimized: {location} ({hits} hit(s))");
        }
        let _ = writeln!(
            message,
            "\nFix the panic, or list it in tests/never_panics/known_crashers.txt with its issue."
        );
        panic!("{message}");
    }

    // The worker has run every generated program without a panic, so they
    // are safe to parse here.
    for case in &cases {
        if case.generator != "grammar" || skipped_generator(case.generator) {
            continue;
        }
        if let Err(error) = parse(&case.input) {
            panic!(
                "{} is a valid program but failed to parse (seed {:#x}):\n{}\n{}",
                case.label,
                config.seed,
                case.input,
                error.render(&case.input, "generated.poo")
            );
        }
    }
}
