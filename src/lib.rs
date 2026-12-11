//! # PooLang
//!
//! PooLang is becoming a sandboxed scripting language for AI agents: LLM agents
//! write PooLang programs, and a host application runs them with only the
//! capabilities and tools it grants, under resource budgets, deterministically,
//! and with diagnostics an LLM can read and act on. The core crate stays free of
//! external dependencies.
//!
//! The `poo` CLI still runs the v0.1 tree-walking interpreter: a lexer
//! ([`lexer`]), a parser that builds the AST ([`ast`], [`parser`]), and an
//! interpreter ([`interpreter`]). Some inputs can still crash it instead of
//! returning an error.
//!
//! The v0.2 core is built next to it, following
//! `docs/src/reference/language.md`, and is embedded through [`Engine`]:
//!
//! - [`diag`]: source spans, the diagnostic code catalogue, and human and JSON
//!   rendering of diagnostics.
//! - [`syntax`]: the v0.2 tokens, lexer ([`syntax::lex`]), syntax tree
//!   ([`syntax::ast`]) and parser ([`syntax::parse`]).
//! - [`check`]: the static checks that run before execution
//!   ([`check::check`]): names, scopes, `mut`, function arity, `std` paths
//!   and tool grants ([`check::Grants`]).
//! - [`runtime`]: the v0.2 values ([`runtime::Value`]), the evaluator
//!   ([`runtime::run`]), the prelude, the output sink and the step and
//!   call-depth budgets.
//!
//! ## Embedding API
//!
//! [`Engine`] holds the [`Budget`] and the tool [`Grants`] for the scripts
//! it runs. [`Engine::check`] lexes, parses and checks a script;
//! [`Engine::run`] does the same and then runs it, so nothing executes when
//! the checks fail. Every failure is a [`Diagnostic`].
//!
//! ```rust
//! use poo::Engine;
//!
//! let engine = Engine::new().with_max_steps(10_000);
//! let run = engine.run("println(\"hi\"); return [1, 2];").unwrap();
//! assert_eq!(run.output, "hi\n");
//! assert_eq!(run.result.to_string(), "[1, 2]");
//!
//! let error = engine.check("poo x = 1; x = 2;").unwrap_err();
//! assert_eq!(error.code.as_str(), "E0303");
//! ```
//!
//! The v0.1 functions remain until the CLI switches to the v0.2 core (#121):
//!
//! - [`run_source_checked`] runs source text and returns the program's result.
//! - [`run_file_checked`] reads a file and runs it.
//! - Both return `Result<Option<interpreter::Value>, LangError>`; the error's
//!   [`LangErrorKind`] is `Io`, `Parse` or `Runtime`.
//! - [`run_source`] and [`run_file`] are convenience wrappers that panic on error;
//!   prefer the checked variants when embedding.
//!
//! ```rust
//! use poo::{run_source_checked, interpreter::Value};
//!
//! let source = "poo x <: 10; return x;".to_string();
//! let result = run_source_checked(source).unwrap();
//! assert_eq!(result, Some(Value::Int(10)));
//! ```

pub mod ast;
pub mod check;
pub mod diag;
pub mod errors;
pub mod interpreter;
pub mod lexer;
pub mod parser;
pub mod runtime;
pub mod syntax;
pub mod type_inference;
pub mod visitor;

pub use check::Grants;
pub use diag::Diagnostic;
pub use runtime::{Budget, OutputSink, Value};

use errors::{LangError, LangErrorKind};
use interpreter::Interpreter;
use lexer::Lexer;
use parser::Parser;
use std::fs;

/// Runs PooLang scripts with the budgets and tool grants that a host
/// chooses.
///
/// An engine is a configuration: the [`Budget`] for each run and the tool
/// [`Grants`]. It keeps no state between calls, so one engine can check
/// and run any number of scripts, and the same script with the same engine
/// always ends the same way (§12 of the language reference).
///
/// Every failure is a [`Diagnostic`] whose code says which stage stopped
/// the script: E01xx for the lexer, E02xx for the parser, E03xx for the
/// static checks, E0601 for a tool the engine has not granted, E04xx for a
/// runtime error, E05xx for an exceeded budget, and E08xx for a source too
/// large to run or an engine that could not run it. A failure before the run
/// starts means no statement executed.
///
/// ```
/// use poo::{Budget, Engine};
///
/// let engine = Engine::new()
///     .with_budget(Budget::default().with_max_steps(1_000))
///     .grant("tools::search");
/// assert_eq!(engine.budget().max_steps, 1_000);
/// assert!(engine.grants().is_granted("tools::search"));
///
/// let error = engine.run("while true {}").unwrap_err();
/// assert_eq!(error.diagnostic.code.as_str(), "E0501");
/// ```
#[derive(Debug, Clone, Default)]
pub struct Engine {
    budget: Budget,
    grants: Grants,
}

/// What a successful [`Engine::run`] produced.
///
/// The result is a [`Value`], which shares its storage through `Rc`, so a
/// `RunOutput` is not `Send`. A host that moves results between threads,
/// such as an async host, must convert the value first, for example to its
/// display form with `result.to_string()` (see #150).
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct RunOutput {
    /// Everything the script printed with `print` and `println`.
    pub output: String,
    /// The script result: the value of a top-level `return`, or `null` if
    /// the script ran to its end.
    pub result: Value,
}

/// A failed [`Engine::run`]: the diagnostic, and everything the script
/// printed before it (§10). The output is empty when the script failed the
/// checks, because then nothing ran.
///
/// It displays as its diagnostic and converts into it with
/// [`Diagnostic::from`]. Unlike [`RunOutput`], it holds no [`Value`], so it
/// is `Send` and can cross threads as it is (see #150).
///
/// ```
/// use poo::{Diagnostic, Engine};
///
/// let error = Engine::new()
///     .run("println(\"before\"); fail(\"stop\");")
///     .unwrap_err();
/// assert_eq!(error.output, "before\n");
/// assert_eq!(error.to_string(), error.diagnostic.to_string());
/// assert_eq!(Diagnostic::from(error).code.as_str(), "E0418");
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct RunError {
    /// Everything the script printed before the failure.
    pub output: String,
    /// What stopped the script.
    pub diagnostic: Diagnostic,
}

impl std::fmt::Display for RunError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(&self.diagnostic, f)
    }
}

impl std::error::Error for RunError {}

impl From<RunError> for Diagnostic {
    fn from(error: RunError) -> Diagnostic {
        error.diagnostic
    }
}

impl Engine {
    /// An engine with the default budget of §12 (1,000,000 steps and a call
    /// depth of 128) and no tools granted.
    pub fn new() -> Engine {
        Engine::default()
    }

    /// The engine with its budget replaced by `budget`.
    pub fn with_budget(mut self, budget: Budget) -> Engine {
        self.budget = budget;
        self
    }

    /// The engine with its step budget set to `max_steps` (E0501 beyond
    /// it).
    pub fn with_max_steps(mut self, max_steps: u64) -> Engine {
        self.budget = self.budget.with_max_steps(max_steps);
        self
    }

    /// The engine with its call-depth budget set to `max_depth` (E0502 for
    /// the call beyond it). Values above
    /// [`MAX_CALL_DEPTH`](runtime::MAX_CALL_DEPTH) count as that limit.
    pub fn with_max_depth(mut self, max_depth: u32) -> Engine {
        self.budget = self.budget.with_max_depth(max_depth);
        self
    }

    /// The engine with the host tool at `path` granted. A script that
    /// names a tool the engine has not granted fails the checks with E0601,
    /// before any statement runs.
    ///
    /// `path` is the full path of one tool, such as `tools::search`. A
    /// grant covers that exact path only, so `tools::web` does not grant
    /// `tools::web::get`, and a string that is not a full tool path, such
    /// as `search`, has no effect.
    ///
    /// Granting a tool only lets a script pass the checks for now: the
    /// engine cannot call host tools until they land (#135), so a run that
    /// reaches a tool fails with E0601.
    pub fn grant(mut self, path: impl Into<String>) -> Engine {
        self.grants.grant(path);
        self
    }

    /// The engine with its grants replaced by `grants`.
    pub fn with_grants(mut self, grants: Grants) -> Engine {
        self.grants = grants;
        self
    }

    /// The budget for each run.
    pub fn budget(&self) -> &Budget {
        &self.budget
    }

    /// The tools this engine grants.
    pub fn grants(&self) -> &Grants {
        &self.grants
    }

    /// Lexes, parses and checks `src` without running it, and returns the
    /// first problem.
    ///
    /// ```
    /// use poo::Engine;
    ///
    /// let engine = Engine::new();
    /// assert!(engine.check("println(1 / 0);").is_ok());
    ///
    /// let error = engine.check("println(totl);").unwrap_err();
    /// assert_eq!(error.to_string(), "error[E0301]: `totl` is not declared");
    /// ```
    pub fn check(&self, src: &str) -> Result<(), Diagnostic> {
        let program = syntax::parse(src)?;
        check::check(&program, &self.grants)
    }

    /// Checks `src` like [`check`](Engine::check), then runs it and returns
    /// what it printed with its result, or with the diagnostic that stopped
    /// it ([`RunError`]). Output printed before an error is kept (§10).
    ///
    /// The result is a [`Value`], which is not `Send`; see [`RunOutput`]
    /// and #150. To stream the output as the script prints it, use
    /// [`run_with_sink`](Engine::run_with_sink).
    ///
    /// ```
    /// use poo::Engine;
    ///
    /// let run = Engine::new().run("println(\"a\", 1); return {ok: true};").unwrap();
    /// assert_eq!(run.output, "a 1\n");
    /// assert_eq!(run.result.to_string(), r#"{"ok": true}"#);
    /// ```
    pub fn run(&self, src: &str) -> Result<RunOutput, RunError> {
        let mut output = String::new();
        match self.run_with_sink(src, &mut output) {
            Ok(result) => Ok(RunOutput { output, result }),
            Err(diagnostic) => Err(RunError { output, diagnostic }),
        }
    }

    /// Checks `src` like [`check`](Engine::check), then runs it, writing
    /// its output to `sink` as the script prints it, and returns its
    /// result.
    ///
    /// Output written before an error stays in `sink` (§10). Nothing is
    /// written when the checks fail.
    ///
    /// ```
    /// use poo::Engine;
    ///
    /// let mut output = String::new();
    /// let error = Engine::new()
    ///     .run_with_sink("println(\"before\"); fail(\"stop\");", &mut output)
    ///     .unwrap_err();
    /// assert_eq!(output, "before\n");
    /// assert_eq!(error.code.as_str(), "E0418");
    /// ```
    pub fn run_with_sink(&self, src: &str, sink: &mut dyn OutputSink) -> Result<Value, Diagnostic> {
        let program = syntax::parse(src)?;
        check::check(&program, &self.grants)?;
        runtime::run(&program, sink, &self.budget)
    }
}

/// Executes the given PooLang source code.
///
/// # Panics
///
/// Panics if there is a syntax or runtime error. Use [`run_source_checked`]
/// for a version that returns a `Result`.
pub fn run_source(input: String) -> Option<interpreter::Value> {
    run_source_checked(input).unwrap_or_else(|error| panic!("{error}"))
}

/// Executes the PooLang code from a file.
///
/// # Panics
///
/// Panics if the file cannot be read, or if there is a syntax or runtime error.
/// Use [`run_file_checked`] for a version that returns a `Result`.
pub fn run_file(file_path: &str) -> Option<interpreter::Value> {
    run_file_checked(file_path).unwrap_or_else(|error| panic!("{error}"))
}

/// Executes the given PooLang source code and returns the result.
///
/// Returns a [`LangError`] if parsing or execution fails.
pub fn run_source_checked(input: String) -> Result<Option<interpreter::Value>, LangError> {
    let lexer = Lexer::new(input);
    let mut parser = Parser::new(lexer);
    let ast = parser.parse_checked()?;

    let mut interpreter = Interpreter::new();
    interpreter.interpret_checked(&ast)
}

/// Executes the PooLang code from a file and returns the result.
///
/// Returns a [`LangError`] if the file cannot be read, or if parsing/execution fails.
pub fn run_file_checked(file_path: &str) -> Result<Option<interpreter::Value>, LangError> {
    let input = fs::read_to_string(file_path)
        .map_err(|error| LangError::io(format!("failed to read '{file_path}': {error}")))?;
    run_source_checked(input).map_err(|error| match error.kind {
        LangErrorKind::Parse => LangError::parse(format!("in '{file_path}': {}", error.message)),
        LangErrorKind::Runtime => {
            LangError::runtime(format!("in '{file_path}': {}", error.message))
        }
        LangErrorKind::Io => error,
    })
}
