//! The v0.2 runtime: values, the evaluator, the prelude and budgets.
//!
//! [`run`] executes a parsed [`Program`](crate::syntax::ast::Program) and
//! returns its result [`Value`] or the first
//! [`Diagnostic`](crate::diag::Diagnostic). Output goes to an
//! [`OutputSink`], and a [`Budget`] limits the steps and the call depth.
//! The contract is §2–§7, §10 and §12 of `docs/src/reference/language.md`.
//!
//! Values have value semantics: assigning or passing a value gives the
//! receiver an independent copy, which shares storage until one side
//! changes it. Nothing here panics, whatever program it runs.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

mod budget;
mod display;
mod engine;
mod eval;
mod methods;
mod modules;
mod ops;
mod output;
mod prelude;
mod value;

pub use budget::{Budget, MAX_CALL_DEPTH};
pub use engine::run;
pub use output::OutputSink;
pub use value::{EqualityError, FuncRef, OrderedMap, RangeIter, RangeValue, Value};

/// The result of a step of the evaluator. The diagnostic is boxed, which
/// keeps every `Result` small and the evaluator's recursive stack frames
/// with it.
pub(crate) type Outcome<T> = Result<T, Box<crate::diag::Diagnostic>>;
