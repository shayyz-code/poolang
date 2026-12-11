//! The v0.2 static checks, which run before any statement executes
//! (reference §3, §3.1, §7 and §9).
//!
//! [`check`] walks a parsed [`Program`] once, in source order, and returns
//! the first problem as a [`Diagnostic`] with an E03xx code:
//!
//! | Code | Problem |
//! |---|---|
//! | E0301 | a name that is not declared, with a near miss in the hint |
//! | E0302 | a name declared twice in the same scope |
//! | E0303 | an assignment, compound or to an element, to a binding that is not `mut` |
//! | E0304 | a mutating method such as `v.push(x)` on a binding that is not `mut` |
//! | E0305 | a function body that changes a top-level binding |
//! | E0306 | a binding, parameter, loop variable or function named after a type |
//! | E0307 | an unknown `std` module or item, or a module used as a value |
//! | E0308 | a named function called with the wrong number of arguments |
//! | E0309 | a `map[K, V]` annotation whose key type is not `str` |
//!
//! Scoping is lexical. The top-level scope holds the prelude, the names
//! brought in by `use`, every top-level `poof` (hoisted, so it is visible
//! everywhere) and every top-level `poo`, which top-level code may read only
//! after its declaration and a function body may read anywhere. Each block,
//! `if` or `else` branch, loop body and function body opens a scope, and a
//! function body sees only its own scopes and the top level. Parameters
//! share the function body's top scope. A `for` variable has a scope of its
//! own around the loop body, so the body may shadow it.
//!
//! The checker does not change or annotate the tree and keeps no state
//! between calls. The parser bounds the depth of the tree (see
//! [`MAX_NESTING`](crate::syntax::MAX_NESTING)), so the walk's recursion is
//! bounded too.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

mod modules;
mod suggest;
mod walk;

use crate::diag::Diagnostic;
use crate::syntax::ast::Program;

/// Checks `program` before it runs and returns the first problem in source
/// order.
///
/// ```
/// use poo::check::check;
/// use poo::syntax::parse;
///
/// let program = parse("poo total = 1; println(totl);").unwrap();
/// let error = check(&program).unwrap_err();
/// assert_eq!(error.to_string(), "error[E0301]: `totl` is not declared");
/// assert_eq!(error.hint.as_deref(), Some("did you mean `total`?"));
///
/// let program = parse("poof twice(x: int) -> int { return x * 2; } println(twice(2));").unwrap();
/// assert!(check(&program).is_ok());
/// ```
pub fn check(program: &Program) -> Result<(), Diagnostic> {
    walk::Checker::new(program)
        .program(program)
        .map_err(|error| *error)
}
