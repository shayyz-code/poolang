//! The v0.2 static checks, which run before any statement executes
//! (reference §3, §3.1, §7 and §9).
//!
//! [`check`] walks a parsed [`Program`] once, in source order, and returns
//! the first problem as a [`Diagnostic`] with an E03xx code, or E0601 for a
//! tool the host has not granted:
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
//! | E0601 | a `tools::` path, in a `use` or an expression, that [`Grants`] does not hold |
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
use std::collections::BTreeSet;

/// The host tools a script may use, by path, such as `tools::search`.
///
/// A script that names any other `tools::` path, in a `use` or in an
/// expression, fails [`check`] with E0601 before any statement runs. A grant
/// covers one exact path: granting `tools::web` does not grant
/// `tools::web::get`.
///
/// ```
/// use poo::check::Grants;
///
/// let mut grants = Grants::new(["tools::search"]);
/// grants.grant("tools::fetch");
/// assert!(grants.is_granted("tools::fetch"));
/// assert!(!Grants::none().is_granted("tools::search"));
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Grants {
    tools: BTreeSet<String>,
}

impl Grants {
    /// No tools: a script may use only the prelude and `std`.
    pub fn none() -> Grants {
        Grants::default()
    }

    /// The tools at `paths`, such as `["tools::search"]`.
    pub fn new<I>(paths: I) -> Grants
    where
        I: IntoIterator,
        I::Item: Into<String>,
    {
        Grants {
            tools: paths.into_iter().map(Into::into).collect(),
        }
    }

    /// Grants the tool at `path`, such as `tools::search`.
    pub fn grant(&mut self, path: impl Into<String>) {
        self.tools.insert(path.into());
    }

    /// Whether the tool at `path` is granted.
    pub fn is_granted(&self, path: &str) -> bool {
        self.tools.contains(path)
    }
}

/// Checks `program` before it runs, with the tools in `grants`, and returns
/// the first problem in source order.
///
/// ```
/// use poo::check::{Grants, check};
/// use poo::syntax::parse;
///
/// let program = parse("poo total = 1; println(totl);").unwrap();
/// let error = check(&program, &Grants::none()).unwrap_err();
/// assert_eq!(error.to_string(), "error[E0301]: `totl` is not declared");
/// assert_eq!(error.hint.as_deref(), Some("did you mean `total`?"));
///
/// let program = parse("use tools::search; println(search(\"rust\"));").unwrap();
/// let error = check(&program, &Grants::none()).unwrap_err();
/// assert_eq!(error.to_string(), "error[E0601]: the host has not granted `tools::search`");
/// assert!(check(&program, &Grants::new(["tools::search"])).is_ok());
/// ```
pub fn check(program: &Program, grants: &Grants) -> Result<(), Diagnostic> {
    walk::Checker::new(program, grants)
        .program(program)
        .map_err(|error| *error)
}
