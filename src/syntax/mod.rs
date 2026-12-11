//! The v0.2 front end: tokens, the lexer, the syntax tree and the parser.
//!
//! [`lex`] turns source text into [`Token`]s, and [`parse`] turns it into an
//! [`ast::Program`]. Each returns the first error as a
//! [`Diagnostic`](crate::diag::Diagnostic). The contract is §1 and §3–§9 of
//! `docs/src/reference/language.md`. Nothing in the v0.1 interpreter uses
//! this module.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

pub mod ast;
mod lexer;
mod parser;
mod token;

pub use lexer::lex;
pub(crate) use lexer::quote;
pub use parser::{MAX_NESTING, parse};
pub use token::{Token, TokenKind};
