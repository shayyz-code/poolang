//! The v0.2 front end: tokens, the lexer and the syntax tree.
//!
//! [`lex`] turns source text into [`Token`]s, or returns the first lexical
//! error as a [`Diagnostic`](crate::diag::Diagnostic). The contract is §1 of
//! `docs/src/reference/language.md`. [`ast`] is the syntax tree that the
//! v0.2 parser builds. Nothing in the v0.1 interpreter uses this module.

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
mod token;

pub use lexer::lex;
pub use token::{Token, TokenKind};
