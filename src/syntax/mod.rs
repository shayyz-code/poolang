//! The v0.2 front end: tokens and the lexer.
//!
//! [`lex`] turns source text into [`Token`]s, or returns the first lexical
//! error as a [`Diagnostic`](crate::diag::Diagnostic). The contract is §1 of
//! `docs/src/reference/language.md`. The v0.2 parser will build on these
//! tokens; nothing in the v0.1 interpreter uses this module.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

mod lexer;
mod token;

pub use lexer::lex;
pub use token::{Token, TokenKind};
