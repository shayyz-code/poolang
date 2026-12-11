//! The v0.2 runtime values.
//!
//! [`Value`] is a value of one of the types of §2 of
//! `docs/src/reference/language.md`, with the equality of §4.3 and the
//! display form of §7.1.
//!
//! Values have value semantics: assigning or passing a value gives the
//! receiver an independent copy, which shares storage until one side
//! changes it. Nothing here panics, whatever value it handles.

#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::unreachable
)]

mod display;
mod value;

pub use value::{EqualityError, FuncRef, OrderedMap, RangeIter, RangeValue, Value};
