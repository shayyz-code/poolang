//! The module registry (reference §9): what `use` declarations and paths
//! such as `std::math::sqrt` can name.
//!
//! Each run gets a [`Modules`], which the evaluator consults the way it
//! consults the method table. `std::math` (#133), `std::json` (#134) and
//! the host's granted tools (#135) add their items to it, so two engines
//! can grant different tools. Until then no path names anything: a path
//! under `std::` is E0307 and a path under `tools::` is E0601.

use super::ops::{shown, shown_path};
use super::value::Value;
use crate::diag::{Diagnostic, Span, codes};

/// The modules and tools that one run can name. Empty for now.
#[derive(Debug, Default)]
pub(crate) struct Modules {}

impl Modules {
    /// The item at `path`, such as `["std", "math", "PI"]`, if the engine
    /// provides it.
    pub(crate) fn item(&self, _path: &[&str]) -> Option<Value> {
        None
    }

    /// Whether `path`, such as `["std", "json"]`, names a module, whose
    /// items can then be written `json::parse(...)` after `use std::json;`.
    pub(crate) fn is_module(&self, _path: &[&str]) -> bool {
        false
    }

    /// The diagnostic for a path that names nothing: E0601 under `tools::`,
    /// which no engine can call yet (#135), and E0307 otherwise.
    pub(crate) fn unknown(&self, path: &[&str], span: Span) -> Diagnostic {
        let joined = path.join("::");
        let text = shown_path(&joined);
        match path {
            // The checks reject a tool the host has not granted, so a tool
            // that gets here was granted, and the engine cannot call tools
            // yet.
            ["tools", ..] => Diagnostic::new(
                codes::UNGRANTED_TOOL,
                format!(
                    "`{text}` cannot be used: this version of PooLang cannot call host tools \
                     yet (#135)"
                ),
            )
            .with_span(span)
            .with_hint(format!("remove `{text}` from the script")),
            ["std", ..] => {
                Diagnostic::new(codes::UNKNOWN_MODULE_ITEM, format!("unknown item `{text}`"))
                    .with_span(span)
                    .with_hint("this engine does not provide the standard library modules yet")
            }
            [root @ ("math" | "json"), ..] => Diagnostic::new(
                codes::UNKNOWN_MODULE_ITEM,
                format!("unknown module `{root}`"),
            )
            .with_span(span)
            .with_hint(format!(
                "write the full path `std::{text}`, or import the module with `use std::{root};`"
            )),
            [root, ..] => Diagnostic::new(
                codes::UNKNOWN_MODULE_ITEM,
                format!("unknown module `{}`", shown(root)),
            )
            .with_span(span)
            .with_hint("module paths start with `std::` or `tools::`"),
            [] => Diagnostic::new(codes::UNKNOWN_MODULE_ITEM, "empty module path").with_span(span),
        }
    }
}
