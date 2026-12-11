//! Budgets (reference §12): the limits a host sets for one run.
//!
//! [`Budget`] holds the limits and [`Meter`] spends them during a run.
//! Exceeding one aborts the run with an E05xx diagnostic. Both budgets here
//! are deterministic: the same script with the same budget always stops at
//! the same point. The allocation, deadline and interrupt budgets of §12
//! will be added to these two types.

use super::Outcome;
use super::ops::shown;
use crate::diag::{Diagnostic, Span, codes};

/// The most nested function calls a run allows, whatever its [`Budget`]
/// says. The engine sizes its stack for this many calls.
pub const MAX_CALL_DEPTH: u32 = 1024;

/// The limits for one run.
///
/// ```
/// use poo::runtime::Budget;
///
/// let budget = Budget::default().with_max_steps(10_000).with_max_depth(32);
/// assert_eq!(budget.max_steps, 10_000);
/// assert_eq!(budget.max_depth, 32);
/// assert_eq!(Budget::default().max_steps, 1_000_000);
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Budget {
    /// The most steps a run may take (E0501 beyond it). A step is a
    /// statement executed, an expression evaluated, or one iteration of a
    /// `for` loop.
    pub max_steps: u64,
    /// The most function calls that may be active at once (E0502 for the
    /// call beyond it). The top-level script is not a call. Values above
    /// [`MAX_CALL_DEPTH`] count as [`MAX_CALL_DEPTH`].
    pub max_depth: u32,
}

impl Budget {
    /// The default step budget of §12.
    pub const DEFAULT_MAX_STEPS: u64 = 1_000_000;
    /// The default call-depth budget of §12.
    pub const DEFAULT_MAX_DEPTH: u32 = 128;

    /// The budget with `max_steps` replaced.
    pub fn with_max_steps(mut self, max_steps: u64) -> Budget {
        self.max_steps = max_steps;
        self
    }

    /// The budget with `max_depth` replaced.
    pub fn with_max_depth(mut self, max_depth: u32) -> Budget {
        self.max_depth = max_depth;
        self
    }

    /// The call depth the engine enforces: `max_depth`, capped at
    /// [`MAX_CALL_DEPTH`].
    pub fn effective_max_depth(&self) -> u32 {
        self.max_depth.min(MAX_CALL_DEPTH)
    }
}

impl Default for Budget {
    /// The defaults of §12: 1,000,000 steps and a call depth of 128.
    fn default() -> Budget {
        Budget {
            max_steps: Budget::DEFAULT_MAX_STEPS,
            max_depth: Budget::DEFAULT_MAX_DEPTH,
        }
    }
}

/// Spends a [`Budget`] during one run.
#[derive(Debug)]
pub(crate) struct Meter {
    steps: u64,
    max_steps: u64,
    depth: u32,
    max_depth: u32,
}

impl Meter {
    pub(crate) fn new(budget: &Budget) -> Meter {
        Meter {
            steps: 0,
            max_steps: budget.max_steps,
            depth: 0,
            max_depth: budget.effective_max_depth(),
        }
    }

    /// Spends one step on the statement, expression or loop iteration at
    /// `span`.
    pub(crate) fn step(&mut self, span: Span) -> Outcome<()> {
        if self.steps >= self.max_steps {
            return Err(self.step_limit(span));
        }
        self.steps += 1;
        Ok(())
    }

    #[cold]
    fn step_limit(&self, span: Span) -> Box<Diagnostic> {
        Box::new(
            Diagnostic::new(
                codes::STEP_LIMIT,
                format!(
                    "the script used up its step budget of {} steps",
                    self.max_steps
                ),
            )
            .with_span(span)
            .with_hint(
                "look for a loop that never ends; otherwise do less work or ask the host for a \
                 larger step budget",
            ),
        )
    }

    /// Enters a call of the function `name` at `span`.
    pub(crate) fn enter_call(&mut self, name: &str, span: Span) -> Outcome<()> {
        if self.depth >= self.max_depth {
            return Err(self.depth_limit(name, span));
        }
        self.depth += 1;
        Ok(())
    }

    #[cold]
    fn depth_limit(&self, name: &str, span: Span) -> Box<Diagnostic> {
        Box::new(
            Diagnostic::new(
                codes::DEPTH_LIMIT,
                format!(
                    "calling `{}` would exceed the call-depth budget of {} nested calls",
                    shown(name),
                    self.max_depth
                ),
            )
            .with_span(span)
            .with_hint(
                "check that the recursion reaches its base case, or rewrite it as a `while` loop",
            ),
        )
    }

    /// Leaves the innermost call.
    pub(crate) fn exit_call(&mut self) {
        self.depth = self.depth.saturating_sub(1);
    }
}
