//! The engine thread: [`run`] evaluates a program on a thread whose stack
//! is large enough that the call-depth budget always stops a deep recursion
//! before the Rust stack overflows.
//!
//! Values share storage through [`Rc`], so they cannot cross threads. The
//! engine thread sends its output to the caller's thread as text and its
//! result as a [`Portable`] value, which the caller turns back into a
//! [`Value`]. The caller's [`OutputSink`] is only used on the caller's
//! thread, so it does not need to be `Send`.

use super::budget::Budget;
use super::eval;
use super::modules::Modules;
use super::output::OutputSink;
use super::value::{FuncRef, FuncTarget, OrderedMap, RangeValue, Value};
use crate::diag::{Diagnostic, codes};
use crate::syntax::ast::Program;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::mpsc::{self, Sender};
use std::thread;

/// Stack for everything but the script's own function calls: the top
/// level, which nests like a function body, and the engine around it.
const BASE_STACK_BYTES: usize = 4 * 1024 * 1024;

/// Stack for one function call whose body nests as deep as the parser
/// allows: twice the most that any nesting shape used in a debug build
/// (256 KiB). The `spec_runtime_depth_limit_fires_before_the_stack_overflows`
/// spec runs those shapes at the default depth.
const STACK_BYTES_PER_CALL: usize = 512 * 1024;

/// The engine thread's stack size for a call-depth budget of `max_depth`.
pub(crate) fn stack_bytes(max_depth: u32) -> usize {
    let calls = usize::try_from(max_depth).unwrap_or(usize::MAX);
    BASE_STACK_BYTES.saturating_add(calls.saturating_mul(STACK_BYTES_PER_CALL))
}

/// Runs `program` and returns the script result: the value of a top-level
/// `return`, or `null` if the script runs to its end.
///
/// `print` and `println` write to `sink`, on the calling thread, as the
/// script runs; output written before an error is kept. The run is
/// deterministic: the same program and budget always give the same output
/// and the same result or diagnostic. Runtime errors are E04xx diagnostics
/// and an exceeded budget is E05xx. A `use` of, or a path into, a module
/// the engine does not provide is E0307 (E0601 under `tools::`), reported
/// before any statement runs if it is a `use`.
///
/// The program is assumed to have passed the static checks. If it has
/// not, what they would have reported is a diagnostic here too, never a
/// panic.
///
/// # Platform and stack
///
/// Each run starts one engine thread with `std::thread`, so `run` needs a
/// target with threads and a 64-bit address space; it does not support
/// `wasm32`. The thread's stack reserves 4 MiB plus 512 KiB for each call
/// the depth budget allows: 68 MiB of address space at the default depth
/// of 128, and about 516 MiB at [`MAX_CALL_DEPTH`](super::MAX_CALL_DEPTH).
/// The system commits only the pages a run touches, typically well under
/// 1 MiB, and at most about 256 KiB per active call in a debug build. The
/// stack is outside the allocation budget (#136).
///
/// If the engine thread cannot start, the run fails with E0805; if it stops
/// unexpectedly, which is a bug, with E0806. Neither has a span, because
/// neither is about the script. Host tools and callbacks that future
/// versions let a script call run on the engine thread, so they will have
/// to be `Send + Sync`.
///
/// ```
/// use poo::runtime::{Budget, run};
///
/// let program = poo::syntax::parse(
///     "poof square(n: int) -> int { return n * n; }\n\
///      println(\"squares:\", [square(2), square(3)]);\n\
///      return {total: square(2) + square(3)};",
/// )
/// .unwrap();
/// let mut output = String::new();
/// let result = run(&program, &mut output, &Budget::default()).unwrap();
///
/// assert_eq!(output, "squares: [4, 9]\n");
/// assert_eq!(result.to_string(), r#"{"total": 13}"#);
/// ```
pub fn run(
    program: &Program,
    sink: &mut dyn OutputSink,
    budget: &Budget,
) -> Result<Value, Diagnostic> {
    let (sender, receiver) = mpsc::channel::<String>();
    thread::scope(|scope| {
        let engine = thread::Builder::new()
            .name("poo-engine".to_string())
            .stack_size(stack_bytes(budget.effective_max_depth()))
            .spawn_scoped(scope, move || {
                let mut output = ChannelSink(sender);
                let modules = Modules::default();
                eval::execute(program, &mut output, budget, &modules)
                    .map(|value| Portable::encode(&value))
            });
        let engine = match engine {
            Ok(engine) => engine,
            Err(error) => {
                return Err(Diagnostic::new(
                    codes::ENGINE_UNAVAILABLE,
                    format!("the host could not start the engine thread: {error}"),
                )
                .with_hint(
                    "the script did not run; free memory or address space, or lower the \
                     call-depth budget, and run it again",
                ));
            }
        };
        for text in receiver {
            sink.write(&text);
        }
        match engine.join() {
            Ok(result) => result.map(Portable::decode),
            Err(_) => Err(Diagnostic::new(
                codes::INTERNAL_ERROR,
                "the engine stopped unexpectedly; this is a bug in PooLang, not in the script",
            )
            .with_hint("report the script and this message to the PooLang maintainers")),
        }
    })
}

/// Sends the engine's output to the calling thread.
struct ChannelSink(Sender<String>);

impl OutputSink for ChannelSink {
    fn write(&mut self, text: &str) {
        // The caller keeps the receiver until the engine thread ends.
        let _ = self.0.send(text.to_string());
    }
}

/// A [`Value`] that can cross threads: its nodes in pre-order. Storage that
/// the value shares appears once and is referred to afterwards, so the
/// encoding is as large as the value's memory, not as its display.
pub(crate) struct Portable {
    nodes: Vec<Node>,
}

enum Node {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Range(RangeValue),
    Func(String, FuncTarget),
    Str(String),
    /// A vec of this many elements, which follow.
    Vec(usize),
    /// A map with these keys, whose values follow in the same order.
    Map(Vec<String>),
    /// The same storage as the node at this index.
    Shared(usize),
}

impl Portable {
    pub(crate) fn encode(value: &Value) -> Portable {
        let mut nodes = Vec::new();
        // Node index of each string, vec and map storage already encoded.
        let mut seen: HashMap<(u8, usize), usize> = HashMap::new();
        let mut pending = vec![value];
        while let Some(value) = pending.pop() {
            let storage = match value {
                Value::Str(text) => Some((0, Rc::as_ptr(text).cast::<u8>().addr())),
                Value::Vec(items) => Some((1, Rc::as_ptr(items).addr())),
                Value::Map(map) => Some((2, Rc::as_ptr(map).addr())),
                _ => None,
            };
            if let Some(storage) = storage {
                if let Some(&index) = seen.get(&storage) {
                    nodes.push(Node::Shared(index));
                    continue;
                }
                seen.insert(storage, nodes.len());
            }
            nodes.push(match value {
                Value::Null => Node::Null,
                Value::Bool(value) => Node::Bool(*value),
                Value::Int(value) => Node::Int(*value),
                Value::Float(value) => Node::Float(*value),
                Value::Range(range) => Node::Range(*range),
                Value::Func(func) => Node::Func(func.name().to_string(), func.target()),
                Value::Str(text) => Node::Str(text.to_string()),
                Value::Vec(items) => {
                    pending.extend(items.iter().rev());
                    Node::Vec(items.len())
                }
                Value::Map(map) => {
                    pending.extend(map.values().rev());
                    Node::Map(map.keys().map(str::to_string).collect())
                }
            });
        }
        Portable { nodes }
    }

    pub(crate) fn decode(self) -> Value {
        // Values of the string, vec and map nodes, for `Node::Shared`.
        let mut built: HashMap<usize, Value> = HashMap::new();
        let mut open: Vec<Open> = Vec::new();
        for (index, node) in self.nodes.into_iter().enumerate() {
            let mut value = match node {
                Node::Null => Value::Null,
                Node::Bool(value) => Value::Bool(value),
                Node::Int(value) => Value::Int(value),
                Node::Float(value) => Value::Float(value),
                Node::Range(range) => Value::Range(range),
                Node::Func(name, target) => Value::Func(FuncRef::new(Rc::from(name), target)),
                Node::Shared(earlier) => built.get(&earlier).cloned().unwrap_or(Value::Null),
                Node::Str(text) => {
                    let value = Value::from(text);
                    built.insert(index, value.clone());
                    value
                }
                Node::Vec(len) => {
                    open.push(Open {
                        node: index,
                        remaining: len,
                        kind: OpenKind::Vec(Vec::with_capacity(len)),
                    });
                    match close_finished(&mut open, &mut built) {
                        Some(value) => value,
                        None => continue,
                    }
                }
                Node::Map(keys) => {
                    open.push(Open {
                        node: index,
                        remaining: keys.len(),
                        kind: OpenKind::Map(keys.into_iter(), OrderedMap::new()),
                    });
                    match close_finished(&mut open, &mut built) {
                        Some(value) => value,
                        None => continue,
                    }
                }
            };
            // Hand the value to the open collections, closing each one that
            // it completes.
            loop {
                let Some(parent) = open.last_mut() else {
                    return value;
                };
                parent.push(value);
                match close_finished(&mut open, &mut built) {
                    Some(finished) => value = finished,
                    None => break,
                }
            }
        }
        Value::Null
    }
}

/// A vec or map being decoded.
struct Open {
    node: usize,
    remaining: usize,
    kind: OpenKind,
}

enum OpenKind {
    Vec(Vec<Value>),
    Map(std::vec::IntoIter<String>, OrderedMap),
}

impl Open {
    fn push(&mut self, value: Value) {
        self.remaining = self.remaining.saturating_sub(1);
        match &mut self.kind {
            OpenKind::Vec(items) => items.push(value),
            OpenKind::Map(keys, map) => {
                if let Some(key) = keys.next() {
                    map.insert(Rc::from(key), value);
                }
            }
        }
    }
}

/// Closes the innermost open collection if it has all its elements, and
/// returns it as a value.
fn close_finished(open: &mut Vec<Open>, built: &mut HashMap<usize, Value>) -> Option<Value> {
    if open.last()?.remaining > 0 {
        return None;
    }
    let finished = open.pop()?;
    let value = match finished.kind {
        OpenKind::Vec(items) => Value::from(items),
        OpenKind::Map(_, map) => Value::from(map),
    };
    built.insert(finished.node, value.clone());
    Some(value)
}
