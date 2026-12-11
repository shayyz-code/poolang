//! Built-in methods (reference §7.2): a registry keyed by receiver type and
//! method name.
//!
//! `a.m(...)` always calls a built-in method. The evaluator looks `m` up for
//! the type of `a` and reports E0411 if there is no such method. The `str`,
//! `vec`, `map` and `range` methods add entries to [`METHODS`] (#129, #130
//! and #131); until then the table is empty and every method call is E0411.
//!
//! A method either reads its receiver ([`MethodKind::Read`]), which may be
//! any expression, or changes it in place ([`MethodKind::Write`]), which
//! needs a `mut` binding or an element of one, like an element assignment.

use super::Outcome;
use super::eval::Interp;
use super::value::Value;
use crate::diag::Span;

/// The built-in methods. An entry whose receiver is `"any"` applies to
/// every type, such as `to_str`.
pub(crate) const METHODS: &[Method] = &[];

/// A built-in method.
pub(crate) struct Method {
    /// The receiver's type name, as [`Value::type_name`] gives it, or
    /// `"any"`.
    pub(crate) receiver: &'static str,
    pub(crate) name: &'static str,
    /// The parameter names. A call with another number of arguments is
    /// E0412.
    pub(crate) params: &'static [&'static str],
    pub(crate) kind: MethodKind,
}

/// How a method uses its receiver.
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "the method table is empty until the str, vec, map and range methods land"
    )
)]
pub(crate) enum MethodKind {
    /// Reads the receiver and returns a new value. It may call back into
    /// the evaluator, for example to call a function argument.
    Read(fn(&mut Interp<'_, '_>, &Value, Vec<Value>, &MethodCall) -> Outcome<Value>),
    /// Changes the receiver in place and returns a result, such as the
    /// removed element.
    Write(fn(&mut Value, Vec<Value>, &MethodCall) -> Outcome<Value>),
}

/// Where a method is called, for diagnostics.
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "the method table is empty until the str, vec, map and range methods land"
    )
)]
pub(crate) struct MethodCall {
    /// The whole call, such as `v.push(1)`.
    pub(crate) span: Span,
    /// Each argument.
    pub(crate) arg_spans: Vec<Span>,
}

/// The method `name` of values of type `receiver`, if there is one.
pub(crate) fn find(
    table: &'static [Method],
    receiver: &str,
    name: &str,
) -> Option<&'static Method> {
    table.iter().find(|method| {
        method.name == name && (method.receiver == receiver || method.receiver == "any")
    })
}

/// The names of the methods of type `receiver`, sorted.
pub(crate) fn names(table: &'static [Method], receiver: &str) -> Vec<&'static str> {
    let mut names: Vec<&'static str> = table
        .iter()
        .filter(|method| method.receiver == receiver || method.receiver == "any")
        .map(|method| method.name)
        .collect();
    names.sort_unstable();
    names.dedup();
    names
}

#[cfg(test)]
#[allow(clippy::panic, clippy::indexing_slicing)]
mod tests {
    use super::{Method, MethodCall, MethodKind};
    use crate::diag::{Code, Diagnostic, codes};
    use crate::runtime::Outcome;
    use crate::runtime::budget::Budget;
    use crate::runtime::eval::{Interp, execute_with};
    use crate::runtime::modules::Modules;
    use crate::runtime::value::Value;
    use crate::syntax::parse;
    use std::rc::Rc;

    /// Stand-ins for the methods that #129–#131 add, to exercise both kinds
    /// of dispatch.
    const TEST_METHODS: &[Method] = &[
        Method {
            receiver: "vec",
            name: "push",
            params: &["x"],
            kind: MethodKind::Write(push),
        },
        Method {
            receiver: "vec",
            name: "len",
            params: &[],
            kind: MethodKind::Read(len),
        },
        Method {
            receiver: "vec",
            name: "apply",
            params: &["f"],
            kind: MethodKind::Read(apply),
        },
        Method {
            receiver: "any",
            name: "to_str",
            params: &[],
            kind: MethodKind::Read(to_str),
        },
    ];

    fn wrong_receiver(call: &MethodCall) -> Box<Diagnostic> {
        Box::new(Diagnostic::new(codes::INVALID_ARGUMENT, "wrong receiver").with_span(call.span))
    }

    fn push(receiver: &mut Value, args: Vec<Value>, call: &MethodCall) -> Outcome<Value> {
        let Value::Vec(items) = receiver else {
            return Err(wrong_receiver(call));
        };
        Rc::make_mut(items).extend(args);
        Ok(Value::Null)
    }

    fn len(
        _: &mut Interp<'_, '_>,
        receiver: &Value,
        _: Vec<Value>,
        call: &MethodCall,
    ) -> Outcome<Value> {
        match receiver {
            Value::Vec(items) => Ok(Value::Int(i64::try_from(items.len()).unwrap_or(i64::MAX))),
            _ => Err(wrong_receiver(call)),
        }
    }

    /// Calls the function argument with the receiver's length.
    fn apply(
        interp: &mut Interp<'_, '_>,
        receiver: &Value,
        args: Vec<Value>,
        call: &MethodCall,
    ) -> Outcome<Value> {
        let length = len(interp, receiver, Vec::new(), call)?;
        let span = call.arg_spans.first().copied().unwrap_or(call.span);
        interp.call_value(&args[0], vec![length], span)
    }

    fn to_str(
        _: &mut Interp<'_, '_>,
        receiver: &Value,
        _: Vec<Value>,
        _: &MethodCall,
    ) -> Outcome<Value> {
        Ok(Value::from(receiver.to_string()))
    }

    fn run(src: &str) -> (String, Result<Value, Diagnostic>) {
        let program = match parse(src) {
            Ok(program) => program,
            Err(error) => panic!("{}", error.render(src, "test.poo")),
        };
        let mut output = String::new();
        let result = execute_with(
            &program,
            &mut output,
            &Budget::default(),
            TEST_METHODS,
            &Modules::default(),
        );
        (output, result)
    }

    fn output(src: &str) -> String {
        match run(src) {
            (output, Ok(_)) => output,
            (_, Err(error)) => panic!("{}", error.render(src, "test.poo")),
        }
    }

    /// Asserts that `src` fails with `code` at the last occurrence of
    /// `at`.
    fn fails(src: &str, code: Code, at: &str) -> Diagnostic {
        let error = match run(src) {
            (_, Err(error)) => error,
            (output, Ok(value)) => panic!("expected {code}, got {value:?} with output {output:?}"),
        };
        assert_eq!(error.code, code, "{}", error.render(src, "test.poo"));
        let start = src
            .rfind(at)
            .unwrap_or_else(|| panic!("{at:?} is not in the source"));
        let span = error.span.unwrap_or_else(|| panic!("no span: {error:?}"));
        assert_eq!(
            (span.start as usize, span.end as usize),
            (start, start + at.len())
        );
        error
    }

    #[test]
    fn mutating_method_changes_only_its_binding() {
        assert_eq!(
            output("poo mut v = [1]; poo w = v; v.push(2); println(v, w, v.len(), w.len());"),
            "[1, 2] [1] 2 1\n"
        );
    }

    #[test]
    fn mutating_method_reaches_nested_elements() {
        assert_eq!(
            output(
                "poo mut m = {a: [1], b: [[]]}; poo before = m;\n\
                 m[\"a\"].push(2); m[\"b\"][0].push(3);\n\
                 println(m); println(before);"
            ),
            "{\"a\": [1, 2], \"b\": [[3]]}\n{\"a\": [1], \"b\": [[]]}\n"
        );
    }

    #[test]
    fn mutating_method_needs_a_mut_binding() {
        let error = fails("poo v = [1]; v.push(2);", codes::MUTATE_IMMUTABLE, "v.push");
        assert_eq!(
            error.message,
            "cannot call `push` on `v`: it is not declared `mut`"
        );
        assert_eq!(
            error.hint.as_deref(),
            Some("declare it as `poo mut v = ...`")
        );
        let error = fails(
            "poo m = {a: [1]}; m[\"a\"].push(2);",
            codes::MUTATE_IMMUTABLE,
            "m[\"a\"].push",
        );
        assert_eq!(
            error.message,
            "cannot call `push` on an element of `m`: it is not declared `mut`"
        );
        let error = fails(
            "for row in [[1]] { row.push(2); }",
            codes::MUTATE_IMMUTABLE,
            "row.push",
        );
        assert_eq!(
            error.hint.as_deref(),
            Some("copy it into a mutable binding first, such as `poo mut value = row`")
        );
        let error = fails(
            "poof f(items: vec[int]) { items.push(2); } f([1]);",
            codes::MUTATE_IMMUTABLE,
            "items.push",
        );
        assert_eq!(
            error.hint.as_deref(),
            Some("declare the parameter as `mut items: vec[int]`")
        );
        fails("[1].push(2);", codes::MUTATE_IMMUTABLE, "[1]");
        fails(
            "poo mut v = [1]; poof f() { v.push(2); } f();",
            codes::FUNCTION_CHANGES_TOP_LEVEL,
            "v.push",
        );
    }

    #[test]
    fn method_receiver_is_checked_like_an_index() {
        fails(
            "poo mut v = [[1]]; v[5].push(1);",
            codes::INDEX_OUT_OF_RANGE,
            "5",
        );
        fails("poo mut v = null; v.push(1);", codes::NULL_ACCESS, "v");
    }

    #[test]
    fn method_arguments_are_counted() {
        let error = fails(
            "poo v = [1]; v.len(2);",
            codes::INVALID_ARGUMENT,
            "v.len(2)",
        );
        assert_eq!(error.message, "`vec.len` takes 0 arguments but 1 was given");
        assert_eq!(error.hint.as_deref(), Some("call it as `.len()`"));
    }

    #[test]
    fn methods_for_any_receiver_apply_to_null() {
        assert_eq!(
            output("println(null.to_str(), [1].to_str());"),
            "null [1]\n"
        );
        fails("poo x = null; x.len();", codes::NULL_ACCESS, "x");
    }

    #[test]
    fn unknown_method_lists_the_receiver_methods() {
        let error = fails("[1].size();", codes::UNKNOWN_METHOD, "size");
        assert_eq!(
            error.hint.as_deref(),
            Some("the `vec` methods are `apply`, `len`, `push`, `to_str`")
        );
    }

    #[test]
    fn read_method_can_call_a_function_value() {
        assert_eq!(
            output("poof double(n: int) -> int { return n * 2; } println([1, 2].apply(double));"),
            "4\n"
        );
        fails(
            "poof pair(a: int, b: int) -> int { return a; } [1].apply(pair);",
            codes::DYNAMIC_ARITY,
            "pair",
        );
        fails("[1].apply(3);", codes::NOT_CALLABLE, "3");
    }
}
