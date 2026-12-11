//! Specs for the v0.2 values (`spec_value_*`) and runtime (`spec_runtime_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`, §2–§7, §10 and §12. Scripts are parsed
//! with `poo::syntax::parse` and run with `poo::runtime::run`.

use poo::diag::{Code, Diagnostic, Span, codes};
use poo::runtime::{
    Budget, EqualityError, MAX_CALL_DEPTH, OrderedMap, OutputSink, RangeValue, Value, run,
};
use poo::syntax::ast::{Expr, ExprKind, Program, Stmt, StmtKind, UnOp};
use poo::syntax::parse;
use std::rc::Rc;

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

fn run_with(src: &str, budget: &Budget) -> (String, Result<Value, Diagnostic>) {
    let program = parse(src)
        .unwrap_or_else(|error| panic!("does not parse:\n{}", error.render(src, "spec.poo")));
    let mut output = String::new();
    let result = run(&program, &mut output, budget);
    (output, result)
}

fn outcome(src: &str) -> (String, Result<Value, Diagnostic>) {
    run_with(src, &Budget::default())
}

/// The output of a script that must succeed.
fn output(src: &str) -> String {
    match outcome(src) {
        (output, Ok(_)) => output,
        (_, Err(error)) => panic!("unexpected error:\n{}", error.render(src, "spec.poo")),
    }
}

/// The result of a script that must succeed, in its quoted (`Debug`) form.
fn result(src: &str) -> String {
    match outcome(src) {
        (_, Ok(value)) => format!("{value:?}"),
        (_, Err(error)) => panic!("unexpected error:\n{}", error.render(src, "spec.poo")),
    }
}

/// Checks that `error` has `code` and a span over occurrence `nth` of `at`
/// in `src`.
fn check_error(src: &str, error: &Diagnostic, code: Code, at: &str, nth: usize) {
    assert_eq!(
        error.code,
        code,
        "wrong code:\n{}",
        error.render(src, "spec.poo")
    );
    let start = src
        .match_indices(at)
        .nth(nth)
        .map(|(start, _)| start)
        .unwrap_or_else(|| panic!("{at:?} does not occur {} times in the source", nth + 1));
    let expected = Span::new(start as u32, (start + at.len()) as u32);
    assert_eq!(
        error.span,
        Some(expected),
        "wrong span:\n{}",
        error.render(src, "spec.poo")
    );
}

/// The error of a script that must fail with `code` at the last occurrence
/// of `at`.
fn fails(src: &str, code: Code, at: &str) -> Diagnostic {
    let nth = src.matches(at).count().saturating_sub(1);
    fails_nth(src, code, at, nth)
}

/// The error of a script that must fail with `code` at occurrence `nth`
/// (from 0) of `at`.
fn fails_nth(src: &str, code: Code, at: &str, nth: usize) -> Diagnostic {
    fails_with(src, &Budget::default(), code, at, nth)
}

fn fails_with(src: &str, budget: &Budget, code: Code, at: &str, nth: usize) -> Diagnostic {
    let error = match run_with(src, budget) {
        (_, Err(error)) => error,
        (output, Ok(value)) => {
            panic!("expected {code}, got {value:?} with output {output:?}")
        }
    };
    check_error(src, &error, code, at, nth);
    error
}

fn hint(error: &Diagnostic) -> &str {
    error.hint.as_deref().unwrap_or("")
}

/// `range` with the step `n`, which must be positive.
fn step(range: RangeValue, n: i64) -> RangeValue {
    range
        .with_step(n)
        .unwrap_or_else(|| panic!("step {n} is not positive"))
}

fn int(value: i64) -> Value {
    Value::Int(value)
}

fn vec_of(items: Vec<Value>) -> Value {
    Value::from(items)
}

fn map_of(entries: &[(&str, Value)]) -> Value {
    let mut map = OrderedMap::new();
    for (key, value) in entries {
        map.insert(Rc::from(*key), value.clone());
    }
    Value::from(map)
}

// ---------------------------------------------------------------------------
// Values: type names and display (§7.1)
// ---------------------------------------------------------------------------

#[test]
fn spec_value_type_names_follow_type_of() {
    let names: Vec<&str> = [
        Value::Null,
        Value::Bool(true),
        int(1),
        Value::Float(1.0),
        Value::from("s"),
        vec_of(vec![]),
        map_of(&[]),
        Value::from(RangeValue::new(0, 1)),
    ]
    .iter()
    .map(Value::type_name)
    .collect();

    assert_eq!(
        names,
        ["null", "bool", "int", "float", "str", "vec", "map", "range"]
    );
}

#[test]
fn spec_value_scalars_display_plainly() {
    assert_eq!(Value::Null.to_string(), "null");
    assert_eq!(Value::Bool(false).to_string(), "false");
    assert_eq!(int(-42).to_string(), "-42");
    assert_eq!(int(i64::MIN).to_string(), "-9223372036854775808");
    assert_eq!(Value::from("say \"hi\"\n").to_string(), "say \"hi\"\n");
}

#[test]
fn spec_value_debug_quotes_top_level_strings() {
    assert_eq!(format!("{:?}", Value::from("a\"b")), r#""a\"b""#);
    assert_eq!(format!("{:?}", int(1)), "1");
}

#[test]
fn spec_value_floats_display_shortest_round_trip_form() {
    let cases: [(f64, &str); 18] = [
        (1.0, "1.0"),
        (0.0, "0.0"),
        (-0.0, "-0.0"),
        (2.5, "2.5"),
        (-2.5, "-2.5"),
        (0.1 + 0.2, "0.30000000000000004"),
        (123_456_789.125, "123456789.125"),
        (1e20, "100000000000000000000.0"),
        (1e21, "1e21"),
        (1e-7, "0.0000001"),
        (-1e-7, "-0.0000001"),
        (1.5e-8, "1.5e-8"),
        (1e300, "1e300"),
        (f64::MAX, "1.7976931348623157e308"),
        (5e-324, "5e-324"),
        (f64::INFINITY, "inf"),
        (f64::NEG_INFINITY, "-inf"),
        (f64::NAN, "NaN"),
    ];
    for (value, expected) in cases {
        assert_eq!(Value::Float(value).to_string(), expected, "for {value:e}");
    }
}

#[test]
fn spec_value_strings_inside_collections_are_json_quoted() {
    let texts = [
        "a",
        "b\"c",
        "\\",
        "\n\t\r\u{8}\u{c}",
        "\u{1}",
        "\u{7f}",
        "\u{9b}",
        "\u{202e}",
        "é",
        "日本",
        "\u{2028}\u{2029}",
    ];
    let value = vec_of(texts.iter().map(|text| Value::from(*text)).collect());

    assert_eq!(
        value.to_string(),
        concat!(
            r#"["a", "b\"c", "\\", "\n\t\r\b\f", "\u0001", "\u007f", "\u009b", "#,
            "\"\\u202e\", \"é\", \"日本\", \"\u{2028}\u{2029}\"]"
        )
    );
}

#[test]
fn spec_value_collections_display_in_insertion_order() {
    let value = map_of(&[
        ("z", vec_of(vec![])),
        ("a", map_of(&[])),
        (
            "m",
            vec_of(vec![
                int(1),
                vec_of(vec![Value::Float(2.0), Value::from("x")]),
                map_of(&[("k", Value::Null)]),
            ]),
        ),
    ]);

    assert_eq!(
        value.to_string(),
        r#"{"z": [], "a": {}, "m": [1, [2.0, "x"], {"k": null}]}"#
    );
}

#[test]
fn spec_value_ranges_display_their_method_form() {
    let stepped = step(RangeValue::new(0, 10), 2);

    assert_eq!(Value::from(RangeValue::new(0, 5)).to_string(), "0..5");
    assert_eq!(Value::from(RangeValue::new(-3, -1)).to_string(), "-3..-1");
    assert_eq!(Value::from(stepped).to_string(), "(0..10).step(2)");
    assert_eq!(
        Value::from(RangeValue::new(0, 5).rev()).to_string(),
        "(0..5).rev()"
    );
    assert_eq!(
        Value::from(stepped.rev()).to_string(),
        "(0..10).step(2).rev()"
    );
    assert_eq!(
        Value::from(stepped.rev().rev()).to_string(),
        "(0..10).step(2)"
    );
    assert_eq!(
        vec_of(vec![Value::from(stepped)]).to_string(),
        "[(0..10).step(2)]"
    );
}

// ---------------------------------------------------------------------------
// Values: equality (§4.3), maps and ranges
// ---------------------------------------------------------------------------

#[test]
fn spec_value_equality_compares_same_type_values() {
    let cases: [(Value, Value, bool); 16] = [
        (int(1), int(1), true),
        (int(1), int(2), false),
        (Value::Float(0.0), Value::Float(-0.0), true),
        (Value::Float(f64::NAN), Value::Float(f64::NAN), false),
        (Value::from("a"), Value::from("a"), true),
        (Value::Bool(true), Value::Bool(false), false),
        (Value::Null, Value::Null, true),
        (int(1), Value::Null, false),
        (Value::Null, Value::from("x"), false),
        (
            vec_of(vec![int(1), vec_of(vec![int(2)])]),
            vec_of(vec![int(1), vec_of(vec![int(2)])]),
            true,
        ),
        (vec_of(vec![int(1)]), vec_of(vec![int(1), int(2)]), false),
        (
            map_of(&[("a", int(1)), ("b", int(2))]),
            map_of(&[("b", int(2)), ("a", int(1))]),
            true,
        ),
        (map_of(&[("a", int(1))]), map_of(&[("b", int(1))]), false),
        (
            Value::from(RangeValue::new(0, 3)),
            Value::from(step(RangeValue::new(0, 3), 2)),
            false,
        ),
        (
            Value::from(RangeValue::new(0, 3).rev()),
            Value::from(RangeValue::new(0, 3)),
            false,
        ),
        (
            Value::from(RangeValue::new(0, 3).rev().rev()),
            Value::from(RangeValue::new(0, 3)),
            true,
        ),
    ];
    for (left, right, expected) in cases {
        assert_eq!(left.equals(&right), Ok(expected), "{left:?} == {right:?}");
    }
}

#[test]
fn spec_value_equality_of_different_types_is_an_error_only_at_the_top() {
    assert_eq!(
        int(1).equals(&Value::Float(1.0)),
        Err(EqualityError::TypeMismatch {
            left: "int",
            right: "float"
        })
    );
    assert_eq!(
        vec_of(vec![int(1)]).equals(&vec_of(vec![Value::Float(1.0)])),
        Ok(false)
    );
    assert_eq!(
        map_of(&[("a", int(1))]).equals(&map_of(&[("a", Value::from("1"))])),
        Ok(false)
    );
}

#[test]
fn spec_value_ordered_map_keeps_insertion_order() {
    let mut map = OrderedMap::new();
    assert!(map.is_empty());
    map.insert(Rc::from("b"), int(1));
    map.insert(Rc::from("a"), int(2));
    map.insert(Rc::from("c"), int(3));
    assert_eq!(
        map.insert(Rc::from("b"), int(10)).map(|v| v.to_string()),
        Some("1".into())
    );
    assert_eq!(map.keys().collect::<Vec<_>>(), ["b", "a", "c"]);

    assert_eq!(map.remove("b").map(|v| v.to_string()), Some("10".into()));
    assert_eq!(map.remove("b").map(|v| v.to_string()), None);
    assert_eq!(map.keys().collect::<Vec<_>>(), ["a", "c"]);
    // The index still finds every key after the removal shifted them.
    assert_eq!(map.get("a").map(Value::to_string), Some("2".into()));
    assert_eq!(map.get("c").map(Value::to_string), Some("3".into()));
    assert!(map.contains_key("c") && !map.contains_key("b"));
    map.insert(Rc::from("b"), int(4));
    assert_eq!(map.keys().collect::<Vec<_>>(), ["a", "c", "b"]);
    assert_eq!(map.len(), 3);

    map.clear();
    assert!(map.is_empty() && map.get("a").is_none());
}

#[test]
fn spec_value_ranges_iterate_half_open() {
    let collect = |range: RangeValue| range.iter().collect::<Vec<i64>>();

    assert_eq!(collect(RangeValue::new(0, 5)), [0, 1, 2, 3, 4]);
    assert_eq!(collect(RangeValue::new(5, 0)), Vec::<i64>::new());
    assert_eq!(collect(RangeValue::new(-2, 1)), [-2, -1, 0]);
    let stepped = step(RangeValue::new(0, 10), 3);
    assert_eq!(collect(stepped), [0, 3, 6, 9]);
    assert_eq!(collect(stepped.rev()), [9, 6, 3, 0]);
    assert_eq!(
        (
            stepped.start(),
            stepped.end(),
            stepped.step(),
            stepped.is_reversed()
        ),
        (0, 10, 3, false)
    );
    assert_eq!(RangeValue::new(0, 10).with_step(0), None);
    assert_eq!(RangeValue::new(0, 10).with_step(-2), None);
    assert_eq!(
        collect(RangeValue::new(i64::MAX - 2, i64::MAX)),
        [i64::MAX - 2, i64::MAX - 1]
    );
    assert_eq!(
        collect(RangeValue::new(i64::MIN, i64::MIN + 2)),
        [i64::MIN, i64::MIN + 1]
    );
    assert_eq!(RangeValue::new(i64::MIN, i64::MAX).len(), u64::MAX);
    assert_eq!(stepped.len(), 4);
}

#[test]
fn spec_value_copies_share_storage_until_changed() {
    let original = vec_of(vec![int(1)]);
    let mut copy = original.clone();
    if let Value::Vec(items) = &mut copy {
        Rc::make_mut(items).push(int(2));
    }

    assert_eq!(original.to_string(), "[1]");
    assert_eq!(copy.to_string(), "[1, 2]");
}

#[test]
fn spec_value_deep_nesting_does_not_overflow_the_stack() {
    const DEPTH: usize = 200_000;
    let mut value = Value::Null;
    for _ in 0..DEPTH {
        value = vec_of(vec![value]);
    }
    let mut map = Value::Null;
    for _ in 0..DEPTH {
        map = map_of(&[("k", map)]);
    }

    let text = value.to_string();
    assert_eq!(text.len(), 2 * DEPTH + 4);
    assert_eq!(text.get(DEPTH - 1..DEPTH + 5), Some("[null]"));
    assert_eq!(value.equals(&value.clone()), Ok(true));
    assert_eq!(map.equals(&map), Ok(true));
    // Dropping both must not recurse once per level either.
    drop(value);
    drop(map);
}

#[test]
fn spec_value_equality_is_linear_in_shared_storage() {
    // Each level holds the level below twice, so the value has 2^64 paths
    // but only 64 distinct vecs.
    let mut left = vec_of(vec![int(1)]);
    let mut right = vec_of(vec![int(1)]);
    for _ in 0..64 {
        left = vec_of(vec![left.clone(), left]);
        right = vec_of(vec![right.clone(), right]);
    }
    assert_eq!(left.equals(&left), Ok(true));
    assert_eq!(left.equals(&right), Ok(true));
    // Shared storage is still compared element by element.
    let nan = vec_of(vec![Value::Float(f64::NAN)]);
    assert_eq!(nan.equals(&nan), Ok(false));
}

#[test]
fn spec_value_ordered_map_keeps_order_through_removals() {
    let mut map = OrderedMap::new();
    for key in 0..10 {
        map.insert(Rc::from(key.to_string()), int(key));
    }
    for key in (0..10).step_by(2) {
        assert_eq!(
            map.remove(&key.to_string()).map(|v| v.to_string()),
            Some(key.to_string())
        );
    }
    map.insert(Rc::from("4"), int(40));
    map.insert(Rc::from("3"), int(30));
    assert_eq!(
        map.keys().collect::<Vec<_>>(),
        ["1", "3", "5", "7", "9", "4"]
    );
    assert_eq!(map.len(), 6);
    assert_eq!(
        map.keys().rev().collect::<Vec<_>>(),
        ["4", "9", "7", "5", "3", "1"]
    );
    assert_eq!(map.values().len(), 6);
    for (key, value) in [("1", "1"), ("3", "30"), ("4", "40"), ("9", "9")] {
        assert_eq!(map.get(key).map(Value::to_string), Some(value.to_string()));
    }
    assert!(map.get("0").is_none() && !map.contains_key("2"));
    assert_eq!(
        Value::from(map.clone()).to_string(),
        r#"{"1": 1, "3": 30, "5": 5, "7": 7, "9": 9, "4": 40}"#
    );
    assert_eq!(
        format!("{map:?}"),
        r#"{"1": 1, "3": 30, "5": 5, "7": 7, "9": 9, "4": 40}"#
    );
}

#[test]
fn spec_value_ordered_map_removes_in_constant_time() {
    const KEYS: i64 = 100_000;
    let mut map = OrderedMap::new();
    for key in 0..KEYS {
        map.insert(Rc::from(key.to_string()), int(key));
    }
    // Removing from the front would shift every later entry each time.
    for key in 0..KEYS - 2 {
        assert!(map.remove(&key.to_string()).is_some());
    }
    assert_eq!(map.keys().collect::<Vec<_>>(), ["99998", "99999"]);
    assert_eq!(
        map.get("99999").map(Value::to_string),
        Some("99999".to_string())
    );
}

// ---------------------------------------------------------------------------
// Literals and the prelude (§5, §7.1)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_prints_literals() {
    assert_eq!(
        output(r#"println(42, -7, 2.5, 1.0, true, false, null, "text", 'single');"#),
        "42 -7 2.5 1.0 true false null text single\n"
    );
}

#[test]
fn spec_runtime_print_separates_arguments_with_one_space() {
    assert_eq!(
        output(r#"print("a"); print("b", 1); println(); print(); println("c");"#),
        "ab 1\nc\n"
    );
}

#[test]
fn spec_runtime_strings_print_raw_at_the_top_and_quoted_inside() {
    assert_eq!(
        output(r#"println("say \"hi\"", ["say \"hi\""], {k: "tab\there"});"#),
        "say \"hi\" [\"say \\\"hi\\\"\"] {\"k\": \"tab\\there\"}\n"
    );
}

#[test]
fn spec_runtime_prints_collections() {
    assert_eq!(
        output(r#"println(["a", 1, [true, null]], {name: "Ada", "age": 36}, [], {});"#),
        "[\"a\", 1, [true, null]] {\"name\": \"Ada\", \"age\": 36} [] {}\n"
    );
}

#[test]
fn spec_runtime_map_literals_keep_source_order() {
    assert_eq!(
        output("println({b: 1, a: 2, if: 3});"),
        "{\"b\": 1, \"a\": 2, \"if\": 3}\n"
    );
}

#[test]
fn spec_runtime_json_document_is_an_expression() {
    assert_eq!(
        result(r#"return {"items": [{"id": 1, "ok": true}], "next": null, "ratio": 0.5};"#),
        r#"{"items": [{"id": 1, "ok": true}], "next": null, "ratio": 0.5}"#
    );
}

#[test]
fn spec_runtime_prints_floats_in_canonical_form() {
    assert_eq!(
        output("println(1.0 / 0.0, -1.0 / 0.0, 0.0 / 0.0, 0.1 + 0.2, 1e21, 1e20, 1.5e-8, -0.0);"),
        "inf -inf NaN 0.30000000000000004 1e21 100000000000000000000.0 1.5e-8 -0.0\n"
    );
}

#[test]
fn spec_runtime_functions_display_as_poof() {
    assert_eq!(
        output(
            "poof add(a: int, b: int) -> int { return a + b; }\n\
             println(add, [add], print, type_of(add), type_of(println));"
        ),
        "<poof add> [<poof add>] <poof print> poof poof\n"
    );
}

#[test]
fn spec_runtime_type_of_names_every_type() {
    assert_eq!(
        output(
            "println(type_of(null), type_of(true), type_of(1), type_of(1.5), type_of(\"s\"), \
             type_of([]), type_of({}), type_of(0..1));"
        ),
        "null bool int float str vec map range\n"
    );
}

#[test]
fn spec_runtime_prelude_functions_are_values() {
    assert_eq!(
        output(r#"poo p = println; p("via", "value"); poo t = type_of; println(t(1));"#),
        "via value\nint\n"
    );
    assert_eq!(
        output("println(print(\"x\"), println());"),
        "x\nnull null\n"
    );
}

#[test]
fn spec_runtime_prelude_names_can_be_shadowed_in_a_block() {
    assert_eq!(
        output(r#"{ poo print = "shadow"; println(print); } print("prelude\n");"#),
        "shadow\nprelude\n"
    );
}

#[test]
fn spec_runtime_fail_aborts_with_its_message() {
    let src = r#"println("start"); fail("bad input: " + "x"); println("never");"#;
    let (out, result) = outcome(src);
    let error = result.expect_err("fail must abort");

    assert_eq!(out, "start\n");
    check_error(
        src,
        &error,
        codes::SCRIPT_FAILED,
        r#"fail("bad input: " + "x")"#,
        0,
    );
    assert_eq!(error.message, "bad input: x");
}

#[test]
fn spec_runtime_fail_message_is_safe_to_print() {
    let src = r#"fail("a\u{1b}[31mb\u{202e}");"#;
    let error = fails(src, codes::SCRIPT_FAILED, src.trim_end_matches(';'));
    // The escape and the bidi override reach the message escaped.
    assert_eq!(error.message, "a\\u{1b}[31mb\\u{202e}");
}

#[test]
fn spec_runtime_fail_shows_any_value() {
    let error = outcome(r#"fail([1, "a"]);"#)
        .1
        .expect_err("fail must abort");
    assert_eq!(error.message, r#"[1, "a"]"#);
    let error = outcome(r#"fail("");"#).1.expect_err("fail must abort");
    assert_eq!(
        error.message,
        "the script called `fail` with an empty message"
    );
}

#[test]
fn spec_runtime_long_fail_message_is_cut() {
    let error = outcome(r#"poo mut s = "x"; for i in 0..12 { s += s; } fail(s);"#)
        .1
        .expect_err("fail must abort");
    assert_eq!(error.message.len(), 1000 + "...".len());
    assert!(error.message.ends_with("x..."));
}

#[test]
fn spec_runtime_output_before_an_error_is_kept() {
    let src = r#"println("one"); print("two"); poo x = 1 / 0;"#;
    let (out, result) = outcome(src);

    assert_eq!(out, "one\ntwo");
    check_error(
        src,
        &result.expect_err("division by zero"),
        codes::DIVISION_BY_ZERO,
        "1 / 0",
        0,
    );
}

#[test]
fn spec_runtime_sink_receives_each_print_in_order() {
    struct Recorder(Vec<String>);
    impl OutputSink for Recorder {
        fn write(&mut self, text: &str) {
            self.0.push(text.to_string());
        }
    }
    let program = parse(r#"print("a"); println("b", 1); print(); println();"#).expect("parses");
    let mut recorder = Recorder(Vec::new());
    run(&program, &mut recorder, &Budget::default()).expect("runs");

    assert_eq!(recorder.0, ["a", "b 1\n", "\n"]);
}

// ---------------------------------------------------------------------------
// Bindings and scope (§3)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_bindings_and_compound_assignment() {
    assert_eq!(
        output(
            "poo a = 1; poo mut b = a; b = b + 10; b += 5; b -= 1; b *= 2; b /= 3; b %= 7;\n\
             poo mut s = \"a\"; s += \"b\"; poo mut f = 1.5; f *= 2.0; f -= 0.5;\n\
             poo limit: int = 3;\n\
             println(a, b, s, f, limit);"
        ),
        "1 3 ab 2.5 3\n"
    );
}

#[test]
fn spec_runtime_unannotated_binding_takes_any_type() {
    assert_eq!(
        output(r#"poo mut x = 1; x = "now a str"; println(x);"#),
        "now a str\n"
    );
}

#[test]
fn spec_runtime_assigning_an_immutable_binding_fails() {
    let error = fails("poo x = 1; x = 2;", codes::ASSIGN_TO_IMMUTABLE, "x");
    assert_eq!(
        error.message,
        "cannot assign to `x`: it is not declared `mut`"
    );
    assert_eq!(hint(&error), "declare it as `poo mut x = ...`");
    fails("poo x = 1; x += 2;", codes::ASSIGN_TO_IMMUTABLE, "x");
    let error = fails(
        "poof f(n: int) { n = 1; } f(0);",
        codes::ASSIGN_TO_IMMUTABLE,
        "n",
    );
    assert_eq!(hint(&error), "declare the parameter as `mut n: int`");
    let error = fails("for i in 0..2 { i = 5; }", codes::ASSIGN_TO_IMMUTABLE, "i");
    assert_eq!(
        error.message,
        "cannot assign to `i`: a loop variable cannot be changed"
    );
    assert_eq!(
        hint(&error),
        "copy it into a mutable binding first, such as `poo mut value = i`"
    );
    let error = fails("poof f() { } f = 1;", codes::ASSIGN_TO_IMMUTABLE, "f");
    assert_eq!(error.message, "cannot assign to `f`: it is a function");
}

#[test]
fn spec_runtime_loop_variable_can_be_shadowed_in_the_body() {
    assert_eq!(
        output("for i in [1, 2] { poo i = i * 10; print(i, \"\"); } println();"),
        "10 20 \n"
    );
}

#[test]
fn spec_runtime_undeclared_name_fails() {
    let error = fails("println(y);", codes::UNDECLARED_NAME, "y");
    assert_eq!(error.message, "`y` is not declared");
    fails("z = 1;", codes::UNDECLARED_NAME, "z");
}

#[test]
fn spec_runtime_block_scope_ends_with_the_block() {
    let src =
        "poo x = 1; { poo x = 2; println(x); } println(x); { poo inner = 3; } println(inner);";
    let (out, result) = outcome(src);

    assert_eq!(out, "2\n1\n");
    check_error(
        src,
        &result.expect_err("inner is gone"),
        codes::UNDECLARED_NAME,
        "inner",
        1,
    );
}

#[test]
fn spec_runtime_inner_scopes_shadow_outer_bindings() {
    assert_eq!(
        output(
            "poo mut total = 0;\n\
             for i in 0..3 { poo total = i * 10; println(total); }\n\
             println(total);"
        ),
        "0\n10\n20\n0\n"
    );
}

// ---------------------------------------------------------------------------
// Element assignment and value semantics (§2, §3)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_element_and_key_assignment() {
    assert_eq!(
        output(
            "poo mut v = [1, 2, 3]; v[0] = 10; v[2] += 5;\n\
             poo mut m = {a: 1}; m[\"a\"] = 2; m[\"b\"] = 3; m[\"a\"] += 40;\n\
             println(v, m);"
        ),
        "[10, 2, 8] {\"a\": 42, \"b\": 3}\n"
    );
}

#[test]
fn spec_runtime_nested_element_assignment() {
    assert_eq!(
        output(
            "poo mut grid = [[0, 0], [0, 0]]; grid[1][0] = 7;\n\
             poo mut m = {a: {b: 1}}; m[\"a\"][\"b\"] += 1; m[\"a\"][\"c\"] = [1];\n\
             m[\"a\"][\"c\"][0] *= 9;\n\
             println(grid, m);"
        ),
        "[[0, 0], [7, 0]] {\"a\": {\"b\": 2, \"c\": [9]}}\n"
    );
}

#[test]
fn spec_runtime_new_keys_go_last_and_existing_keys_keep_their_place() {
    assert_eq!(
        output(r#"poo mut m = {x: 1, y: 2}; m["x"] = 3; m["z"] = 4; println(m);"#),
        "{\"x\": 3, \"y\": 2, \"z\": 4}\n"
    );
}

#[test]
fn spec_runtime_copies_are_independent() {
    assert_eq!(
        output("poo a = [1, [2, 3]]; poo mut b = a; b[1][0] = 99; b[0] = 0; println(a, b);"),
        "[1, [2, 3]] [0, [99, 3]]\n"
    );
    assert_eq!(
        output(
            "poo mut grid = [[1, 2], [3, 4]]; poo row = grid[0]; grid[0][1] = 20;\n\
             println(row, grid);"
        ),
        "[1, 2] [[1, 20], [3, 4]]\n"
    );
}

#[test]
fn spec_runtime_parameters_and_results_are_copies() {
    assert_eq!(
        output(
            "poof reset(mut v: vec[int]) -> vec[int] { v[0] = 0; return v; }\n\
             poo data = [5, 6]; println(reset(data), data);"
        ),
        "[0, 6] [5, 6]\n"
    );
    assert_eq!(
        output(
            "poo m = {k: [1]};\n\
             poof get(x: map[str, vec[int]]) -> vec[int] { return x[\"k\"]; }\n\
             poo mut copy = get(m); copy[0] = 5; println(m, copy);"
        ),
        "{\"k\": [1]} [5]\n"
    );
}

#[test]
fn spec_runtime_for_iterates_the_value_at_loop_start() {
    assert_eq!(
        output("poo mut v = [1, 2, 3]; for x in v { v[0] += x; print(x, \"\"); } println(v);"),
        "1 2 3 [7, 2, 3]\n"
    );
    assert_eq!(
        output(r#"poo mut m = {a: 1}; for k in m { m["new_" + k] = 0; } println(m);"#),
        "{\"a\": 1, \"new_a\": 0}\n"
    );
}

#[test]
fn spec_runtime_element_assignment_errors() {
    let error = fails("poo v = [1]; v[0] = 2;", codes::ASSIGN_TO_IMMUTABLE, "v[0]");
    assert_eq!(
        error.message,
        "cannot assign to an element of `v`: it is not declared `mut`"
    );
    assert_eq!(hint(&error), "declare it as `poo mut v = ...`");
    fails(
        r#"for row in [[1]] { row[0] = 2; }"#,
        codes::ASSIGN_TO_IMMUTABLE,
        "row[0]",
    );
    fails("poo mut v = [1]; v[1] = 2;", codes::INDEX_OUT_OF_RANGE, "1");
    fails(
        "poo mut v = [[1]]; v[3][0] = 1;",
        codes::INDEX_OUT_OF_RANGE,
        "3",
    );
    fails(
        r#"poo mut m = {a: 1}; m["b"] += 1;"#,
        codes::MISSING_KEY,
        r#""b""#,
    );
    fails(
        r#"poo mut m = {a: {}}; m["b"]["c"] = 1;"#,
        codes::MISSING_KEY,
        r#""b""#,
    );
    fails(
        r#"poo mut v = [1]; v["a"] = 2;"#,
        codes::INVALID_INDEX,
        r#""a""#,
    );
    fails("poo mut n = null; n[0] = 1;", codes::NULL_ACCESS, "n");
    let error = fails(
        r#"poo mut s = "abc"; s[0] = "x";"#,
        codes::INVALID_INDEX,
        "s",
    );
    assert_eq!(hint(&error), "use `s.chars()[0]`");
    fails(
        r#"poo mut v = [1]; v[0] += "a";"#,
        codes::TYPE_MISMATCH,
        r#"v[0] += "a";"#,
    );
}

#[test]
fn spec_runtime_assignment_reports_the_failing_part_of_the_target() {
    let error = fails(
        r#"poo mut m = {a: 1}; m["a"]["b"] = 2;"#,
        codes::INVALID_INDEX,
        r#"m["a"]"#,
    );
    assert_eq!(error.message, "an `int` cannot be indexed");
    fails(
        r#"poo mut m = {a: [null]}; m["a"][0][1] += 2;"#,
        codes::NULL_ACCESS,
        r#"m["a"][0]"#,
    );
}

#[test]
fn spec_runtime_string_append_grows_in_place() {
    let (_, result) = outcome("poo mut s = \"\"; for i in 0..100000 { s += \"x\"; } return s;");
    let value = result.expect("runs");
    assert!(matches!(&value, Value::Str(text) if text.len() == 100_000));
    assert_eq!(
        output(
            "poo mut s = \"a\"; poo t = s; s += \"b\";\n\
             poo mut m = {k: \"x\"}; poo n = m; m[\"k\"] += \"y\";\n\
             poo mut u = \"z\"; u += u;\n\
             println(s, t, m, n, u);"
        ),
        "ab a {\"k\": \"xy\"} {\"k\": \"x\"} zz\n"
    );
}

#[test]
fn spec_runtime_assignment_target_runs_before_the_value() {
    let error = fails(
        r#"poo mut v = [1]; v[fail("index")] = fail("value");"#,
        codes::SCRIPT_FAILED,
        r#"fail("index")"#,
    );
    assert_eq!(error.message, "index");
}

// ---------------------------------------------------------------------------
// Operators (§4.1, §4.2)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_integer_arithmetic() {
    assert_eq!(
        output(
            "println(7 + 3, 7 - 10, 6 * 7, 7 / 2, -7 / 2, 7 % 3, -7 % 3, 7 % -3, 2 + 3 * 4, (2 + 3) * 4);"
        ),
        "10 -3 42 3 -3 1 -1 1 14 20\n"
    );
}

#[test]
fn spec_runtime_float_arithmetic_follows_ieee() {
    assert_eq!(
        output(
            "println(1.5 + 2.25, 1.0 - 2.5, 1.5 * 4.0, 1.0 / 4.0, 7.5 % 2.0, -7.5 % 2.0, \
             1.0 / 0.0, 0.0 / 0.0, 1.0 % 0.0);"
        ),
        "3.75 -1.5 6.0 0.25 1.5 -1.5 inf NaN NaN\n"
    );
}

#[test]
fn spec_runtime_string_concatenation() {
    assert_eq!(
        output(r#"poo name = "Ada"; println("hi " + name + "!");"#),
        "hi Ada!\n"
    );
}

#[test]
fn spec_runtime_integer_overflow_fails() {
    fails(
        "poo x = 9223372036854775807 + 1;",
        codes::INTEGER_OVERFLOW,
        "9223372036854775807 + 1",
    );
    fails(
        "poo y = 3037000500 * 3037000500;",
        codes::INTEGER_OVERFLOW,
        "3037000500 * 3037000500",
    );
    fails(
        "poo m = -9223372036854775807 - 1; poo y = -m;",
        codes::INTEGER_OVERFLOW,
        "-m",
    );
    fails(
        "poo m = -9223372036854775807 - 1; poo y = m / -1;",
        codes::INTEGER_OVERFLOW,
        "m / -1",
    );
    fails(
        "poo mut x = 9223372036854775807; x += 1;",
        codes::INTEGER_OVERFLOW,
        "x += 1;",
    );
    assert_eq!(
        output("poo m = -9223372036854775807 - 1; println(m % -1, m);"),
        "0 -9223372036854775808\n"
    );
}

#[test]
fn spec_runtime_division_by_zero_fails() {
    let error = fails("println(1 / 0);", codes::DIVISION_BY_ZERO, "1 / 0");
    assert_eq!(error.message, "integer division by zero: `1 / 0`");
    fails(
        "poo z = 0; poo r = 5 % z;",
        codes::DIVISION_BY_ZERO,
        "5 % z",
    );
}

#[test]
fn spec_runtime_mixed_numbers_need_an_explicit_conversion() {
    let error = fails("poo x = 1 + 1.0;", codes::TYPE_MISMATCH, "1 + 1.0");
    assert_eq!(error.message, "cannot apply `+` to `int` and `float`");
    assert_eq!(hint(&error), "convert explicitly: `x.to_float()`");
    let error = fails(
        "poo n = 2; poo y = 1.5 * n;",
        codes::TYPE_MISMATCH,
        "1.5 * n",
    );
    assert_eq!(hint(&error), "convert explicitly: `n.to_float()`");
}

#[test]
fn spec_runtime_str_plus_number_needs_an_explicit_conversion() {
    let error = fails(
        r#"poo n = 3; poo s = "n=" + n;"#,
        codes::TYPE_MISMATCH,
        r#""n=" + n"#,
    );
    assert_eq!(hint(&error), "convert explicitly: `n.to_str()`");
    let error = fails(r#"poo s = "a" + 1;"#, codes::TYPE_MISMATCH, r#""a" + 1"#);
    assert_eq!(hint(&error), "convert explicitly: `n.to_str()`");
}

#[test]
fn spec_runtime_arithmetic_on_other_types_fails() {
    let error = fails("poo x = [1] + [2];", codes::TYPE_MISMATCH, "[1] + [2]");
    assert_eq!(
        hint(&error),
        "`+` adds two `int`s or two `float`s, or joins two `str`s"
    );
    let error = fails(
        r#"poo y = "a" - "b";"#,
        codes::TYPE_MISMATCH,
        r#""a" - "b""#,
    );
    assert_eq!(hint(&error), "`-` needs two `int`s or two `float`s");
}

#[test]
fn spec_runtime_comparisons() {
    assert_eq!(
        output(
            "println(1 < 2, 2 <= 2, 3 > 4, 4 >= 5, 1.5 < 2.5, \"apple\" < \"banana\", \
             \"b\" > \"abc\", \"Z\" < \"a\", 0.0 / 0.0 < 1.0);"
        ),
        "true true false false true true true true false\n"
    );
}

#[test]
fn spec_runtime_comparing_different_types_fails() {
    let error = fails("poo x = 1 < 1.5;", codes::TYPE_MISMATCH, "1 < 1.5");
    assert_eq!(hint(&error), "convert explicitly: `x.to_float()`");
    let error = fails(r#"poo y = "1" < 2;"#, codes::TYPE_MISMATCH, r#""1" < 2"#);
    assert_eq!(
        hint(&error),
        "convert explicitly, e.g. `s.to_int()` or `n.to_str()`"
    );
    let error = fails("poo z = [1] < [2];", codes::TYPE_MISMATCH, "[1] < [2]");
    assert_eq!(
        hint(&error),
        "`<` compares two `int`s, two `float`s or two `str`s"
    );
}

#[test]
fn spec_runtime_logic_short_circuits() {
    assert_eq!(
        output(
            "println(true && false, false || true, !true, !(1 > 2));\n\
             println(false && fail(\"not evaluated\"), true || fail(\"not evaluated\"));"
        ),
        "false true false true\nfalse true\n"
    );
}

#[test]
fn spec_runtime_logic_needs_bools() {
    let error = fails("poo x = 1 && true;", codes::CONDITION_NOT_BOOL, "1");
    assert_eq!(
        error.message,
        "the left operand of `&&` must be a `bool`, not an `int`"
    );
    fails(
        r#"poo y = false || "yes";"#,
        codes::CONDITION_NOT_BOOL,
        r#""yes""#,
    );
    let error = fails("poo z = !0;", codes::TYPE_MISMATCH, "!0");
    assert_eq!(
        hint(&error),
        "compare explicitly, e.g. `x != null` or `v.len() > 0`"
    );
}

#[test]
fn spec_runtime_unary_minus() {
    assert_eq!(output("poo x = 5; println(-x, -2.5, - -3);"), "-5 -2.5 3\n");
    fails(r#"poo s = -"a";"#, codes::TYPE_MISMATCH, r#"-"a""#);
}

#[test]
fn spec_runtime_coalesce_defaults_null() {
    assert_eq!(
        output(
            "poo a = null;\n\
             println(a ?? 1, 2 ?? fail(\"not evaluated\"), null ?? null ?? \"x\", false ?? true);"
        ),
        "1 2 x false\n"
    );
}

// ---------------------------------------------------------------------------
// Equality (§4.3)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_equality_compares_values() {
    assert_eq!(
        output(
            "println(1 == 1, 1 != 2, 1.5 == 1.5, \"a\" == \"a\", true != false, \
             [1, [2]] == [1, [2]], [1] == [1, 2], {a: 1, b: 2} == {b: 2, a: 1}, \
             {a: 1} == {a: 2}, {a: 1} == {b: 1}, 0..3 == 0..3, 0..3 == 0..4);"
        ),
        "true true true true true true false true false false true false\n"
    );
}

#[test]
fn spec_runtime_anything_compares_with_null() {
    assert_eq!(
        output(
            "poof f() { }\n\
             println(null == null, 1 == null, null != \"x\", [] == null, f == null, null == f);"
        ),
        "true false true false false false\n"
    );
}

#[test]
fn spec_runtime_equality_of_different_types_fails() {
    let error = fails("poo x = 1 == 1.0;", codes::TYPE_MISMATCH, "1 == 1.0");
    assert_eq!(error.message, "`==` cannot compare `int` with `float`");
    assert_eq!(hint(&error), "convert explicitly: `x.to_float()`");
    let error = fails(r#"poo y = "1" != 1;"#, codes::TYPE_MISMATCH, r#""1" != 1"#);
    assert_eq!(
        hint(&error),
        "convert explicitly, e.g. `s.to_int()` or `n.to_str()`"
    );
    let error = fails("poo z = [1] == {};", codes::TYPE_MISMATCH, "[1] == {}");
    assert_eq!(
        hint(&error),
        "`==` compares two values of the same type, or any value with `null`"
    );
}

#[test]
fn spec_runtime_elements_of_different_types_are_unequal() {
    assert_eq!(
        output(r#"println([1] == [1.0], {a: 1} == {a: "1"}, [null] == [0]);"#),
        "false false false\n"
    );
}

#[test]
fn spec_runtime_comparing_functions_fails() {
    fails(
        "poof f() { } poo x = f == f;",
        codes::FUNCTION_COMPARISON,
        "f == f",
    );
    fails(
        "poof g() { } poo y = [g] != [g];",
        codes::FUNCTION_COMPARISON,
        "[g] != [g]",
    );
    // A function operand is an error before the type rule, and whatever
    // the other elements are.
    let error = fails(
        "poof h() { } poo z = h == 1;",
        codes::FUNCTION_COMPARISON,
        "h == 1",
    );
    assert_eq!(error.message, "`==` cannot compare a function value");
    fails(
        "poof f() { } poof g() { } poo w = [1, f] == [2, g];",
        codes::FUNCTION_COMPARISON,
        "[1, f] == [2, g]",
    );
    fails(
        "poof f() { } poo w = [1] != {a: [f]};",
        codes::FUNCTION_COMPARISON,
        "[1] != {a: [f]}",
    );
    assert_eq!(
        output("poof f() { } println([f] == null, null != {a: f});"),
        "false true\n"
    );
}

#[test]
fn spec_runtime_equality_walks_shared_storage_once() {
    let src = "poo mut v = [1]; for i in 0..64 { v = [v, v]; } println(v == v, v != [v, v]);";
    assert_eq!(output(src), "true true\n");
    fails(
        "poof f() { } poo mut v = [f]; for i in 0..64 { v = [v, v]; } poo x = v == [1];",
        codes::FUNCTION_COMPARISON,
        "v == [1]",
    );
}

#[test]
fn spec_runtime_nan_is_not_equal_to_itself() {
    assert_eq!(
        output("poo nan = 0.0 / 0.0; println(nan == nan, nan != nan, [nan] == [nan]);"),
        "false true false\n"
    );
}

// ---------------------------------------------------------------------------
// Ranges (§4.4)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_ranges_are_values() {
    assert_eq!(
        output(
            "poo r = 2..5; println(r, r == 2..5, r == 2..6, type_of(r), [-1..1]);\n\
             for i in r { print(i); } println();\n\
             for i in 5..2 { print(\"never\"); } println(\"done\");"
        ),
        "2..5 true false range [-1..1]\n234\ndone\n"
    );
}

#[test]
fn spec_runtime_range_bounds_must_be_ints() {
    let error = fails("poo r = 0..2.5;", codes::TYPE_MISMATCH, "0..2.5");
    assert_eq!(hint(&error), "convert explicitly: `x.to_int()`");
    fails(r#"poo r = "a".."b";"#, codes::TYPE_MISMATCH, r#""a".."b""#);
}

// ---------------------------------------------------------------------------
// Indexing and fields (§4.5, §10)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_indexing() {
    assert_eq!(
        output(
            "poo v = [10, 20, 30]; poo m = {a: {b: [1, 2]}};\n\
             println(v[0], v[2], m[\"a\"][\"b\"][1], [1, 2][1], {k: \"v\"}[\"k\"]);"
        ),
        "10 30 2 2 v\n"
    );
}

#[test]
fn spec_runtime_index_out_of_range_fails() {
    let error = fails(
        "poo v = [1, 2]; poo x = v[2];",
        codes::INDEX_OUT_OF_RANGE,
        "2",
    );
    assert_eq!(
        error.message,
        "index 2 is out of range for a vec of length 2"
    );
    assert_eq!(
        hint(&error),
        "valid indices are 0 to 1; use `v.get(2)` to get `null` instead"
    );
    let error = fails(
        "poo v = [1]; poo x = v[-1];",
        codes::INDEX_OUT_OF_RANGE,
        "-1",
    );
    assert_eq!(
        hint(&error),
        "negative indices are not supported; the last element is `v[v.len() - 1]`"
    );
    let error = fails("poo e = []; poo x = e[0];", codes::INDEX_OUT_OF_RANGE, "0");
    assert_eq!(
        hint(&error),
        "the vec is empty; check `e.len() > 0` first, or use `e.get(0)` to get `null`"
    );
}

#[test]
fn spec_runtime_missing_map_key_fails() {
    let error = fails(
        r#"poo m = {a: 1}; poo x = m["b"];"#,
        codes::MISSING_KEY,
        r#""b""#,
    );
    assert_eq!(error.message, r#"key "b" is not in the map"#);
    assert_eq!(
        hint(&error),
        r#"check `m.has("b")` first, or use `m.get("b") ?? default`"#
    );
}

#[test]
fn spec_runtime_invalid_index_fails() {
    let error = fails(r#"poo s = "abc"; poo c = s[1];"#, codes::INVALID_INDEX, "s");
    assert_eq!(hint(&error), "use `s.chars()[1]`");
    let error = fails(
        "poo v = [1, 2, 3]; poo w = v[0..2];",
        codes::INVALID_INDEX,
        "0..2",
    );
    assert_eq!(hint(&error), "use `v.slice(0, 2)`");
    fails(
        r#"poo v = [1]; poo x = v["0"];"#,
        codes::INVALID_INDEX,
        r#""0""#,
    );
    let error = fails("poo m = {a: 1}; poo x = m[0];", codes::INVALID_INDEX, "0");
    assert_eq!(hint(&error), "convert explicitly: `k.to_str()`");
    let error = fails("poo n = 5; poo x = n[0];", codes::INVALID_INDEX, "n");
    assert_eq!(error.message, "an `int` cannot be indexed");
    fails("poo r = 0..3; poo x = r[0];", codes::INVALID_INDEX, "r");
}

#[test]
fn spec_runtime_indexing_null_fails() {
    let error = fails("poo x = null; poo y = x[0];", codes::NULL_ACCESS, "x");
    assert_eq!(error.message, "`x` is `null`, so it cannot be indexed");
    assert_eq!(
        hint(&error),
        "check `x != null` first, or give a default with `x ?? fallback`"
    );
}

#[test]
fn spec_runtime_field_access_fails() {
    let error = fails(
        "poo point = {x: 1}; poo y = point.x;",
        codes::FIELD_ACCESS,
        "point.x",
    );
    assert_eq!(hint(&error), r#"maps use `point["x"]`"#);
    let error = fails("poo v = [1]; poo n = v.len;", codes::FIELD_ACCESS, "v.len");
    assert_eq!(hint(&error), "to call a method, add parentheses: `v.len()`");
}

// ---------------------------------------------------------------------------
// Control flow (§6)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_if_else_chains() {
    assert_eq!(
        output(
            "poof grade(score: int) -> str {\n\
                 if score >= 90 { return \"A\"; } else if score >= 75 { return \"B\"; } \
                 else { return \"C\"; }\n\
             }\n\
             println(grade(95), grade(80), grade(10));\n\
             if false { println(\"no\"); }"
        ),
        "A B C\n"
    );
}

#[test]
fn spec_runtime_conditions_must_be_bools() {
    let error = fails("if 1 { }", codes::CONDITION_NOT_BOOL, "1");
    assert_eq!(
        error.message,
        "the `if` condition must be a `bool`, not an `int`"
    );
    assert_eq!(
        hint(&error),
        "compare explicitly, e.g. `x != null` or `v.len() > 0`"
    );
    fails(
        "poo items = []; while items { }",
        codes::CONDITION_NOT_BOOL,
        "items",
    );
    fails(
        "if false { } else if null { }",
        codes::CONDITION_NOT_BOOL,
        "null",
    );
}

#[test]
fn spec_runtime_while_with_break_and_continue() {
    assert_eq!(
        output(
            "poo mut i = 0;\n\
             while i < 10 {\n\
                 i += 1;\n\
                 if i % 2 == 0 { continue; }\n\
                 if i > 7 { break; }\n\
                 print(i, \"\");\n\
             }\n\
             println(i);"
        ),
        "1 3 5 7 9\n"
    );
}

#[test]
fn spec_runtime_for_over_vecs_ranges_and_map_keys() {
    assert_eq!(
        output(
            "for item in [\"a\", \"b\"] { print(item); }\n\
             for n in 0..3 { print(n); }\n\
             poo config = {host: \"x\", port: 1};\n\
             for key in config { print(key, config[key], \"\"); }\n\
             poo empty = {};\n\
             for key in empty { print(\"never\"); }\n\
             println();"
        ),
        "ab012host x port 1 \n"
    );
}

#[test]
fn spec_runtime_break_leaves_the_innermost_loop() {
    assert_eq!(
        output(
            "for i in 0..3 { for j in 0..3 { if j == 1 { break; } print(i, j, \"\"); } }\n\
             println();"
        ),
        "0 0 1 0 2 0 \n"
    );
}

#[test]
fn spec_runtime_iterating_a_non_collection_fails() {
    let error = fails(r#"for c in "abc" { }"#, codes::NOT_ITERABLE, r#""abc""#);
    assert_eq!(error.message, "cannot iterate over a `str`");
    let error = fails("poo n = 3; for i in n { }", codes::NOT_ITERABLE, "n");
    assert_eq!(hint(&error), "iterate over a range such as `0..n`");
    fails("for x in null { }", codes::NOT_ITERABLE, "null");
}

// ---------------------------------------------------------------------------
// Functions (§7)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_function_calls_and_returns() {
    assert_eq!(
        output(
            "poof add(a: int, b: int) -> int { return a + b; }\n\
             poof nothing() { }\n\
             poof early(n: int) -> int { if n > 0 { return 1; } return 0; }\n\
             poof stop() { for i in 0..10 { if i == 2 { return; } print(i); } }\n\
             println(add(2, 3), nothing(), early(5), early(-5), stop());"
        ),
        "01".to_string() + "5 null 1 0 null\n"
    );
}

#[test]
fn spec_runtime_functions_are_hoisted() {
    assert_eq!(
        output(
            "println(twice(4), is_even(10), is_odd(7));\n\
             poof twice(n: int) -> int { return n * 2; }\n\
             poof is_even(n: int) -> bool { if n == 0 { return true; } return is_odd(n - 1); }\n\
             poof is_odd(n: int) -> bool { if n == 0 { return false; } return is_even(n - 1); }"
        ),
        "8 true true\n"
    );
}

#[test]
fn spec_runtime_recursion() {
    assert_eq!(
        output(
            "poof fib(n: int) -> int { if n < 2 { return n; } return fib(n - 1) + fib(n - 2); }\n\
             println(fib(15));"
        ),
        "610\n"
    );
}

#[test]
fn spec_runtime_functions_are_values() {
    assert_eq!(
        output(
            "poof inc(n: int) -> int { return n + 1; }\n\
             poof dbl(n: int) -> int { return n * 2; }\n\
             poof apply(f: any, x: int) -> int { return f(x); }\n\
             poo f = inc;\n\
             poo fs = [inc, dbl];\n\
             poo table = {go: dbl};\n\
             println(f(1), fs[1](5), table[\"go\"](4), apply(dbl, 21), apply(inc, 0));"
        ),
        "2 10 8 42 1\n"
    );
}

#[test]
fn spec_runtime_wrong_argument_count_fails() {
    let error = fails(
        "poof add(a: int, b: int) -> int { return a + b; } add(1);",
        codes::WRONG_ARITY,
        "add(1)",
    );
    assert_eq!(error.message, "`add` takes 2 arguments but 1 was given");
    assert_eq!(hint(&error), "call it as `add(a, b)`");
    let error = fails(
        "poof add(a: int, b: int) -> int { return a + b; } poo f = add; f(1, 2, 3);",
        codes::DYNAMIC_ARITY,
        "f(1, 2, 3)",
    );
    assert_eq!(error.message, "`add` takes 2 arguments but 3 were given");
    let error = fails("type_of();", codes::WRONG_ARITY, "type_of()");
    assert_eq!(hint(&error), "call it as `type_of(x)`");
    fails("poo t = type_of; t(1, 2);", codes::DYNAMIC_ARITY, "t(1, 2)");
    fails(
        r#"fail("a", "b");"#,
        codes::WRONG_ARITY,
        r#"fail("a", "b")"#,
    );
}

#[test]
fn spec_runtime_calling_a_non_function_fails() {
    let error = fails("poo x = 5; x(1);", codes::NOT_CALLABLE, "x");
    assert_eq!(error.message, "`x` is an `int`, not a function");
    let error = fails("[1](0);", codes::NOT_CALLABLE, "[1]");
    assert_eq!(error.message, "this value is a `vec`, not a function");
    let error = fails("poo f = null; f();", codes::NOT_CALLABLE, "f");
    assert_eq!(
        hint(&error),
        "check the value with `!= null` before calling it"
    );
}

#[test]
fn spec_runtime_callee_cannot_see_caller_locals() {
    fails_nth(
        "poof inner() { println(local); }\n\
         poof outer() { poo local = 1; inner(); }\n\
         outer();",
        codes::UNDECLARED_NAME,
        "local",
        0,
    );
    assert_eq!(
        output(r#"poo x = "top"; poof show() { println(x); } { poo x = "block"; show(); }"#),
        "top\n"
    );
}

#[test]
fn spec_runtime_function_reads_top_level_bindings_when_called() {
    assert_eq!(
        output(
            "poo mut limit = 1; poof show() { println(limit); } show(); limit = 2; show();\n\
             poo n = 100; poof own(n: int) -> int { return n; } println(own(1), n);"
        ),
        "1\n2\n1 100\n"
    );
}

#[test]
fn spec_runtime_reading_an_uninitialized_top_level_binding_fails() {
    let error = fails_nth(
        "poof show() { println(later); } show(); poo later = 1;",
        codes::UNINITIALIZED,
        "later",
        0,
    );
    assert_eq!(
        error.message,
        "`later` is read before the script initializes it"
    );
    // At the top level, a name used before its declaration is undeclared.
    fails_nth(
        "println(later); poo later = 1;",
        codes::UNDECLARED_NAME,
        "later",
        0,
    );
}

#[test]
fn spec_runtime_function_cannot_change_top_level_bindings() {
    let error = fails(
        "poo mut count = 0; poof bump() { count += 1; } bump();",
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        "count",
    );
    assert_eq!(
        hint(&error),
        "return the new value and assign it at the top level"
    );
    fails(
        "poo mut v = [0]; poof set() { v[0] = 1; } set();",
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        "v[0]",
    );
}

#[test]
fn spec_runtime_top_level_return_is_the_script_result() {
    let (out, value) = outcome(r#"println("before"); return [1, "two"]; println("after");"#);
    assert_eq!(out, "before\n");
    assert_eq!(format!("{:?}", value.expect("runs")), r#"[1, "two"]"#);

    assert_eq!(result("return;"), "null");
    assert_eq!(result("poo x = 1;"), "null");
    assert_eq!(result(r#"return "done";"#), r#""done""#);
    assert_eq!(
        result("for i in 0..10 { if i == 3 { { return i * 2; } } } return -1;"),
        "6"
    );
}

#[test]
fn spec_runtime_result_keeps_shared_and_deep_values() {
    assert_eq!(
        result("poo row = [1, 2]; return [row, row, {r: row}];"),
        r#"[[1, 2], [1, 2], {"r": [1, 2]}]"#
    );
    let src = "poo mut v = []; poo mut i = 0;\n\
               while i < 50000 { v = [v]; i += 1; }\n\
               println(v == v);\n\
               return v;";
    let (out, value) = outcome(src);
    assert_eq!(out, "true\n");
    let text = value.expect("runs").to_string();
    assert_eq!(text.len(), 2 * 50_000 + 2);
}

// ---------------------------------------------------------------------------
// Methods and modules (§4.5, §7.2, §9)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_methods_are_unknown_until_they_are_built_in() {
    let error = fails("poo v = [1]; v.len();", codes::UNKNOWN_METHOD, "len");
    assert_eq!(error.message, "`vec` has no method `len`");
    assert_eq!(hint(&error), "this engine has no methods on `vec` values");
    let error = fails(r#""s".to_upper();"#, codes::UNKNOWN_METHOD, "to_upper");
    assert_eq!(error.message, "`str` has no method `to_upper`");
}

#[test]
fn spec_runtime_method_on_null_fails() {
    let error = fails("poo x = null; x.len();", codes::NULL_ACCESS, "x");
    assert_eq!(
        error.message,
        "`x` is `null`, so it cannot be called with `.len()`"
    );
}

#[test]
fn spec_runtime_std_modules_are_not_available_yet() {
    let src = r#"use std::math::{sqrt}; println("never");"#;
    let (out, result) = outcome(src);
    let error = result.expect_err("std is unknown");
    assert_eq!(out, "");
    check_error(src, &error, codes::UNKNOWN_MODULE_ITEM, "sqrt", 0);
    assert_eq!(error.message, "unknown item `std::math::sqrt`");
    fails(
        "use std::json; println(1);",
        codes::UNKNOWN_MODULE_ITEM,
        "std::json",
    );
    fails(
        "poo x = std::math::sqrt(4.0);",
        codes::UNKNOWN_MODULE_ITEM,
        "std::math::sqrt",
    );
    let error = fails("poo y = a::b::c;", codes::UNKNOWN_MODULE_ITEM, "a::b::c");
    assert_eq!(error.message, "unknown module `a`");
}

#[test]
fn spec_runtime_tools_cannot_be_called_yet() {
    // The checks reject a tool the host has not granted, so a tool that
    // reaches the runtime is a granted one, which this version cannot call
    // (#135). The diagnostic must not claim that it is not granted.
    let src = r#"use tools::search; println("never");"#;
    let (out, result) = outcome(src);
    let error = result.expect_err("tools cannot be called");
    assert_eq!(out, "");
    check_error(src, &error, codes::UNGRANTED_TOOL, "tools::search", 0);
    assert_eq!(
        error.message,
        "`tools::search` cannot be used: this version of PooLang cannot call host tools yet (#135)"
    );
    assert_eq!(hint(&error), "remove `tools::search` from the script");
    let src = r#"println("before"); tools::search("q");"#;
    let (out, result) = outcome(src);
    assert_eq!(out, "before\n");
    let error = result.expect_err("tools cannot be called");
    check_error(src, &error, codes::UNGRANTED_TOOL, "tools::search", 0);
    assert!(!error.message.contains("not granted"), "{error}");
}

// ---------------------------------------------------------------------------
// Budgets (§12)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_infinite_loop_exhausts_the_step_budget() {
    let budget = Budget::default().with_max_steps(1_000);
    let error = fails_with("while true { }", &budget, codes::STEP_LIMIT, "true", 0);
    assert_eq!(
        error.message,
        "the script used up its step budget of 1000 steps"
    );
}

#[test]
fn spec_runtime_each_for_iteration_takes_a_step() {
    let budget = Budget::default().with_max_steps(10_000);
    fails_with(
        "for i in 0..1000000000 { }",
        &budget,
        codes::STEP_LIMIT,
        "i",
        0,
    );
}

#[test]
fn spec_runtime_steps_count_statements_and_expressions() {
    // `poo x = 1 + 2;` is one statement and three expressions.
    let src = "poo x = 1 + 2;";
    assert!(
        run_with(src, &Budget::default().with_max_steps(4))
            .1
            .is_ok()
    );
    fails_with(
        src,
        &Budget::default().with_max_steps(3),
        codes::STEP_LIMIT,
        "2",
        0,
    );
    fails_with(
        "println(1);",
        &Budget::default().with_max_steps(0),
        codes::STEP_LIMIT,
        "println(1);",
        0,
    );
}

#[test]
fn spec_runtime_recursion_exhausts_the_depth_budget() {
    let error = fails(
        "poof down(n: int) -> int { return down(n + 1); } down(0);",
        codes::DEPTH_LIMIT,
        "down(n + 1)",
    );
    assert_eq!(
        error.message,
        "calling `down` would exceed the call-depth budget of 128 nested calls"
    );
}

#[test]
fn spec_runtime_depth_budget_allows_exactly_that_many_calls() {
    let script = |n: u32| {
        format!(
            "poof depth(n: int) -> int {{ if n == 0 {{ return 1; }} return depth(n - 1) + 1; }}\n\
             println(depth({n}));"
        )
    };
    assert_eq!(output(&script(127)), "128\n");
    fails(&script(128), codes::DEPTH_LIMIT, "depth(n - 1)");
    let small = Budget::default().with_max_depth(5);
    assert!(run_with(&script(4), &small).1.is_ok());
    fails_with(&script(5), &small, codes::DEPTH_LIMIT, "depth(n - 1)", 0);
}

#[test]
fn spec_runtime_call_depth_is_capped() {
    let budget = Budget::default().with_max_depth(u32::MAX);
    assert_eq!(budget.effective_max_depth(), MAX_CALL_DEPTH);
    let error = fails_with(
        "poof down(n: int) -> int { return down(n + 1); } down(0);",
        &budget,
        codes::DEPTH_LIMIT,
        "down(n + 1)",
        0,
    );
    assert!(error.message.ends_with("budget of 1024 nested calls"));
}

/// Recursion to the depth limit through function bodies that nest as deep
/// as the parser allows, in every shape the evaluator recurses on. The depth
/// limit must stop each one before the engine's stack overflows (which
/// would abort this test binary).
#[test]
fn spec_runtime_depth_limit_fires_before_the_stack_overflows() {
    type Shape = (&'static str, fn(usize) -> String);
    fn wrap(open: &str, call: &str, close: &str, n: usize) -> String {
        format!("{}{call}{}", open.repeat(n), close.repeat(n))
    }
    let shapes: [Shape; 13] = [
        ("blocks", |n| wrap("{ ", "return f(n - 1);", " }", n)),
        ("ifs", |n| wrap("if true { ", "return f(n - 1);", " }", n)),
        ("whiles", |n| {
            wrap("while true { ", "return f(n - 1);", " }", n)
        }),
        ("fors", |n| {
            wrap("for i in 0..1 { ", "return f(n - 1);", " }", n)
        }),
        ("binary_right", |n| {
            format!("return {};", wrap("0 + (", "f(n - 1)", ")", n))
        }),
        ("binary_left", |n| {
            format!("return f(n - 1){};", " + 0".repeat(n))
        }),
        ("unary", |n| format!("return {}f(n - 1);", "- ".repeat(n))),
        ("coalesce", |n| {
            format!("return {};", wrap("null ?? (", "f(n - 1)", ")", n))
        }),
        ("vecs", |n| {
            format!("poo x = {}; return 0;", wrap("[", "f(n - 1)", "]", n))
        }),
        ("maps", |n| {
            format!("poo x = {}; return 0;", wrap("{a: ", "f(n - 1)", "}", n))
        }),
        ("index", |n| {
            format!("poo x = [f(n - 1)]{}; return 0;", "[0]".repeat(n))
        }),
        ("args", |n| {
            format!(
                "poo x = {}; return 0;",
                wrap("type_of(", "f(n - 1)", ")", n)
            )
        }),
        ("assign_index", |n| {
            format!(
                "poo mut v = [0]; v[{}] = 1; return 0;",
                wrap("0 * (", "f(n - 1)", ")", n)
            )
        }),
    ];
    for (name, body) in shapes {
        // The deepest version of the shape that still parses.
        let src = (1..200)
            .rev()
            .map(|n| {
                format!(
                    "poof f(n: int) -> int {{ if n == 0 {{ return 0; }} {} }}\nprintln(f(1000));",
                    body(n)
                )
            })
            .find(|src| parse(src).is_ok())
            .unwrap_or_else(|| panic!("no version of {name} parses"));
        let error = run_with(&src, &Budget::default())
            .1
            .expect_err("the recursion is too deep");
        assert_eq!(error.code, codes::DEPTH_LIMIT, "{name}: {error}");
    }
}

#[test]
fn spec_runtime_rejects_a_hand_built_break_outside_a_loop() {
    // The parser rejects this; a tree built by hand must not reach a panic.
    let program = Program {
        stmts: vec![Stmt {
            kind: StmtKind::Break,
            span: Span::new(0, 6),
        }],
    };
    let error = run(&program, &mut String::new(), &Budget::default()).expect_err("no loop");
    assert_eq!(error.code, codes::LOOP_CONTROL_OUTSIDE_LOOP);
    assert_eq!(error.span, Some(Span::new(0, 6)));
}

#[test]
fn spec_runtime_rejects_a_hand_built_tree_that_nests_too_deep() {
    let at = Span::new(0, 1);
    let mut expr = Expr {
        kind: ExprKind::Int(1),
        span: at,
    };
    for _ in 0..1_000 {
        expr = Expr {
            kind: ExprKind::Unary {
                op: UnOp::Neg,
                expr: Box::new(expr),
            },
            span: at,
        };
    }
    let program = Program {
        stmts: vec![Stmt {
            kind: StmtKind::Expr(expr),
            span: at,
        }],
    };
    let error = run(&program, &mut String::new(), &Budget::default()).expect_err("too deep");
    assert_eq!(error.code, codes::NESTING_TOO_DEEP);
}

// ---------------------------------------------------------------------------
// Determinism (§12)
// ---------------------------------------------------------------------------

#[test]
fn spec_runtime_runs_are_deterministic() {
    let src = "poof label(n: int) -> str { if n % 3 == 0 { return \"fizz\"; } return \"n\"; }\n\
               poo mut counts = {};\n\
               for i in 0..200 {\n\
                   poo key = label(i) + \"_\" + type_of(i * 2 == null);\n\
                   if counts == {} || i % 7 == 0 { counts[key + \"_\" + label(i + 1)] = i; }\n\
               }\n\
               println(counts, 0.1 + 0.7, [label, print]);\n\
               return counts;";
    let first = outcome(src);
    let second = outcome(src);
    assert_eq!(first.0, second.0);
    assert_eq!(
        format!("{:?}", first.1.expect("runs")),
        format!("{:?}", second.1.expect("runs"))
    );

    let failing = "poo m = {b: 1, a: 2}; for k in m { println(k); } poo x = m[\"c\"];";
    let first = outcome(failing);
    let second = outcome(failing);
    assert_eq!(first.0, "b\na\n");
    assert_eq!(first.0, second.0);
    assert_eq!(
        first.1.expect_err("missing key"),
        second.1.expect_err("missing key")
    );
}

#[test]
fn spec_runtime_diagnostics_clip_long_names() {
    let name = "a".repeat(100);
    let shown = format!("{}...", "a".repeat(40));
    let error = fails(&format!("println({name});"), codes::UNDECLARED_NAME, &name);
    assert_eq!(error.message, format!("`{shown}` is not declared"));

    let src = format!("poof {name}() {{ return {name}(); }} {name}();");
    let error = fails_nth(&src, codes::DEPTH_LIMIT, &format!("{name}()"), 1);
    assert!(
        error
            .message
            .starts_with(&format!("calling `{shown}` would exceed"))
    );

    let error = fails(
        &format!("poo {name} = 1; {name}[0] = 2;"),
        codes::ASSIGN_TO_IMMUTABLE,
        &format!("{name}[0]"),
    );
    assert_eq!(
        hint(&error),
        format!("declare it as `poo mut {shown} = ...`")
    );
    let error = fails(
        &format!("poo {name} = null; poo x = {name}[0];"),
        codes::NULL_ACCESS,
        &name,
    );
    assert_eq!(error.message, "`null` cannot be indexed");

    let path = vec!["segment"; 40].join("::");
    let path = format!("std::{path}");
    let error = fails(
        &format!("poo x = {path};"),
        codes::UNKNOWN_MODULE_ITEM,
        &path,
    );
    assert!(error.message.chars().count() < 100, "{}", error.message);
}

#[test]
fn spec_runtime_only_script_function_calls_count_toward_the_depth() {
    let none = Budget::default().with_max_depth(0);
    let (out, result) = run_with("println(type_of(1)); poo p = print; p(\"x\");", &none);
    assert_eq!(out, "int\nx");
    assert!(result.is_ok());
    let src = "poof f() { } println(\"before\"); f();";
    let error = fails_with(src, &none, codes::DEPTH_LIMIT, "f()", 1);
    assert_eq!(
        error.message,
        "calling `f` would exceed the call-depth budget of 0 nested calls"
    );
    let one = Budget::default().with_max_depth(1);
    let (out, result) = run_with("poof f() { println(type_of(f)); } f();", &one);
    assert_eq!(out, "poof\n");
    assert!(result.is_ok());
}

#[test]
fn spec_runtime_compound_assignment_evaluates_the_target_once() {
    assert_eq!(
        output(
            "poof k() -> str { print(\"k\"); return \"a\"; }\n\
             poof f() -> int { print(\"f\"); return 1; }\n\
             poo mut m = {a: {a: 1}};\n\
             m[k()][k()] += f();\n\
             println(m);"
        ),
        "kkf{\"a\": {\"a\": 2}}\n"
    );
}
