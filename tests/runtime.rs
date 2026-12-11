//! Specs for the v0.2 values (`spec_value_*`).
//!
//! The v0.2 core is built next to the v0.1 interpreter, whose specs live in
//! `tests/language_specs/` until the cutover. The contract is
//! `docs/src/reference/language.md`, §2, §4.3 and §7.1.

use poo::runtime::{EqualityError, OrderedMap, RangeValue, Value};
use std::rc::Rc;

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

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
