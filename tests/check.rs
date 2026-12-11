//! Specs for the v0.2 static checks (`spec_check_*`).
//!
//! Each spec parses a script with `poo::syntax::parse` and runs
//! `poo::check::check` on it. The contract is
//! `docs/src/reference/language.md`, §3, §3.1, §7 and §9.

use poo::check::{Grants, check};
use poo::diag::{Code, Diagnostic, Kind, Span, codes};
use poo::syntax::{MAX_NESTING, parse};
use std::thread;

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

fn checked_with(src: &str, grants: &Grants) -> Result<(), Diagnostic> {
    let program = parse(src)
        .unwrap_or_else(|error| panic!("{src:?} must parse:\n{}", error.render(src, "test.poo")));
    check(&program, grants)
}

fn ok(src: &str) {
    ok_with(src, &Grants::none());
}

fn ok_with(src: &str, grants: &Grants) {
    if let Err(error) = checked_with(src, grants) {
        panic!(
            "{src:?} must pass the checks:\n{}",
            error.render(src, "test.poo")
        );
    }
}

fn error_with(src: &str, grants: &Grants) -> Diagnostic {
    match checked_with(src, grants) {
        Ok(()) => panic!("{src:?} must fail the checks"),
        Err(error) => error,
    }
}

fn is_name_char(ch: char) -> bool {
    ch.is_ascii_alphanumeric() || ch == '_'
}

/// The spans where `at` occurs in `src` as a whole token: a match that
/// starts or ends with a name char must not touch another name char, so
/// `f` does not match inside `poof`.
fn occurrences(src: &str, at: &str) -> Vec<Span> {
    let starts_name = at.starts_with(is_name_char);
    let ends_name = at.ends_with(is_name_char);
    src.match_indices(at)
        .filter(|(start, _)| {
            let end = start + at.len();
            let before = src[..*start].chars().next_back();
            let after = src[end..].chars().next();
            !(starts_name && before.is_some_and(is_name_char))
                && !(ends_name && after.is_some_and(is_name_char))
        })
        .map(|(start, _)| {
            let start = u32::try_from(start).unwrap();
            Span::new(start, start + u32::try_from(at.len()).unwrap())
        })
        .collect()
}

/// The span of the `nth` (0-based) whole-token occurrence of `at` in `src`.
fn span_of(src: &str, at: &str, nth: usize) -> Span {
    occurrences(src, at)
        .get(nth)
        .copied()
        .unwrap_or_else(|| panic!("{at:?} does not occur {} times in {src:?}", nth + 1))
}

/// Asserts that `src` fails with `code` at the `nth` occurrence of `at`.
fn fails_nth(src: &str, code: Code, at: &str, nth: usize) -> Diagnostic {
    fails_nth_with(src, &Grants::none(), code, at, nth)
}

fn fails_nth_with(src: &str, grants: &Grants, code: Code, at: &str, nth: usize) -> Diagnostic {
    let error = error_with(src, grants);
    let rendered = error.render(src, "test.poo");
    assert_eq!(error.code, code, "wrong code for {src:?}:\n{rendered}");
    assert_eq!(
        error.span,
        Some(span_of(src, at, nth)),
        "wrong span for {src:?}:\n{rendered}"
    );
    error
}

/// Asserts that `src` fails with `code` at `at`, which must occur once.
fn fails(src: &str, code: Code, at: &str) -> Diagnostic {
    assert_eq!(
        occurrences(src, at).len(),
        1,
        "{at:?} is ambiguous in {src:?}; use fails_nth"
    );
    fails_nth(src, code, at, 0)
}

fn hint(error: &Diagnostic) -> &str {
    error.hint.as_deref().unwrap_or("")
}

// ---------------------------------------------------------------------------
// Codes
// ---------------------------------------------------------------------------

#[test]
fn spec_check_codes_are_check_codes() {
    let check_codes = [
        (codes::UNDECLARED_NAME, "E0301"),
        (codes::REDECLARED_NAME, "E0302"),
        (codes::ASSIGN_TO_IMMUTABLE, "E0303"),
        (codes::MUTATE_IMMUTABLE, "E0304"),
        (codes::FUNCTION_CHANGES_TOP_LEVEL, "E0305"),
        (codes::TYPE_NAME_AS_NAME, "E0306"),
        (codes::UNKNOWN_MODULE_ITEM, "E0307"),
        (codes::WRONG_ARITY, "E0308"),
        (codes::NON_STR_MAP_KEY, "E0309"),
    ];
    for (code, text) in check_codes {
        assert_eq!(code.as_str(), text);
        assert_eq!(code.kind(), Kind::Check);
    }
    assert_eq!(codes::UNGRANTED_TOOL.as_str(), "E0601");
    assert_eq!(codes::UNGRANTED_TOOL.kind(), Kind::Capability);
}

#[test]
fn spec_check_accepts_a_script_that_uses_every_construct() {
    ok(r#"
use std::math::{sqrt, PI};
use std::json;

poof area(r: float) -> float {
    return PI * r * r;
}

poof describe(mut items: vec[int], label: str) -> map[str, any] {
    items.push(1);
    return {label: label, count: items.len(), root: sqrt(2.0)};
}

poo mut totals: map[str, vec[int]] = {};
poo limit: int? = null;
for n in (0..10).step(2) {
    if n % 4 == 0 {
        continue;
    } else if n > 7 {
        break;
    }
    poo key = n.to_str();
    totals[key] = [n, n * 2];
    totals[key][0] += 1;
}
while false {
    {
        poo inner = limit ?? 3;
        println(inner);
    }
}
println(area(1.0), describe([1, 2], "x"), json::stringify(totals), std::json::parse("1"));
print(type_of(totals), std::math::E, -std::math::INT_MAX);
return totals;
"#);
}

// ---------------------------------------------------------------------------
// E0301: undeclared names
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_an_undeclared_name() {
    let error = fails("println(count);", codes::UNDECLARED_NAME, "count");
    assert_eq!(error.message, "`count` is not declared");
    assert_eq!(hint(&error), "declare it with `poo count = ...`");
}

#[test]
fn spec_check_undeclared_name_hint_names_a_near_miss() {
    let error = fails(
        "poo total = 1;\nprintln(totl);",
        codes::UNDECLARED_NAME,
        "totl",
    );
    assert_eq!(hint(&error), "did you mean `total`?");

    // Swapped letters count as one edit.
    let error = fails(
        "poo length = 1; println(lenght);",
        codes::UNDECLARED_NAME,
        "lenght",
    );
    assert_eq!(hint(&error), "did you mean `length`?");

    // Functions and prelude names are candidates too.
    let error = fails("printn(1);", codes::UNDECLARED_NAME, "printn");
    assert_eq!(hint(&error), "did you mean `print`?");
}

#[test]
fn spec_check_near_miss_ties_go_to_the_first_name_alphabetically() {
    let error = fails(
        "poo cat = 1; poo bat = 2; println(hat);",
        codes::UNDECLARED_NAME,
        "hat",
    );
    assert_eq!(hint(&error), "did you mean `bat`?");
}

#[test]
fn spec_check_near_miss_needs_more_letters_than_edits() {
    let error = fails("poo y = 1; println(x);", codes::UNDECLARED_NAME, "x");
    assert_eq!(hint(&error), "declare it with `poo x = ...`");

    let error = fails(
        "poo total = 1; println(count);",
        codes::UNDECLARED_NAME,
        "count",
    );
    assert_eq!(hint(&error), "declare it with `poo count = ...`");
}

#[test]
fn spec_check_undeclared_std_item_hint_names_its_module() {
    let error = fails("println(sqrt(2.0));", codes::UNDECLARED_NAME, "sqrt");
    assert_eq!(
        hint(&error),
        "`sqrt` is in `std::math`: add `use std::math::sqrt;` or write `std::math::sqrt`"
    );

    let error = fails("poo v = parse(\"1\");", codes::UNDECLARED_NAME, "parse");
    assert!(
        hint(&error).contains("`use std::json::parse;`"),
        "{error:?}"
    );
}

#[test]
fn spec_check_assigning_an_undeclared_std_name_gets_the_declare_hint() {
    let error = fails("max = 0;", codes::UNDECLARED_NAME, "max");
    assert_eq!(hint(&error), "declare it with `poo max = ...`");
    let error = fails("PI = 3.0;", codes::UNDECLARED_NAME, "PI");
    assert_eq!(hint(&error), "declare it with `poo PI = ...`");
}

#[test]
fn spec_check_undeclared_slips_get_specific_hints() {
    let cases = [
        (
            "println(range(3));",
            "range",
            "write `0..n` (or `(0..n).step(k)`)",
        ),
        (
            "poo r = range;",
            "range",
            "write `0..n` (or `(0..n).step(k)`)",
        ),
        (
            "poo x = 1; println(type_of(x) == str);",
            "str",
            "`str` names a type, not a value; compare type names as strings, such as \
             `type_of(x) == \"str\"`",
        ),
        (
            "poo m = map;",
            "map",
            "`map` names a type, not a value; compare type names as strings, such as \
             `type_of(x) == \"map\"`",
        ),
        (
            "println(str(5));",
            "str",
            "convert explicitly: `x.to_str()`",
        ),
        (
            "poo n = int(\"3\");",
            "int",
            "convert explicitly: `x.to_int()`",
        ),
        (
            "poo f = float(1);",
            "float",
            "convert explicitly: `x.to_float()`",
        ),
        ("int = 1;", "int", "`int` names a type; pick another name"),
        ("println(len([1]));", "len", "write `x.len()`"),
        (
            "poo y = std;",
            "std",
            "write a full path, such as `std::math::sqrt`",
        ),
        (
            "poo t = tools;",
            "tools",
            "write a full tool path, such as `tools::search`",
        ),
    ];
    for (src, at, expected) in cases {
        let error = fails(src, codes::UNDECLARED_NAME, at);
        assert_eq!(hint(&error), expected, "{src}");
    }
    // Once declared, these are ordinary names.
    ok("poo len = 1; poo std = 2; poo tools = 3; println(len, std, tools);");
}

#[test]
fn spec_check_near_miss_handles_long_names() {
    let error = fails(
        "poo configuration_value = 1;\nprintln(configuraton_valeu);",
        codes::UNDECLARED_NAME,
        "configuraton_valeu",
    );
    assert_eq!(hint(&error), "did you mean `configuration_value`?");

    // A name longer than 64 chars gets no suggestion.
    let long = "a".repeat(65);
    let src = format!("poo {long}b = 1;\nprintln({long});");
    let error = fails(&src, codes::UNDECLARED_NAME, &long);
    assert!(
        hint(&error).starts_with("declare it with `poo aaaa"),
        "{error:?}"
    );
}

#[test]
fn spec_check_reports_an_undeclared_callee() {
    fails("helper(1);", codes::UNDECLARED_NAME, "helper");
    fails("poo v = [1].map(double);", codes::UNDECLARED_NAME, "double");
}

#[test]
fn spec_check_reports_assignment_to_an_undeclared_name() {
    let error = fails("count = 1;", codes::UNDECLARED_NAME, "count");
    assert_eq!(error.message, "`count` is not declared");
    assert_eq!(hint(&error), "declare it with `poo count = ...`");

    let error = fails(
        "poo mut count = 0;\ncuont += 1;",
        codes::UNDECLARED_NAME,
        "cuont",
    );
    assert_eq!(
        hint(&error),
        "did you mean `count`? If not, declare it with `poo cuont = ...`"
    );

    fails("grid[0][1] = 2;", codes::UNDECLARED_NAME, "grid");
}

#[test]
fn spec_check_checks_every_part_of_an_assignment() {
    fails(
        "poo mut v = [0]; v[missing] = 1;",
        codes::UNDECLARED_NAME,
        "missing",
    );
    fails(
        "poo mut v = [0]; v[0] = missing;",
        codes::UNDECLARED_NAME,
        "missing",
    );
}

#[test]
fn spec_check_top_level_reads_need_an_earlier_declaration() {
    let src = "println(x);\npoo x = 1;";
    let error = fails_nth(src, codes::UNDECLARED_NAME, "x", 0);
    assert_eq!(error.message, "`x` is not declared yet");
    assert_eq!(
        hint(&error),
        "`x` is declared further down; move its declaration above this line"
    );

    // Also inside a block of top-level code.
    fails_nth(
        "if true { println(late); }\npoo late = 1;",
        codes::UNDECLARED_NAME,
        "late",
        0,
    );
    fails_nth(
        "late = 2; poo mut late = 1;",
        codes::UNDECLARED_NAME,
        "late",
        0,
    );
}

#[test]
fn spec_check_a_binding_is_not_in_scope_in_its_own_initializer() {
    let error = fails_nth("poo x = x + 1;", codes::UNDECLARED_NAME, "x", 1);
    assert_eq!(
        hint(&error),
        "a binding is not in scope in its own initializer; compute the value from other names"
    );

    let error = fails_nth("{ poo y = y; }", codes::UNDECLARED_NAME, "y", 1);
    assert_eq!(
        hint(&error),
        "a binding is not in scope in its own initializer; compute the value from other names"
    );

    // The initializer still sees an outer binding of the same name.
    ok("poo x = 1; { poo x = x + 1; println(x); }");
}

#[test]
fn spec_check_a_local_read_before_its_declaration_is_declared_later() {
    let src = "{\n    println(a);\n    poo a = 1;\n}";
    let error = fails_nth(src, codes::UNDECLARED_NAME, "a", 0);
    assert_eq!(error.message, "`a` is not declared yet");
    assert_eq!(
        hint(&error),
        "`a` is declared further down; move its declaration above this line"
    );

    // Inside a function too, where the hint is not about parameters.
    let error = fails_nth(
        "poof f() {\n    println(q);\n    poo q = 1;\n}",
        codes::UNDECLARED_NAME,
        "q",
        0,
    );
    assert_eq!(
        hint(&error),
        "`q` is declared further down; move its declaration above this line"
    );
    fails_nth(
        "poof f() -> int {\n    if true {\n        println(tmp);\n        poo tmp = 1;\n    }\n    return 0;\n}",
        codes::UNDECLARED_NAME,
        "tmp",
        0,
    );
    fails_nth("{ a = 1; poo mut a = 0; }", codes::UNDECLARED_NAME, "a", 0);
    // A declaration in a nested block that has closed does not count.
    let error = fails_nth(
        "{ { poo b = 1; } println(b); }",
        codes::UNDECLARED_NAME,
        "b",
        1,
    );
    assert_eq!(error.message, "`b` is not declared");
    // The nearest binding declared before the read is an outer one.
    ok("poo a = 1; { println(a); poo a = 2; println(a); }");
}

#[test]
fn spec_check_block_scopes_end_at_their_closing_brace() {
    fails_nth(
        "{ poo inner = 1; }\nprintln(inner);",
        codes::UNDECLARED_NAME,
        "inner",
        1,
    );
    fails_nth(
        "if true { poo a = 1; } else { println(a); }",
        codes::UNDECLARED_NAME,
        "a",
        1,
    );
    fails_nth(
        "while false { poo w = 1; } println(w);",
        codes::UNDECLARED_NAME,
        "w",
        1,
    );
    fails_nth(
        "if true { } else if false { poo b = 1; } println(b);",
        codes::UNDECLARED_NAME,
        "b",
        1,
    );
}

#[test]
fn spec_check_for_variable_is_scoped_to_the_loop_body() {
    ok("for i in 0..3 { println(i); for j in [i] { println(i, j); } }");
    fails_nth(
        "for i in 0..3 { }\nprintln(i);",
        codes::UNDECLARED_NAME,
        "i",
        1,
    );
    // The iterable is checked outside the loop's scope.
    fails_nth("for i in i { }", codes::UNDECLARED_NAME, "i", 1);
}

#[test]
fn spec_check_functions_are_hoisted() {
    ok(r#"
println(double(2));
poof double(x: int) -> int {
    return x * 2;
}
"#);
}

#[test]
fn spec_check_allows_recursion_and_mutual_recursion() {
    ok(r#"
poof fact(n: int) -> int {
    if n <= 1 { return 1; }
    return n * fact(n - 1);
}
poof is_even(n: int) -> bool {
    if n == 0 { return true; }
    return is_odd(n - 1);
}
poof is_odd(n: int) -> bool {
    if n == 0 { return false; }
    return is_even(n - 1);
}
println(fact(5), is_even(4));
"#);
}

#[test]
fn spec_check_functions_read_top_level_bindings_wherever_declared() {
    ok(r#"
poof show() {
    println(limit, later);
}
poo limit = 3;
show();
poo later = 4;
"#);
}

#[test]
fn spec_check_functions_do_not_see_the_callers_locals() {
    let src = "poof show() {\n    println(local);\n}\n{\n    poo local = 1;\n    show();\n}";
    let error = fails_nth(src, codes::UNDECLARED_NAME, "local", 0);
    assert!(hint(&error).contains("parameter"), "{error:?}");

    fails_nth(
        "for item in [1] { show(); }\npoof show() { println(item); }",
        codes::UNDECLARED_NAME,
        "item",
        1,
    );
}

#[test]
fn spec_check_functions_and_prelude_functions_are_values() {
    ok(r#"
poof add(a: int, b: int) -> int { return a + b; }
poo f = add;
poo p = print;
poo fns = [add, println, type_of, fail];
println(f(1, 2), type_of(p), fns.len());
"#);
}

// ---------------------------------------------------------------------------
// E0302: redeclaration
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_a_redeclared_binding() {
    let error = fails_nth("poo x = 1;\npoo x = 2;", codes::REDECLARED_NAME, "x", 1);
    assert_eq!(error.message, "`x` is already declared at the top level");
    assert_eq!(
        hint(&error),
        "pick another name, or declare the first one as `poo mut x` and assign to it"
    );

    let error = fails_nth("poo mut x = 1; poo x = 2;", codes::REDECLARED_NAME, "x", 1);
    assert_eq!(
        hint(&error),
        "assign to the existing binding with `x = ...`, or pick another name"
    );

    let error = fails_nth("{ poo a = 1; poo a = 2; }", codes::REDECLARED_NAME, "a", 1);
    assert_eq!(error.message, "`a` is already declared in this scope");
}

#[test]
fn spec_check_allows_shadowing_in_nested_scopes() {
    ok(r#"
poo x = 1;
{
    poo x = "inner";
    println(x);
    {
        poo x = 2.0;
        println(x);
    }
}
if true { poo x = [x]; } else { poo x = null; }
for x in [x] { println(x); }
poof f(x: int) -> int {
    poo y = x;
    { poo x = y + 1; return x; }
}
"#);
}

#[test]
fn spec_check_reports_a_redeclared_function() {
    let error = fails_nth("poof f() { }\npoof f() { }", codes::REDECLARED_NAME, "f", 1);
    assert_eq!(error.message, "`f` is already declared as a function");

    // A function and a top-level binding share one scope, in either order.
    fails_nth("poo f = 1;\npoof f() { }", codes::REDECLARED_NAME, "f", 1);
    fails_nth("poof f() { }\npoo f = 1;", codes::REDECLARED_NAME, "f", 1);
}

#[test]
fn spec_check_parameters_share_the_function_body_scope() {
    let error = fails_nth("poof f(a: int, a: int) { }", codes::REDECLARED_NAME, "a", 1);
    assert_eq!(error.message, "`a` is already a parameter of this function");

    let error = fails_nth(
        "poof f(a: int) {\n    poo a = 2;\n}",
        codes::REDECLARED_NAME,
        "a",
        1,
    );
    assert_eq!(
        hint(&error),
        "pick another name, or declare the parameter as `mut a: int` and assign to it"
    );

    // A nested block inside the body may shadow a parameter.
    ok("poof f(a: int) { if true { poo a = 2; println(a); } }");
    // A parameter may shadow a top-level name, including the function's own.
    ok("poo a = 1; poof f(a: int, f: str) { println(a, f); }");
}

#[test]
fn spec_check_loop_body_may_shadow_the_for_variable() {
    ok("for i in 0..3 { poo i = i * 2; println(i); }");
    ok("for line in \"a\\nb\".lines() { poo line = line.trim(); println(line); }");
    ok("for i in 0..3 { { poo i = 1; println(i); } }");
    // The body is still one scope of its own.
    fails_nth(
        "for i in 0..3 { poo j = i; poo j = 2; }",
        codes::REDECLARED_NAME,
        "j",
        1,
    );
}

#[test]
fn spec_check_prelude_names_cannot_be_redeclared_at_the_top_level() {
    let error = fails("poo print = 1;", codes::REDECLARED_NAME, "print");
    assert_eq!(
        error.message,
        "`print` is a prelude function, so it cannot be redeclared at the top level"
    );
    fails("poof println() { }", codes::REDECLARED_NAME, "println");
    fails("poo type_of = 1;", codes::REDECLARED_NAME, "type_of");
    fails("poof fail(m: str) { }", codes::REDECLARED_NAME, "fail");
}

#[test]
fn spec_check_prelude_names_may_be_shadowed_in_nested_scopes() {
    ok(r#"
{ poo print = 1; println(print); }
for fail in 0..2 { println(fail); }
poof f(type_of: int) -> int {
    poo println = type_of;
    return println;
}
"#);
}

#[test]
fn spec_check_imports_share_the_top_level_scope() {
    fails_nth(
        "use std::math::sqrt;\nuse std::math::{sqrt};",
        codes::REDECLARED_NAME,
        "sqrt",
        1,
    );
    fails_nth(
        "use std::math::{abs, abs};",
        codes::REDECLARED_NAME,
        "abs",
        1,
    );
    let error = fails_nth(
        "use std::math::sqrt;\npoo sqrt = 1;",
        codes::REDECLARED_NAME,
        "sqrt",
        1,
    );
    assert_eq!(
        error.message,
        "`sqrt` is already brought into scope by `use`"
    );
    fails_nth(
        "use std::math;\npoof math() { }",
        codes::REDECLARED_NAME,
        "math",
        1,
    );
    // Imports may be shadowed in nested scopes.
    ok("use std::math::PI; { poo PI = 3; println(PI); }");
}

// ---------------------------------------------------------------------------
// E0303, E0304 and E0305: mutability
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_assignment_to_an_immutable_binding() {
    let error = fails_nth("poo x = 1;\nx = 2;", codes::ASSIGN_TO_IMMUTABLE, "x", 1);
    assert_eq!(
        error.message,
        "cannot assign to `x`: it is not declared `mut`"
    );
    assert_eq!(hint(&error), "declare it as `poo mut x = ...`");

    for op in ["=", "+=", "-=", "*=", "/=", "%="] {
        let src = format!("poo n = 1;\nn {op} 2;");
        fails_nth(&src, codes::ASSIGN_TO_IMMUTABLE, "n", 1);
    }
    fails_nth("{ poo y = 1; y = 2; }", codes::ASSIGN_TO_IMMUTABLE, "y", 1);
    // The nearest binding decides, so an immutable shadow cannot be assigned.
    fails_nth(
        "poo mut x = 1; { poo x = 2; x = 3; }",
        codes::ASSIGN_TO_IMMUTABLE,
        "x",
        2,
    );
}

#[test]
fn spec_check_reports_element_assignment_to_an_immutable_binding() {
    let error = fails(
        "poo v = [1];\nv[0] = 2;",
        codes::ASSIGN_TO_IMMUTABLE,
        "v[0]",
    );
    assert_eq!(
        error.message,
        "cannot assign to an element of `v`: it is not declared `mut`"
    );
    assert_eq!(hint(&error), "declare it as `poo mut v = ...`");

    fails(
        "poo m = {a: {b: 1}};\nm[\"a\"][\"b\"] += 1;",
        codes::ASSIGN_TO_IMMUTABLE,
        "m[\"a\"][\"b\"]",
    );
    // The target is reported before the index expressions are checked.
    fails(
        "poo v = [1];\nv[missing] = 2;",
        codes::ASSIGN_TO_IMMUTABLE,
        "v[missing]",
    );
}

#[test]
fn spec_check_allows_changing_mut_bindings() {
    ok(r#"
poo mut x = 1;
x = 2;
x += 1;
poo mut grid = [[1, 2], [3, 4]];
grid[0][1] = 5;
grid[1][0] *= 2;
poo mut m = {};
m["k"] = {inner: [1]};
m["k"]["inner"][0] -= 1;
m["k"]["inner"].push(2);
m["k"].remove("inner");
poo mut v = [];
v.push(1);
v.insert(0, 2);
v.extend([3]);
poo first = v.remove(0);
poo last = v.pop();
v.clear();
poo y = 1;
{ poo mut y = 2; y = 3; }
if true { x -= 1; }
for i in 0..3 { v.push(i); }
"#);
}

#[test]
fn spec_check_reports_a_mutating_method_on_an_immutable_binding() {
    for method in [
        "push(1)",
        "pop()",
        "insert(0, 1)",
        "remove(0)",
        "extend([1])",
        "clear()",
    ] {
        let src = format!("poo v = [1];\nv.{method};");
        let name = method.split('(').next().unwrap();
        let error = fails(&src, codes::MUTATE_IMMUTABLE, &format!("v.{name}"));
        assert_eq!(
            error.message,
            format!("cannot call `{name}` on `v`: it is not declared `mut`")
        );
        assert_eq!(hint(&error), "declare it as `poo mut v = ...`");
    }

    let error = fails(
        "poo m = {a: [1]};\nm[\"a\"].clear();",
        codes::MUTATE_IMMUTABLE,
        "m[\"a\"].clear",
    );
    assert_eq!(
        error.message,
        "cannot call `clear` on an element of `m`: it is not declared `mut`"
    );

    // In any expression, not only as a statement.
    fails(
        "poo v = [1];\nprintln(v.pop());",
        codes::MUTATE_IMMUTABLE,
        "v.pop",
    );
    fails(
        "poo m = {k: 1};\npoo old = m.remove(\"k\") ?? 0;",
        codes::MUTATE_IMMUTABLE,
        "m.remove",
    );
}

#[test]
fn spec_check_allows_other_methods_and_mutating_methods_on_temporaries() {
    ok(r#"
poo v = [3, 1, 2];
println(v.sorted(), v.len(), v.get(0), v.slice(0, 1), v.contains(1));
poo m = {a: 1};
println(m.keys(), m.get("a"), m.has("a"));
println([1, 2].pop(), "a,b".split(",").pop(), v.sorted().clear());
"#);
}

#[test]
fn spec_check_parameters_change_only_when_declared_mut() {
    let error = fails_nth(
        "poof f(a: int) {\n    a = 2;\n}",
        codes::ASSIGN_TO_IMMUTABLE,
        "a",
        1,
    );
    assert_eq!(hint(&error), "declare the parameter as `mut a: int`");

    let error = fails(
        "poof f(items: vec[int]) {\n    items.push(1);\n}",
        codes::MUTATE_IMMUTABLE,
        "items.push",
    );
    assert_eq!(
        hint(&error),
        "declare the parameter as `mut items: vec[int]`"
    );

    // A `mut` parameter is a local copy that may change.
    ok(r#"
poof bump(mut n: int, mut items: vec[int], mut m: map[str, int]) -> vec[int] {
    n += 1;
    items.push(n);
    items[0] = n;
    m["k"] = n;
    m.clear();
    return items;
}
"#);
}

#[test]
fn spec_check_loop_variables_cannot_change() {
    let error = fails_nth(
        "for i in 0..3 {\n    i += 1;\n}",
        codes::ASSIGN_TO_IMMUTABLE,
        "i",
        1,
    );
    assert_eq!(
        error.message,
        "cannot assign to `i`: a loop variable cannot be changed"
    );
    assert_eq!(
        hint(&error),
        "copy it into a mutable binding first, such as `poo mut value = i`"
    );

    fails(
        "for row in [[1]] {\n    row.push(2);\n}",
        codes::MUTATE_IMMUTABLE,
        "row.push",
    );
    fails(
        "for row in [[1]] {\n    row[0] = 2;\n}",
        codes::ASSIGN_TO_IMMUTABLE,
        "row[0]",
    );
    // The loop variable's scope surrounds the body's, and stays immutable.
    fails_nth(
        "for i in [1] { i = 2; }",
        codes::ASSIGN_TO_IMMUTABLE,
        "i",
        1,
    );
    fails_nth(
        "for i in [1] { { i = 2; } }",
        codes::ASSIGN_TO_IMMUTABLE,
        "i",
        1,
    );
    ok("for i in [1] { poo mut i = i; i += 1; println(i); }");
}

#[test]
fn spec_check_reports_assignment_to_a_function_module_or_constant() {
    let error = fails("print = 1;", codes::ASSIGN_TO_IMMUTABLE, "print");
    assert_eq!(error.message, "cannot assign to `print`: it is a function");
    assert_eq!(
        hint(&error),
        "declare a new binding with another name, such as `poo value = ...`"
    );

    fails_nth("poof f() { }\nf = 1;", codes::ASSIGN_TO_IMMUTABLE, "f", 1);
    let error = fails_nth(
        "use std::math::PI;\nPI = 3.0;",
        codes::ASSIGN_TO_IMMUTABLE,
        "PI",
        1,
    );
    assert_eq!(error.message, "cannot assign to `PI`: it is a constant");
    let error = fails_nth(
        "use std::math;\nmath[\"PI\"] = 3.0;",
        codes::ASSIGN_TO_IMMUTABLE,
        "math[\"PI\"]",
        0,
    );
    assert_eq!(
        error.message,
        "cannot assign to an element of `math`: it is a module"
    );
    // Also inside a function: these are not top-level bindings.
    fails_nth(
        "poof f() {\n    f = 1;\n}",
        codes::ASSIGN_TO_IMMUTABLE,
        "f",
        1,
    );
}

#[test]
fn spec_check_reports_a_function_that_changes_a_top_level_binding() {
    let src = "poo mut total = 0;\npoof add(n: int) {\n    total += n;\n}";
    let error = fails_nth(src, codes::FUNCTION_CHANGES_TOP_LEVEL, "total", 1);
    assert_eq!(
        error.message,
        "function `add` cannot change the top-level binding `total`"
    );
    assert_eq!(
        hint(&error),
        "return the new value and assign it at the top level, such as `total = add(...)`"
    );

    // Whether or not the binding is `mut`, and wherever it is declared. The
    // fix for a binding that is not `mut` needs it to be.
    let error = fails_nth(
        "poof f() { limit = 2; }\npoo limit = 1;",
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        "limit",
        0,
    );
    assert_eq!(
        hint(&error),
        "declare it as `poo mut limit = ...`, then return the new value and assign it at \
         the top level, such as `limit = f(...)`"
    );
    fails(
        "poo mut seen = {};\npoof mark(k: str) { seen[k] = true; }",
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        "seen[k]",
    );
    let error = fails(
        "poo mut log = [];\npoof note(s: str) {\n    if true { log.push(s); }\n}",
        codes::FUNCTION_CHANGES_TOP_LEVEL,
        "log.push",
    );
    assert_eq!(
        error.message,
        "function `note` cannot change the top-level binding `log`"
    );
}

#[test]
fn spec_check_functions_change_their_own_locals() {
    ok(r#"
poo mut total = 0;
poo mut log = [];
poof get() -> int { return total + log.len(); }
poof local() -> int {
    poo mut total = 1;
    total += 1;
    poo mut log = [total];
    log.push(2);
    return total;
}
poof param(mut total: int, mut log: vec[int]) -> int {
    total += 1;
    log.clear();
    return total;
}
total = get() + local() + param(1, [2]);
log.push(total);
"#);
}

// ---------------------------------------------------------------------------
// E0306: type names as names
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_a_type_name_declared_as_a_name() {
    let error = fails("poo map = {};", codes::TYPE_NAME_AS_NAME, "map");
    assert_eq!(
        error.message,
        "`map` names a type, so it cannot be a binding name"
    );
    assert_eq!(hint(&error), "`map` names a type; pick another name");

    for name in ["int", "float", "bool", "str", "any", "range", "vec", "map"] {
        let cases = [
            (format!("poo {name} = 1;"), "binding", 0),
            (format!("{{ poo mut {name} = 1; }}"), "binding", 0),
            (format!("poof {name}() {{ }}"), "function", 0),
            (format!("poof f({name}: int) {{ }}"), "parameter", 0),
            (format!("poof f(mut {name}: any) {{ }}"), "parameter", 0),
            (format!("for {name} in [] {{ }}"), "loop variable", 0),
        ];
        for (src, what, nth) in cases {
            let error = fails_nth(&src, codes::TYPE_NAME_AS_NAME, name, nth);
            assert_eq!(
                error.message,
                format!("`{name}` names a type, so it cannot be a {what} name")
            );
        }
    }
}

#[test]
fn spec_check_type_names_may_be_map_keys_and_method_names() {
    ok(r#"
poof inc(x: int) -> int { return x + 1; }
poo m = {map: 1, str: 2, "vec": 3};
println(m["map"], [1].map(inc));
"#);
}

// ---------------------------------------------------------------------------
// E0307: std modules and items
// ---------------------------------------------------------------------------

#[test]
fn spec_check_accepts_std_imports_and_paths() {
    ok(r#"
use std::math;
use std::json::{parse, stringify};
use std::math::{abs, min, max, pow, sqrt, floor, ceil, round, PI, E, INT_MAX, INT_MIN};
println(math::sqrt(2.0), math::PI, parse("[1]"), stringify([1]));
println(abs(-1), min(1, 2), max(1, 2), pow(2, 3), floor(1.5), ceil(1.5), round(1.5));
println(E, INT_MAX, INT_MIN, sqrt(4.0), PI);
"#);
    ok("use std::{math, json}; println(math::abs(-1), json::parse(\"1\"));");
    ok("println(std::math::sqrt(2.0), std::json::parse(\"{}\"), std::math::PI);");
    ok("poof f() -> float { return std::math::floor(std::math::E); }");
}

#[test]
fn spec_check_reports_std_time_and_rand_as_host_tools() {
    let error = fails("use std::time;", codes::UNKNOWN_MODULE_ITEM, "time");
    assert_eq!(
        error.message,
        "there is no module `std::time`: v0.2 has no clock"
    );
    assert!(hint(&error).contains("tools"), "{error:?}");

    let error = fails_nth(
        "use std::rand::{random};",
        codes::UNKNOWN_MODULE_ITEM,
        "rand",
        0,
    );
    assert!(hint(&error).contains("tools"), "{error:?}");

    fails(
        "poo now = std::time::now();",
        codes::UNKNOWN_MODULE_ITEM,
        "time",
    );
}

#[test]
fn spec_check_reports_an_unknown_std_module() {
    let error = fails("use std::maths;", codes::UNKNOWN_MODULE_ITEM, "maths");
    assert_eq!(error.message, "there is no module `std::maths`");
    assert_eq!(hint(&error), "did you mean `std::math`?");

    let error = fails(
        "use std::{math, strings};",
        codes::UNKNOWN_MODULE_ITEM,
        "strings",
    );
    assert_eq!(
        hint(&error),
        "the `std` modules are `std::math` and `std::json`"
    );

    let error = fails("use std::println;", codes::UNKNOWN_MODULE_ITEM, "println");
    assert_eq!(
        error.message,
        "there is no `std::println`: `println` is in the prelude"
    );
    assert_eq!(
        hint(&error),
        "call `println(...)` directly; prelude functions need no `use`"
    );

    let error = fails("use std::sqrt;", codes::UNKNOWN_MODULE_ITEM, "sqrt");
    assert_eq!(hint(&error), "`sqrt` is in `std::math::sqrt`");
}

#[test]
fn spec_check_reports_an_unknown_std_item() {
    let error = fails("use std::math::sqr;", codes::UNKNOWN_MODULE_ITEM, "sqr");
    assert_eq!(error.message, "`std::math` has no item `sqr`");
    assert_eq!(hint(&error), "did you mean `std::math::sqrt`?");

    fails(
        "println(std::math::sqr(2.0));",
        codes::UNKNOWN_MODULE_ITEM,
        "sqr",
    );
    fails(
        "use std::math; println(math::tau);",
        codes::UNKNOWN_MODULE_ITEM,
        "tau",
    );

    let error = fails(
        "use std::math::{sqrt, hypot};",
        codes::UNKNOWN_MODULE_ITEM,
        "hypot",
    );
    assert_eq!(
        hint(&error),
        "`std::math` has `abs`, `min`, `max`, `pow`, `sqrt`, `floor`, `ceil`, `round`, `PI`, \
         `E`, `INT_MAX` and `INT_MIN`"
    );

    let error = fails("use std::math::parse;", codes::UNKNOWN_MODULE_ITEM, "parse");
    assert_eq!(hint(&error), "`parse` is in `std::json::parse`");
}

#[test]
fn spec_check_reports_a_path_that_does_not_start_at_a_module() {
    // The v0.1 form.
    let error = fails("use math::PI;", codes::UNKNOWN_MODULE_ITEM, "math");
    assert_eq!(error.message, "there is no module `math`");
    assert_eq!(
        hint(&error),
        "start the path at `std`: write `use std::math::PI;`"
    );

    let error = fails(
        "println(math::sqrt(2.0));",
        codes::UNKNOWN_MODULE_ITEM,
        "math",
    );
    assert_eq!(
        hint(&error),
        "write `std::math::sqrt` or add `use std::math;`"
    );

    let error = fails("foo::bar(1);", codes::UNKNOWN_MODULE_ITEM, "foo");
    assert_eq!(
        hint(&error),
        "module paths start at `std` or `tools`, such as `std::math::sqrt` or `tools::search`"
    );

    let error = fails("println(sdt::math::PI);", codes::UNKNOWN_MODULE_ITEM, "sdt");
    assert_eq!(hint(&error), "did you mean `std`?");

    let error = fails_nth(
        "use std::math::sqrt; println(sqrt::x);",
        codes::UNKNOWN_MODULE_ITEM,
        "sqrt",
        1,
    );
    assert_eq!(error.message, "`sqrt` is not a module");

    // `use` paths start at `std`, even for an imported module.
    fails_nth(
        "use std::math; use math::PI;",
        codes::UNKNOWN_MODULE_ITEM,
        "math",
        1,
    );
}

#[test]
fn spec_check_reports_a_path_that_goes_on_after_an_item() {
    let error = fails(
        "println(std::math::sqrt::x);",
        codes::UNKNOWN_MODULE_ITEM,
        "x",
    );
    assert_eq!(
        error.message,
        "`std::math::sqrt` is a function, not a module"
    );
    let error = fails("use std::math::PI::{x};", codes::UNKNOWN_MODULE_ITEM, "x");
    assert_eq!(error.message, "`std::math::PI` is a constant, not a module");
}

#[test]
fn spec_check_reports_a_module_used_as_a_value() {
    let error = fails_nth(
        "use std::math;\npoo m = math;",
        codes::UNKNOWN_MODULE_ITEM,
        "math",
        1,
    );
    assert_eq!(error.message, "`math` is a module, not a value");
    assert_eq!(
        hint(&error),
        "use one of its items, such as `math::sqrt(x)`"
    );

    let error = fails(
        "poo j = std::json;",
        codes::UNKNOWN_MODULE_ITEM,
        "std::json",
    );
    assert_eq!(
        hint(&error),
        "use one of its items, such as `std::json::parse(text)`"
    );

    fails_nth(
        "use std::math; math(1);",
        codes::UNKNOWN_MODULE_ITEM,
        "math",
        1,
    );

    // A local binding may shadow an imported module.
    ok("use std::math; { poo math = 1; println(math, math::PI); }");
}

// ---------------------------------------------------------------------------
// E0308: argument counts
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_a_named_function_called_with_the_wrong_arity() {
    let src = "poof add(a: int, b: int) -> int { return a + b; }\nprintln(add(1, 2, 3));";
    let error = fails(src, codes::WRONG_ARITY, "add(1, 2, 3)");
    assert_eq!(
        error.message,
        "`add` takes 2 arguments, but this call passes 3"
    );
    assert_eq!(hint(&error), "call it as `add(a, b)`");

    let src = "poof add(a: int, b: int) -> int { return a + b; }\nadd();";
    let error = fails(src, codes::WRONG_ARITY, "add()");
    assert_eq!(
        error.message,
        "`add` takes 2 arguments, but this call passes none"
    );

    let error = fails(
        "poof hello() { }\nhello(1);",
        codes::WRONG_ARITY,
        "hello(1)",
    );
    assert_eq!(
        error.message,
        "`hello` takes no arguments, but this call passes 1"
    );
    assert_eq!(hint(&error), "call it as `hello()`");
}

#[test]
fn spec_check_counts_arguments_of_hoisted_and_recursive_calls() {
    fails(
        "twice(1, 2);\npoof twice(x: int) -> int { return x * 2; }",
        codes::WRONG_ARITY,
        "twice(1, 2)",
    );
    fails(
        "poof f(n: int) -> int { return f(n, 1); }",
        codes::WRONG_ARITY,
        "f(n, 1)",
    );
}

#[test]
fn spec_check_reports_prelude_calls_with_the_wrong_arity() {
    let error = fails("type_of();", codes::WRONG_ARITY, "type_of()");
    assert_eq!(
        error.message,
        "`type_of` takes 1 argument, but this call passes none"
    );
    assert_eq!(hint(&error), "call it as `type_of(value)`");

    let error = fails("fail(\"bad\", 2);", codes::WRONG_ARITY, "fail(\"bad\", 2)");
    assert_eq!(hint(&error), "call it as `fail(message)`");

    ok("print(); println(); print(1, 2, 3); println(1, \"a\", [2], {b: 3});");
}

#[test]
fn spec_check_reports_std_calls_with_the_wrong_arity() {
    let error = fails(
        "println(std::math::pow(2));",
        codes::WRONG_ARITY,
        "std::math::pow(2)",
    );
    assert_eq!(
        error.message,
        "`std::math::pow` takes 2 arguments, but this call passes 1"
    );
    assert_eq!(hint(&error), "call it as `std::math::pow(base, exponent)`");

    let error = fails(
        "use std::math::{sqrt};\nsqrt(1.0, 2.0);",
        codes::WRONG_ARITY,
        "sqrt(1.0, 2.0)",
    );
    assert_eq!(
        error.message,
        "`sqrt` takes 1 argument, but this call passes 2"
    );

    fails(
        "use std::json;\njson::stringify();",
        codes::WRONG_ARITY,
        "json::stringify()",
    );
    fails(
        "poo m = std::math::min(1, 2, 3);",
        codes::WRONG_ARITY,
        "std::math::min(1, 2, 3)",
    );
}

#[test]
fn spec_check_does_not_count_arguments_of_calls_through_values() {
    ok(r#"
poof add(a: int, b: int) -> int { return a + b; }
poo g = add;
g(1);
poof apply(f: any, type_of: any) {
    f(1, 2, 3);
    type_of(1, 2);
}
poof shadow(add: any) { add(1); }
{ poo print = add; print(1, 2); }
std::math::PI();
"#);
}

#[test]
fn spec_check_checks_arguments_after_their_count() {
    fails(
        "poof add(a: int, b: int) -> int { return a + b; }\nadd(1, missing);",
        codes::UNDECLARED_NAME,
        "missing",
    );
    fails(
        "poof one(a: int) -> int { return a; }\none(one(1, 2));",
        codes::WRONG_ARITY,
        "one(1, 2)",
    );
}

// ---------------------------------------------------------------------------
// E0309: map key types
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_a_map_type_with_a_non_str_key() {
    let error = fails("poo m: map[int, str] = {};", codes::NON_STR_MAP_KEY, "int");
    assert_eq!(
        error.message,
        "map keys must be `str`, but this map type has `int` keys"
    );
    assert_eq!(
        hint(&error),
        "write `map[str, str]` and convert each key with `.to_str()`"
    );

    fails(
        "poo v: vec[map[str, map[float, int]]]? = null;",
        codes::NON_STR_MAP_KEY,
        "float",
    );
    fails(
        "poof f(m: map[bool, int]) { }",
        codes::NON_STR_MAP_KEY,
        "bool",
    );
    fails(
        "poof g() -> map[any, int] { return {}; }",
        codes::NON_STR_MAP_KEY,
        "any",
    );
    fails(
        "{ poo m: map[str?, int] = {}; }",
        codes::NON_STR_MAP_KEY,
        "str?",
    );
    fails(
        "poo m: map[map[str, int], int] = {};",
        codes::NON_STR_MAP_KEY,
        "map[str, int]",
    );
}

#[test]
fn spec_check_accepts_str_keyed_map_types() {
    ok(
        "poo m: map[str, map[str, vec[int?]]]? = null; poof f(x: map[str, any]) -> map[str, int] { return {}; }",
    );
}

// ---------------------------------------------------------------------------
// E0601: tool grants
// ---------------------------------------------------------------------------

#[test]
fn spec_check_grants_name_tool_paths() {
    let none = Grants::none();
    assert!(!none.is_granted("tools::search"));
    assert_eq!(Grants::default(), none);

    let mut grants = Grants::new(["tools::search", "tools::web::fetch"]);
    assert!(grants.is_granted("tools::search"));
    assert!(grants.is_granted("tools::web::fetch"));
    assert!(!grants.is_granted("tools::web"));
    assert!(!grants.is_granted("tools::Search"));
    assert!(!grants.is_granted("tools::delete"));

    grants.grant("tools::delete");
    assert!(grants.is_granted("tools::delete"));
    let owned = Grants::new(vec![String::from("tools::delete")]);
    assert!(owned.is_granted("tools::delete"));
}

#[test]
fn spec_check_reports_an_ungranted_tool_import() {
    let error = fails(
        "use tools::search;\npoo hits = search(\"rust\");",
        codes::UNGRANTED_TOOL,
        "tools::search",
    );
    assert_eq!(error.kind(), Kind::Capability);
    assert_eq!(error.message, "the host has not granted `tools::search`");
    assert_eq!(
        hint(&error),
        "grant `tools::search` to the engine (CLI: `--allow tools::search`)"
    );

    let grants = Grants::new(["tools::search"]);
    let error = fails_nth_with(
        "use tools::{search, fetch};",
        &grants,
        codes::UNGRANTED_TOOL,
        "fetch",
        0,
    );
    assert_eq!(error.message, "the host has not granted `tools::fetch`");
}

#[test]
fn spec_check_accepts_granted_tools() {
    let grants = Grants::new(["tools::search", "tools::fetch_orders", "tools::web::get"]);
    ok_with(
        r#"
use tools::search;
use tools::{fetch_orders};
use tools::web::{get};
poof first(q: str) -> any {
    return search(q, 10)[0];
}
poo orders = fetch_orders({region: "eu"});
println(first("rust"), get(), tools::search(), tools::web::get(1, 2, 3));
poo f = tools::search;
"#,
        &grants,
    );
}

#[test]
fn spec_check_reports_an_ungranted_tool_path() {
    let error = fails(
        "poo hits = tools::search(\"rust\");",
        codes::UNGRANTED_TOOL,
        "tools::search",
    );
    assert_eq!(
        hint(&error),
        "grant `tools::search` to the engine (CLI: `--allow tools::search`)"
    );

    // Before anything runs: in a function that is never called, in code
    // that never runs, and without a call.
    fails(
        "poof never() { tools::delete_all(); }",
        codes::UNGRANTED_TOOL,
        "tools::delete_all",
    );
    fails(
        "if false { tools::delete_all(); }",
        codes::UNGRANTED_TOOL,
        "tools::delete_all",
    );
    fails(
        "poo f = tools::delete_all;",
        codes::UNGRANTED_TOOL,
        "tools::delete_all",
    );

    // A grant names one exact path.
    let grants = Grants::new(["tools::web"]);
    fails_nth_with(
        "tools::web::get();",
        &grants,
        codes::UNGRANTED_TOOL,
        "tools::web::get",
        0,
    );
}

#[test]
fn spec_check_reports_a_long_tool_name_in_full() {
    let name = format!("tools::{}", "fetch_".repeat(12));
    let error = fails(&format!("{name}();"), codes::UNGRANTED_TOOL, &name);
    assert_eq!(
        hint(&error),
        format!("grant `{name}` to the engine (CLI: `--allow {name}`)")
    );
}

#[test]
fn spec_check_imported_tools_are_top_level_names() {
    let grants = Grants::new(["tools::search"]);
    fails_nth_with(
        "use tools::search;\npoo search = 1;",
        &grants,
        codes::REDECLARED_NAME,
        "search",
        1,
    );
    let error = fails_nth_with(
        "use tools::search;\nsearch = 1;",
        &grants,
        codes::ASSIGN_TO_IMMUTABLE,
        "search",
        1,
    );
    assert_eq!(error.message, "cannot assign to `search`: it is a function");
    fails_nth_with(
        "use tools::search;\nsearch::x();",
        &grants,
        codes::UNKNOWN_MODULE_ITEM,
        "search",
        1,
    );
    // Without the import, the tool's bare name is not declared.
    fails_nth_with("search(1);", &grants, codes::UNDECLARED_NAME, "search", 0);
    let error = fails("tool::search(1);", codes::UNKNOWN_MODULE_ITEM, "tool");
    assert_eq!(hint(&error), "did you mean `tools`?");
}

#[test]
fn spec_check_reports_tools_in_source_order() {
    fails(
        "println(missing);\ntools::search();",
        codes::UNDECLARED_NAME,
        "missing",
    );
    fails(
        "tools::search();\nprintln(missing);",
        codes::UNGRANTED_TOOL,
        "tools::search",
    );
    fails(
        "use std::math::{sqrt, nope};\nuse tools::search;",
        codes::UNKNOWN_MODULE_ITEM,
        "nope",
    );
}

// ---------------------------------------------------------------------------
// Order and robustness
// ---------------------------------------------------------------------------

#[test]
fn spec_check_reports_the_first_problem_in_source_order() {
    fails("poo a = b;\npoo map = 1;", codes::UNDECLARED_NAME, "b");
    // The name of a binding comes before its initializer.
    fails_nth(
        "poo x = 1;\npoo x = missing;",
        codes::REDECLARED_NAME,
        "x",
        1,
    );
    // A function body is checked where it is declared.
    fails(
        "poof early() { missing(); }\nprintln(nope);",
        codes::UNDECLARED_NAME,
        "missing",
    );
    // A hoisted duplicate is reported at the later declaration.
    fails_nth(
        "use std::math::sqrt;\npoo y = sqrt(1.0);\npoof sqrt() { }",
        codes::REDECLARED_NAME,
        "sqrt",
        2,
    );
}

#[test]
fn spec_check_gives_the_same_answer_every_time() {
    let src = "poo alpha = 1; poo alpah = 2; poo lapha = 3; println(alph);";
    let program = parse(src).unwrap();
    let first = check(&program, &Grants::none()).unwrap_err();
    for _ in 0..20 {
        assert_eq!(check(&program, &Grants::none()).unwrap_err(), first);
    }
    assert_eq!(hint(&first), "did you mean `alpah`?");
}

/// The deepest nesting of `open` and `close` around `inner` that the parser
/// accepts. `prefix` and `suffix` go around the whole nest.
fn deepest(prefix: &str, open: &str, inner: &str, close: &str, suffix: &str) -> String {
    (1..=MAX_NESTING as usize)
        .rev()
        .map(|depth| {
            format!(
                "{prefix}{}{inner}{}{suffix}",
                open.repeat(depth),
                close.repeat(depth)
            )
        })
        .find(|src| parse(src).is_ok())
        .unwrap_or_else(|| panic!("no nesting of {open:?} parses"))
}

#[test]
fn spec_check_handles_the_deepest_nesting_the_parser_accepts() {
    let sources = [
        deepest("poo x = 1; ", "{ ", "println(x);", " }", ""),
        deepest("poo x = 1; poo y = ", "[", "x", "]", ";"),
        deepest("poo x = 1; poo y = ", "-", "x", "", ";"),
        deepest("poo x = 1; poo y = ", "{a: ", "x", "}", ";"),
        deepest("poo x = 1; poo y = ", "type_of(", "x", ")", ";"),
        deepest("poo x = 1; poo y = ", "", "x", ".to_str()", ";"),
        deepest("poo x = 1; ", "if true { ", "println(x);", " }", ""),
        deepest(
            "poo x = 1; ",
            "if false { } else ",
            "{ println(x); }",
            "",
            "",
        ),
        deepest("poo x: ", "vec[", "map[str, int]", "]", " = [];"),
        deepest("poof f() { ", "while true { ", "println(f);", " }", " }"),
    ];
    // A host is likely to run a script on a spawned thread with the default
    // 2 MiB stack.
    let handle = thread::Builder::new()
        .stack_size(2 * 1024 * 1024)
        .spawn(move || {
            for src in &sources {
                let program = parse(src).unwrap();
                let result = check(&program, &Grants::none());
                assert!(
                    result.is_ok(),
                    "{src}: {:?}",
                    result.map_err(|error| error.render(src, "deep.poo"))
                );
            }
        })
        .unwrap();
    handle.join().unwrap();
}
