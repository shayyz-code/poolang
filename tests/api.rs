//! Specs for the embedding API (`spec_api_*`): [`poo::Engine`].
//!
//! The contract is `docs/src/reference/language.md`: the pipeline of §11
//! (lexer, parser, static checks, then the run), tool grants (§9), budgets
//! (§12) and output kept before an error (§10).

use poo::check::Grants;
use poo::diag::{Code, codes};
use poo::{Budget, Diagnostic, Engine, OutputSink, RunError, RunOutput, Value};

/// The diagnostic of a script that must fail to run, with the output it
/// printed first. `run` and `run_with_sink` must agree on both.
fn run_error(engine: &Engine, src: &str) -> (String, Diagnostic) {
    let mut output = String::new();
    let diagnostic = match engine.run_with_sink(src, &mut output) {
        Ok(value) => panic!("expected an error, got {value:?} after {output:?}"),
        Err(diagnostic) => diagnostic,
    };
    let error = engine.run(src).expect_err("run fails like run_with_sink");
    assert_eq!(error.output, output, "run keeps the same output");
    assert_eq!(
        error.diagnostic, diagnostic,
        "run reports the same diagnostic"
    );
    (output, diagnostic)
}

/// The result of a script that must run.
fn run_ok(engine: &Engine, src: &str) -> RunOutput {
    engine.run(src).unwrap_or_else(|error| {
        panic!(
            "unexpected error:\n{}",
            error.diagnostic.render(src, "spec.poo")
        )
    })
}

fn assert_code(error: &Diagnostic, code: Code) {
    assert_eq!(error.code, code, "wrong code: {error}");
}

// ---------------------------------------------------------------------------
// Running
// ---------------------------------------------------------------------------

#[test]
fn spec_api_run_returns_output_and_result() {
    let run = run_ok(
        &Engine::new(),
        "poof square(n: int) -> int { return n * n; }\n\
         println(\"squares:\", [square(2), square(3)]);\n\
         return {total: square(2) + square(3)};",
    );
    assert_eq!(run.output, "squares: [4, 9]\n");
    assert_eq!(run.result.to_string(), r#"{"total": 13}"#);
}

#[test]
fn spec_api_run_without_return_gives_null() {
    let run = run_ok(&Engine::new(), "print(\"a\"); print(\"b\");");
    assert_eq!(run.output, "ab");
    assert!(matches!(run.result, Value::Null));
}

#[test]
fn spec_api_run_with_sink_streams_output_in_order() {
    struct Chunks(Vec<String>);
    impl OutputSink for Chunks {
        fn write(&mut self, text: &str) {
            self.0.push(text.to_string());
        }
    }

    let mut chunks = Chunks(Vec::new());
    let result = Engine::new()
        .run_with_sink(
            "for i in 0..3 { print(i); } println(); return \"done\";",
            &mut chunks,
        )
        .unwrap_or_else(|error| panic!("unexpected error: {error}"));
    assert_eq!(chunks.0, ["0", "1", "2", "\n"]);
    assert_eq!(result.to_string(), "done");
}

#[test]
fn spec_api_run_keeps_output_before_a_runtime_error() {
    let (output, error) = run_error(
        &Engine::new(),
        "println(\"before\");\npoo v = [1, 2];\nprintln(v[5]);\nprintln(\"after\");",
    );
    assert_eq!(output, "before\n");
    assert_code(&error, codes::INDEX_OUT_OF_RANGE);
    assert!(error.span.is_some(), "a runtime error has a span");
}

#[test]
fn spec_api_run_error_keeps_output_before_the_error() {
    let error = Engine::new()
        .run("println(\"before\");\nprint(\"partial\");\nfail(\"stop\");\nprintln(\"after\");")
        .expect_err("fail stops the run");
    assert_eq!(error.output, "before\npartial");
    assert_code(&error.diagnostic, codes::SCRIPT_FAILED);

    // A failure before the run starts has printed nothing.
    let error = Engine::new()
        .run("println(\"before\");\nprintln(totl);")
        .expect_err("undeclared name");
    assert_eq!(error.output, "");
    assert_code(&error.diagnostic, codes::UNDECLARED_NAME);
}

#[test]
fn spec_api_run_error_is_its_diagnostic() {
    let error: RunError = Engine::new()
        .run("println(1);\nfail(\"stop\");")
        .expect_err("fail stops the run");
    assert_eq!(error.to_string(), error.diagnostic.to_string());
    let boxed: Box<dyn std::error::Error> = Box::new(error.clone());
    assert_eq!(boxed.to_string(), error.diagnostic.to_string());
    let diagnostic = Diagnostic::from(error.clone());
    assert_eq!(diagnostic, error.diagnostic);
}

#[test]
fn spec_api_run_reports_fail_with_its_message() {
    let (output, error) = run_error(&Engine::new(), "println(1); fail(\"out of \" + \"stock\");");
    assert_eq!(output, "1\n");
    assert_code(&error, codes::SCRIPT_FAILED);
    assert!(
        error.message.contains("out of stock"),
        "message: {}",
        error.message
    );
}

#[test]
fn spec_api_engine_is_reusable() {
    let engine = Engine::new();
    let first = run_ok(&engine, "poo mut n = 0; n += 1; return n;");
    let second = run_ok(&engine, "poo mut n = 0; n += 1; return n;");
    assert_eq!(first.result.to_string(), "1");
    assert_eq!(second.result.to_string(), "1");
    let (_, error) = run_error(&engine, "fail(\"x\");");
    assert_code(&error, codes::SCRIPT_FAILED);
    assert_eq!(run_ok(&engine, "return 2;").result.to_string(), "2");
}

#[test]
fn spec_api_runs_are_deterministic() {
    let src = "poo keys = [\"b\", \"a\", \"d\", \"c\"];\n\
               poo mut m = {};\n\
               poo mut i = 0;\n\
               for k in keys { m[k] = i * i; i += 1; }\n\
               poo mut total = 0;\n\
               for k in m { total += m[k]; print(k, \"\"); }\n\
               println();\n\
               println([1.5, 0.1 + 0.2, 1e21, -0.0, 1.0 / 0.0], m);\n\
               if total > 0 { fail(total); }";
    let engine = Engine::new();
    let runs: Vec<(String, Diagnostic)> = (0..3).map(|_| run_error(&engine, src)).collect();
    for run in &runs[1..] {
        assert_eq!(run, &runs[0]);
    }
    let (output, error) = &runs[0];
    assert_eq!(
        output,
        "b a d c \n[1.5, 0.30000000000000004, 1e21, -0.0, inf] {\"b\": 0, \"a\": 1, \"d\": 4, \"c\": 9}\n"
    );
    assert_code(error, codes::SCRIPT_FAILED);
    assert!(error.message.contains("14"), "message: {}", error.message);
}

// ---------------------------------------------------------------------------
// Each stage of the pipeline
// ---------------------------------------------------------------------------

/// A failure before the run must print nothing, even when the script
/// would print before reaching the problem.
fn assert_fails_before_running(src: &str, code: Code) {
    let engine = Engine::new();
    let checked = engine.check(src).expect_err("check must fail");
    assert_code(&checked, code);
    assert!(checked.span.is_some(), "{code} has a span");
    let (output, error) = run_error(&engine, src);
    assert_eq!(output, "", "nothing runs when {code} is reported");
    assert_eq!(error, checked, "run reports what check reports");
}

#[test]
fn spec_api_reports_lex_errors_before_running() {
    assert_fails_before_running(
        "println(\"a\");\npoo s = \"open;",
        codes::UNTERMINATED_STRING,
    );
}

#[test]
fn spec_api_reports_parse_errors_before_running() {
    assert_fails_before_running("println(\"a\");\npoo x = 1\n", codes::MISSING_SEMICOLON);
}

#[test]
fn spec_api_reports_check_errors_before_running() {
    assert_fails_before_running(
        "println(\"a\");\npoo x = 1;\nx = 2;",
        codes::ASSIGN_TO_IMMUTABLE,
    );
    assert_fails_before_running("println(\"a\");\nprintln(totl);", codes::UNDECLARED_NAME);
}

#[test]
fn spec_api_reports_ungranted_tools_before_running() {
    assert_fails_before_running(
        "use tools::search;\nprintln(\"a\");\nsearch(\"rust\");",
        codes::UNGRANTED_TOOL,
    );
    assert_fails_before_running(
        "println(\"a\");\nif false { tools::search(\"rust\"); }",
        codes::UNGRANTED_TOOL,
    );
}

#[test]
fn spec_api_check_does_not_run_the_script() {
    let engine = Engine::new().with_max_steps(0);
    assert_eq!(engine.check("println(1 / 0); fail(\"never\");"), Ok(()));
}

#[test]
fn spec_api_reports_hints_for_the_model() {
    let error = Engine::new()
        .check("poo count = 0;\ncount += 1;")
        .expect_err("assignment to an immutable binding");
    assert_code(&error, codes::ASSIGN_TO_IMMUTABLE);
    assert_eq!(
        error.hint.as_deref(),
        Some("declare it as `poo mut count = ...`")
    );
    let rendered = error.render("poo count = 0;\ncount += 1;", "agent.poo");
    assert!(rendered.starts_with("error[E0303]: "), "{rendered}");
    assert!(rendered.contains(" --> agent.poo:2:1"), "{rendered}");
}

// ---------------------------------------------------------------------------
// Grants
// ---------------------------------------------------------------------------

#[test]
fn spec_api_grant_lets_a_tool_pass_the_checks() {
    let src = "use tools::search;\nsearch(\"rust\");";
    assert_code(
        &Engine::new().check(src).expect_err("ungranted"),
        codes::UNGRANTED_TOOL,
    );
    let engine = Engine::new().grant("tools::search");
    assert!(engine.grants().is_granted("tools::search"));
    assert_eq!(engine.check(src), Ok(()));
}

#[test]
fn spec_api_grant_covers_only_the_named_tool() {
    let engine = Engine::new().grant("tools::search");
    let error = engine
        .check("use tools::search;\nuse tools::fetch;\nsearch(fetch(1));")
        .expect_err("tools::fetch is not granted");
    assert_code(&error, codes::UNGRANTED_TOOL);
    assert!(error.message.contains("tools::fetch"), "{error}");
    let engine = engine.grant("tools::fetch");
    assert_eq!(
        engine.check("use tools::search;\nuse tools::fetch;\nsearch(fetch(1));"),
        Ok(())
    );
}

#[test]
fn spec_api_with_grants_replaces_the_grants() {
    let src = "use tools::search;\nsearch(\"rust\");";
    let engine = Engine::new()
        .grant("tools::fetch")
        .with_grants(Grants::new(["tools::search"]));
    assert!(engine.grants().is_granted("tools::search"));
    assert!(!engine.grants().is_granted("tools::fetch"));
    assert_eq!(engine.check(src), Ok(()));
    let engine = engine.with_grants(Grants::none());
    assert_code(
        &engine.check(src).expect_err("no grants"),
        codes::UNGRANTED_TOOL,
    );
}

#[test]
fn spec_api_grant_needs_the_full_tool_path() {
    let src = "use tools::search;\nsearch(\"rust\");";
    for path in ["search", "tools", "tools::search::all", "Tools::search"] {
        let error = Engine::new().grant(path).check(src).expect_err(path);
        assert_code(&error, codes::UNGRANTED_TOOL);
    }
}

#[test]
fn spec_api_granted_tool_cannot_be_called_yet() {
    // Host tools land with #135. Until then a granted tool passes the
    // checks, and the run stops where it would call it, without claiming
    // that the tool is not granted.
    let error = Engine::new()
        .grant("tools::search")
        .run("println(\"start\");\nprintln(tools::search(\"rust\"));")
        .expect_err("tools cannot be called yet");
    assert_eq!(error.output, "start\n");
    assert_code(&error.diagnostic, codes::UNGRANTED_TOOL);
    assert!(
        error
            .diagnostic
            .message
            .contains("cannot call host tools yet"),
        "{}",
        error.diagnostic
    );
    assert!(!error.diagnostic.message.contains("not granted"));
}

// ---------------------------------------------------------------------------
// Budgets
// ---------------------------------------------------------------------------

#[test]
fn spec_api_new_engine_has_the_default_budget() {
    let engine = Engine::new();
    assert_eq!(engine.budget(), &Budget::default());
    assert_eq!(engine.budget().max_steps, 1_000_000);
    assert_eq!(engine.budget().max_depth, 128);
    assert!(!engine.grants().is_granted("tools::search"));
}

#[test]
fn spec_api_step_budget_stops_a_run() {
    let engine = Engine::new().with_max_steps(1_000);
    let (output, error) = run_error(
        &engine,
        "println(\"start\");\npoo mut i = 0;\nwhile true { i += 1; }",
    );
    assert_eq!(output, "start\n");
    assert_code(&error, codes::STEP_LIMIT);
    assert_eq!(
        run_ok(&engine, "poo mut i = 0; while i < 10 { i += 1; } return i;")
            .result
            .to_string(),
        "10"
    );
}

#[test]
fn spec_api_depth_budget_stops_a_run() {
    let src = "poof down(n: int) -> int { if n == 0 { return 0; } return down(n - 1); }\n\
               return down(5);";
    let engine = Engine::new().with_max_depth(6);
    assert_eq!(run_ok(&engine, src).result.to_string(), "0");
    let engine = Engine::new().with_max_depth(5);
    let (_, error) = run_error(&engine, src);
    assert_code(&error, codes::DEPTH_LIMIT);
}

#[test]
fn spec_api_with_budget_replaces_every_limit() {
    let engine = Engine::new()
        .with_max_steps(5)
        .with_budget(Budget::default().with_max_depth(0));
    assert_eq!(engine.budget().max_steps, Budget::DEFAULT_MAX_STEPS);
    assert_eq!(engine.budget().max_depth, 0);
    let (_, error) = run_error(&engine, "poof f() {}\nf();");
    assert_code(&error, codes::DEPTH_LIMIT);
}
