//! Specs for the `poo` command line (`spec_cli_*`): the commands, options,
//! output, diagnostics and exit codes of §11 of
//! `docs/src/reference/language.md`.
//!
//! The conformance corpus runs `poo run` on scripts; these specs cover what
//! it cannot: `poo check`, `--help`, `--version`, files that cannot be
//! read, and arguments that are not UTF-8.

use std::ffi::OsStr;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};

/// A fresh directory for one spec's files.
fn scratch(label: &str) -> PathBuf {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join(format!(
        "cli-{label}-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap_or_else(|error| panic!("cannot create {dir:?}: {error}"));
    dir
}

/// Writes `script.poo` with `src` into a fresh directory.
fn script(label: &str, src: impl AsRef<[u8]>) -> PathBuf {
    let path = scratch(label).join("script.poo");
    fs::write(&path, src).unwrap_or_else(|error| panic!("cannot write {path:?}: {error}"));
    path
}

/// Runs `poo` with `args` in the directory of `cwd`.
fn poo<I, S>(cwd: &Path, args: I) -> Run
where
    I: IntoIterator<Item = S>,
    S: AsRef<OsStr>,
{
    let output = Command::new(env!("CARGO_BIN_EXE_poo"))
        .args(args)
        .current_dir(cwd)
        .output()
        .unwrap_or_else(|error| panic!("cannot run poo: {error}"));
    Run::from(output)
}

/// Runs `poo <command> script.poo [extra...]` next to the script.
fn poo_on(command: &str, script: &Path, extra: &[&str]) -> Run {
    let dir = script.parent().unwrap_or(Path::new("."));
    let mut args = vec![command, "script.poo"];
    args.extend_from_slice(extra);
    poo(dir, args)
}

#[derive(Debug)]
struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

impl From<Output> for Run {
    fn from(output: Output) -> Run {
        Run {
            code: output.status.code(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        }
    }
}

impl Run {
    fn assert_success(&self, stdout: &str) {
        assert_eq!(self.code, Some(0), "{self:#?}");
        assert_eq!(self.stdout, stdout, "{self:#?}");
        assert_eq!(self.stderr, "", "{self:#?}");
    }

    /// Asserts a diagnostic with `code` on stderr, the exit code that
    /// belongs to it and nothing more on stdout than `stdout`.
    fn assert_error(&self, code: &str, stdout: &str) {
        let exit = if code.starts_with("E08") { 2 } else { 1 };
        assert_eq!(self.code, Some(exit), "{self:#?}");
        assert!(
            self.stderr.starts_with(&format!("error[{code}]: ")),
            "{self:#?}"
        );
        assert_eq!(self.stdout, stdout, "{self:#?}");
    }

    fn hint(&self) -> &str {
        self.stderr
            .lines()
            .find_map(|line| line.trim_start().strip_prefix("= hint: "))
            .unwrap_or_else(|| panic!("no hint: {self:#?}"))
    }
}

// ---------------------------------------------------------------------------
// poo run
// ---------------------------------------------------------------------------

#[test]
fn spec_cli_run_prints_output_then_the_result() {
    let path = script(
        "result",
        "println(\"total:\", 3);\nreturn {items: [1, \"a\"], ok: true};\n",
    );
    poo_on("run", &path, &[])
        .assert_success("total: 3\nResult: {\"items\": [1, \"a\"], \"ok\": true}\n");
}

#[test]
fn spec_cli_run_prints_a_top_level_string_result_raw() {
    let path = script("raw", "return \"done\";");
    poo_on("run", &path, &[]).assert_success("Result: done\n");
}

#[test]
fn spec_cli_result_starts_its_own_line() {
    let path = script("own-line", "print(\"no newline\");\nreturn 1;");
    poo_on("run", &path, &[]).assert_success("no newline\nResult: 1\n");
}

#[test]
fn spec_cli_null_result_prints_no_result_line() {
    let path = script("null", "print(\"a\");\nreturn null;");
    poo_on("run", &path, &[]).assert_success("a");
    let path = script("no-return", "println(\"a\");");
    poo_on("run", &path, &[]).assert_success("a\n");
}

#[test]
fn spec_cli_runtime_error_keeps_output_and_exits_1() {
    let path = script(
        "runtime",
        "println(\"before\");\npoo v = [1];\nprintln(v[3]);\n",
    );
    let run = poo_on("run", &path, &[]);
    run.assert_error("E0404", "before\n");
    assert!(run.stderr.contains(" --> script.poo:3:11"), "{run:#?}");
    assert!(run.stderr.contains("3 | println(v[3]);"), "{run:#?}");
}

#[test]
fn spec_cli_check_error_runs_nothing_and_exits_1() {
    let path = script("check-error", "println(\"before\");\npoo x = 1;\nx = 2;\n");
    let run = poo_on("run", &path, &[]);
    run.assert_error("E0303", "");
    assert_eq!(run.hint(), "declare it as `poo mut x = ...`");
}

#[test]
fn spec_cli_budget_options_limit_the_run() {
    let path = script("steps", "println(\"start\");\nwhile true {}\n");
    poo_on("run", &path, &["--max-steps", "100"]).assert_error("E0501", "start\n");
    poo_on("run", &path, &["--max-steps=100"]).assert_error("E0501", "start\n");

    let path = script(
        "depth",
        "poof down(n: int) -> int { if n == 0 { return 0; } return down(n - 1); }\n\
         return down(3);",
    );
    poo_on("run", &path, &["--max-depth", "4"]).assert_success("Result: 0\n");
    poo_on("run", &path, &["--max-depth", "3"]).assert_error("E0502", "");
    poo(
        path.parent().unwrap_or(Path::new(".")),
        ["run", "--max-depth", "4", "script.poo"],
    )
    .assert_success("Result: 0\n");
}

#[test]
fn spec_cli_max_depth_is_at_most_1024() {
    let path = script("depth-cap", "println(1);");
    poo_on("run", &path, &["--max-depth", "1024"]).assert_success("1\n");
    let run = poo_on("run", &path, &["--max-depth", "1025"]);
    run.assert_error("E0804", "");
    assert!(
        run.stderr
            .contains("`--max-depth` needs a whole number from 0 to 1024, got `1025`"),
        "{run:#?}"
    );
    assert_eq!(
        run.hint(),
        "write a whole number up to 1024, such as `--max-depth 256`"
    );
}

#[test]
fn spec_cli_reads_a_script_with_a_byte_order_mark() {
    let path = script("bom", "\u{feff}println(\"bom\");");
    poo_on("run", &path, &[]).assert_success("bom\n");
}

#[test]
fn spec_cli_double_dash_ends_the_options() {
    let dir = scratch("double-dash");
    fs::write(dir.join("-x.poo"), "println(1);").unwrap_or_else(|error| panic!("{error}"));
    poo(&dir, ["run", "--", "-x.poo"]).assert_success("1\n");
}

// ---------------------------------------------------------------------------
// poo check
// ---------------------------------------------------------------------------

#[test]
fn spec_cli_check_does_not_run_the_script() {
    let path = script(
        "check-ok",
        "println(\"never printed\");\nfail(\"never\");\n",
    );
    poo_on("check", &path, &[]).assert_success("");
    poo_on("check", &path, &["--max-steps", "0"]).assert_success("");
}

#[test]
fn spec_cli_check_reports_the_first_problem() {
    let path = script(
        "check-bad",
        "println(\"a\");\nprintln(totl);\npoo total = 1;\n",
    );
    let run = poo_on("check", &path, &[]);
    run.assert_error("E0301", "");
    assert!(run.stderr.contains(" --> script.poo:2:9"), "{run:#?}");
    let path = script("check-tool", "use tools::search;\n");
    poo_on("check", &path, &[]).assert_error("E0601", "");
}

// ---------------------------------------------------------------------------
// Help, version and usage errors
// ---------------------------------------------------------------------------

#[test]
fn spec_cli_help_and_version() {
    let dir = scratch("help");
    for flag in ["--help", "-h", "help"] {
        let run = poo(&dir, [flag]);
        assert_eq!(run.code, Some(0), "{run:#?}");
        assert!(run.stdout.contains("poo run <file>"), "{run:#?}");
        assert!(run.stdout.contains("poo check <file>"), "{run:#?}");
        assert!(run.stdout.contains("--max-steps"), "{run:#?}");
        assert!(run.stdout.contains("at most 1024"), "{run:#?}");
        assert_eq!(run.stderr, "");
    }
    assert_eq!(
        poo(&dir, ["run", "--help"]).stdout,
        poo(&dir, ["--help"]).stdout
    );
    for flag in ["--version", "-V"] {
        poo(&dir, [flag]).assert_success(&format!("poo {}\n", env!("CARGO_PKG_VERSION")));
    }
}

#[test]
fn spec_cli_usage_errors_exit_2() {
    let path = script("usage", "println(1);");
    let dir = path.parent().unwrap_or(Path::new("."));
    let cases: &[(&[&str], &str)] = &[
        (&[], "run a script with `poo run <file>`"),
        (
            &["script.poo"],
            "to run the script, write `poo run script.poo`",
        ),
        (&["frobnicate"], "the commands are `run` and `check`"),
        (&["run"], "write `poo run <file>`"),
        (&["check"], "write `poo check <file>`"),
        (&["run", "script.poo", "extra"], "give one script"),
        (&["run", "script.poo", "--no-such-flag"], "the options are"),
        (
            &["run", "script.poo", "--max-steps"],
            "write a whole number after it",
        ),
        (
            &["run", "script.poo", "--max-steps", "lots"],
            "write a whole number",
        ),
        (
            &["run", "script.poo", "--max-steps", "-5"],
            "write a whole number",
        ),
        (
            &["run", "script.poo", "--max-depth", "4294967296"],
            "write a whole number up to 1024",
        ),
        (
            &["run", "script.poo", "--max-depth", "1025"],
            "write a whole number up to 1024",
        ),
        (
            &["run", "script.poo", "--max-depth", "1", "--max-depth", "2"],
            "give `--max-depth` once",
        ),
    ];
    for (args, hint) in cases {
        let run = poo(dir, *args);
        run.assert_error("E0804", "");
        assert!(run.hint().starts_with(hint), "{args:?}: {run:#?}");
    }
}

#[test]
fn spec_cli_planned_options_are_rejected() {
    let path = script("planned", "println(1);");
    let cases: &[(&[&str], &str)] = &[
        (&["--allow", "tools::search"], "#135"),
        (&["--tools", "fixtures.json"], "#135"),
        (&["--max-alloc", "1000"], "#136"),
        (&["--deadline-ms", "100"], "#136"),
        (&["--json"], "#137"),
        (&["--allow=tools::search"], "#135"),
    ];
    for command in ["run", "check"] {
        for (args, issue) in cases {
            let run = poo_on(command, &path, args);
            run.assert_error("E0804", "");
            let flag = args
                .first()
                .and_then(|arg| arg.split('=').next())
                .unwrap_or("");
            assert_eq!(
                run.hint(),
                format!("remove `{flag}`: it is not available yet ({issue})"),
                "{run:#?}"
            );
        }
    }
}

// ---------------------------------------------------------------------------
// Files and arguments
// ---------------------------------------------------------------------------

#[test]
fn spec_cli_unreadable_script_exits_2() {
    let dir = scratch("missing");
    let run = poo(&dir, ["run", "missing.poo"]);
    run.assert_error("E0802", "");
    assert!(run.stderr.contains("`missing.poo`"), "{run:#?}");
    let run = poo(&dir, ["check", "."]);
    run.assert_error("E0802", "");
    assert!(run.stderr.contains("is a directory"), "{run:#?}");
}

#[test]
fn spec_cli_invalid_utf8_script_exits_2() {
    let path = script("utf8", b"println(\"ok\");\npoo s = \"caf\xe9\";\n");
    let run = poo_on("run", &path, &[]);
    run.assert_error("E0803", "");
    assert!(
        run.stderr.contains("byte 0xe9 at line 2, column 13"),
        "{run:#?}"
    );
    poo_on("check", &path, &[]).assert_error("E0803", "");
}

#[cfg(unix)]
#[test]
fn spec_cli_too_large_script_exits_2() {
    // A sparse file: its length is checked before it is read.
    let path = scratch("large").join("script.poo");
    let file = fs::File::create(&path).unwrap_or_else(|error| panic!("{error}"));
    file.set_len(u64::from(u32::MAX))
        .unwrap_or_else(|error| panic!("{error}"));
    drop(file);
    let run = poo_on("run", &path, &[]);
    let _ = fs::remove_file(&path);
    run.assert_error("E0801", "");
}

#[cfg(unix)]
#[test]
fn spec_cli_non_utf8_arguments_are_reported() {
    use std::os::unix::ffi::OsStrExt;

    let dir = scratch("non-utf8");
    let bad = |bytes: &[u8]| OsStr::from_bytes(bytes).to_os_string();

    // A command or an option that is not UTF-8 is a usage error.
    let run = poo(&dir, [bad(b"\xff.poo")]);
    run.assert_error("E0804", "");
    let run = poo(&dir, [bad(b"run"), bad(b"--\xff")]);
    run.assert_error("E0804", "");
    let run = poo(
        &dir,
        [
            bad(b"run"),
            bad(b"x.poo"),
            bad(b"--max-steps"),
            bad(b"\xff"),
        ],
    );
    run.assert_error("E0804", "");

    // A path need not be UTF-8: a missing one cannot be read.
    let run = poo(&dir, [bad(b"run"), bad(b"\xff.poo")]);
    run.assert_error("E0802", "");
    assert!(run.stderr.contains("\u{fffd}.poo"), "{run:#?}");
}

#[test]
fn spec_cli_escapes_control_characters_in_paths() {
    let dir = scratch("control");
    let run = poo(&dir, ["run", "a\u{1b}[31m.poo"]);
    run.assert_error("E0802", "");
    assert!(!run.stderr.contains('\u{1b}'), "{run:#?}");
    assert!(run.stderr.contains("a\\u{1b}[31m.poo"), "{run:#?}");
}

#[cfg(unix)]
#[test]
fn spec_cli_reads_a_script_from_a_fifo() {
    // A FIFO has no length to check first, so the read itself is bounded.
    let dir = scratch("fifo");
    let fifo = dir.join("script.poo");
    let made = Command::new("mkfifo")
        .arg(&fifo)
        .status()
        .unwrap_or_else(|error| panic!("cannot run mkfifo: {error}"));
    assert!(made.success(), "mkfifo failed");
    let writer = {
        let fifo = fifo.clone();
        std::thread::spawn(move || fs::write(&fifo, "println(\"piped\");"))
    };
    let run = poo(&dir, ["run", "script.poo"]);
    writer
        .join()
        .unwrap_or_else(|_| panic!("writer panicked"))
        .unwrap_or_else(|error| panic!("cannot write the FIFO: {error}"));
    run.assert_success("piped\n");
}

// ---------------------------------------------------------------------------
// Output
// ---------------------------------------------------------------------------

/// Runs `poo run script.poo` next to the script with stdout redirected to
/// `out.txt`, in a shell that makes every write to a regular file fail
/// with EFBIG (`ulimit -f 0`, with SIGXFSZ ignored).
#[cfg(unix)]
fn poo_with_failing_stdout(script: &Path) -> Run {
    let dir = script.parent().unwrap_or(Path::new("."));
    let output = Command::new("sh")
        .arg("-c")
        .arg("trap '' XFSZ; ulimit -f 0; exec \"$0\" run script.poo > out.txt")
        .arg(env!("CARGO_BIN_EXE_poo"))
        .current_dir(dir)
        .output()
        .unwrap_or_else(|error| panic!("cannot run sh: {error}"));
    Run::from(output)
}

#[cfg(unix)]
#[test]
fn spec_cli_output_failure_exits_2() {
    let path = script("output-failed", "println(\"a\");\nreturn 1;");
    let run = poo_with_failing_stdout(&path);
    run.assert_error("E0807", "");
    assert!(
        run.stderr.contains("cannot write the output to stdout"),
        "{run:#?}"
    );
    assert!(!run.stderr.contains(" --> "), "no span: {run:#?}");
    assert_eq!(run.stderr.matches("error[").count(), 1, "{run:#?}");

    // The script's own diagnostic is still reported, before the output
    // failure, and the exit code is that of the output failure.
    let path = script("output-failed-error", "println(\"a\");\nfail(\"stop\");");
    let run = poo_with_failing_stdout(&path);
    assert_eq!(run.code, Some(2), "{run:#?}");
    assert!(run.stderr.starts_with("error[E0418]: "), "{run:#?}");
    assert!(run.stderr.contains("\nerror[E0807]: "), "{run:#?}");
}

#[test]
fn spec_cli_closed_stdout_pipe_is_quiet() {
    use std::process::Stdio;

    // More output than a pipe buffers, so the script is still printing
    // when the reader goes away.
    let path = script(
        "broken-pipe",
        "poo mut i = 0;\n\
         while i < 20000 {\n\
             println(\"0123456789012345678901234567890123456789012345678901234567890123\");\n\
             i += 1;\n\
         }",
    );
    let mut child = Command::new(env!("CARGO_BIN_EXE_poo"))
        .args(["run", "script.poo"])
        .current_dir(path.parent().unwrap_or(Path::new(".")))
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|error| panic!("cannot run poo: {error}"));
    drop(child.stdout.take());
    let output = child
        .wait_with_output()
        .unwrap_or_else(|error| panic!("cannot wait for poo: {error}"));
    let run = Run::from(output);
    assert_eq!(run.code, Some(0), "{run:#?}");
    assert_eq!(run.stderr, "", "{run:#?}");
}
