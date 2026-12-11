//! Conformance corpus harness.
//!
//! Runs `poo run <case> [arguments]` for every
//! `tests/conformance/<area>/<case>.poo` and compares the outcome with the
//! sibling expectation files: exact stdout, the diagnostic code, hint and
//! other lines expected in stderr, and the exit code derived from them.
//! See `tests/conformance/README.md` for the format, `BLESS=1` and
//! `POO_CASE=<substring>`.
//!
//! Cases marked with an `.ignore` file still run. They are listed with their
//! tracking issue, and one that passes fails the harness until its marker
//! is removed.

use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::fs;
use std::io::{self, Read};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;
use std::time::{Duration, Instant};

/// Wall-clock budget for a single case before the process is killed. The
/// step-budget cases run a million steps in a debug build.
const CASE_TIMEOUT: Duration = Duration::from_secs(60);
/// How often a running case is polled for completion.
const POLL_INTERVAL: Duration = Duration::from_millis(2);
/// Exit code for a diagnostic about the script (E01 to E07).
const SCRIPT_ERROR_EXIT_CODE: i32 = 1;
/// Exit code for an I/O or usage diagnostic (E08).
const IO_ERROR_EXIT_CODE: i32 = 2;
/// Exit code of a Rust process that panicked.
const PANIC_EXIT_CODE: i32 = 101;
/// Maximum bytes of each output stream shown in a failure report.
const REPORT_STREAM_LIMIT: usize = 4096;
/// The extensions a case may have next to its `.poo` file.
const CASE_FILES: &[&str] = &["poo", "stdout", "error", "args", "ignore"];

#[test]
fn conformance_corpus() {
    let manifest_dir = Path::new(env!("CARGO_MANIFEST_DIR"));
    let corpus_dir = manifest_dir.join("tests").join("conformance");
    let bless = std::env::var_os("BLESS").is_some_and(|value| value == "1");
    let filter = std::env::var("POO_CASE")
        .ok()
        .filter(|value| !value.is_empty());

    let mut files = Vec::new();
    if let Err(error) = collect_files(&corpus_dir, &mut files) {
        panic!("cannot read corpus {}: {error}", corpus_dir.display());
    }
    files.sort();

    let mut report = Report::default();
    for problem in stray_files(&corpus_dir, &files) {
        report.failed.push(problem);
    }
    let cases: Vec<(String, PathBuf)> = files
        .iter()
        .filter(|path| path.extension().is_some_and(|ext| ext == "poo"))
        .map(|path| (case_name(&corpus_dir, path), path.clone()))
        .filter(|(name, _)| filter.as_deref().is_none_or(|f| name.contains(f)))
        .collect();
    report.total = cases.len();

    for (name, verdict) in run_all(manifest_dir, &cases, bless) {
        match verdict {
            Verdict::Passed => report.passed += 1,
            Verdict::Blessed => report.blessed.push(name),
            Verdict::Known { issue, reason } => report.known.push((issue, name, reason)),
            Verdict::Failed(problem) => report.failed.push(format!("{name}: {problem}")),
        }
    }

    let summary = report.summary(filter.as_deref());
    if report.total == 0 {
        panic!("no conformance cases matched\n{summary}");
    }
    if !report.failed.is_empty() {
        panic!("{summary}");
    }
    println!("{summary}");
}

/// Runs every case on a pool of worker threads and returns the verdicts in
/// case order.
fn run_all(
    manifest_dir: &Path,
    cases: &[(String, PathBuf)],
    bless: bool,
) -> Vec<(String, Verdict)> {
    let next = AtomicUsize::new(0);
    let verdicts = Mutex::new(Vec::with_capacity(cases.len()));
    let workers = thread::available_parallelism().map_or(4, |n| n.get().min(16));
    thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| {
                loop {
                    let index = next.fetch_add(1, Ordering::Relaxed);
                    let Some((name, path)) = cases.get(index) else {
                        break;
                    };
                    let verdict = run_case(manifest_dir, path, bless);
                    let mut verdicts = verdicts.lock().unwrap_or_else(|e| e.into_inner());
                    verdicts.push((index, name.clone(), verdict));
                }
            });
        }
    });
    let mut verdicts = verdicts.into_inner().unwrap_or_else(|e| e.into_inner());
    verdicts.sort_by_key(|(index, ..)| *index);
    verdicts
        .into_iter()
        .map(|(_, name, verdict)| (name, verdict))
        .collect()
}

enum Verdict {
    Passed,
    Blessed,
    /// Failed as expected: the case is marked with this issue.
    Known {
        issue: String,
        reason: String,
    },
    Failed(String),
}

#[derive(Default)]
struct Report {
    total: usize,
    passed: usize,
    blessed: Vec<String>,
    /// `(issue, case, first line of the failure)`.
    known: Vec<(String, String, String)>,
    failed: Vec<String>,
}

impl Report {
    fn summary(&self, filter: Option<&str>) -> String {
        let mut out = String::new();
        for name in &self.blessed {
            let _ = writeln!(out, "BLESSED {name}");
        }
        for (issue, name, reason) in &self.known {
            let _ = writeln!(out, "IGNORED {name} ({issue}): {reason}");
        }
        for line in &self.failed {
            let _ = writeln!(out, "FAILED {line}");
        }
        let mut by_issue: BTreeMap<u32, usize> = BTreeMap::new();
        for (issue, ..) in &self.known {
            let number = issue.trim_start_matches('#').parse().unwrap_or(0);
            *by_issue.entry(number).or_default() += 1;
        }
        if !by_issue.is_empty() {
            let counts: Vec<String> = by_issue
                .iter()
                .map(|(issue, count)| format!("#{issue}: {count}"))
                .collect();
            let _ = writeln!(out, "ignored by issue: {}", counts.join(", "));
        }
        let _ = write!(
            out,
            "conformance: {} passed, {} ignored, {} failed",
            self.passed,
            self.known.len(),
            self.failed.len()
        );
        if !self.blessed.is_empty() {
            let _ = write!(out, ", {} blessed", self.blessed.len());
        }
        if let Some(filter) = filter {
            let _ = write!(out, " (POO_CASE={filter:?}, {} matched)", self.total);
        }
        out
    }
}

/// Collects every file below `dir`, recursively.
fn collect_files(dir: &Path, files: &mut Vec<PathBuf>) -> io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let path = entry?.path();
        if path.is_dir() {
            collect_files(&path, files)?;
        } else {
            files.push(path);
        }
    }
    Ok(())
}

/// Reports files that belong to no case, such as a misspelled `.stdout`.
/// Markdown files and JSON tool fixtures are allowed anywhere.
fn stray_files(corpus_dir: &Path, files: &[PathBuf]) -> Vec<String> {
    files
        .iter()
        .filter(|path| {
            let extension = path.extension().and_then(|ext| ext.to_str()).unwrap_or("");
            match extension {
                "md" | "json" => false,
                "poo" => false,
                _ if CASE_FILES.contains(&extension) => !path.with_extension("poo").exists(),
                _ => true,
            }
        })
        .map(|path| {
            format!(
                "{}: belongs to no case; a case is a `.poo` file with {} files next to it",
                case_name(corpus_dir, path),
                CASE_FILES
                    .iter()
                    .skip(1)
                    .map(|ext| format!("`.{ext}`"))
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        })
        .collect()
}

/// Corpus-relative case name with `/` separators and no extension, such as
/// `bindings/mut_reassign`.
fn case_name(corpus_dir: &Path, case: &Path) -> String {
    let relative = case.strip_prefix(corpus_dir).unwrap_or(case);
    let parts: Vec<_> = relative
        .with_extension("")
        .components()
        .map(|part| part.as_os_str().to_string_lossy().into_owned())
        .collect();
    parts.join("/")
}

/// What a case expects, read from its sibling files.
struct Expected {
    stdout: Option<String>,
    error: Option<ExpectedError>,
    args: Vec<String>,
    /// The tracking issue of an ignored case, such as `#129`.
    issue: Option<String>,
}

struct ExpectedError {
    /// The diagnostic code, such as `E0402`.
    code: String,
    hint: Option<String>,
    /// Other lines that must appear in stderr (stdout with `--json`).
    lines: Vec<String>,
}

impl ExpectedError {
    fn exit_code(&self) -> i32 {
        if self.code.starts_with("E08") {
            IO_ERROR_EXIT_CODE
        } else {
            SCRIPT_ERROR_EXIT_CODE
        }
    }
}

impl Expected {
    fn read(case: &Path) -> Result<Expected, String> {
        let issue = match read_optional(&case.with_extension("ignore"))? {
            Some(text) => Some(issue_reference(&text).ok_or_else(|| {
                "the `.ignore` file must name the tracking issue, such as `#135`".to_owned()
            })?),
            None => None,
        };
        let error = match read_optional(&case.with_extension("error"))? {
            Some(text) => Some(parse_error_file(&text)?),
            None => None,
        };
        let stdout = read_optional(&case.with_extension("stdout"))?.map(|text| normalize(&text));
        if error.is_none() && stdout.is_none() {
            return Err(if issue.is_some() {
                "has neither `.stdout` nor `.error`; write the intended output by hand".to_owned()
            } else {
                "has neither `.stdout` nor `.error`; run with BLESS=1 to create one".to_owned()
            });
        }
        let args = read_optional(&case.with_extension("args"))?
            .map(|text| {
                normalize(&text)
                    .lines()
                    .filter(|line| !line.is_empty())
                    .map(str::to_owned)
                    .collect()
            })
            .unwrap_or_default();
        Ok(Expected {
            stdout,
            error,
            args,
            issue,
        })
    }

    fn json(&self) -> bool {
        self.args.iter().any(|arg| arg == "--json")
    }
}

/// Parses an `.error` file: the code line `error[E0xxx]`, then an optional
/// `hint: <text>` line and other lines.
fn parse_error_file(text: &str) -> Result<ExpectedError, String> {
    let text = normalize(text);
    let mut lines = text.lines().filter(|line| !line.trim().is_empty());
    let first = lines.next().unwrap_or_default();
    let code = first
        .strip_prefix("error[")
        .and_then(|rest| rest.strip_suffix(']'))
        .filter(|code| {
            code.len() == 5
                && code.starts_with("E0")
                && code.bytes().skip(1).all(|byte| byte.is_ascii_digit())
        })
        .ok_or_else(|| {
            format!("the first line of the `.error` file must be a code such as `error[E0402]`, not {first:?}")
        })?;
    let mut hint = None;
    let mut others = Vec::new();
    for line in lines {
        match line.strip_prefix("hint: ") {
            Some(text) if hint.is_none() => hint = Some(text.to_owned()),
            Some(_) => return Err("the `.error` file has more than one `hint:` line".to_owned()),
            None => others.push(line.to_owned()),
        }
    }
    Ok(ExpectedError {
        code: code.to_owned(),
        hint,
        lines: others,
    })
}

/// Returns the first `#<digits>` reference in an `.ignore` file.
fn issue_reference(text: &str) -> Option<String> {
    text.split(|c: char| !(c == '#' || c.is_ascii_digit()))
        .filter_map(|word| word.strip_prefix('#'))
        .find(|digits| !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()))
        .map(|digits| format!("#{digits}"))
}

fn run_case(manifest_dir: &Path, case: &Path, bless: bool) -> Verdict {
    let expected = match Expected::read(case) {
        Ok(expected) => expected,
        Err(problem) => return Verdict::Failed(problem),
    };
    let outcome = run_poo(manifest_dir, case, &expected.args);
    judge(case, &expected, outcome, bless)
}

/// The verdict for a case from the outcome of its run.
fn judge(
    case: &Path,
    expected: &Expected,
    outcome: Result<Outcome, String>,
    bless: bool,
) -> Verdict {
    // A timeout, a panic or a crash is never an expected failure, even for
    // an ignored case: the interpreter must always end in a value or a
    // diagnostic.
    let outcome = match outcome.and_then(|outcome| check_status(&outcome).map(|()| outcome)) {
        Ok(outcome) => outcome,
        Err(problem) => return Verdict::Failed(problem),
    };

    if bless && expected.issue.is_none() {
        return match bless_case(case, expected, &outcome) {
            Ok(()) => Verdict::Blessed,
            Err(problem) => Verdict::Failed(problem),
        };
    }

    match (&expected.issue, check_case(expected, &outcome)) {
        (None, Ok(())) => Verdict::Passed,
        (None, Err(problem)) => Verdict::Failed(problem),
        (Some(issue), Err(problem)) => Verdict::Known {
            issue: issue.clone(),
            reason: problem.lines().next().unwrap_or_default().to_owned(),
        },
        (Some(issue), Ok(())) => Verdict::Failed(format!(
            "passes but is marked as a known failure; delete its `.ignore` file ({issue})"
        )),
    }
}

struct Outcome {
    status: ExitStatus,
    stdout: String,
    stderr: String,
}

/// Runs `poo run` on one case with a deadline.
fn run_poo(manifest_dir: &Path, case: &Path, args: &[String]) -> Result<Outcome, String> {
    // A path relative to the crate root keeps paths in diagnostics stable
    // across machines.
    let path = case.strip_prefix(manifest_dir).unwrap_or(case);
    let mut child = Command::new(env!("CARGO_BIN_EXE_poo"))
        .arg("run")
        .arg(path)
        .args(args)
        .current_dir(manifest_dir)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|error| format!("cannot start poo: {error}"))?;

    // Drain both pipes on their own threads so a chatty case cannot block on
    // a full pipe while it is being polled.
    let stdout = drain(child.stdout.take());
    let stderr = drain(child.stderr.take());

    let status = wait_with_deadline(&mut child)?;
    let stdout = join_output(stdout, "stdout")?;
    let stderr = join_output(stderr, "stderr")?;
    match status {
        Some(status) => Ok(Outcome {
            status,
            stdout,
            stderr,
        }),
        None => Err(format!(
            "timed out after {}s and was killed",
            CASE_TIMEOUT.as_secs()
        )),
    }
}

fn drain<R: Read + Send + 'static>(pipe: Option<R>) -> thread::JoinHandle<io::Result<Vec<u8>>> {
    thread::spawn(move || {
        let mut buffer = Vec::new();
        if let Some(mut pipe) = pipe {
            pipe.read_to_end(&mut buffer)?;
        }
        Ok(buffer)
    })
}

fn join_output(
    handle: thread::JoinHandle<io::Result<Vec<u8>>>,
    stream: &str,
) -> Result<String, String> {
    match handle.join() {
        Ok(Ok(bytes)) => Ok(normalize(&String::from_utf8_lossy(&bytes))),
        Ok(Err(error)) => Err(format!("cannot read {stream}: {error}")),
        Err(_) => Err(format!("{stream} reader thread panicked")),
    }
}

/// Waits for the child until [`CASE_TIMEOUT`]; kills it and returns `None`
/// when the deadline passes.
fn wait_with_deadline(child: &mut Child) -> Result<Option<ExitStatus>, String> {
    let deadline = Instant::now() + CASE_TIMEOUT;
    loop {
        match child.try_wait() {
            Ok(Some(status)) => return Ok(Some(status)),
            Ok(None) if Instant::now() >= deadline => {
                let _ = child.kill();
                let _ = child.wait();
                return Ok(None);
            }
            Ok(None) => thread::sleep(POLL_INTERVAL),
            Err(error) => {
                let _ = child.kill();
                let _ = child.wait();
                return Err(format!("cannot wait for poo: {error}"));
            }
        }
    }
}

/// Compares an outcome with what the case expects.
fn check_case(expected: &Expected, outcome: &Outcome) -> Result<(), String> {
    check_status(outcome)?;
    let json = expected.json();
    let code = outcome.status.code();

    match &expected.error {
        Some(error) => {
            let exit_code = error.exit_code();
            if code != Some(exit_code) {
                return Err(format!(
                    "expected exit code {exit_code} for {}, got {}\n{}",
                    error.code,
                    describe_status(outcome.status),
                    streams(outcome)
                ));
            }
            if json {
                check_json_error(error, outcome)?;
            } else {
                check_error(error, outcome)?;
            }
        }
        None => {
            if code != Some(0) {
                return Err(format!(
                    "expected exit code 0, got {}\n{}",
                    describe_status(outcome.status),
                    streams(outcome)
                ));
            }
            if !outcome.stderr.is_empty() {
                return Err(format!(
                    "expected nothing on stderr after a successful run\n{}",
                    streams(outcome)
                ));
            }
        }
    }

    if let Some(stdout) = &expected.stdout
        && outcome.stdout != *stdout
    {
        return Err(stdout_mismatch(stdout, &outcome.stdout));
    }
    Ok(())
}

/// Checks the human form of a diagnostic on stderr.
fn check_error(error: &ExpectedError, outcome: &Outcome) -> Result<(), String> {
    let first_line = outcome.stderr.lines().next().unwrap_or_default();
    if !first_line.starts_with(&format!("error[{}]: ", error.code)) {
        return Err(format!(
            "expected error[{}], got {first_line:?}\n{}",
            error.code,
            streams(outcome)
        ));
    }
    if let Some(hint) = &error.hint {
        let wanted = format!("= hint: {hint}");
        if !outcome
            .stderr
            .lines()
            .any(|line| line.trim_start().starts_with(&wanted))
        {
            return Err(format!("expected the hint {hint:?}\n{}", streams(outcome)));
        }
    }
    for line in &error.lines {
        if !contains_expected(&outcome.stderr, line) {
            return Err(format!(
                "stderr does not contain {line:?}\n{}",
                streams(outcome)
            ));
        }
    }
    Ok(())
}

/// Checks the diagnostic in the `--json` object on stdout.
fn check_json_error(error: &ExpectedError, outcome: &Outcome) -> Result<(), String> {
    if !outcome.stderr.is_empty() {
        return Err(format!(
            "expected nothing on stderr with `--json`\n{}",
            streams(outcome)
        ));
    }
    let code = format!(r#""code":"{}""#, error.code);
    if !outcome.stdout.contains(&code) {
        return Err(format!(
            "stdout does not contain {code}\n{}",
            streams(outcome)
        ));
    }
    if let Some(hint) = &error.hint {
        // The hint must start with the expected text, so leave the JSON
        // string open.
        let quoted = json_string(hint);
        let open = quoted.strip_suffix('"').unwrap_or(&quoted);
        let wanted = format!(r#""hint":{open}"#);
        if !outcome.stdout.contains(&wanted) {
            return Err(format!(
                "stdout does not contain {wanted}\n{}",
                streams(outcome)
            ));
        }
    }
    for line in &error.lines {
        if !contains_expected(&outcome.stdout, line) {
            return Err(format!(
                "stdout does not contain {line:?}\n{}",
                streams(outcome)
            ));
        }
    }
    Ok(())
}

/// Whether `expected` appears in `stream`. A line that ends with a digit,
/// such as the location `case.poo:2:9`, must not continue with another
/// digit there, so it does not match `case.poo:2:91`.
fn contains_expected(stream: &str, expected: &str) -> bool {
    let ends_with_digit = expected.ends_with(|c: char| c.is_ascii_digit());
    stream.match_indices(expected).any(|(at, _)| {
        let next = stream
            .get(at + expected.len()..)
            .and_then(|rest| rest.chars().next());
        !(ends_with_digit && next.is_some_and(|c| c.is_ascii_digit()))
    })
}

/// `text` as a JSON string, escaped the way `poo.diagnostic/v1` escapes it.
fn json_string(text: &str) -> String {
    let mut out = String::from('"');
    for ch in text.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            _ if u32::from(ch) < 0x20 => {
                let _ = write!(out, "\\u{:04x}", u32::from(ch));
            }
            _ => out.push(ch),
        }
    }
    out.push('"');
    out
}

/// Rejects outcomes that never count as a pass, blessed or not.
fn check_status(outcome: &Outcome) -> Result<(), String> {
    match outcome.status.code() {
        Some(PANIC_EXIT_CODE) => Err(format!(
            "the interpreter panicked (exit code {PANIC_EXIT_CODE})\n{}",
            streams(outcome)
        )),
        Some(0 | SCRIPT_ERROR_EXIT_CODE | IO_ERROR_EXIT_CODE) => Ok(()),
        _ => Err(format!(
            "unexpected termination: {}\n{}",
            describe_status(outcome.status),
            streams(outcome)
        )),
    }
}

/// Rewrites the expectation files from the actual outcome.
///
/// A successful run writes `.stdout` and removes a stale `.error`. A failed
/// run keeps an `.error` that still matches, so hand-written hint and
/// location lines survive, and otherwise writes the code line alone; it
/// refreshes `.stdout` only when the case already has one.
fn bless_case(case: &Path, expected: &Expected, outcome: &Outcome) -> Result<(), String> {
    check_status(outcome)?;
    let stdout_path = case.with_extension("stdout");
    let error_path = case.with_extension("error");
    if outcome.status.success() {
        if error_path.exists() {
            fs::remove_file(&error_path)
                .map_err(|error| format!("cannot remove {}: {error}", error_path.display()))?;
        }
        return write_file(&stdout_path, &outcome.stdout);
    }

    let still_matches = expected.error.as_ref().is_some_and(|error| {
        outcome.status.code() == Some(error.exit_code())
            && if expected.json() {
                check_json_error(error, outcome).is_ok()
            } else {
                check_error(error, outcome).is_ok()
            }
    });
    if !still_matches {
        let code = actual_code(expected.json(), outcome)
            .ok_or_else(|| format!("found no diagnostic code\n{}", streams(outcome)))?;
        write_file(&error_path, &format!("error[{code}]\n"))?;
    }
    if stdout_path.exists() {
        write_file(&stdout_path, &outcome.stdout)?;
    }
    Ok(())
}

/// The code of the diagnostic in an outcome, such as `E0402`.
fn actual_code(json: bool, outcome: &Outcome) -> Option<String> {
    let code = if json {
        let (_, rest) = outcome.stdout.split_once(r#""code":""#)?;
        rest.split('"').next()?
    } else {
        let rest = outcome.stderr.strip_prefix("error[")?;
        rest.split(']').next()?
    };
    Some(code.to_owned())
}

fn stdout_mismatch(expected: &str, actual: &str) -> String {
    let expected_lines = output_lines(expected);
    let actual_lines = output_lines(actual);
    let line = expected_lines
        .iter()
        .zip(&actual_lines)
        .position(|(e, a)| e != a)
        .unwrap_or_else(|| expected_lines.len().min(actual_lines.len()));
    let headline = match (expected_lines.get(line), actual_lines.get(line)) {
        (None, None) => "stdout differs only in its trailing newline".to_owned(),
        (expected_line, actual_line) => format!(
            "stdout differs at line {}: expected {}, got {}",
            line + 1,
            describe_line(expected_line),
            describe_line(actual_line)
        ),
    };
    format!(
        "{headline}\n--- expected stdout\n{}\n--- actual stdout\n{}\n---",
        cap(expected),
        cap(actual)
    )
}

/// Splits output into lines; a final newline does not start an extra line.
fn output_lines(text: &str) -> Vec<&str> {
    text.strip_suffix('\n')
        .unwrap_or(text)
        .split('\n')
        .collect()
}

fn describe_line(line: Option<&&str>) -> String {
    match line {
        Some(text) => format!("{text:?}"),
        None => "<end of output>".to_owned(),
    }
}

fn streams(outcome: &Outcome) -> String {
    format!(
        "--- stdout\n{}\n--- stderr\n{}\n---",
        cap(&outcome.stdout),
        cap(&outcome.stderr)
    )
}

/// Shortens a stream for a failure report to at most [`REPORT_STREAM_LIMIT`]
/// bytes, noting how much was cut.
fn cap(text: &str) -> Cow<'_, str> {
    if text.len() <= REPORT_STREAM_LIMIT {
        return Cow::Borrowed(text);
    }
    let mut end = REPORT_STREAM_LIMIT;
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    Cow::Owned(format!(
        "{}\n[... {} more bytes truncated]",
        text.get(..end).unwrap_or_default(),
        text.len() - end
    ))
}

fn describe_status(status: ExitStatus) -> String {
    match status.code() {
        Some(code) => format!("exit code {code}"),
        None => format!("termination without exit code ({status})"),
    }
}

/// Normalizes line endings so Windows checkouts compare equal.
fn normalize(text: &str) -> String {
    text.replace("\r\n", "\n")
}

fn read_optional(path: &Path) -> Result<Option<String>, String> {
    match fs::read_to_string(path) {
        Ok(text) => Ok(Some(text)),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(format!("cannot read {}: {error}", path.display())),
    }
}

fn write_file(path: &Path, contents: &str) -> Result<(), String> {
    fs::write(path, contents).map_err(|error| format!("cannot write {}: {error}", path.display()))
}

// ---------------------------------------------------------------------------
// The harness's own rules
// ---------------------------------------------------------------------------

#[test]
fn harness_location_lines_do_not_match_longer_numbers() {
    let stderr = "error[E0203]: expected `;`\n --> tests/conformance/a/case.poo:2:91\n";
    assert!(!contains_expected(stderr, "case.poo:2:9"));
    assert!(contains_expected(stderr, "case.poo:2:91"));
    let stderr = " --> case.poo:2:9\n --> case.poo:2:91";
    assert!(contains_expected(stderr, "case.poo:2:9"));
    assert!(contains_expected("--> case.poo:12:3", "case.poo:12:3"));
    assert!(contains_expected("boom 12", "boom"));
}

#[cfg(unix)]
#[test]
fn harness_crashes_fail_even_when_ignored() {
    use std::os::unix::process::ExitStatusExt;

    let expected = Expected {
        stdout: Some(String::new()),
        error: None,
        args: Vec::new(),
        issue: Some("#135".to_owned()),
    };
    let case = Path::new("tests/conformance/area/case.poo");
    let panicked = Outcome {
        status: ExitStatus::from_raw(PANIC_EXIT_CODE << 8),
        stdout: String::new(),
        stderr: "thread 'main' panicked".to_owned(),
    };
    assert!(matches!(
        judge(case, &expected, Ok(panicked), false),
        Verdict::Failed(problem) if problem.contains("panicked")
    ));
    assert!(matches!(
        judge(case, &expected, Err("timed out after 60s and was killed".to_owned()), false),
        Verdict::Failed(problem) if problem.contains("timed out")
    ));
    let failed = Outcome {
        status: ExitStatus::from_raw(SCRIPT_ERROR_EXIT_CODE << 8),
        stdout: String::new(),
        stderr: "error[E0411]: `vec` has no method `sorted`\n".to_owned(),
    };
    assert!(matches!(
        judge(case, &expected, Ok(failed), false),
        Verdict::Known { issue, .. } if issue == "#135"
    ));
}
