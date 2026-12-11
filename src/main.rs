//! The `poo` command line: checks and runs PooLang scripts with the v0.2
//! engine (§11 of `docs/src/reference/language.md`).
//!
//! `poo run <file>` streams the script's output to stdout and, if the
//! script returns a value other than `null`, prints `Result: <display
//! form>` on its own line. `poo check <file>` checks the script without
//! running it. A diagnostic goes to stderr in its human form. The exit code
//! is 0 on success, 1 for a diagnostic about the script (E01 to E07) and 2
//! for an I/O or usage problem (E08).

// The same lint wall as the library: the CLI reports problems as
// diagnostics and never panics.
#![deny(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::string_slice,
    clippy::todo,
    clippy::unimplemented,
    clippy::unreachable
)]

use poo::diag::{Kind, codes};
use poo::runtime::MAX_CALL_DEPTH;
use poo::{Diagnostic, Engine, OutputSink, Value};
use std::ffi::{OsStr, OsString};
use std::fs;
use std::io::{self, Read, Write};
use std::path::PathBuf;
use std::process::ExitCode;

const USAGE: &str = "\
poo runs PooLang scripts in a sandbox.

Usage:
  poo run <file> [options]     Check and run a script
  poo check <file> [options]   Check a script without running it
  poo --help                   Show this help
  poo --version                Show the version

Options:
  --max-steps <N>       Stop the run after N steps (default 1000000)
  --max-depth <N>       Allow at most N nested function calls (default 128,
                        at most 1024)

  These options are planned and rejected for now:
  --allow <tool>        Grant a host tool such as tools::search (#135)
  --tools <file>        Load tool results from a JSON file (#135)
  --max-alloc <bytes>   Limit the bytes a run allocates (#136)
  --deadline-ms <N>     Stop the run after N milliseconds (#136)
  --json                Print the result as one JSON object (#137)

`poo check` accepts the same options; the budgets do not affect it.

Output from print and println goes to stdout. If the script returns a value
other than null, `Result: <value>` follows on its own line. A diagnostic goes
to stderr.

Exit codes: 0 on success, 1 for a diagnostic about the script (E01-E07),
2 for an I/O or usage problem (E08).
";

/// The largest source a script may have: spans are `u32` byte offsets.
const MAX_SOURCE_BYTES: u64 = u32::MAX as u64 - 1;

fn main() -> ExitCode {
    let args: Vec<OsString> = std::env::args_os().skip(1).collect();
    match parse_args(&args) {
        Ok(Command::Help) => print_stdout(USAGE),
        Ok(Command::Version) => print_stdout(&format!("poo {}\n", env!("CARGO_PKG_VERSION"))),
        Ok(Command::Run(invocation)) => run(&invocation, Mode::Run),
        Ok(Command::Check(invocation)) => run(&invocation, Mode::Check),
        Err(error) => report(&error, "", ""),
    }
}

enum Command {
    Help,
    Version,
    Run(Invocation),
    Check(Invocation),
}

#[derive(Clone, Copy)]
enum Mode {
    Run,
    Check,
}

/// A script and the engine to check or run it with.
struct Invocation {
    file: PathBuf,
    engine: Engine,
}

/// Flags that later issues implement. The CLI accepts their syntax but
/// rejects them until then.
const PLANNED_FLAGS: &[(&str, &str)] = &[
    ("--allow", "#135"),
    ("--tools", "#135"),
    ("--max-alloc", "#136"),
    ("--deadline-ms", "#136"),
    ("--json", "#137"),
];

fn parse_args(args: &[OsString]) -> Result<Command, Diagnostic> {
    let Some((command, rest)) = args.split_first() else {
        return Err(usage_error(
            "missing command",
            "run a script with `poo run <file>`, or see `poo --help`",
        ));
    };
    let command = utf8_arg(command)?;
    let mode = match command {
        "run" => Mode::Run,
        "check" => Mode::Check,
        "--help" | "-h" | "help" => return Ok(Command::Help),
        "--version" | "-V" => return Ok(Command::Version),
        _ if command.ends_with(".poo") => {
            return Err(usage_error(
                format!("unknown command `{command}`"),
                format!("to run the script, write `poo run {command}`"),
            ));
        }
        _ => {
            return Err(usage_error(
                format!("unknown command `{command}`"),
                "the commands are `run` and `check`; see `poo --help`",
            ));
        }
    };

    let mut file: Option<PathBuf> = None;
    let mut engine = Engine::new();
    let mut seen: Vec<&str> = Vec::new();
    let mut rest = rest.iter();
    let mut only_files = false;
    while let Some(arg) = rest.next() {
        let is_flag = !only_files && arg.as_encoded_bytes().starts_with(b"-");
        if !is_flag {
            if let Some(first) = &file {
                return Err(usage_error(
                    format!(
                        "unexpected argument `{}` after the script `{}`",
                        arg.to_string_lossy(),
                        first.display()
                    ),
                    "give one script; scripts take no arguments, so pass data through a tool",
                ));
            }
            file = Some(PathBuf::from(arg));
            continue;
        }
        let text = utf8_arg(arg)?;
        if text == "--" {
            only_files = true;
            continue;
        }
        if text == "--help" || text == "-h" {
            return Ok(Command::Help);
        }
        let (flag, inline_value) = match text.split_once('=') {
            Some((flag, value)) => (flag, Some(value)),
            None => (text, None),
        };
        if let Some(&(name, issue)) = PLANNED_FLAGS.iter().find(|(name, _)| *name == flag) {
            return Err(usage_error(
                format!("the `{name}` option is not available yet"),
                format!("remove `{name}`: it is not available yet ({issue})"),
            ));
        }
        // The name, the largest value and an example value.
        let (name, max, example) = match flag {
            "--max-steps" => ("--max-steps", u64::MAX, 1000),
            "--max-depth" => ("--max-depth", u64::from(MAX_CALL_DEPTH), 256),
            _ => {
                return Err(usage_error(
                    format!("unknown option `{text}`"),
                    "the options are `--max-steps <N>` and `--max-depth <N>`; see `poo --help`",
                ));
            }
        };
        if seen.contains(&name) {
            return Err(usage_error(
                format!("`{name}` is given more than once"),
                format!("give `{name}` once"),
            ));
        }
        seen.push(name);
        let value = match inline_value {
            Some(value) => value,
            None => match rest.next() {
                Some(value) => utf8_arg(value)?,
                None => {
                    return Err(usage_error(
                        format!("`{name}` needs a value"),
                        format!("write a whole number after it, such as `{name} {example}`"),
                    ));
                }
            },
        };
        let number = parse_count(name, value, max, example)?;
        engine = match name {
            "--max-steps" => engine.with_max_steps(number),
            _ => engine.with_max_depth(u32::try_from(number).unwrap_or(u32::MAX)),
        };
    }

    let Some(file) = file else {
        return Err(usage_error(
            format!("`poo {command}` needs a script"),
            format!("write `poo {command} <file>`, such as `poo {command} script.poo`"),
        ));
    };
    let invocation = Invocation { file, engine };
    Ok(match mode {
        Mode::Run => Command::Run(invocation),
        Mode::Check => Command::Check(invocation),
    })
}

/// The argument as text, or E0804 if it is not valid UTF-8.
fn utf8_arg(arg: &OsStr) -> Result<&str, Diagnostic> {
    arg.to_str().ok_or_else(|| {
        usage_error(
            format!(
                "the argument `{}` is not valid UTF-8",
                arg.to_string_lossy()
            ),
            "pass commands and options as UTF-8 text",
        )
    })
}

/// A whole number from 0 to `max` for the option `name`. The hint names
/// `max` when it is a real limit and suggests `example`.
fn parse_count(name: &str, value: &str, max: u64, example: u64) -> Result<u64, Diagnostic> {
    let parsed = if !value.is_empty() && value.bytes().all(|byte| byte.is_ascii_digit()) {
        value.parse::<u64>().ok().filter(|number| *number <= max)
    } else {
        None
    };
    parsed.ok_or_else(|| {
        let hint = if max == u64::MAX {
            format!("write a whole number such as `{name} {example}`")
        } else {
            format!("write a whole number up to {max}, such as `{name} {example}`")
        };
        usage_error(
            format!("`{name}` needs a whole number from 0 to {max}, got `{value}`"),
            hint,
        )
    })
}

fn usage_error(message: impl Into<String>, hint: impl Into<String>) -> Diagnostic {
    Diagnostic::new(codes::BAD_USAGE, message).with_hint(hint)
}

/// Reads the script, then checks it or checks and runs it.
fn run(invocation: &Invocation, mode: Mode) -> ExitCode {
    let path = invocation.file.display().to_string();
    let src = match read_source(invocation) {
        Ok(src) => src,
        Err(error) => return report(&error, "", &path),
    };
    match mode {
        Mode::Check => match invocation.engine.check(&src) {
            Ok(()) => ExitCode::SUCCESS,
            Err(error) => report(&error, &src, &path),
        },
        Mode::Run => {
            let mut stdout = Stdout::new();
            let script_error = match invocation.engine.run_with_sink(&src, &mut stdout) {
                Ok(value) => {
                    if !matches!(value, Value::Null) {
                        if !stdout.at_line_start {
                            stdout.write("\n");
                        }
                        stdout.write(&format!("Result: {value}\n"));
                    }
                    None
                }
                Err(error) => Some(error),
            };
            // Both are reported, the script's diagnostic first; the exit
            // code is that of the last one.
            let output_error = stdout.finish();
            let mut exit = ExitCode::SUCCESS;
            for error in [script_error, output_error].iter().flatten() {
                exit = report(error, &src, &path);
            }
            exit
        }
    }
}

/// The script's text: E0802 if the file cannot be read, E0801 if it is too
/// large and E0803 if it is not UTF-8.
///
/// The length of a regular file is checked before it is read. A FIFO or a
/// device has no length, so the read itself stops one byte past the limit.
fn read_source(invocation: &Invocation) -> Result<String, Diagnostic> {
    let path = invocation.file.display();
    let unreadable = |error: io::Error| {
        Diagnostic::new(
            codes::UNREADABLE_FILE,
            format!("cannot read the script `{path}`: {error}"),
        )
        .with_hint("check the path; a relative path starts from the current directory")
    };
    let metadata = fs::metadata(&invocation.file).map_err(unreadable)?;
    if metadata.is_dir() {
        return Err(Diagnostic::new(
            codes::UNREADABLE_FILE,
            format!("cannot read the script `{path}`: it is a directory"),
        )
        .with_hint("give the path of a `.poo` file"));
    }
    if metadata.len() > MAX_SOURCE_BYTES {
        return Err(too_large(Some(metadata.len())));
    }
    let mut bytes = Vec::new();
    fs::File::open(&invocation.file)
        .and_then(|file| file.take(MAX_SOURCE_BYTES + 1).read_to_end(&mut bytes))
        .map_err(unreadable)?;
    if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > MAX_SOURCE_BYTES {
        return Err(too_large(None));
    }
    String::from_utf8(bytes).map_err(|error| {
        let valid = error.utf8_error().valid_up_to();
        let bytes = error.as_bytes();
        let before = bytes.get(..valid).unwrap_or_default();
        let line = before.iter().filter(|&&byte| byte == b'\n').count() + 1;
        let line_start = before
            .iter()
            .rposition(|&byte| byte == b'\n')
            .map_or(0, |at| at + 1);
        let column = String::from_utf8_lossy(before.get(line_start..).unwrap_or_default())
            .chars()
            .count()
            + 1;
        let byte = bytes.get(valid).copied().unwrap_or_default();
        Diagnostic::new(
            codes::INVALID_UTF8,
            format!(
                "the script `{path}` is not valid UTF-8: byte 0x{byte:02x} at line {line}, column {column}"
            ),
        )
        .with_hint("save the script as UTF-8 text")
    })
}

/// E0801 for a source of `len` bytes, or of an unknown length past the
/// limit when it was read from a FIFO or a device.
fn too_large(len: Option<u64>) -> Diagnostic {
    let message = match len {
        Some(len) => format!(
            "the source is {len} bytes, more than the {MAX_SOURCE_BYTES} bytes a script may have"
        ),
        None => format!("the source is more than the {MAX_SOURCE_BYTES} bytes a script may have"),
    };
    Diagnostic::new(codes::SOURCE_TOO_LARGE, message)
        .with_hint("split the work into smaller scripts")
}

/// Writes `error` to stderr and returns its exit code: 2 for E08 (I/O and
/// usage), 1 otherwise.
fn report(error: &Diagnostic, src: &str, path: &str) -> ExitCode {
    let mut stderr = io::stderr().lock();
    let _ = writeln!(stderr, "{}", error.render(src, path));
    let _ = stderr.flush();
    if error.kind() == Kind::Io {
        ExitCode::from(2)
    } else {
        ExitCode::from(1)
    }
}

fn print_stdout(text: &str) -> ExitCode {
    let mut stdout = Stdout::new();
    stdout.write(text);
    match stdout.finish() {
        Some(error) => report(&error, "", ""),
        None => ExitCode::SUCCESS,
    }
}

/// Streams the script's output to stdout as it is printed.
///
/// The first write error stops the output, while the script runs on and
/// its diagnostic or result is still reported. A closed pipe, as when the
/// output goes to `head`, stops it quietly; any other error, such as a full
/// disk, is reported as E0807 by [`finish`](Stdout::finish).
struct Stdout {
    out: io::StdoutLock<'static>,
    /// Whether nothing has been written yet or the last text ended a line.
    at_line_start: bool,
    /// Whether the reader closed the pipe.
    closed: bool,
    /// The first write error other than a closed pipe.
    failed: Option<io::Error>,
}

impl Stdout {
    fn new() -> Stdout {
        Stdout {
            out: io::stdout().lock(),
            at_line_start: true,
            closed: false,
            failed: None,
        }
    }

    fn stopped(&self) -> bool {
        self.closed || self.failed.is_some()
    }

    fn record(&mut self, result: io::Result<()>) {
        match result {
            Ok(()) => {}
            Err(error) if error.kind() == io::ErrorKind::BrokenPipe => self.closed = true,
            Err(error) => self.failed = Some(error),
        }
    }

    /// Flushes the output and returns E0807 if it could not all be written
    /// for a reason other than a closed pipe.
    fn finish(mut self) -> Option<Diagnostic> {
        if !self.stopped() {
            let flushed = self.out.flush();
            self.record(flushed);
        }
        self.failed.map(|error| {
            Diagnostic::new(
                codes::OUTPUT_FAILED,
                format!("cannot write the output to stdout: {error}"),
            )
            .with_hint(
                "send stdout somewhere that can take the output, such as a file on a disk \
                 with free space, and run the script again",
            )
        })
    }
}

impl OutputSink for Stdout {
    fn write(&mut self, text: &str) {
        if self.stopped() {
            return;
        }
        if let Some(last) = text.chars().last() {
            self.at_line_start = last == '\n';
        }
        let written = self.out.write_all(text.as_bytes());
        self.record(written);
    }
}
