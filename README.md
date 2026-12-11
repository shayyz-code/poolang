<p align="center">
  <img width="500" height="281" alt="PooLang banner" src="https://github.com/user-attachments/assets/70181432-f458-4949-beb2-51e6e9eb8549" />
</p>

<h1 align="center">PooLang</h1>

<p align="center">
  <a href="https://www.rust-lang.org">
    <img src="https://img.shields.io/badge/Rust-stable-orange.svg?style=for-the-badge&logo=rust" alt="Rust stable" />
  </a>
  <a href="https://github.com/shayyz-code/poolang/releases/tag/v0.1.11">
    <img src="https://img.shields.io/badge/release-v0.1.11-blue.svg?style=for-the-badge" alt="Release v0.1.11" />
  </a>
  <a href="LICENSE">
    <img src="https://img.shields.io/badge/license-MIT-blue.svg?style=for-the-badge" alt="MIT License" />
  </a>
</p>

<p align="center">
  <a href="https://github.com/shayyz-code/poolang#readme">English</a> |
  <a href="https://github.com/shayyz-code/poolang/blob/main/README.mm.md">မြန်မာ</a>
</p>

PooLang is a sandboxed scripting language for AI agents: an LLM agent writes a
PooLang script, and a host program runs it safely. A script can call only the
tools the host grants, runs within budgets the host sets, and reports errors as
diagnostics the agent can read and fix.
The name **Poo (ပူး)** comes from the Burmese word for guinea pig.

> [!IMPORTANT]
> **Status:** `main` runs the v0.2 core: the `poo run` and `poo check`
> commands and the Rust `Engine` API. Methods, `std`, host tools, the
> allocation and deadline budgets and JSON output are being added before the
> v0.2.0 release. The released v0.1.11 binary still runs the legacy syntax.
> See the [roadmap (TODO.md)](https://github.com/shayyz-code/poolang/blob/main/TODO.md)
> and [milestones](https://github.com/shayyz-code/poolang/milestones).

## Why PooLang

Agents increasingly solve tasks by writing code, and a host has to run code it
did not write and cannot fully trust. General-purpose languages start with
access to files, the network, and the clock, and then have to be locked down.
PooLang is built the other way around:

- **Zero ambient authority.** A script has no file, network, clock or process
  access. It can call only the tools the host grants, and a script that names
  any other tool is rejected before it runs.
- **Budgets.** The host limits steps and call depth, so a runaway loop ends
  with an error instead of stalling the agent. Memory and wall-clock budgets
  are planned (#136).
- **Determinism.** The same script with the same inputs and tool results gives
  the same output, so runs can be replayed and tested.
- **Never panics.** Every input ends in a value or a typed diagnostic, never a
  crash of the host.
- **Diagnostics an LLM can act on.** Each error carries a stable code, a source
  span and a fix hint, so the agent can repair its own script. JSON output
  from the CLI is planned (#137).

The first host interface is the Rust embedding API. Python and WASM bindings
and an MCP server will follow later.

## Project Status

| Track | Availability | Purpose |
| --- | --- | --- |
| v0.1.11 | Released, legacy | Small tree-walking interpreter with the legacy syntax; no sandbox controls |
| v0.2 core | On `main` | Conventional syntax, static checks, tool grants, step and call-depth budgets, deterministic execution, diagnostics with codes, spans and hints, the `Engine` API, and `poo run`/`poo check` |
| v0.2.0 | In progress | Built-in methods, `std::math` and `std::json`, host tools, allocation and deadline budgets, and JSON output |
| Later | Not scheduled | Structs, closures, Python and WASM bindings, MCP server, and editor support |

v0.2 has no compatibility mode for the v0.1 syntax; the language reference
lists the [changes from v0.1](docs/src/reference/language.md#13-changes-from-v01).

## The Language

```text
use tools::search;            // a host-granted tool
poo limit = 10;
poo mut hits: vec[str] = [];
for doc in search("rust sandbox", limit) {
    if doc["score"] >= 0.5 && doc["title"] != "" { hits.push(doc["title"]); }
}
println(hits.len());
```

`search` exists only if the host grants it as a tool. Without that grant, the
script is rejected before it runs with a capability (E06) diagnostic. This
example also needs host tools (#135) and `vec` methods (#130), which are not
implemented yet; the [examples](#examples) run today.

The [language reference](docs/src/reference/language.md) is the contract:
values with copy-on-write value semantics, `mut` bindings, functions declared
with `poof`, JSON-compatible literals, maps, ranges, `??`, the prelude
(`print`, `println`, `type_of`, `fail`), tools, diagnostics and budgets.

## Installation

Releases are published on GitHub for macOS, Linux, and Windows, with shell and
PowerShell installers. The latest release is v0.1.11, which runs the legacy
syntax and has no `run` or `check` commands; build from source to use the
v0.2 core described here. The v0.1.11 Homebrew formula (`shayyz-code/tap/poo`),
npm package (`@shayyz-code/poo`) and MSI installer remain available but are
legacy: these channels are paused until v0.2.0 and will not receive updates.

### Linux or macOS installer

```bash
curl --proto '=https' --tlsv1.2 -LsSf https://github.com/shayyz-code/poolang/releases/latest/download/poo-installer.sh | sh
```

### Windows PowerShell installer

```powershell
powershell -ExecutionPolicy Bypass -c "irm https://github.com/shayyz-code/poolang/releases/latest/download/poo-installer.ps1 | iex"
```

### Build from source

Install a stable Rust toolchain, then run:

```bash
git clone https://github.com/shayyz-code/poolang.git
cd poolang
cargo install --path .
```

## Running Programs

```text
poo run <file> [options]     Check and run a script
poo check <file> [options]   Check a script without running it
poo --help                   Show the usage
poo --version                Show the version

Options:
  --max-steps <N>       Stop the run after N steps (default 1000000)
  --max-depth <N>       Allow at most N nested function calls (default 128,
                        at most 1024)
```

`poo run` checks the whole script first, so nothing runs if it has a syntax or
check error. Output from `print` and `println` streams to stdout. If the
script returns a value other than `null` at the top level, `Result: <value>`
follows on its own line. A diagnostic goes to stderr:

```text
error[E0303]: cannot assign to `total`: it is not declared `mut`
 --> script.poo:2:1
  |
2 | total = 3;
  | ^^^^^
  = hint: declare it as `poo mut total = ...`
```

The exit code is 0 on success, 1 for a diagnostic about the script (E01 to
E07), and 2 for an I/O or usage problem (E08), such as output that cannot be
written (E0807). A closed pipe, as when the output goes to `head`, stops the
output quietly. `--allow`, `--tools`,
`--max-alloc`, `--deadline-ms` and `--json` are reserved for host tools
(#135), the allocation and deadline budgets (#136) and JSON output (#137);
until those land they are rejected with E0804.

From a repository checkout:

```bash
cargo run -- run examples/orders_report.poo
```

## Embedding

```rust
use poo::Engine;

let source = "println(\"hello\"); return [1, 2];";
let engine = Engine::new().with_max_steps(100_000).with_max_depth(32);
match engine.run(source) {
    Ok(run) => println!("{}Result: {}", run.output, run.result),
    Err(error) => {
        print!("{}", error.output);
        eprintln!("{}", error.diagnostic.render(source, "script.poo"));
    }
}
```

`Engine::run` keeps what the script printed before an error: a `RunError`
holds that output with the `Diagnostic`, displays as the diagnostic and
converts into it. `Engine::check` checks a script without running it, and
`Engine::run_with_sink` streams the output to an `OutputSink` as the script
prints it. Every failure is a `Diagnostic` with a code, a span, a hint and a
JSON form (`to_json`). A call depth above 1024 (`poo::runtime::MAX_CALL_DEPTH`)
counts as 1024.

`Engine::grant("tools::search")` grants the host tool at that full path, and
`Engine::with_grants` replaces the grants. Host tools cannot be called yet
(#135): a grant only lets a script pass the checks, and a run that reaches the
tool stops with E0601.

The result in a `RunOutput` is a `Value`, which shares its storage through `Rc`
and is not `Send`. A host that moves results across threads, such as an async
host, converts the value first, for example with `to_string()` (#150).

## Examples

`examples/` holds short agent-style scripts that run with the current core:

- `orders_report.poo` totals the billable orders per customer.
- `tool_call_guard.poo` checks a proposed tool call, fills in defaults and
  clamps the limit.
- `retry_backoff.poo` plans retries with exponential backoff within a budget.
- `dedupe_events.poo` drops repeated webhook deliveries and counts events by
  type.

```bash
cargo run -- run examples/retry_backoff.poo
```

## Releases and CI

SemVer tags drive the cargo-dist `Release` workflow. The current configuration
produces checksummed archives for Apple Silicon and Intel macOS, ARM64 and
x86-64 Linux, and x86-64 Windows, plus shell and PowerShell installers, all
attached to the GitHub release.

Pull requests run:

- The issue-link policy check.
- A commit policy check: Conventional Commit headers, plus Cargo check and
  tests on each commit before the head.
- Rustfmt, Cargo check, strict Clippy, and the complete Cargo test suite on
  Ubuntu (`just check-fast`) for the head commit.
- The mdBook build.
- A check that the generated release workflow matches `dist-workspace.toml`,
  when the release configuration changes.
- `cargo deny check` for the dependency policy, when `Cargo.toml`,
  `Cargo.lock` or `deny.toml` change. It also runs weekly.

Pushes to `main` rebuild and deploy the project site, including its link check.
Platform release builds run for version tags, not for pull requests.

## Development

```bash
just setup       # enable the commit-msg hook (once per clone)
just check-fast  # formatting, compilation, Clippy, and tests
just check       # every check required before review
just case scope/ # conformance cases whose name contains the filter
just fuzz        # never-panic harness for the lexer, parser and runtime (optional seed)
```

`just check` also builds the mdBook documentation, verifies the
generated release workflow, and runs `cargo deny check`. Required tools and
versions are listed in [CONTRIBUTING.md](CONTRIBUTING.md).

Core Rust code lives in `src/`. The language contract is
`docs/src/reference/language.md`, and the executable specification is the
conformance corpus in `tests/conformance/`. Sample programs live in
`examples/`, and documentation sources in `docs/src/`. Generated `docs/book/` and `public/` output is not
tracked.

Every change starts with a GitHub issue and a branch from `main`. Pull requests
must remain small, contain exactly one closing issue reference, and are
rebase-merged only. Every commit lands on `main` as written, so each one must be
a self-contained Conventional Commit that passes `just check`. See
[CONTRIBUTING.md](CONTRIBUTING.md).

## License

PooLang is licensed under the [MIT License](LICENSE).

<p align="center">Hand-crafted by <a href="https://github.com/shayyz-code"><b>Shayy</b></a></p>
