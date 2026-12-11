# PooLang Roadmap

PooLang is a sandboxed scripting language for AI agents. An LLM agent writes a script, and a host program runs it with only the tools it grants, under budgets, deterministically. The run returns a value, or a diagnostic the agent can act on.

Every item below becomes a GitHub issue before work starts. Progress is tracked in the milestones [M1–M4](https://github.com/shayyz-code/poolang/milestones), not with checkboxes in this file.

## Status

Snapshot: 2026-12-11.

- **v0.1.11** is released. It is a small tree-walking interpreter with legacy syntax and is not safe for untrusted code:
  - Errors are `panic!`s caught with `catch_unwind` while the global panic hook is swapped out.
  - Deep or long input overflows the stack.
  - Scoping is dynamic, so a callee can see its caller's locals.
  - Map order is random.
  - There are no source spans, budgets or capability checks.
  v0.1 is frozen: no fixes or features.
- **v0.2** is a staged rewrite. The contract is [`docs/src/reference/language.md`](docs/src/reference/language.md). The executable spec is the conformance corpus in `tests/conformance/`. Since the cutover (#121), `main` runs the v0.2 core through `poo run`, `poo check` and the `Engine` API, and the v0.1 code is gone; the corpus cases for M3 features carry `.ignore` markers naming their issues.

## Locked Decisions

1. **Target: a sandboxed scripting language for AI agents.** Pillars:
   - Zero ambient authority: scripts reach only the tools the host grants.
   - Budgets: steps, call depth, allocation and wall-clock deadline.
   - Determinism.
   - Never panic, on any input.
   - LLM-readable diagnostics: stable code, span, hint and JSON output.
   - Rust embedding first; Python and WASM bindings and an MCP server later.
2. **Merging: rebase-merge only.** History stays linear, and every commit is a self-contained Conventional Commit that passes the checks on its own.
3. **Language: the v0.2 reference is the contract.**
   - Conventional syntax that keeps `poo` and `poof`.
   - Value semantics with copy-on-write; `mut` is deep.
   - Top-level functions that are values but not closures.
   - JSON-compatible literals.
   - A pure `std` (`math`, `json`).
   - Host tools under `tools::`.
   - Slip words such as `let` and `elif` are errors with fix hints.
   - No legacy compatibility mode.
4. **Lean v0.2 scope.** Structs, `impl` blocks and closures move to v0.3 (see [Later](#later)).
5. **Implementation: a staged rewrite.**
   - The core is built as new modules (`diag`, `syntax`, `check`, `runtime`) beside v0.1, then one cutover deletes v0.1.
   - The core crate has zero dependencies.
   - A lint wall denies `unwrap`, `expect`, `panic!`, slice indexing and `unreachable!`.
   - A randomized never-panic harness exercises the lexer, the parser and the runtime.
6. **Distribution until v0.2.0:** GitHub releases with shell and PowerShell installers. npm, Homebrew and MSI are paused, and their v0.1.11 packages remain as legacy.

Diagnostic code ranges: E01 lex, E02 parse, E03 check, E04 runtime, E05 budget, E06 capability, E07 host, E08 io/cli.

## Milestones

### M1 — Workflow reset

Goal: agent guidance, CI and docs that match the v0.2 plan.

- Point the agent guidance at the corpus and the reference (#111).
- Add the `just case` and `just bless` recipes (#112).
- Cut redundant pull-request CI jobs (#113).
- Drop the npm, Homebrew and MSI installers until v0.2 (#114).
- Remove the legacy book pages and freeze the Burmese README (#115).
- Specify the v0.2 language contract (#34).
- Rewrite this roadmap and triage the v0.1 issues (#116).

### M2 — v0.2 core

Goal: the v0.2 pipeline from source to result, with no panics, replaces v0.1.

- Diagnostics and the v0.2 lexer, with the ported never-panic harness (#117).
- The v0.2 AST and parser, with a nesting limit and slip-word hints (#118).
- Static checks before execution: names, `mut`, functions, `std` items and tool grants (#119).
- The runtime: copy-on-write values, an ordered map, the evaluator, the prelude, and the step and call-depth budgets (#120).
- Cutover (#121):
  - The `Engine` API and `poo run` / `poo check`.
  - The v0.2 corpus, with one area per reference section and `.ignore` markers for M3.
  - Deletion of v0.1.

### M3 — v0.2 language and sandbox

Goal: every rule in the reference passes its conformance cases. Each issue removes the `.ignore` markers it names.

- Operators: `%`, compound assignment, overflow, `??`, non-associative chains.
- Control flow: `break`/`continue`, and `for` over ranges, vecs and maps, with `.step` and `.rev`.
- The built-in method catalogue for str, vec, map, int, float and range.
- Annotations: `any`, `T?`, typed collections, parameter and return checks, missing return.
- `std::math`, and a dependency-free `std::json`.
- Host tools:
  - `register_tool` and grants.
  - E06 for ungranted tools and E07 for host errors.
  - JSON-only values.
  - A CLI `--tools <fixtures.json>` option that returns canned results.
- The allocation, deadline and interrupt budgets, and their CLI flags.
- `--json` output for diagnostics and run results.
- A determinism test (the corpus run twice gives identical output) and a runtime never-panic harness.
- Report non-UTF-8 CLI arguments instead of panicking (#110).
- A `SECURITY.md` threat model.

### M4 — v0.2.0 release

Goal: every documented example runs, and v0.2.0 ships.

- A doc-snippet test that runs the `poo` code blocks from the book and README.
- A user guide built from the reference and the corpus.
- `poo --prompt`, which prints a "PooLang for LLMs" cheat sheet.
- A README rewrite. The owner updates `README.mm.md`.
- More agent use-case examples and a Rust embedding example (#76). The cutover replaced `examples/app.poo` with short v0.2 scripts and removed the donut animation, which v0.2 cannot run without a clock.
- Platform code signing, and a decision on re-enabling the npm and Homebrew channels.
- The 0.2.0 version bump. The owner tags the release.

## Later

Not scheduled; each needs a `language-change` or design issue first.

- Structs, `impl` blocks and methods on user types.
- Closures and anonymous functions, and function type annotations.
- String interpolation, recoverable errors, destructuring, labelled loops, and non-`str` map keys.
- `std::time` and `std::rand` (until then, hosts expose them as tools).
- A static type checker beyond the v0.2 checks.
- An MCP server, Python (PyO3) bindings, and JavaScript/WASM bindings.
- A Tree-sitter grammar, a language server, and editor extensions.
- Package and module loading.

## Out of Scope

LLVM or native compilation, an async runtime, an HTTP/web framework, databases, gRPC or microservices, and garbage-collector work. PooLang is a sandbox: the host provides I/O through granted tools, so these belong to the host.

## History

- **2026-07 (original roadmap):**
  - Governance baseline (`main`, branch protection, issue-first PRs).
  - rustfmt, Clippy and `cargo test` enforced in CI.
  - mdBook output separated from sources.
  - README reconciled and Burmese translation added.
  - Lexer and parser error baselines.
  - A hardened release pipeline, and dependency and supply-chain policy.
- **2026-10-14:**
  - Retargeted to the agent sandbox.
  - P0 agentic development setup (#23–#29).
  - P1 product repositioning (#30–#33).
  - P2 safety net (#78–#89): split specs, conformance corpus harness, and characterization of v0.1.
- **2026-12-11:**
  - An audit found v0.1's architecture blocks every pillar, so the in-place refactor and the 41 v0.1 bug fixes (old P3/P4) were dropped in favour of the staged rewrite.
  - Value semantics and the lean v0.2 scope were chosen.
  - P3–P7 were replaced by M1–M4.
