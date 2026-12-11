# Repository Guidelines

PooLang is a sandboxed scripting language for AI agents. An LLM writes a script and a host runs it with only the tools the host grants, under budgets, deterministically. The run ends in a value or in a diagnostic the model can act on. The crate is Rust 2024 and has no third-party dependencies.

## Sources of truth

When these disagree, the earlier one wins and the later one has the bug:

1. `docs/src/reference/language.md`: the v0.2 language contract. To change the language, update this page first, through a `language-change` issue.
2. `tests/conformance/`: the executable spec. Each case is a `.poo` program with its expected output or error (see its `README.md`).
3. The code in `src/`.

`TODO.md` holds the roadmap; the GitHub milestones M1–M4 track it.

## Project Structure

v0.2 is a staged rewrite of the v0.1 interpreter:

- The v0.2 core lands in milestone M2 as `src/diag.rs` (spans, diagnostics, the code catalogue), `src/syntax/` (lexer, AST, parser), `src/check/` (static checks) and `src/runtime/` (values, evaluator, budgets).
- The v0.1 interpreter (`src/lexer.rs`, `src/parser.rs`, `src/interpreter.rs`, `src/type_inference.rs`, `src/visitor.rs`, `src/errors.rs`, `src/ast.rs`) and `tests/language_specs/` are deleted at the cutover (#121). Do not fix or extend them.
- `src/lib.rs` is the embedding API, and `src/main.rs` is the `poo` CLI.
- Tests: `tests/conformance/` runs the `poo` binary on every case. Other `tests/*.rs` files are Rust specs named `spec_<component>_<behavior>`.
- `docs/src/` holds the book sources (`docs/book/` is generated output), `examples/` holds sample programs, and `dist-workspace.toml` configures releases.

## Testing

Write the failing test first. Cover the success path and every relevant failure path.

- **Language behaviour:** add a conformance case, `tests/conformance/<area>/<case>.poo`, plus a `.stdout` or `.error` file. Mark behaviour that is specified but not implemented with a `.ignore` file naming its tracking issue. Until the cutover, the corpus runs the v0.1 binary, so the new v0.2 modules are specified with Rust specs in `tests/*.rs`.
- **Embedding API and modules:** Rust specs in `tests/*.rs`.
- **Failures** are typed diagnostics with a code, a span and a hint, written for an LLM reader. They are never panics. v0.2 modules deny `unwrap`, `expect`, `panic!`, slice indexing and `unreachable!`.

## Commands

- `just check-fast` runs the format check, `cargo check --all-targets`, Clippy with `-D warnings` and `cargo test`. Use it while iterating.
- `just check` adds the book build, `dist generate --check` and `cargo deny check`. It must pass before review.
- `just case <filter>` runs the conformance cases whose name contains the filter. `just bless <filter>` rewrites their expected files; review the diff before committing.
- `just setup` enables the commit-msg hook (once per clone).
- `cargo run -- <file.poo>` runs a script.

## Issues, Commits & Pull Requests

- Every change starts from an existing issue. One PR addresses one issue and one concern. Branch from a fresh `origin/main` as `<type>/<issue>-<slug>`.
- Issues labelled `language-change` need an agreed plan and an updated language reference before any code is written.
- PRs are rebase-merged, so every commit lands on `main` exactly as written. Each commit must be a self-contained, imperative Conventional Commit with a header of at most 72 characters (`feat: add ranges`, `fix(parser): report missing delimiter`), and must pass `just check` on its own. CI lints each message and builds and tests each commit.
- Fold review fixes into the commit they belong to: `git commit --fixup <sha>`, then `GIT_SEQUENCE_EDITOR=: git rebase -i --autosquash origin/main`. Update only your own branch, with `git push --force-with-lease`, and keep it up to date with `main`.
- The PR body follows `.github/pull_request_template.md`: exactly one `Closes #N`, the verification you ran, and the documentation impact.
- User-visible changes update `docs/src/` and `README.md`. `README.mm.md` (Burmese) is frozen until v0.2.0.

## Never, Unless the Owner Explicitly Asks

- Merge PRs, push to `main`, force-push without a lease, create or push tags, run releases, or publish crates.
- Edit `docs/book/`, which is generated, or `.github/workflows/v-release.yml`. To change the release workflow, change `dist-workspace.toml`, run `dist generate --mode=ci`, and follow `RELEASING.md`.
- Add a dependency to the core crate (see `DEPENDENCY_POLICY.md`).
