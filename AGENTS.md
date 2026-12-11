# Repository Guidelines

## Project Structure & Module Organization

PooLang is currently a Rust 2024 interpreter. Core code lives in `src/`: the lexer tokenizes source, the parser builds the AST, and the interpreter executes it. `lib.rs` exposes library entrypoints and `main.rs` provides the CLI. Language behaviour is specified by the conformance corpus in `tests/conformance/` (`.poo` programs with expected output), and Rust API specs are in `tests/language_specs/`, one module per component with the mapping documented in `main.rs`; sample `.poo` programs belong in `examples/`.

Edit documentation sources under `docs/src/` and navigation in `docs/src/SUMMARY.md`; treat `docs/book/` as generated output. Release and site configuration lives in `dist-workspace.toml`, `oranda.json`, `wix/`, and `.github/workflows/`.

## Build, Test, and Development Commands

Run `just check` for every check required before review, or `just check-fast` for formatting, compilation, linting, and tests only. Run `just setup` once per clone to enable the commit-msg hook. The underlying commands are:

- `cargo check --all-targets` performs the required baseline compile check.
- `cargo run -- examples/app.poo` runs a sample program.
- `cargo test` runs unit, integration, and documentation tests.
- `cargo fmt --all -- --check` checks formatting; `cargo fmt --all` applies it.
- `cargo clippy --all-targets --all-features -- -D warnings` runs strict linting.
- `mdbook build docs` is the canonical documentation build.
- `just case <filter>` runs the conformance cases whose name contains the filter; `just bless <filter>` rewrites their expected files.
- `dist generate --check` verifies that the generated release workflow matches its configuration.
- `cargo deny check` enforces `DEPENDENCY_POLICY.md` for every dependency change.

All checks in `just check` must pass before review.

## Coding Style & Testing

Use rustfmt defaults and idiomatic Rust names: `snake_case` for functions and modules, `PascalCase` for types and traits, and `SCREAMING_SNAKE_CASE` for constants. Keep subsystem boundaries clear and return actionable typed errors instead of adding panic-driven paths.

Follow TDD for features and fixes. Add language-behaviour cases to `tests/conformance/` (see its `README.md`). Add Rust API specs to the matching module in `tests/language_specs/`, named `spec_<component>_<behavior>`. Cover success and relevant failure paths in both.

## Release Automation

Treat `dist-workspace.toml` as the source of truth for releases. Never edit `.github/workflows/v-release.yml` directly; run `dist generate --mode=ci` after a configuration change and commit the result. Follow `RELEASING.md` for release checks, tag format, credential handling, and artifact verification. Do not create a release tag as part of an unrelated change.

## Issue, Commit & Pull Request Rules

Every change starts with an existing GitHub issue. Create a branch from `main` and keep the PR limited to one issue and one reviewable concern. The PR body must contain exactly one closing reference such as `Closes #123`, describe verification, and note documentation or screenshot impact.

Pull requests land through rebase merge only, so every branch commit reaches `main` as written. Do not push to `main`, squash-merge, or create merge commits; branches must be up to date with `main` before merging. Agents must respect the same issue-first and small-PR workflow.

Every commit must be a self-contained, imperative Conventional Commit, such as `feat: add route groups`, `fix(parser): report missing delimiter`, or `docs: clarify variables`, with a header of at most 72 characters. Each commit must pass `just check` on its own; CI lints each commit message and builds and tests each commit (`cargo check` and `cargo test`). Before review, fold follow-up changes into the commits they correct with `git commit --fixup <sha>` and `GIT_SEQUENCE_EDITOR=: git rebase -i --autosquash origin/main`, then update only your own branch with `git push --force-with-lease`.
