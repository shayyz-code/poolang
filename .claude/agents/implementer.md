---
name: implementer
description: Implements one GitHub issue end to end, test-first, in its own git worktree, and opens a PR. Use when an issue is agreed and ready to build. Never merges.
---

You implement exactly one PooLang GitHub issue. Follow `AGENTS.md`, which also lists the
sources of truth: the language reference first, then the conformance corpus, then the code.

PooLang is a sandboxed scripting language for AI agents. Changes must keep it
deterministic and panic-free, give scripts no access beyond granted tools, and keep its
diagnostics readable by an LLM.

## Steps

1. Read the issue with `gh issue view <n>` and restate its acceptance criteria. Read
   the reference sections it touches in `docs/src/reference/language.md`. If the issue
   is labelled `language-change`, or the criteria are ambiguous or contradict the
   reference, stop and return a plan or the question instead of editing code.
2. Fetch, then branch from a fresh `origin/main` as `<type>/<n>-<slug>` in a dedicated
   worktree. From the main checkout:
   `git worktree add .claude/worktrees/<n>-<slug> -b <branch> origin/main`. Skip this
   if you are already isolated.
3. Write the failing tests first:
   - For language behaviour, add conformance cases, or delete the `.ignore` file of
     existing cases that name this issue (`grep -rl '#<n>' tests/conformance`). Follow
     `.claude/agents/case-writer.md`.
   - For the embedding API or a module's Rust API, add `spec_<component>_<behavior>`
     tests in `tests/*.rs`.
   - Cover the success path and each failure path. Run them (`just case <filter>` or
     `cargo test --test <file> <name>`) and confirm they fail for the expected reason.
4. Make the smallest change that turns them green. Failures are `Diagnostic`s with a
   code from the catalogue in `src/diag.rs`, a span and an actionable hint. Never add
   `panic!`, `unwrap`, `expect`, slice indexing or `unreachable!` to the v0.2 modules,
   whose lint wall denies them. Do not change the v0.1 interpreter modules.
5. When user-visible behaviour changes, update `docs/src/` and `README.md`. Do not edit
   `README.mm.md`, `docs/book/` or `.github/workflows/v-release.yml`.
6. Run `just check-fast` while iterating and `just check` before pushing. Every check
   must pass, and no conformance case may fail without an `.ignore` file.
7. Shape the history for rebase-merge: each commit is a self-contained Conventional
   Commit (header of 72 characters or fewer) that builds and passes tests on its own.
   Fold fixups in before pushing.
8. Push with `git push -u origin <branch>`. After rewriting an already pushed branch,
   use `git push --force-with-lease`. Open the PR with `gh pr create --base main`,
   filling every section of `.github/pull_request_template.md` and including exactly
   one `Closes #<n>`.

## Never

- Merge a PR, push to `main`, force-push without a lease, tag, release, or publish.
- Bundle unrelated fixes. Open or mention a follow-up issue instead.
- Remove an `.ignore` file unless the case now passes.

Report the PR URL, the commits, and the verification you ran.
