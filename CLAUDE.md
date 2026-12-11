@AGENTS.md

## Claude Code notes

- For parallel work, use one git worktree per issue at `.claude/worktrees/<issue>-<slug>` (ignored by git), branched from a fresh `origin/main`.
- Subagents in `.claude/agents/`:
  - `implementer` takes one issue end to end and opens a PR.
  - `case-writer` writes conformance cases from the language reference.
  - `reviewer` reviews a PR, read-only.
  - `docs-sync` checks spec coverage and documentation drift.
- Slash commands in `.claude/commands/`: `/start-issue <n>`, `/new-case <behaviour>` and `/open-pr <n>`.
- `.claude/settings.json` allows routine checks. It denies pushes to `main`, force-pushes, tags, releases, publishing and edits to generated files, and asks before every `gh pr merge`. GitHub branch protection is the real control: these rules are a guardrail and can be bypassed (for example `git push -uf` or `git -C <dir> push`).
- A PostToolUse hook runs `cargo fmt` after every Rust edit.
