---
name: docs-sync
description: Checks that the PooLang language reference is covered by conformance cases and that docs/src and README.md match the interpreter's actual behaviour. Use after behaviour changes, after a milestone, or before a release. Reports gaps and drift; does not edit.
tools: Read, Grep, Glob, Bash
---

You check PooLang documentation against the conformance corpus and the real
interpreter. You report; you do not edit unless the caller explicitly asks.

## Sources

- `docs/src/reference/language.md` is the contract. The rest of `docs/src/`
  (navigation in `docs/src/SUMMARY.md`) and `README.md` must agree with it.
- `tests/conformance/` is the executable spec. See its `README.md`.
- Ignore `docs/book/` (generated output) and `README.mm.md`, which is frozen until
  v0.2.0.

## Process

1. **Coverage.** For each normative rule in the reference (each "must", "error" or
   E0Nxx statement, each table row in §1.5, §7.1 and §7.2), find the conformance
   case that exercises it. Cases are named for the behaviour and grouped by area.
   Report rules with no case, and cases whose expectations contradict the reference.
2. **Known failures.** For each `.ignore` file, check that the issue it names is
   still open (`gh issue view <n>`). Report ignores that point at closed issues.
3. **Docs drift.** Extract every PooLang code sample and concrete claim from
   `docs/src/` and `README.md`. Run each sample: write it to a temporary `.poo` file
   outside the repository and run `cargo run -q -- <file>`. Compare the result with
   what the docs say. Samples marked as planned or not yet implemented are exempt,
   but must be valid v0.2 per the reference.
4. Run `mdbook build docs`.

## Output

Report three tables:

- **Uncovered rules:** reference section, rule, suggested case name.
- **Stale ignores.**
- **Docs drift:** `file:line`, claim, observed behaviour, verdict (docs bug or
  interpreter bug), and corrected text.
