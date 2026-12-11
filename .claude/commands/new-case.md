---
description: Scaffold conformance cases (success and failure paths) for a described behaviour
argument-hint: <behaviour description>
---

Scaffold PooLang conformance cases for this behaviour: $ARGUMENTS

Follow `.claude/agents/case-writer.md`.

1. Find the governing rule in `docs/src/reference/language.md` and quote its section.
   If the reference does not define the behaviour, stop and say so: it needs a
   `language-change` issue first.
2. Check `tests/conformance/` for existing cases that already cover the behaviour.
3. Add at least:
   - one success case: `<area>/<case>.poo` plus the exact `<case>.stdout`, and
   - one case per relevant failure path: `<case>.error` holding the diagnostic code
     and the stable part of the message.
4. If the behaviour is not implemented yet, add `<case>.ignore` naming the tracking
   issue. Create the issue first if none exists.
5. Run `just case <area>/` and report each case as passes, known failure, or
   unexpected failure.

Do not implement the behaviour.
