# v0.2 conformance corpus

These cases turn the rules of the v0.2 language reference
(`docs/src/reference/language.md`) into PooLang programs with their expected
output or diagnostic. They were written from the reference before the v0.2
interpreter existed, so none of them has been run yet.

The current harness (`tests/conformance.rs`) reads only `tests/conformance/`
and ignores this directory. The v0.2 cutover (#121) moves these cases into
`tests/conformance/`, replacing the v0.1 cases, extends the harness to the
format below, and fixes whichever side is wrong: where a case and the reference
disagree, the reference wins.

## Running a case

Each case is `tests/conformance_v2/<area>/<case>.poo`. It runs as one `poo`
process with the crate root as the working directory:

```sh
poo run tests/conformance_v2/<area>/<case>.poo [arguments from <case>.args]
```

Output from `print` and `println` goes to stdout. If the script's top-level
`return` value is not `null`, the CLI then prints `Result: <display form>` on
its own line. On a diagnostic, stderr gets the human-readable form (§11), whose
first line is `error[E0xxx]: <message>` and which may contain a line
`  = hint: <hint>`. Output written before a runtime error stays on stdout.

## Files

| File | Meaning |
| --- | --- |
| `<case>.poo` | The program. |
| `<case>.stdout` | Exact expected stdout, including the trailing newline that `println` prints. Required unless `<case>.error` exists. |
| `<case>.error` | The case must fail with a diagnostic. Each non-empty line must appear somewhere in stderr (see below). |
| `<case>.args` | Optional. Extra CLI arguments, one per line. |
| `<case>.ignore` | Known failure. Contains the tracking issue, such as `#121`. Every case has one for now. |

Cases that test `\uXXXX` escapes must contain those six ASCII characters,
not the character they stand for. Some editors and agent tools decode such
text when they write a file, so check these cases with `od -c`.

### `.stdout`

The file is compared byte for byte, after `\r\n` is read as `\n`. An empty
`.stdout` next to a `.error` asserts that nothing was printed. Cases use it to
check that lexical, parse and check errors (E01 to E03) and ungranted tools
(E06) are reported before any statement runs. A `.error` case without
`.stdout` does not check stdout.

### `.error`

- The first line is always the exact code, written as `error[E0402]`.
- A line `hint: <text>` asserts the hint. Cases include it only where the
  reference gives the exact hint text: slip words (§1.5), the v0.3 keywords
  (§1.4), `` `map` names a type; pick another name `` (§1.6), bare `vec` and
  `map` types (§2), the `mut` and undeclared-name hints (§3), the top-level
  change hint (§3.1), conversion hints (§2, §4.2), chained operators and the
  ternary (§4.1), the range index hint (§4.4), the map field hint (§4.5),
  conditions (§6), `poof` placement (§7), missing `;` (§6) and tool grants
  (§9). Where the reference gives only a fragment of the hint (slip type
  names in §1.6, float literal overflow in §1.8, slip operators in §1.10,
  `to_int()` on text with whitespace in §7.2, methods on `null` in §10), the
  case asserts the code only. Placeholder names in hints (`name`, `x`, `n`,
  `v`, `m`, `a < b`) are matched by naming the bindings in the case the same
  way.
- A few cases add one more line that must appear in stderr: the location of
  the diagnostic as `<case>.poo:<line>:<column>` (§11, columns count chars),
  or the message passed to `fail(...)` (§7.1). Because stderr also quotes the
  source line, a case that must tell two messages apart builds them at run
  time (`fail(a + " first")`), so the asserted text is not in the source.
- Messages are not asserted otherwise.

### Exit codes

The format has no file for the exit code; the harness must derive it from
the case and assert it (§11): 0 for a case without `.error`, 1 for a `.error`
case whose code is in E01 to E07, and 2 for E08 (I/O and CLI usage). This
holds with and without `--json`.

### `--json`

Cases whose `.args` include `--json` check the machine-readable output (§11,
#137). In that mode the CLI writes nothing to stderr and one compact JSON
object on one line to stdout, so the harness also asserts that stderr is
empty. `.stdout` is still compared byte for byte; the cases expect the line
to end with a newline. In a `.error` file, `error[E0xxx]` is checked against
the `code` member of `diagnostic`, a `hint: <text>` line against its `hint`
member, and every other line must appear in stdout.

### `.args`

One argument per line, passed after the case path. The flags used are
`--allow <tool path>` (repeatable), `--tools <fixtures.json>`,
`--max-steps N`, `--max-depth N`, `--max-alloc BYTES` and `--deadline-ms N`.
Until the M3 issue that implements a flag lands, the CLI rejects it with
E0804, so those cases stay ignored under that issue.

### Tool fixtures

`--tools <file>` loads a JSON object that maps each tool path to the fixed
JSON value the tool returns, whatever its arguments:

```json
{"tools::search": [{"title": "a", "score": 0.9}]}
```

The shared fixtures are in `tools/fixtures.json`. Paths in `.args` are relative
to the crate root, so they change when the corpus moves to
`tests/conformance/`.

### `.ignore`

Every case starts ignored. `#121` marks the v0.2 core: lexical structure,
syntax and slips, bindings and scope with every E03 check, operators and
evaluation order, equality, plain ranges, indexing and element or key
assignment, control flow, functions, the prelude and display form, `null` and
`??`, value semantics, the step and call-depth budgets, and diagnostics. The
cutover removes the `#121` markers of the cases that pass. Later features
carry their M3 issue; a case that needs several uses the latest in this order:
`#121` < `#132` < `#129`/`#130`/`#131` < `#133`/`#134` < `#135`/`#136`/`#137`.

| Issue | Feature |
| --- | --- |
| #121 | v0.2 core |
| #129 | `str` methods, `to_str()` on any value including `null`, number conversions |
| #130 | `vec` methods |
| #131 | `map` and `range` methods, including the display of stepped and reversed ranges |
| #132 | type annotations: deep enforcement as binding invariants, `T?`, missing return |
| #133 | `std::math` |
| #134 | `std::json` |
| #135 | tools and grants |
| #136 | allocation and deadline budgets |
| #137 | `--json` output |

## Areas

| Directory | Reference |
| --- | --- |
| `lexical` | §1.1 source text, §1.2 comments, §1.3 identifiers, §1.4 keywords, §1.10 tokens and unmatched closing delimiters |
| `literals` | §1.7 integers, §1.8 floats, §1.9 strings, §5 literals |
| `slips` | §1.4 v0.3 keywords, §1.5 slip words, §1.6 reserved and slip type names, §1.10 slip operators |
| `bindings` | §3 bindings, assignment, compound assignment, changing part of a value |
| `scope` | §3.1 scope, hoisting, functions and top-level bindings; §9 `use` placement and resolution |
| `operators` | §4.1 precedence and evaluation order, §4.2 arithmetic, comparison operators |
| `equality` | §4.3 equality |
| `control_flow` | §6 statements and control flow, `{` in condition heads, top-level `return`; agent-style scripts |
| `ranges` | §4.4 ranges, §7.2 `range` methods |
| `indexing` | §4.5 indexing, methods and paths |
| `functions` | §7 functions, function values |
| `prelude` | §7.1 `print`, `println`, `type_of`, `fail`: prelude functions as values, redeclaration, arity |
| `display` | §7.1 display form of floats, strings in collections, ranges and functions; `to_str()`, the `Result:` line |
| `null` | §10 null, `??`, `to_str()` and other methods on `null`, errors keep earlier output |
| `values` | §2 value semantics; agent-style scripts |
| `annotations` | §2 types and bare `vec`/`map`, §3 and §7 annotation checks (deep, binding invariants), `T?`, missing return |
| `methods_str` | §2 conversions, §7.2 `str`, `int` and `float` methods and their errors |
| `methods_vec` | §7.2 `vec` methods and their errors, §3 `mut` receivers |
| `methods_map` | §7.2 `map` methods |
| `std_math` | §9 `std::math`, §8 |
| `std_json` | §9 `std::json`, §7.1 number and string forms in `stringify` |
| `tools` | §9 host tools and grants, §14 example (`orders_report`) |
| `budgets` | §12 budgets, the call-depth boundary |
| `diagnostics` | §11 diagnostics, spans, nesting limit, CLI usage errors, `--json` output |
