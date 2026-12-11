# Introduction

PooLang is a sandboxed scripting language for AI agents. An LLM agent writes a
short script, and a host program runs it with only the tools the host grants,
within budgets the host sets. The host gets back either a result or a
diagnostic that the agent can read and fix. The same script and tool results
always produce the same run.

The name **Poo** comes from the Burmese word for guinea pig (ပူး).

```text
use tools::search;            // a host-granted tool

poo mut titles: vec[str] = [];
for doc in search("rust sandbox", 10) {
    if doc["score"] >= 0.5 {
        titles.push(doc["title"]);
    }
}
println(titles.len(), "relevant documents");
return titles;
```

## Running a script

```text
poo run script.poo     # check the script, then run it
poo check script.poo   # check it without running it
```

`poo run` prints what the script prints and, if the script returns a value
other than `null`, `Result: <value>` on its own line. A problem is reported
as a diagnostic with a code, the location in the script and a hint, before
any statement runs if the script does not pass the checks. `--max-steps` and
`--max-depth` set the budgets, and `poo --help` lists the options. A Rust
host embeds the same pipeline with `poo::Engine`.

## Status

The v0.2 core runs on `main`: the lexer, the parser, the static checks and
tool grants, the runtime with its step and call-depth budgets, the `poo` CLI
and the `Engine` API.

- The [language reference](reference/language.md) is the v0.2 contract: syntax,
  values, built-in methods, tools, diagnostics and budgets.
- Built-in methods, `std::math` and `std::json`, host tools, the allocation
  and deadline budgets and JSON output are still being added; the
  [milestones](https://github.com/shayyz-code/poolang/milestones) track them,
  then the v0.2.0 release with a full guide. The example above needs host
  tools and `vec` methods.
- The released v0.1.11 interpreter uses an older syntax that v0.2 replaces;
  the reference lists the [changes from v0.1](reference/language.md#13-changes-from-v01).
