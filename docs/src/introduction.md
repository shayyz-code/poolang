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

## Status

PooLang v0.2 is being built as a staged rewrite of the v0.1.11 interpreter:

- The [language reference](reference/language.md) is the v0.2 contract: syntax,
  values, built-in methods, tools, diagnostics and budgets.
- Progress is tracked in the
  [milestones](https://github.com/shayyz-code/poolang/milestones): the v0.2
  core, then the language and sandbox features, then the v0.2.0 release with a
  full guide.
- The released v0.1.11 interpreter uses an older syntax that v0.2 replaces;
  the reference lists the [changes from v0.1](reference/language.md#13-changes-from-v01).
