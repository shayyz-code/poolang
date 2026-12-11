# PooLang v0.2 Language Reference

> [!IMPORTANT]
> **This is the v0.2 contract.** The v0.2 core ([M2](https://github.com/shayyz-code/poolang/milestone/10))
> and its features ([M3](https://github.com/shayyz-code/poolang/milestone/11))
> implement this page, and the conformance corpus in `tests/conformance/` turns
> each rule into an executable case. The released v0.1.11 interpreter does
> **not** accept this syntax; see [Changes from v0.1](#13-changes-from-v01).
> A change to the language changes this page first, through a
> `language-change` issue.

PooLang is a sandboxed scripting language for AI agents. An LLM writes the
script and a host program runs it. The host grants tools, sets budgets, and
gets back either a result or a diagnostic the model can act on. Execution is
deterministic and the interpreter never panics on any input.

**Design rule.** Use conventional syntax that LLMs already write correctly, and
keep one canonical form per construct. Mistakes that models predictably make
(`let`, `elif`, `and`, `x++`, …) are not accepted as aliases. They produce a
diagnostic with a fix hint instead.

**Value rule.** Every value behaves like a value. Assigning or passing a `vec`
or `map` gives the receiver its own copy (copy-on-write makes this cheap), so
changing one binding never changes another. There is no aliasing and no cyclic
data.

The words **must**, **must not**, **error** and **may** are normative. "Error
E0Nxx" means a diagnostic in that [code range](#11-diagnostics); the exact
sub-codes are listed in `src/diag.rs`.

## 1. Lexical structure

### 1.1 Source text

- Source is UTF-8. A leading byte-order mark is ignored. A file that is not
  valid UTF-8 is rejected with E08xx before lexing, and so is a source of
  4294967295 bytes (just under 4 GiB) or more.
- Line terminators are `\n` and `\r\n`. Whitespace is space, tab, CR and LF.
  Any other character outside a string or comment that is not part of a token
  (including other Unicode whitespace) is error E01xx.
- Line and column numbers are 1-based. Columns count Unicode scalar values.

### 1.2 Comments

```text
// line comment, runs to the end of the line
/* block comment,
   may span lines */
```

Block comments do not nest: the first `*/` closes the comment. An unterminated
block comment is E01xx. Comments are allowed anywhere whitespace is.

### 1.3 Identifiers

```ebnf
identifier = ( letter | "_" ) { letter | digit | "_" } ;
letter     = "A" … "Z" | "a" … "z" ;
digit      = "0" … "9" ;
```

Identifiers are ASCII only and case-sensitive. A non-ASCII letter in an
identifier is E01xx with a hint to use ASCII. `_` alone is a valid identifier.
By convention, bindings and functions use `snake_case`; this is not enforced.

### 1.4 Keywords

These words are reserved and must not be used as identifiers:

```text
poo  poof  mut  if  else  while  for  in  break  continue  return
use  true  false  null  struct  impl  self  Self
```

`struct`, `impl`, `self` and `Self` are reserved for structs, which are planned
for v0.3. Using any of them in v0.2 is E02xx with the hint "structs are planned
for v0.3; use a map such as `{x: 1.0, y: 2.0}`".

### 1.5 Reserved slip words

These words are not part of the language. They are reserved so that the
predictable mistake gets a precise diagnostic (E02xx) with a fix hint, instead
of a confusing "unknown name" error later.

| Word | Hint |
|---|---|
| `let`, `var`, `const` | write `poo x = ...;` (add `mut` to reassign: `poo mut x = ...;`) |
| `fn`, `def`, `func`, `function`, `lambda` | declare functions with `poof name(a: T) -> R { ... }` |
| `elif` | write `else if` |
| `and` | use `&&` |
| `or` | use `\|\|` |
| `not` | use `!` |
| `None`, `nil`, `undefined` | use `null` |
| `True`, `False` | use `true` / `false` |
| `class` | v0.2 has no classes; use a map such as `{x: 1.0, y: 2.0}` |
| `import`, `from` | write `use std::module::{a, b};` |
| `match`, `switch` | use `if` / `else if` chains |
| `loop` | write `while true { ... }` |
| `try`, `catch`, `throw`, `raise` | v0.2 has no exceptions; use `fail("message")` to abort |
| `pub` | v0.2 has no visibility modifiers; remove `pub` |
| `trait`, `inherits` | v0.2 has no traits or inheritance |
| `step` | write `(a..b).step(n)` |
| `otherwise` | use `??` |

Slip words are only reserved as identifiers. They may appear as map keys
(`{"and": 1}`, `{and: 1}`), inside strings and comments, and as method names
after `.`.

### 1.6 Reserved type names

`int`, `float`, `bool`, `str`, `vec`, `map`, `any` and `range` name types.
They are not keywords, but they must not be declared as a binding, parameter
or function name (E03xx, hint "`map` names a type; pick another name"). They
may be used as map keys and method names.

In type position, the slip type names `string`, `char`, `void`, `i64`, `f64`,
`list`, `dict` and `array` produce E02xx with hints (`str`, `str`, omit the
return type, `int`, `float`, `vec[T]`, `map[str, V]`, `vec[T]`).

### 1.7 Integer literals

```ebnf
int_lit       = "0" | nonzero_digit { [ "_" ] digit } ;
nonzero_digit = "1" … "9" ;
```

- Decimal only. No hex, octal or binary literals in v0.2.
- `_` separators are allowed between digits: `1_000_000`. A separator must not
  be leading, trailing or doubled.
- Leading zeros are an error (`007`, E01xx) to avoid octal confusion.
- Integer literals have type `int` (i64). A literal larger than
  `9223372036854775807` is E01xx. Because `-` is a unary operator,
  `i64::MIN` cannot be written as a literal; use `std::math::INT_MIN`.

### 1.8 Float literals

```ebnf
float_lit = int_lit "." digits [ exponent ]
          | int_lit exponent ;
exponent  = ( "e" | "E" ) [ "+" | "-" ] digits ;
digits    = digit { [ "_" ] digit } ;
```

- A `.` must have a digit on both sides: `1.0` and `0.5` are valid; `1.` and
  `.5` are E01xx with a hint (`1.0`, `0.5`).
- An integer followed by `.` and a letter or `_` is a method call, not a float:
  `1.to_float()` is `1`, `.`, `to_float`, `(`, `)`.
- `1e3`, `2.5E-4` and `1_000.5` are floats.
- `1..5` lexes as `1`, `..`, `5` (a range), not as a float.
- Float literals have type `float` (IEEE 754 binary64).
- A float literal that overflows to infinity, such as `1e999`, is E01xx with a
  hint giving the largest finite `float`, `1.7976931348623157e308`. A literal
  too small to represent rounds to `0.0`: `1e-999` is `0.0`.

### 1.9 String literals

Strings use double quotes `"..."` or single quotes `'...'`. Both produce a
`str`; there is no `char` type. A string may span lines; the line break is part
of the value.

| Escape | Meaning |
|---|---|
| `\n` `\t` `\r` | newline, tab, carriage return |
| `\\` `\"` `\'` `\/` | literal `\`, `"`, `'`, `/` |
| `\0` `\b` `\f` | NUL, backspace, form feed |
| `\u{X…}` | Unicode scalar, 1–6 hex digits |
| `\uXXXX` | JSON form, exactly 4 hex digits; a surrogate pair written as two `\uXXXX` escapes is combined |

Any other escape, a lone surrogate, or a code point above `U+10FFFF` is E01xx.
An unterminated string is E01xx and the span points at the opening quote.

### 1.10 Punctuation and operators

```text
(  )  [  ]  {  }  ,  ;  :  ::  .  ..  ->  ?
=  +=  -=  *=  /=  %=
+  -  *  /  %  !  &&  ||  ??
==  !=  <  <=  >  >=
```

Tokens are formed by longest match. `++`, `--`, `**`, `===`, `!==`, `=>`,
`<:`, `>>`, `..=` and `...` are not tokens; each produces E02xx with a hint
(`x += 1`, `x -= 1`, `std::math::pow`, `==`, `!=`, "declare a named function
with `poof`", `=`, `->`, `a..(b + 1)`, `a..b`).

A closing `)`, `]` or `}` with no matching opening delimiter is E02xx.

## 2. Types

| Type | Values | Notes |
|---|---|---|
| `int` | 64-bit signed integers | Overflow is a runtime error (E04xx), never wraparound. |
| `float` | IEEE 754 binary64 | Follows IEEE semantics, including `inf` and `NaN`. |
| `bool` | `true`, `false` | |
| `str` | immutable Unicode text | `.len()` counts Unicode scalar values (chars), not bytes. |
| `null` | `null` | The only value of type `null`. |
| `vec[T]` | ordered, growable list | A value: see the value rule above. |
| `map[str, V]` | insertion-ordered string-keyed map | A value. Keys must be `str` in v0.2. |
| `range` | integer range from `a..b` | Iterable; see [§4.4](#44-ranges). |
| function | a named `poof` | Callable and passable; see [§7](#7-functions). There is no function type annotation; use `any`. |
| `any` | any value, including `null` | Disables the runtime check for that annotation. |
| `T?` | `T` or `null` | Plain `T` never accepts `null`. |

- **No implicit conversions.** `1 + 1.0` is E04xx with the hint
  "convert explicitly: `x.to_float()`". Conversions are explicit methods:
  `int.to_float()`, `float.to_int()` (truncates toward zero; E04xx if the value
  is non-finite or out of range), `x.to_str()` on any value, and
  `str.to_int()` and `str.to_float()` (E04xx if the text does not parse).
- `vec` and `map` must always be parameterized in annotations: `vec[any]`, not
  `vec`. A bare `vec` or `map` in type position is E02xx with the hint
  "write `vec[any]`" or "write `map[str, any]`".
- `map[int, V]` (any key type other than `str`) is E03xx.
- **Value semantics.** `poo b = a;` and passing `a` to a function give the
  receiver an independent value. Changing `b` (or the parameter) never changes
  `a`. The implementation shares storage until one side changes it.

## 3. Bindings

```text
poo name = expr;            // immutable binding
poo mut count = 0;          // mutable binding
poo limit: int = 10;        // annotated
poo mut best: float? = null;
```

- Every binding must be initialized.
- An annotation is checked at runtime when the binding is initialized and on
  every later assignment. A mismatch is E04xx naming the expected and actual
  types.
- An annotation is an invariant of the binding. Every element or key
  assignment and every mutating method call must keep it too (the same E04xx
  otherwise).
- `vec[T]` and `map[str, V]` are checked deeply, on every element. An element
  assignment or `push` checks only the new value against the element type.
- An unannotated binding accepts any value on reassignment. Type checks apply
  only where there is an annotation.
- Reassignment `name = expr;` is allowed only if `name` was declared `mut`.
  Otherwise E03xx with the hint "declare it as `poo mut name = ...`".
  Assigning to an undeclared name is E03xx with the hint "declare it with
  `poo name = ...`".
- **Compound assignment** `+= -= *= /= %=` is shorthand for
  `x = x op y` and follows the same rules, except that the target's index
  expressions are evaluated once: `m[k()] += f()` calls `k` once, then `f`.
  Assignment is a statement, not an expression; `poo a = b = 1;` is E02xx.
- **Changing part of a value.** Assigning to an element or key
  (`v[0] = 1;`, `m["k"] = 1;`, `m["a"]["b"] += 1;`) and calling a mutating
  method (`v.push(x)`, `m.remove(k)`, …; see [§7.2](#72-built-in-methods)) are
  allowed only on a `mut` binding (E03xx otherwise). Because of the value rule,
  only that binding sees the change. `mut` therefore means the whole value may
  change, however deeply nested.

### 3.1 Scope

- Scoping is lexical. Every `{ ... }` block opens a new scope; function bodies
  and loop bodies are blocks.
- Declaring a name that already exists **in the same scope** is E03xx.
  Parameters are in the same scope as the top level of the function body.
- Declaring a name that exists in an **enclosing** scope shadows it until the
  end of the inner block.
- A name refers to the nearest binding declared before it in an enclosing
  scope. A name with no such binding is E03xx ("`x` is not declared").
- `poof` declarations are hoisted to the top of the script, so functions may
  call each other regardless of order.
- A function body sees its own parameters and locals, every top-level binding
  of the script (wherever it is declared) and the other functions. It may
  **read** top-level bindings (their value at the time of the read) but must
  not assign to them or change them (E03xx with the hint "return the new value
  and assign it at the top level"). Reading a top-level binding that the script
  has not initialized yet is E04xx ("used before initialization"). There are
  no closures in v0.2.

## 4. Expressions

### 4.1 Operator precedence

From lowest to highest. All binary operators are left-associative except
where noted.

| Level | Operators | Operand types | Notes |
|---|---|---|---|
| 1 | `??` | any | `a ?? b` is `a` unless `a` is `null`; `b` is evaluated only if needed. |
| 2 | `\|\|` | `bool` | Short-circuits. |
| 3 | `&&` | `bool` | Short-circuits. |
| 4 | `==` `!=` | see [§4.3](#43-equality) | Non-associative. |
| 5 | `<` `<=` `>` `>=` | `int`/`int`, `float`/`float`, `str`/`str` | Non-associative. Strings compare by code point. |
| 6 | `..` | `int`/`int` | Non-associative. Produces a `range`. |
| 7 | `+` `-` | `int`, `float`; `+` also on `str`/`str` | `+` on two `str` concatenates. |
| 8 | `*` `/` `%` | `int`, `float` | See [§4.2](#42-arithmetic). |
| 9 | unary `!` `-` | `!` on `bool`; `-` on `int`, `float` | Prefix, right-associative. |
| 10 | call `f(...)`, index `a[i]`, method `a.m(...)`, path `a::b` | | Postfix, left to right. |

- Chaining a non-associative operator (`a < b < c`, `a == b == c`,
  `a..b..c`) is E02xx with the hint "split it: `a < b && b < c`".
- `&&` and `||` require `bool` operands (E04xx otherwise). There is no
  truthiness.
- Parentheses group as usual.
- **Evaluation order** is left to right as written: operands, call arguments,
  collection elements and map entries. An assignment target's index
  expressions are evaluated before the right-hand side, so `v[i()] = f();`
  calls `i` before `f`. `&&`, `||` and `??` short-circuit.
- There is no ternary `? :`. It is E02xx with the hint "use `if`/`else`".

### 4.2 Arithmetic

- Both operands must have the same numeric type (E04xx otherwise).
- `int` `/` truncates toward zero. `int` `%` takes the sign of the dividend.
  Integer division or remainder by zero is E04xx.
- Any `int` result outside the i64 range (including `-INT_MIN` and
  `INT_MIN / -1`) is E04xx.
- `float` arithmetic follows IEEE 754: `1.0 / 0.0` is `inf`, `0.0 / 0.0` is
  `NaN`.
- `float` `%` is the truncated remainder and, like `int` `%`, takes the sign
  of the dividend: `7.5 % 2.0` is `1.5`, `-7.5 % 2.0` is `-1.5`, and
  `x % 0.0` is `NaN`.
- `str + str` concatenates. `str + int` is E04xx with the hint
  "convert explicitly: `n.to_str()`".

### 4.3 Equality

- `==` and `!=` compare values of the same type: numbers and booleans by value,
  strings by content, `vec` element by element, `map` by key set and values
  (key order does not matter), ranges by start, end, step and direction.
- Any value may be compared with `null`, including a function. `x == null` is
  `true` only when `x` is `null`, so `f == null` is `false`.
- Comparing two non-null values of different types (`1 == 1.0`, `"1" == 1`)
  is E04xx with a conversion hint. This catches a common LLM bug instead of
  silently returning `false`.
- The same-type rule applies only to the two operands of `==` and `!=`. Inside
  collections, elements of different types are simply unequal:
  `[1] == [1.0]` is `false`.
- Comparing a function value is E04xx, at any depth: when either operand of
  `==` or `!=` is a function or contains one, and neither is `null`, the
  comparison is an error whatever the other elements are. `[1, f] == [2, f]`
  is an error too.
- `NaN == NaN` is `false`, as in IEEE 754.

### 4.4 Ranges

- `a..b` is an expression of type `range` over the integers
  `a, a+1, …, b-1`. It is half-open; `..=` is E02xx with the hint
  "write `a..(b + 1)`".
- If `a >= b` the range is empty.
- Ranges are iterable and have the methods in [§7.2](#72-built-in-methods):
  `.step(n)` (`n > 0`, else E04xx), `.rev()`, `.len()`, `.contains(i)` and
  `.to_vec()`.
- Ranges cannot index or slice: `v[1..3]` is E04xx with the hint
  "use `v.slice(1, 3)`".

### 4.5 Indexing, methods and paths

- `v[i]` on a `vec` requires an `int` index with `0 <= i < v.len()`. Anything
  else is E04xx. Negative indices are not supported. `v.get(i)` returns `null`
  when out of range.
- `m[k]` on a `map` requires a `str` key that exists (E04xx otherwise, naming
  the missing key). `m.get(k)` returns `null` for a missing key, so the
  idiomatic default is `m.get(k) ?? fallback`.
- Strings cannot be indexed; use `s.chars()[i]` (E04xx hint).
- `a.m(...)` always calls a built-in method. `a.name` without a call is E04xx;
  on a map the hint is "maps use `m["name"]`".
- `a::b` names an item `b` of a module, such as `std::math::sqrt` or
  `tools::search`.

## 5. Literals

```text
42   3.14   1e-3   "text"   'text'   true   false   null
[1, 2, 3]                          // vec
[]                                 // empty vec
{"name": "Ada", "age": 36}         // map
{name: "Ada", age: 36}             // same map: bare keys are str keys
{}                                 // empty map (in expression position)
```

- Trailing commas are allowed in every comma-separated list: literals,
  parameters, arguments and `use` lists.
- Map keys are either string literals or bare identifiers. A bare identifier
  key is the string of its name; it is never evaluated as a variable. Keys may
  be any identifier, including keywords and slip words (`{if: 1}`).
- A duplicate key in one map literal is E02xx.
- Because of the above, every JSON document is a valid PooLang expression, with
  one exception: JSON objects with duplicate keys are rejected.
- `{` at the start of a statement always opens a block, never a map. In
  expression position `{` always starts a map.

## 6. Statements and control flow

A script is a sequence of statements executed top to bottom.

- **Semicolons are required** after bindings, assignments, expression
  statements, `return`, `break`, `continue` and `use`. They are not written
  after block statements (`if`, `while`, `for`, `poof`). A missing semicolon is
  E02xx with the hint "add `;`" pointing just after the statement.
- **Blocks** `{ ... }` introduce a scope.

```text
if score >= 90 {
    println("A");
} else if score >= 75 {
    println("B");
} else {
    println("C");
}

poo mut i = 0;
while i < 10 {
    i += 1;
    if i % 2 == 0 { continue; }
    if i > 7 { break; }
}

for n in 0..5 { println(n); }
for n in (0..10).step(2) { println(n); }
for item in items { println(item); }
for key in config { println(key, config[key]); }
for entry in config.entries() { println(entry[0], entry[1]); }
```

- `if` and `while` conditions must be `bool` (E04xx with the hint "compare
  explicitly, e.g. `x != null` or `v.len() > 0`"). Braces are required; there
  is no single-statement form. `if` is a statement, not an expression.
- `for x in e` accepts a `vec` (elements), a `range` (integers) or a `map`
  (keys in insertion order). Anything else is E04xx. Use `m.values()` or
  `m.entries()` for values or `[key, value]` pairs. There is no destructuring
  in v0.2.
- In the head of `if`, `while` and `for`, a `{` that begins an operand starts
  a map literal. The body is the first `{` after a complete expression, so
  `for k in {} {}` iterates an empty map.
- The loop variable is a fresh immutable binding on each iteration.
- `for` iterates over the value the collection had when the loop started.
  Changing the collection inside the loop does not affect the iteration.
- `break` and `continue` apply to the innermost loop. Outside a loop they are
  E02xx. There are no labels.
- `return expr;` and `return;` leave the current function. At the top level,
  `return` ends the script and the value becomes the **script result** handed
  to the host (`null` if omitted or if the script runs to the end).

## 7. Functions

```text
poof add(a: int, b: int) -> int {
    return a + b;
}

poof greet(name: str) {             // no return type: returns null
    println("hello", name);
}

poof with_twice(mut items: vec[int], x: int) -> vec[int] {
    items.push(x);                  // changes the local copy only
    items.push(x);
    return items;
}

poof is_even(n: int) -> bool {
    return n % 2 == 0;
}

poo evens = [1, 2, 3, 4].filter(is_even);   // functions are values
```

- `poof` declarations are allowed only at the top level of a script (E02xx
  inside a block, with the hint "declare functions at the top level").
- Parameter types are **required**. The return type is optional; without it
  the function returns `null`.
- A `mut` parameter is a mutable local copy of the argument. Without `mut`, the
  parameter cannot be reassigned or changed.
- Arguments are checked against parameter types at call time (E04xx). The
  wrong number of arguments is E03xx when the callee is a named function and
  E04xx otherwise. There are no default, named or variadic parameters in user
  functions.
- The return value is checked against the declared return type. Reaching the
  end of a function returns `null`; if the declared return type does not accept
  `null`, that is E04xx ("missing return").
- Recursion is allowed. Depth is limited by the call-depth budget
  ([§12](#12-budgets)).
- A function name used without a call is a function value. It can be bound
  (`poo f = add;`), stored in a collection, passed as an argument and called
  (`f(1, 2)`). There are no anonymous functions and no closures in v0.2.

### 7.1 Prelude

These functions are always in scope without `use`:

| Function | Effect |
|---|---|
| `print(a, b, …)` | Writes the display form of each argument, separated by one space, to the host's output sink. |
| `println(a, b, …)` | Same as `print`, then a newline. |
| `type_of(x)` | Returns the type name as `str`: `"null"`, `"bool"`, `"int"`, `"float"`, `"str"`, `"vec"`, `"map"`, `"range"` or `"poof"`. |
| `fail(message)` | Aborts the script with runtime error E04xx. `message` may be any value; the diagnostic carries its display form, cut at 1000 bytes, with characters that are unsafe to print escaped. |

- Prelude functions are values: `type_of(print)` is `"poof"` and `print`
  displays as `<poof print>`. `print` and `println` return `null`.
- Redeclaring a prelude name at the top level is E03xx. Shadowing one in a
  nested scope is allowed.
- `type_of` and `fail` take exactly one argument. Any other count is E03xx
  when called by name and E04xx when called through a value.

**Display form** is deterministic. `vec` prints as `[1, 2]`, `map` as
`{"a": 1}` in insertion order, and a function as `<poof name>`.
`x.to_str()` returns the top-level display form.

- Strings print raw at the top level. Inside collections they are quoted with
  JSON escaping: `"` and `\` are written `\"` and `\\`; newline, carriage
  return, tab, backspace and form feed are written `\n`, `\r`, `\t`, `\b` and
  `\f`; the other C0 controls, DEL, the C1 controls and the bidi controls
  (U+061C, U+200E–U+200F, U+202A–U+202E, U+2066–U+2069) are written as `\u`
  and four lowercase hex digits (`\u001b`, `\u202e`). Every other non-ASCII
  character prints raw: `["é"]`.
- Floats use the shortest representation that round-trips. When
  `1e-7 <= |x| < 1e21` they print as plain decimals with at least one
  fractional digit (`1.0`, `0.0000001`, `100000000000000000000.0`); other
  finite non-zero values print in exponent form with a lowercase `e` and no
  `+` (`1e21`, `1.5e-8`). Zero prints as `0.0` or `-0.0`, and the non-finite
  values as `inf`, `-inf` and `NaN`.
- A range prints as `0..5`, `(0..10).step(2)`, `(0..5).rev()` or
  `(0..10).step(2).rev()`. A step of 1 is not shown.
- Functions and ranges inside collections display as they do at the top
  level, unquoted: `[<poof f>, 0..5]`.
- `std::json::stringify` uses the same number and string forms.

### 7.2 Built-in methods

Methods marked **mut** change the receiver. The receiver must be a `mut`
binding or an element of one (E03xx otherwise). All other methods return a new
value and leave the receiver unchanged. Calling an unknown method is E04xx;
when a near-miss exists, the hint names it (for example `sort` → `sorted`).

**Every value**

| Method | Result |
|---|---|
| `to_str()` | `str`, the display form |

`to_str()` works on `null` too: `null.to_str()` is `"null"`. Any other method
called on `null`, and indexing `null`, is E04xx with a hint to use `??`.

**`int` and `float`**

| Method | Result |
|---|---|
| `int.to_float()` | `float` |
| `float.to_int()` | `int`, truncated toward zero; E04xx if non-finite or out of range |

**`str`**

| Method | Result |
|---|---|
| `len()`, `is_empty()` | `int` (chars), `bool` |
| `contains(s)`, `starts_with(s)`, `ends_with(s)` | `bool` |
| `find(s)` | `int?`, char index of the first match |
| `slice(a, b)` | `str`, chars `a` to `b - 1`; E04xx if out of range |
| `split(sep)` | `vec[str]`; `sep` must not be empty |
| `lines()`, `chars()` | `vec[str]` |
| `trim()`, `to_upper()`, `to_lower()` | `str` |
| `replace(from, to)`, `repeat(n)` | `str` |
| `to_int()`, `to_float()` | parsed number; E04xx if the text does not parse |

- `replace` replaces every non-overlapping match, left to right.
- `split` keeps empty parts: `"a,b,".split(",")` is `["a", "b", ""]` and
  `"".split(",")` is `[""]`.
- `lines()` splits on `\n` and strips a trailing `\r` from each line. A final
  newline adds no empty line: `"a\nb\n".lines()` is `["a", "b"]` and
  `"".lines()` is `[]`.
- `to_int()` accepts an optional `+` or `-` followed by ASCII digits.
  Whitespace and `_` are E04xx; with whitespace the hint is
  `s.trim().to_int()`.
- `to_float()` accepts an optional `+` or `-`, ASCII digits, an optional `.`
  with digits on both sides, and an optional exponent (`"3"`, `"007.5"`,
  `"2.5e-3"`). Whitespace, `_`, `"inf"` and `"NaN"` are E04xx.
- Text that is a valid number but does not fit (`"9223372036854775808".to_int()`,
  `"1e999".to_float()`) is the same conversion E04xx, not an overflow.

**`vec[T]`**

| Method | Result |
|---|---|
| `len()`, `is_empty()` | `int`, `bool` |
| `get(i)`, `first()`, `last()` | `T?` |
| `contains(x)` | `bool` |
| `index_of(x)` | `int?` |
| `slice(a, b)` | `vec[T]`, elements `a` to `b - 1`; E04xx if out of range |
| `join(sep)` | `str` of the elements' display forms |
| `sorted()` | `vec[T]` in ascending order; elements must all be `int`, all `float` or all `str` |
| `sorted_by(key)` | `vec[T]` ordered by `key(x)`, a function returning `int`, `float` or `str`; stable |
| `reversed()` | `vec[T]` |
| `filter(pred)` | `vec[T]` of the elements for which `pred(x)` returns `true`; `pred` must return `bool` |
| `map(f)` | `vec[any]` of `f(x)` for each element |
| `sum()` | `int` or `float`; `0` for an empty vec |
| `min()`, `max()` | `T?`; `null` for an empty vec |
| `repeat(n)` | `vec[T]` with the elements repeated `n` times (`n >= 0`) |
| `push(x)` **mut** | `null`; appends `x` |
| `pop()` **mut** | `T?`; removes and returns the last element |
| `insert(i, x)` **mut** | `null`; `0 <= i <= len` |
| `remove(i)` **mut** | `T`; removes and returns element `i` |
| `extend(other)` **mut** | `null`; appends every element of `other` |
| `clear()` **mut** | `null` |

**`map[str, V]`**

| Method | Result |
|---|---|
| `len()`, `is_empty()` | `int`, `bool` |
| `has(k)` | `bool` |
| `get(k)` | `V?` |
| `keys()`, `values()` | `vec[str]`, `vec[V]` in insertion order |
| `entries()` | `vec[vec[any]]` of `[key, value]` pairs |
| `remove(k)` **mut** | `V?`; removes and returns the value |
| `clear()` **mut** | `null` |

**`range`**

| Method | Result |
|---|---|
| `step(n)` | `range` with step `n > 0`; E04xx on a reversed range, with the hint "call `.step(n)` before `.rev()`" |
| `rev()` | `range` iterating from the last element down to the first; `.rev().rev()` is the original range |
| `len()`, `contains(i)` | `int`, `bool` |
| `to_vec()` | `vec[int]` |

Adding a key is written `m[k] = v;` on a `mut` binding; there is no `insert`
method on maps.

**Errors from methods**

- A position outside its allowed range is E04xx, the same diagnostic as an
  out-of-range index. `slice(a, b)` needs `0 <= a <= b <= len`,
  `insert(i, x)` needs `0 <= i <= len` and `remove(i)` needs
  `0 <= i < len`. `get(i)` returns `null` instead.
- Any other broken method contract is an invalid-argument E04xx: `step(0)`,
  `split("")`, `replace("", x)`, a negative `repeat(n)`, `sorted()` on mixed
  element types, a `sorted_by` key that returns anything other than `int`,
  `float` or `str` or returns mixed types, and a `filter` predicate that
  returns a non-`bool`.

## 8. Structs (v0.3)

Structs, `impl` blocks, methods on user types, `self` and `Self` are planned
for v0.3. In v0.2 the keywords are reserved ([§1.4](#14-keywords)) and records
are maps:

```text
poo point = {x: 3.0, y: 4.0};
poof norm(p: map[str, float]) -> float {
    return std::math::sqrt(p["x"] * p["x"] + p["y"] * p["y"]);
}
```

## 9. Modules and tools

```text
use std::math::{sqrt, PI};
use std::json;
use tools::search;
```

- `use` statements are allowed only at the top level of a script, before any
  other statement, including `poof` declarations (E02xx otherwise).
- `use a::b::c;` brings `c` into scope. `use a::b::{c, d};` brings several
  items. `use std::json;` brings the module, so its items are written
  `json::parse(...)`. Fully qualified paths such as `std::math::sqrt(x)` work
  without `use`. There is no `*` import and no renaming.
- Items are resolved **before execution starts**. An unknown module or item is
  E03xx.
- **`std` is pure and always available:**
  - `std::math`: `abs`, `min`, `max`, `pow`, `sqrt`, `floor`, `ceil`, `round`
    (functions on `int` and `float`; `floor`, `ceil` and `round` return
    `float`), and the constants `PI`, `E`, `INT_MAX`, `INT_MIN`.
    - `round` rounds half away from zero: `round(2.5)` is `3.0` and
      `round(-2.5)` is `-3.0`.
    - `sqrt` accepts `int` or `float` and returns `float`.
    - `abs`, `min` and `max` return their argument type. `min` or `max` of an
      `int` and a `float` is E04xx, the same rule as arithmetic.
    - `pow(int, int)` returns `int`; a negative exponent or an overflowing
      result is E04xx. `pow(float, float)` returns `float`. Mixed `int` and
      `float` arguments are E04xx.
  - `std::json`: `parse(text) -> any` (E04xx on invalid JSON, naming the line
    and column) and `stringify(value) -> str` (compact, keys in insertion
    order; E04xx for functions, ranges and non-finite floats).
- v0.2 has no clock, randomness, filesystem, network, process or environment
  access. A host that wants to offer them exposes a tool.
- **Host tools** live under `tools::`. Every `tools::*` function needs an
  explicit host grant. A tool receives its arguments as JSON values (`null`,
  `bool`, `int`, `float`, `str`, `vec`, `map`) and returns one JSON value or an
  error (E07xx).
- Using an ungranted tool is E06xx and is reported before any statement runs.
  The hint names the grant, e.g. "grant `tools::search` to the engine (CLI:
  `--allow tools::search`)".
- Output goes only to the host's output sink, via `print` and `println`.

## 10. Null and errors

- `null` is the absence of a value. Only `T?`, `null` and `any` annotations
  accept it.
- `a ?? b` gives a default for `null`. Calling a method other than `to_str()`
  on `null`, or indexing it, is E04xx with a hint to use `??` or a `!= null`
  check.
- A runtime error aborts the script and produces one diagnostic. Output written
  before the error is kept.
- There is no `try`/`catch` in v0.2. Recoverable error handling is planned for
  a later version.

## 11. Diagnostics

Every failure is reported as a diagnostic:

```text
{
  "schema": "poo.diagnostic/v1",
  "code": "E0203",
  "kind": "parse",
  "message": "expected `;` after statement",
  "span": { "line": 4, "col": 18, "end_line": 4, "end_col": 18 },
  "hint": "add `;`"
}
```

- `code` is `E` followed by four digits. The first two digits give the range:

| Range | `kind` | Raised by |
|---|---|---|
| E01xx | `lex` | Lexer: bad characters, literals, escapes, unterminated strings or comments. |
| E02xx | `parse` | Parser: unexpected tokens, slip words, missing `;`, nesting limit. |
| E03xx | `check` | Static checks before execution: undeclared names, redeclaration, assignment to non-`mut`, unknown modules. |
| E04xx | `runtime` | Execution: type mismatch, overflow, out-of-bounds, missing key, `fail(...)`. |
| E05xx | `budget` | Exceeded steps, call depth, allocation or deadline, or host interrupt. |
| E06xx | `capability` | Ungranted tool. |
| E07xx | `host` | A host tool returned an error or an invalid value. |
| E08xx | `io` | CLI, I/O and engine: unreadable file, invalid UTF-8, bad flags, a source that is too large, an engine that could not start a run, and an engine that stopped unexpectedly. None of these is the script's fault. |

- `span` uses 1-based lines and columns (columns in chars) and is always
  present for E01–E06. It may be `null` for E07 and E08.
- `hint` is a single actionable sentence, or `null`.
- The message and hint are written for an LLM reader: they say what was found,
  what was expected, and how to fix it, and they quote the user's code.
- The human-readable form is:

```text
error[E0203]: expected `;` after statement
 --> script.poo:4:18
  |
4 | poo total = a + b
  |                  ^
  = hint: add `;`
```

**Command line.** With `--json`, `poo run` and `poo check` write nothing to
stderr and one compact JSON object on one line to stdout, for example
`{"schema":"poo.run/v1","ok":true,"output":"hi\n","result":null,"diagnostic":null}`.
`ok` says whether the run succeeded, `output` holds everything the script
printed, `result` is the display form of the top-level `return` value (or
`null`), and `diagnostic` is a `poo.diagnostic/v1` object like the one above,
written on one line (or `null`). The keys appear in this order, `result` is
a JSON string, and the object is followed by one newline. The exit code is 0 on success, 1 for a
diagnostic in E01–E07 and 2 for E08 (I/O and usage).

## 12. Budgets

The host sets limits for each run. Exceeding one aborts the script with E05xx.

| Budget | Counts | Default |
|---|---|---|
| Steps | Each statement executed, each expression evaluated, each `for` iteration and each `else if` test. | 1,000,000 |
| Call depth | Nesting of function calls, including recursion. | 128 |
| Allocation | Bytes allocated for values and for output written by `print`/`println`, over the whole run. | 64 MiB |
| Deadline | Wall-clock time. This is the only budget whose outcome can vary between runs. | none |

A call-depth budget of N allows N function calls to be active at once. The
top-level script is not a call, so call N + 1 is E05xx. Only calls to script
functions count, whether made by name, through a value, or by `sorted_by`,
`filter` or `map`; prelude functions and built-in methods do not. A budget of
0 allows no script function call.

The host can also interrupt a running script, which is reported as E05xx. With
the same script, tool results and budgets other than the deadline, a run always
ends the same way: same output, same result or same diagnostic.

## 13. Changes from v0.1

There is no compatibility mode. v0.1 scripts must be rewritten.

| v0.1 | v0.2 |
|---|---|
| `poo x <: 1;` | `poo x = 1;` |
| `poo x int = 1;` | `poo x: int = 1;` |
| `mut x <: 0;` / `mut d bool = true;` | `poo mut x = 0;` / `poo mut d: bool = true;` |
| `poof f(a int) >> int { ... }` | `poof f(a: int) -> int { ... }` |
| `>> void` | omit the return type |
| `vec:int` | `vec[int]` |
| `map` | `map[str, V]` |
| `// comment //` | `// comment` or `/* comment */` |
| `and` / `or` / `not` | `&&` / `\|\|` / `!` |
| `elif` | `else if` |
| `x otherwise y` | `x ?? y` |
| `pout(...)` / `poutln(...)` | `print(...)` / `println(...)` (prelude, no `use`) |
| `use std::(a, b);` | `use std::{a, b};` (`print`/`println` need no `use`) |
| `use math::PI;` | `use std::math::PI;` |
| `m.key` on a map | `m["key"]` |
| `struct`, `impl`, `Name::{ a: 1 }`, `inherits`, `trait`, `pub` | removed; use maps (structs return in v0.3) |
| `'c'` (`char`) | `'c'` is a one-character `str`; `char` type removed |
| `s.chars()` → `vec:char` | `s.chars()` → `vec[str]` |
| `s.len()` in bytes | `s.len()` in chars |
| `i._f()` / `f._i()` | `i.to_float()` / `f.to_int()` |
| `[x >> n]` | `[x].repeat(n)` |
| `for i in 0..10 step 2` | `for i in (0..10).step(2)` |
| `v.nth(i)` | `v.get(i)` or `v[i]` |
| `s.nth_char_otherwise_(i, c)` | `s.chars().get(i) ?? c` |
| `v.push(x)` / `v.pop()` return a new vec | they change `v` in place (`v` must be `mut`); `pop` returns the removed element or `null` |
| functions see the caller's variables | lexical scope: functions see only their own locals and the top level |
| `cls()`, `time::sleep(ms)` | removed |
| no `<=`, `>=`, `%`, `break`, `continue`, `null` | all supported |

## 14. Example

An agent script that asks a host tool for order records, filters them, and
aggregates the result:

```text
use tools::fetch_orders;

poof is_billable(order: map[str, any]) -> bool {
    return order["status"] == "paid" && !(order.get("refunded") ?? false);
}

poo orders: vec[map[str, any]] = fetch_orders({region: "eu", limit: 100});
poo mut totals: map[str, map[str, any]] = {};

for order in orders.filter(is_billable) {
    poo customer: str = order["customer"];
    if !totals.has(customer) {
        totals[customer] = {count: 0, amount: 0.0};
    }
    totals[customer]["count"] += 1;
    totals[customer]["amount"] += order["amount"];
}

poo mut report = [];
for customer in totals {
    poo t = totals[customer];
    println(customer, t["count"], t["amount"]);
    report.push({customer: customer, orders: t["count"], total: t["amount"]});
}

return report;
```

`totals[customer]["count"] += 1` is allowed because `totals` is `mut`. If the
host has not granted `tools::fetch_orders`, the script stops before the first
statement with an E06xx diagnostic naming that tool.

## 15. Design decisions

The owner fixed the direction on 2026-10-14 (conventional syntax keeping `poo`
and `poof`, no compatibility mode, no inheritance or traits) and settled the
rest on 2026-12-11. Each decision below can only change through a
`language-change` issue.

**Syntax**

1. Slip words and slip operator tokens are errors with hints, never aliases.
2. Identifiers are ASCII only. Integer literals are decimal with `_`
   separators; floats need a digit on both sides of `.` and accept exponents.
3. Strings use either quote, may span lines, and accept JSON escapes, so JSON
   text is a valid expression. Block comments do not nest.
4. `pub` and visibility are gone; `struct`, `impl`, `self` and `Self` are
   reserved for v0.3.

**Values**

5. Value semantics for every type, implemented with copy-on-write. There is no
   aliasing, no `.clone()` and no cyclic data.
6. `mut` is deep: changing an element, a key or calling a mutating method needs
   a `mut` binding.
7. Types: `int`, `float`, `bool`, `str`, `null`, `vec[T]`, `map[str, V]`,
   `range`, functions, `any` and `T?`. No implicit conversions; `float` follows
   IEEE 754; integer overflow and division by zero are errors.
8. Unannotated bindings are dynamically typed on reassignment; annotated ones
   are checked on every assignment.
9. `==` between operands of different non-null types is an error, not
   `false`.

**Control and functions**

10. Lexical scope with shadowing in inner blocks; redeclaring in the same scope
    is an error.
11. Functions are declared only at the top level, are hoisted, can read but not
    change top-level bindings, and are values. No anonymous functions, no
    closures, no default or variadic parameters.
12. `for` iterates over vecs, ranges and maps (keys), over the value at loop
    start. Ranges are half-open; stepping is `.step(n)`.
13. No ternary, no `if` expressions, no `switch`; top-level `return` sets the
    script result.

**Host**

14. Prelude: `print`, `println`, `type_of`, `fail`. Arguments are separated by
    one space; the display form is deterministic.
15. `std` is pure (`std::math`, `std::json`). Clock and randomness are not part
    of v0.2; hosts expose them as tools.
16. Tool grants are checked before execution starts. Tools take and return JSON
    values.
17. Budgets: steps, call depth, allocation and deadline, with the defaults in
    §12; everything except the deadline is deterministic.

**Deferred to v0.3 or later:** structs and `impl` blocks, closures and
anonymous functions, function type annotations, string interpolation,
recoverable errors (`try`/`catch` or result values), destructuring, labelled
loops, `std::time` and `std::rand`, and non-`str` map keys.
