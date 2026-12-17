# gbnfkit

[![CI](https://github.com/zips/gbnfkit/actions/workflows/ci.yml/badge.svg)](https://github.com/zips/gbnfkit/actions/workflows/ci.yml)

Check, test and generate the grammars llama.cpp uses to constrain what a model writes (GBNF, as in `--grammar-file` and the `grammar` field of llama-server). A mistake in a grammar usually shows up only when the model is loaded, as `parse: error parsing grammar`, or later as a model that never stops. gbnfkit finds those mistakes in the file.

```console
$ gbnfkit check grammars/broken.gbnf
grammars/broken.gbnf:4:23: error: rule "sentance" is not defined; did you mean "sentence"?
grammars/broken.gbnf:6:1: warning: rule "sentence" is never used: nothing reachable from root refers to it
grammars/broken.gbnf:7:1: warning: rule "word" is never used: nothing reachable from root refers to it
grammars/broken.gbnf:11:1: error: left recursion: list -> list can come back to itself without reading any text, and llama.cpp rejects that; use repetition instead, such as list ::= item ("," item)*
grammars/broken.gbnf:14:8: warning: [ \t\n]* allows unlimited whitespace, so a model can keep adding spaces or new lines and never finish; give it a limit, such as {0,20}
grammars/broken.gbnf: 2 errors, 3 warnings
```

```console
$ gbnfkit test grammars/json.gbnf '{"name": "Ada" "age": 36}'
no match at line 1, column 16:
  {"name": "Ada" "age": 36}
                 ^
expected one of: "," "}"
```

```console
$ gbnfkit from-schema examples/ticket.schema.json
root ::= "{" ws "\"category\"" ws ":" ws ("\"billing\"" | "\"bug\"" | "\"account\"" | "\"feature request\"" | "\"other\"") ws "," ws "\"priority\"" ws ":" ws natural ...
customer ::= "{" ws "\"id\"" ws ":" ws uuid ("," ws "\"plan\"" ws ":" ws ("\"free\"" | "\"pro\"" | "\"team\"") ws)? "}" ws
steps ::= "[" ws string ("," ws string){0,4} "]" ws
...
```

## What `check` finds

Each check follows what llama.cpp's grammar parser (`src/llama-grammar.cpp`) actually does:

- **Syntax errors** with line and column: an unclosed quote or bracket, a missing `::=`, an unknown escape, `_` in a rule name, `{5,2}`.
- **Undefined rules**, with a suggestion when a defined name is close: llama.cpp fails with `Undefined rule identifier`.
- **Left recursion**, direct or through other rules and optional items: llama.cpp rejects the grammar.
- **Repeating something that can be empty**, such as `("a"?)*`: llama.cpp turns it into left recursion and rejects it.
- **Repetition limits**: llama.cpp refuses more than 2000 repetitions, and also groups whose repetition would write out more than 2000 rules (gbnfkit counts them the same way). A limit above 2000, such as `{0,5000}`, is quietly treated as no limit.
- **Unlimited whitespace**, such as `ws ::= [ \t\n]*`: the model can keep writing spaces or new lines and never finish. llama.cpp's own `json.gbnf` limits whitespace the same way.
- **No `root` rule**, **unused rules**, **rules that can never be completed**, **a rule defined twice** (llama.cpp keeps only the later one), **empty classes** and **ranges written backwards**.

Errors make `check` exit with 1; warnings do too with `--strict`. All the grammars that ship with llama.cpp parse; `arithmetic.gbnf` and `c.gbnf` get the whitespace warning.

## `test`: does this text match?

```bash
gbnfkit test grammar.gbnf 'some text'             # or pipe it in, or --input file.txt
gbnfkit test grammar.gbnf --cases cases.txt       # many texts at once
gbnfkit test grammar.gbnf 'x' --root answer       # from another rule
```

A cases file has one text per line: `+` for texts that should match, `-` for ones that should not, `\n` for a line break.

```text
+ {"category": "bug", "priority": 2, "summary": "App crashes on login", "needs_human": false}
- {"category": "urgent", "priority": 2, "summary": "x", "needs_human": false}
```

```console
$ gbnfkit test examples/ticket.gbnf --cases examples/ticket-cases.txt
10 cases: all as expected
```

The matcher handles any grammar llama.cpp accepts, ambiguous ones included, and when a text does not match it shows the furthest point it reached and every alternative that could have come next. Model tokens such as `<think>` or `<[123]>` need the model's vocabulary, so texts are not matched against them.

## `from-schema`: a grammar from JSON Schema

```bash
gbnfkit from-schema schema.json -o schema.gbnf
```

Supported: `type` (one or a list), `properties` with `required`, `additionalProperties` for map-like objects, `items`, `prefixItems`, `minItems` and `maxItems`, `enum`, `const`, `anyOf`, `oneOf`, `minLength` and `maxLength`, the formats `date`, `time`, `date-time` and `uuid`, non-negative integers, and `$ref` into `$defs` or `definitions`, recursion included. Nested objects get their own named rules, so the result can be read and edited.

Things a grammar cannot enforce, such as `maximum` or `pattern`, are listed as notes on stderr. Properties are written in a fixed order: the required ones first, then the optional ones, each in schema order. Whitespace is limited, so the model cannot pad forever.

## Install

Download the program for your system from the [latest release](https://github.com/zips/gbnfkit/releases/latest), or build it with GHC 9.4 or newer:

```bash
git clone https://github.com/zips/gbnfkit && cd gbnfkit
cabal install    # needs only the libraries that come with GHC
```

## Develop

```bash
cabal test       # parser, checks, matcher and schema conversion
```

CI runs the tests on GHC 9.4 to 9.10 and on Windows, and runs every command on the files in `grammars/` and `examples/`.

MIT licensed.
