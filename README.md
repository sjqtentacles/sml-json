# sml-json

[![CI](https://github.com/sjqtentacles/sml-json/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-json/actions/workflows/ci.yml)

A small, self-contained **JSON parser and serializer** for Standard ML, built
on the [`sml-parsec`](https://github.com/sjqtentacles/sml-parsec) parser
combinator library. `sml-parsec` is vendored (its source is committed under
`lib/`), so there are no external dependencies to install or fetch — clone the
repo and `make`. Parses to a simple algebraic data type, serializes back to
minified or pretty-printed JSON, comes with accessors, equality and object
helpers (`JsonUtil`), and ships with a tiny `jsonfmt` CLI.

Verified TDD-style on both **MLton** and **Poly/ML**.

## Features

- Full [RFC 8259](https://www.rfc-editor.org/rfc/rfc8259) value grammar:
  `null`, booleans, numbers, strings, arrays, objects.
- Strict number grammar: rejects leading zeros (`01`), explicit plus (`+1`),
  bare fractions (`.5`), and trailing dots (`1.`). Integers and reals are kept
  distinct (`JInt` vs `JReal`) so `42` round-trips as `42`, not `42.0`.
- Arbitrary-precision integers: `JInt` carries an `IntInf.int`, so large values
  (ids, millisecond timestamps, …) parse losslessly and *identically* under
  MLton and Poly/ML — no `Overflow` crash on values past MLton's fixed-width
  `int` range (~2^31). Use `asInt` to narrow to a machine `int` when it fits.
- Escape-aware string parsing: `\" \\ \/ \b \f \n \r \t` and `\uXXXX`
  decoded to UTF-8, with surrogate pairs combined and lone surrogates rejected.
  Raw control characters (U+0000 to U+001F) inside strings are rejected.
- Reals too large for `real` (such as `1e999`) are a parse error.
- Reals are read exactly: a `JReal` is the double nearest the number written
  (ties to even), worked out in integer arithmetic rather than by the
  compiler's `Real.fromString`, so a document gives the same reals under MLton
  and Poly/ML and serializer output reads back bit for bit.
- Whole-input parsing with precise line/column error reporting.
- Serialization with correct re-escaping and JSON-correct signs (`-3`, not the
  SML `~3`), in both compact and indented forms, in time linear in the output
  however deep the value is.
- A second parser entry point, `parseText`, that needs no sml-parsec types and
  takes options: a nesting limit, a duplicate-key policy, a leading byte-order
  mark, UTF-8 validation.
- Serializer options (`toStringWith`): sorted keys, ASCII-only output, `\/`,
  an exception instead of `null` for NaN/infinity, and shortest round-trip
  reals (`0.1` prints as `0.1`).
- `JsonUtil`: field and index lookup, narrowing (`asString`, `asReal`, …),
  order-insensitive `equal`, exact `equalOrdered`, a total `compare`, and
  `insert` / `remove` / `merge` / `sortKeys` / `dedupKeys` / `map` / `fold`.

## AST

```sml
datatype json =
    JNull
  | JBool of bool
  | JInt  of IntInf.int (* JSON integer, arbitrary precision (any size) *)
  | JReal of real       (* JSON number with a fraction/exponent *)
  | JStr  of string
  | JArr  of json list
  | JObj  of (string * json) list
```

Note: `json` contains a `real`, so it has no derived equality. Use
`JsonUtil.equalOrdered` (the trees as built), `JsonUtil.equal` (the JSON
values: member order and `1` vs `1.0` ignored) or `JsonUtil.compare`.

**Breaking change:** `JInt` now carries `IntInf.int` (was `int`), so integers of
any size parse losslessly and identically across compilers. Code that
pattern-matched `JInt n` and used `n` as a machine `int` should switch to
`asInt`, or convert explicitly with `IntInf.toInt` / `IntInf.fromInt`.

## API

### `structure Json` — the tree and the parsers

```sml
val parseJson : string -> json CharParsec.result
val asInt     : json -> int option
```

`parseJson` skips leading whitespace, parses one JSON value, and requires
end-of-input (trailing garbage is an error). `asInt` narrows a `JInt` to a
machine `int`, returning `NONE` for a non-integer or a value outside the signed
32-bit range (−2³¹ … 2³¹−1). The bound is fixed, not this compiler's `Int`
range, so the answer is the same under MLton (32-bit `int`) and Poly/ML
(63-bit). The result of `parseJson` is `CharParsec`'s `result`:

```sml
datatype 'a result = Ok of 'a | Err of error
```

On `Err e`, `CharParsec.errorToString e` produces a human-readable message with
line and column.

The second entry point uses this library's own types, so a caller needs
nothing from sml-parsec:

```sml
type parseError = {line : int, col : int, offset : int, msg : string}
datatype 'a parseResult = Parsed of 'a | ParseFailed of parseError
val parseErrorToString : parseError -> string

datatype dupPolicy = KeepAll | KeepFirst | KeepLast | RejectDup
type parseOptions = { maxDepth : int option, duplicateKeys : dupPolicy
                    , allowBom : bool, validateUtf8 : bool }
val defaultParseOptions : parseOptions
val parseText     : string -> json parseResult
val parseTextWith : parseOptions -> string -> json parseResult
```

| Option | Meaning | Default |
|---|---|---|
| `maxDepth` | deepest nesting of arrays/objects; `SOME 0` admits only scalars, `NONE` is unbounded | `SOME 512` |
| `duplicateKeys` | `KeepAll` keeps every member in order, `KeepFirst` / `KeepLast` keep one member per key, `RejectDup` fails | `KeepAll` |
| `allowBom` | skip one leading UTF-8 byte-order mark | `false` |
| `validateUtf8` | reject strings and keys whose raw bytes are not well-formed UTF-8 | `false` |

`parseText` is `parseTextWith defaultParseOptions`; neither raises. With
`maxDepth = NONE` and the other defaults, `parseTextWith` accepts exactly the
documents `parseJson` accepts and returns the same value (the test suite
checks this on a conformance corpus and on randomly damaged documents); only
the error type and wording differ. `line` and `col` start at 1, `offset` at
0, and all count bytes. `parseJson` itself has no nesting limit.

The new names avoid `parse`, `result`, `error` and `errorToString` on purpose:
code that does `open CharParsec` and then `open Json` keeps the sml-parsec
meaning of those.

Two helpers work on one member list (the `(string * 'a) list` of a `JObj`):

```sml
exception DuplicateKey of string
val dedupMembers : dupPolicy -> (string * 'a) list -> (string * 'a) list
val sortMembers  : (string * 'a) list -> (string * 'a) list   (* stable, by key bytes *)
```

### `structure JsonPretty` — serializers

```sml
val toString       : json -> string         (* compact / minified *)
val toStringIndent : int -> json -> string   (* pretty, n-space indent *)
```

Both guarantee their output re-parses to a structurally equal value, except that
a NaN or infinite `JReal` you build yourself prints as `null`. A negative indent
is treated as 0. A real prints as `<integer>.0` when it is integral and below
1e15, and otherwise in 17-significant-digit scientific form (`2.5` prints as
`2.5000000000000000e0`), which both compilers produce byte-identically and
which reads back as the same real.

```sml
datatype nonFinite = AsNull | Raise
exception NonFinite
type options = { indent : int option, sortKeys : bool, asciiOnly : bool
               , escapeSlash : bool, nonFinite : nonFinite, shortReals : bool }
val defaultOptions : options
val toStringWith   : options -> json -> string
val realToString   : real -> string
val escapeString   : string -> string        (* no surrounding quotes *)
val quote          : string -> string        (* with quotes *)
```

| Option | Meaning | Default |
|---|---|---|
| `indent` | `NONE` compact, `SOME n` indented as `toStringIndent n` | `NONE` |
| `sortKeys` | members of every object sorted by key (bytes; repeats keep their order) | `false` |
| `asciiOnly` | characters above U+007F print as `\uXXXX`, a surrogate pair above U+FFFF; a byte that is not UTF-8 prints as `\ufffd` | `false` |
| `escapeSlash` | `/` prints as `\/` | `false` |
| `nonFinite` | `AsNull` prints NaN/infinity as `null`, `Raise` raises `NonFinite` | `AsNull` |
| `shortReals` | reals print with `realToString` | `false` |

`toStringWith defaultOptions` is `toString`, byte for byte.

`realToString` gives the shortest decimal that reads back as exactly the same
real, laid out as ECMAScript's `Number::toString` does (plain decimal from 1e-6
up to 1e21, otherwise `d.ddde+N`), except that an integral value keeps a
trailing `.0` so it stays a `JReal`, and negative zero prints as `-0.0`. When
two shortest texts are equally near, the one ending in an even digit is chosen,
as ECMAScript and Python do:

| real | `toString` | `realToString` / `shortReals` |
|---|---|---|
| 0.1 | `1.0000000000000001e-1` | `0.1` |
| 2.5 | `2.5000000000000000e0` | `2.5` |
| 1/3 | `3.3333333333333331e-1` | `0.3333333333333333` |
| 100 | `100.0` | `100.0` |
| 1e21 | `1.0000000000000000e21` | `1e+21` |
| 5e-324 | `4.9406564584124654e-324` | `5e-324` |

`JsonPretty` is not sealed and also re-exports `Json` (it `open`s it), as it
always has.

### `structure JsonUtil` — accessors, equality, object helpers

```sml
(* looking inside *)
val get    : json -> string -> json option       (* first member named k *)
val getAll : json -> string -> json list
val at     : json -> int -> json option          (* array element, from 0 *)
val keys   : json -> string list

(* narrowing *)
val asBool   : json -> bool option
val asString : json -> string option
val asIntInf : json -> IntInf.int option
val asReal   : json -> real option               (* JReal, or JInt converted *)
val asArray  : json -> json list option
val asObject : json -> (string * json) list option
val typeName : json -> string    (* null boolean number string array object *)

(* comparing *)
val equal        : json * json -> bool
val equalOrdered : json * json -> bool
val compare      : json * json -> order

(* editing objects *)
val insert : string * json -> json -> json
val remove : string -> json -> json
val merge  : json * json -> json

(* whole-tree transforms *)
val sortKeys  : json -> json
val dedupKeys : Json.dupPolicy -> json -> json
val map  : (json -> json) -> json -> json            (* bottom-up *)
val fold : (json * 'a -> 'a) -> 'a -> json -> 'a     (* container, then children *)
```

- Nothing raises except `dedupKeys Json.RejectDup` (`Json.DuplicateKey k`). An
  accessor on the wrong kind of value gives `NONE` or `[]`; `insert` and
  `remove` return a non-object unchanged.
- `equal` compares the JSON values: member order does not matter, and
  `JInt n` equals `JReal r` when they are the same number, compared exactly.
  Reals compare by `Real.==` (0.0 equals -0.0; NaN equals nothing). Objects
  that repeat a key are equal when the values under each key match in order.
- `equalOrdered` compares the trees as built: member order and `JInt` vs
  `JReal` both matter.
- `compare` is a total order for using `json` as a map key:
  null < boolean < `JInt` < `JReal` < string < array < object, NaN greatest
  among reals. Away from NaN it is `EQUAL` exactly when `equalOrdered` holds.
- `insert (k, v)` replaces the first member named `k` in place (dropping later
  repeats) or appends. `merge (a, b)` keeps `a`'s members in order, merging
  each with `b`'s member of the same key (objects recursively, otherwise `b`
  wins), then appends `b`'s new keys.
- `asReal (JInt n)` rounds to the nearest real (ties to even) and is `NONE`
  when `n` is beyond the range of `real`.

### Example

```sml
open Json

val Ok v = parseJson "{ \"name\": \"ml\", \"nums\": [1, 2.5, -3] }"
(* v = JObj [("name", JStr "ml"),
             ("nums", JArr [JInt 1, JReal 2.5, JInt ~3])] *)

val compact = JsonPretty.toString v
(* {"name":"ml","nums":[1,2.5000000000000000e0,-3]} *)

val short = JsonPretty.toStringWith
              { indent = SOME 2, sortKeys = false, asciiOnly = false
              , escapeSlash = false, nonFinite = JsonPretty.AsNull
              , shortReals = true } v
(* {
     "name": "ml",
     "nums": [
       1,
       2.5,
       -3
     ]
   } *)

val name = Option.mapPartial JsonUtil.asString (JsonUtil.get v "name")
(* SOME "ml" *)

val checked =
  case parseTextWith { maxDepth = SOME 32, duplicateKeys = RejectDup
                     , allowBom = false, validateUtf8 = true }
                     "{\"a\":1,\"a\":2}" of
      Parsed j => "ok"
    | ParseFailed e => parseErrorToString e
(* "parse error at line 1, column 8: duplicate key \"a\"" *)
```

## Example

```sml
open Json

val Ok v = parseJson "{ \"name\": \"ml\", \"nums\": [1, 2.5, -3] }"
(* v = JObj [("name", JStr "ml"),
             ("nums", JArr [JInt 1, JReal 2.5, JInt ~3])] *)

val compact = JsonPretty.toString v
(* {"name":"ml","nums":[1,2.5,-3]} *)

val pretty = JsonPretty.toStringIndent 2 v
(* {
     "name": "ml",
     "nums": [
       1,
       2.5,
       -3
     ]
   } *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
parses a small JSON document, round-trips it through both serializers, narrows
a field with `asInt`, reports a parse error on invalid input, and then shows
`parseTextWith`, the `JsonUtil` accessors and `toStringWith` (output is
byte-identical under MLton and Poly/ML — note `2.5` re-serializes in the
library's deterministic scientific form by default, and as `2.5` with
`shortReals`):

```
Input document:
{"name":"sml-json","stable":true,"count":42,"ratio":2.5,"tags":["json","parser"],"meta":null}

Compact round-trip (JsonPretty.toString):
{"name":"sml-json","stable":true,"count":42,"ratio":2.5000000000000000e0,"tags":["json","parser"],"meta":null}

Indented round-trip (JsonPretty.toStringIndent 2):
{
  "name": "sml-json",
  "stable": true,
  "count": 42,
  "ratio": 2.5000000000000000e0,
  "tags": [
    "json",
    "parser"
  ],
  "meta": null
}

Json.asInt on the "count" field: 42

Parsing invalid JSON ("{"):
  parse error at line 1, column 2: expected '}'

Json.parseText with a duplicate-key policy and UTF-8 validation:
  {"a":1,"b":[true,null]}  =>  {"a":1,"b":[true,null]}
  {"a":1,"a":2}  =>  parse error at line 1, column 8: duplicate key "a"
  [1,x]  =>  parse error at line 1, column 4: expected JSON value

JsonUtil accessors on the first document:
  name  = sml-json
  tags[1] = parser
  type of ratio = number
  keys  = name,stable,count,ratio,tags,meta

JsonUtil.equal ignores member order and 1 vs 1.0:
  equal = true, equalOrdered = false

JsonPretty.toStringWith (sorted keys, short reals, ASCII only):
{
  "caf\u00e9": 0.1,
  "count": 42,
  "meta": null,
  "name": "sml-json",
  "ratio": 2.5,
  "stable": true,
  "tags": [
    "json",
    "parser"
  ]
}
```

## CLI: `jsonfmt`

Reads JSON from stdin, validates it, and writes it back out.

```sh
make fmt                                  # builds bin/jsonfmt (MLton)

echo '{"b":2,"a":[1,2,3]}' | bin/jsonfmt        # pretty (2-space indent)
echo '{"b":2,"a":[1,2,3]}' | bin/jsonfmt -c      # compact / minified
echo '{"b":2,"a":[1,2,3]}' | bin/jsonfmt -i 4    # pretty, 4-space indent
```

Exits non-zero and prints a parse error to stderr on invalid input.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both, then check their output is byte-identical
make example     # build + run the demo (MLton); example-poly for Poly/ML
make fmt         # build the jsonfmt CLI (MLton only)
make clean
```

The suite has 755 checks: unit tests for every function, property tests
(via the vendored `sml-check`) that compare the two parsers with each other,
the serializers with their earlier implementation, and the real reader and
`realToString` with exact-arithmetic references, and a parsing corpus of 315 cases modelled on
[JSONTestSuite](https://github.com/nst/JSONTestSuite) in
`test/conformance.sml`. Both compilers must print the same output.

## Layout

```
sml-json/
  sml.pkg                         smlpkg manifest (documents the upstream deps)
  Makefile                        MLton + Poly/ML targets
  .github/workflows/ci.yml        CI: MLton + Poly/ML
  lib/github.com/sjqtentacles/
    sml-parsec/      vendored sml-parsec (the library's only dependency)
    sml-check/ sml-prng/ sml-test/   vendored, used by the tests only
  src/
    json.sig         signature JSON
    json.sml         datatype json, parseJson, parseText, member-list helpers
    jsonPretty.sml   JsonPretty: serializers, options, realToString
    jsonUtil.sig     signature JSON_UTIL
    jsonUtil.sml     JsonUtil: accessors, equality, object helpers
    json.mlb         basis + vendored parsec.mlb + src files
  examples/
    demo.sml         parse / round-trip / accessors / options walkthrough
    sources.mlb
  test/
    sources.mlb      sml-prng, sml-test, sml-check, the library, the suite
    harness.sml      check helpers shared by the suite
    test.sml         parser and serializer tests, properties (sml-check)
    features.sml     parseText, JsonUtil, toStringWith, realToString
    conformance.sml  parsing corpus modelled on JSONTestSuite
  cli/
    jsonfmt.sml      CLI source (MLton-only)
    jsonfmt.mlb
  tools/polybuild    expands an .mlb for Poly/ML
  bin/                              build output only (git-ignored)
```

## Vendoring note

This repo vendors `sml-parsec` under
`lib/github.com/sjqtentacles/sml-parsec/` (committed, no network required to
build). `sml.pkg` records the upstream dependency
(`require github.com/sjqtentacles/sml-parsec`) for users who prefer
`smlpkg sync`, but the build uses the committed copy. `sml-check`, with the
`sml-prng` and `sml-test` it needs, is vendored the same way for the test
suite only.

If you list this library's files yourself instead of including
`src/json.mlb`, add `jsonUtil.sig` and `jsonUtil.sml` after `jsonPretty.sml`
to get `JsonUtil`; `json.sml` and `jsonPretty.sml` do not depend on them.

## License

MIT.
