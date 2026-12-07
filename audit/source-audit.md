# relude Source Signature and Semantic Parity Audit

Date: 2026-04-25

## Scope

This report compares the original ReasonML/Melange source tree against the ReScript v12 port for source-level parity:

- same public type signatures, allowing only ReScript syntax migration and documented type migrations;
- same public function signatures, including arity, argument order, return shape, infix direction, functor inputs, and module type outputs;
- same runtime semantics unless explicitly documented;
- same or similar implementation structure, with intentional ReScript v12 rewrites documented separately.

## Inventory

| Metric | Count |
|---|---:|
| Original source artifacts | 106 |
| Port source artifacts | 108 |
| Paired original-to-port source artifacts | 106 |
| Original-only source artifacts | 0 |
| Port-only source artifacts | 2 |
| Public API matrix rows | 5290 |

Port-only source artifacts are `src/ocaml/ocaml_map.res` and `src/ocaml/ocaml_map.resi`. They support the ReScript v12 HMap/Map implementation and do not replace a missing original public module.

## Signature Parity

The required `rg -n "^(module type|module|type|let|external|include)\\b" src` scan was run in both repositories. A broader nested scan captured module types, functors, nested modules, types, functions, externals, includes, and infix bindings.

The declaration-level result is in `relude-api-coverage-matrix.csv`:

| Status | Rows |
|---|---:|
| equivalent | 3991 |
| renamed-equivalent | 74 |
| port-only | 1225 |
| missing | 0 |
| signature-mismatch | 0 |
| behavior-mismatch | 0 |

The `renamed-equivalent` rows are syntax or naming-shape translations such as ReasonML generic syntax to ReScript generic syntax, quoted operator definitions, or explicit wrapper helpers needed in ReScript uncurried mode. They are not missing source items.

The generated function-level inventory is `relude-function-by-function-audit.csv`.

| Function audit metric | Count |
|---|---:|
| Source function-like rows | 2549 |
| Paired source rows | 2323 |
| Rows paired through API matrix because scanner paths differed | 64 |
| Port-only helper/support rows | 162 |

## Semantic Parity

The port preserves function behavior, constructors, result shapes, infix direction, law helpers, and module/functor surfaces except for documented runtime/API migrations:

| Area | Original surface | Port surface | Status |
|---|---|---|---|
| Numeric parsing | OCaml-style strict parser expectations | ReScript/JavaScript parser behavior | documented semantic difference |
| Promise rejection type | `Js.Promise.error` | `exn` / `JsExn`-compatible handling | documented type migration |
| JSON interop | legacy `Js.Json`/dict style | `JSON.t` / `JSON.*` APIs | intentional ReScript v12 rewrite |
| HMap map support | OCaml/Reason map support | ReScript compatibility shim | implementation support, public API preserved |
| Curried shorthand | ReasonML curried/point-free forms | explicit ReScript wrappers | implementation rewrite, public behavior preserved |

## Implementation Parity

Most source files are direct translations from ReasonML syntax to ReScript syntax. Material implementation differences are documented in `relude-implementation-differences.md`; known semantic mismatches are documented in `relude-semantic-mismatches.md`.

Non-language-only source and test differences found by the per-function pass are listed in `relude-function-and-test-differences.md`. No implementation change was made in this pass.
