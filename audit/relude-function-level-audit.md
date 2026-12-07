# relude Function-Level Semantic Audit

Date: 2026-04-25

## Scope

This audit compares public declarations from original `src` and `src/js` against the ReScript port's `src` and `src/js`. The complete declaration list is in `relude-api-coverage-matrix.csv`.

## Audit Method

- Required declaration scan was run using `rg -n "^(module type|module|type|let|external|include)\\b" src` in both repositories.
- A broader declaration pass also captured nested declarations with leading indentation for modules, functors, module types, functions, externals, includes, and infix bindings.
- Public function families were checked for argument order, constructor returns, infix direction, functor inputs/outputs, and ReScript v12 interop replacements.
- Source-level signature and semantic parity is summarized in `source-audit.md`.

## Public API Matrix Summary

| Kind | Rows |
|---|---:|
| module | 1318 |
| type | 433 |
| let | 3302 |
| functor | 143 |
| infix | 46 |
| module type | 44 |
| external | 4 |

| Status | Rows |
|---|---:|
| equivalent | 3991 |
| renamed-equivalent | 74 |
| port-only | 1225 |
| missing | 0 |
| signature-mismatch | 0 |
| behavior-mismatch | 0 |

## Function-by-Function Pass

The generated function inventory is `relude-function-by-function-audit.csv`.

| Classification | Rows |
|---|---:|
| Same signature after syntax migration | 2144 |
| Same or matrix-paired signature after syntax migration | 64 |
| Same public signature after JSON/HMap migration | 155 |
| Same signature with documented runtime difference | 5 |
| Call shape changed for ReScript uncurried wrappers | 12 |
| Type migrated | 2 |
| Port-only helper/support | 162 |

## Module Family Findings

| Family | Result | Semantic notes |
|---|---|---|
| Root re-exports and globals | equivalent | Public module aliases are preserved. Port-only omissions are not present in current branch. |
| Primitive modules | equivalent with documented parsing differences | Bool, Int, Float, String, Decimal, Unit, Void, Eq, Ord, Ordering preserve argument order and constructors. Number parser strictness differs where ReScript delegates to JavaScript parsers. |
| Collections | equivalent | Array, List, Option, Map, Set, NonEmpty, HList, HMap, Sequence, and zipper modules preserve function surfaces. The port uses native ReScript syntax and compatibility shims where needed. |
| Typeclass instances/extensions | equivalent | Functor/applicative/monad/foldable/ord/eq helpers preserve infix direction and generated helper behavior. Point-free ReasonML forms were expanded where ReScript uncurried mode requires explicit lambdas. |
| Monad transformers | equivalent | OptionT, ResultT, ReaderT, StateT, WriterT, RIO, RWST, ContT, Free Applicative, and Free Monad compile and are exercised by translated or port-only regression tests. |
| JS interop | equivalent with documented type migration | JSON APIs use `JSON.t`/`JSON.*`; Promise error surface uses `exn` because the original `Js.Promise.error` surface is gone in ReScript v12. |

## Curried to Uncurried Review

Reviewed patterns include point-free composition, placeholders such as `F.map(f, _)`, applicative/monadic infix rewrites, and explicit wrappers replacing ReasonML curried shorthand. No current behavior mismatches were found beyond documented parser and Promise error type differences.

## Signature and Semantic Review

The audit checks same type signatures, same function signatures, same semantics, and same or similar implementation. ReScript syntax migrations are accepted only when the public shape remains the same or the migration is explicitly documented.

Non-language-only findings are summarized in `relude-function-and-test-differences.md`.

## Compile Witnesses

The port build passes and the matrix marks declarations as witnessed by source review and compile success. Port-only module type/functor support is specifically covered by existing tests such as RWST, transformers, collection instances, and the HMap/Map compatibility shim.
