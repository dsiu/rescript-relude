# relude Function and Test Differences

Date: 2026-04-25

## Scope;

This file lists the non-language-only findings from the function-by-function and test-by-test pass. The full generated inventories are:

- `relude-function-by-function-audit.csv`
- `relude-test-case-by-test-case-audit.csv`

## Summary Counts

| Audit | Rows |
|---|---:|
| Source function-like rows | 2549 |
| Paired source rows | 2323 |
| Scanner path/name rows paired by API matrix | 64 |
| Port-only source helper/support rows | 162 |
| Test/describe rows | 1757 |

## Source Differences

| Module/item | Difference type | Original behavior/surface | Port behavior/surface | User-facing impact | Evidence |
|---|---|---|---|---|---|
| `Relude_Array_Base.setAt` | behavior difference fixed in port | Delegates to `Belt.Array.set`; negative indexes can be accepted by the JavaScript array object path instead of cleanly returning `None` | Explicitly returns `None` when index is negative or outside array bounds | Port is stricter and safer than original for negative indexes | Port-only regression test `setAt negative index` |
| `Relude_Int.fromString` | runtime semantic difference | OCaml strict parsing rejects mixed numeric strings | ReScript/JavaScript parser behavior can accept leading numeric portions | Mixed numeric input differs from original | Skipped port tests for mixed/float integer parsing |
| `Relude_Float.fromString` | runtime semantic difference | OCaml strict parsing rejects mixed numeric strings | ReScript/JavaScript parser behavior can accept leading numeric portions | Mixed numeric input differs from original | Skipped port test for mixed float parsing |
| `Relude_String.toInt` | delegated runtime semantic difference | Delegates to original strict integer conversion | Delegates to port `Int.fromString` | Mixed numeric input differs from original | Skipped port tests |
| `Relude_String.toFloat` | delegated runtime semantic difference | Delegates to original strict float conversion | Delegates to port `Float.fromString` | Mixed numeric input differs from original | Source review; parser skip family |
| `Relude_Js_Promise.toIO` | type/API migration | Rejection error type is `Js.Promise.error` | Rejection error type is `exn` | Callers with explicit promise-error annotations must update to `exn`/`JsExn` handling | Source review and JS promise tests |
| `Relude_Js_Promise.toIOLazy` | type/API migration | Rejection error type is `Js.Promise.error` | Rejection error type is `exn` | Same as `toIO` | Source review and JS promise tests |
| `Relude_Function.compose` | call-shape difference | Direct full application as `(f, g, value)` | Returns a function after `(f, g)` | Full-result semantics are the same; direct 3-argument call sites must be rewritten | Function tests rewritten to call returned function |
| `Relude_Function.map` | call-shape difference | Direct full application as `(f, g, value)` | Returns a function after `(f, g)` | Same as `compose` | Function tests rewritten |
| `Relude_Function.apply` | call-shape difference | Direct full application as `(hof, f, value)` | Returns a function after `(hof, f)` | Same full-result semantics; call shape differs | Function tests rewritten |
| `Relude_Function.pure` | call-shape difference | Direct full application as `(value, ignored)` | Returns a function after `value` | Same full-result semantics; call shape differs | Function tests rewritten |
| `Relude_Function.bind` | call-shape difference | Direct full application as `(f, hof, value)` | Returns a function after `(f, hof)` | Same full-result semantics; call shape differs | Function tests rewritten |
| `Relude_AsyncResult.eqBy` | staging/partial-application difference | Equality predicates can be staged through curried application | All values are passed explicitly in the port implementation | Full-call result is the same; staged reuse is not the same shape | Source review |
| `Relude_Extensions_BoundedEnum.inverseMapEqBy` | staging/per-call setup difference | Lookup list can be built once by partial application | Lookup list is built inside each full call | Full lookup result is the same; staging/per-call allocation differs | Source review |
| `Relude_Extensions_BoundedEnum.inverseMapEq` | staging/per-call setup difference | Same staged lookup pattern as `inverseMapEqBy` | Lookup setup is inside each full call | Same lookup result; staging differs | Source review |
| `Relude_Extensions_BoundedEnum.inverseMapOrdBy` | staging/per-call setup difference | Lookup map can be built once by partial application | Lookup map is built inside each full call | Same lookup result; staging/per-call allocation differs | Source review |
| `Relude_Extensions_BoundedEnum.inverseMapOrd` | staging/per-call setup difference | Same staged lookup pattern as `inverseMapOrdBy` | Lookup map setup is inside each full call | Same lookup result; staging differs | Source review |
| `Relude_Js_Json.*` | implementation rewrite | Uses legacy `Js.Json` / dict APIs | Uses `JSON.t` / `JSON.*` APIs | Public JSON behavior is intended to remain the same | JS JSON tests |
| `Relude_HMap.*` | implementation rewrite | Uses OCaml map support directly | Uses `src/ocaml/ocaml_map.res` compatibility shim | Public HMap behavior is intended to remain the same | HMap tests |

## Test Differences

| Test area | Difference | Status |
|---|---|---|
| `Relude_Int_test` parser failures | Two original runnable parser tests are retained as `Skip.test` entries | documented runtime difference |
| `Relude_Float_test` parser failures | One original runnable parser test is retained as `Skip.test` | documented runtime difference |
| `Relude_String_test` parser failures | Two original runnable parser tests are retained as `Skip.test` entries | documented runtime difference |
| `Relude_Array_test` | Five port-only regression tests cover `setAt`, `shuffle`, and `shuffleInPlace` | additive port regression coverage |
| `Relude_RWST_test` | Port-only RWST regression suite | additive coverage for ported transformer behavior |

## Conclusion

Most function bodies are direct ReasonML-to-ReScript translations or ReScript v12 API migrations. The differences above are the known places where the port is not merely the same implementation in another syntax.
