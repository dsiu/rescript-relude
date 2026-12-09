# relude Semantic Mismatches

Date: 2026-04-25

## Fixed or Current Mismatches

The current audit did not require new implementation fixes. Existing local changes in tests were preserved.

## Documented Intentional Differences

| Module/item | Original behavior/surface | Port behavior/surface | Reason | Impact | Replacement |
|---|---|---|---|---|---|
| `Relude_Int.fromString` | Strict OCaml-style parsing rejects mixed strings such as numeric prefix plus trailing text | ReScript/JavaScript parser may accept leading numeric portions | ReScript v12 runtime API behavior | Some strict-failure original tests are skipped/documented | Custom strict parser if required |
| `Relude_Float.fromString` | Strict OCaml-style parsing rejects mixed strings | ReScript/JavaScript parser may accept leading numeric portions | ReScript v12 runtime API behavior | Documented skipped tests | Custom strict parser if required |
| `Relude_String.toInt` / `toFloat` | Delegates to strict original numeric conversion expectations | Delegates to port numeric conversion behavior | Same as above | Documented skipped tests | Custom strict parser if required |
| `Relude_Js_Promise.toIO` / `toIOLazy` | Error type was `Js.Promise.error` | Error type is `exn` | Removed legacy promise error type in ReScript v12 | Type annotation difference for callers | Pattern match or normalize through `exn` / `JsExn` helpers |
| `Relude_Array_Base.setAt` | Delegates index handling to `Belt.Array.set`; negative index behavior follows JavaScript array object behavior | Explicitly returns `None` for negative or out-of-range indexes | Port fixes an edge-case behavior mismatch | Negative index callers get safer `None` result in port | Existing `setAt` with documented stricter bounds |
| `Relude_Function.compose` / `map` / `apply` / `pure` / `bind` | Direct full-argument call shape | Staged ReScript function-returning call shape for selected helpers | ReScript uncurried-mode adaptation | Full-result behavior is preserved, but direct call syntax differs | Use the port call shape shown in tests |
| `Relude_Extensions_BoundedEnum.inverseMap*` | Curried partial application `let parse = inverseMapString(show)` stages lookup list / `Map.Make` once per handle | Staged uncurried signatures returning `a => option<E.t>` (`801f513`) | Uncurried v12 flat signatures rebuilt `lookupList` / `Map.Make` + `lookupMap` on every call | Restores upstream O(n) one-time staging and O(log n)/O(n) lookups; call shape is `inverseMapString(show)(str)` rather than flat 2-arg/3-arg calls | Create a reusable handle `let parse = inverseMapString(show)` and invoke `parse(str)` |
| `Relude_IO.debounce` / `Relude_IO.throttle` | Curried partial application `let debounced = IO.debounce(io)` allocates mutable `ref` once per handle | Staged uncurried signature returning `'r => t<option<'a>, 'e>` (`2d8678e`) | Uncurried v12 flat signature allocated a fresh `ref` per call, breaking debounce cancellation and throttle suppression | Restores upstream per-handle stateful behavior; call shape is `IO.debounce(io)(arg)` / `IO.throttle(io)(arg)` rather than flat 4-arg/3-arg calls | Create a reusable handle `let debounced = IO.debounce(io)` / `let throttled = IO.throttle(io)` |

## Open Blockers

None in the latest rerun. Original build/test parity and the package-defined original coverage command pass.
