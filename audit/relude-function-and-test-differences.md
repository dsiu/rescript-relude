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
| `Relude_IO.unsafeRunAsyncPar2` / `unsafeRunAsyncPar3` | bug fix diverging from upstream (PR #1) | No completion guard; multi-shot `Async` callbacks can invoke `onDone` more than once | Guards completion with `isDone` so `onDone` is invoked at most once | Prevents duplicate side effects from multi-shot callbacks | Z3 + Node suite (`verification/io-parallel-error/verify.mjs`) and `Relude_IO_test.res` |
| `Relude_IO.catchErrorApply` / `flipApply` / `summonErrorApply` | bug fix diverging from upstream (PR #1) | Hand-rolled `Apply` AST rewriters short-circuit on left-hand `Throw` and serialize branches, disagreeing with `unsafeRunAsync` | Delegates to `unsafeRunAsyncPar2` + `Relude_Result.apply`, matching `unsafeRunAsync` and preserving parallelism | Dual-error `Apply` pipelines now observe the same right-hand error as `unsafeRunAsync` | Z3 + Node suite (`verification/io-parallel-error/verify.mjs`) and `Relude_IO_test.res` |
| `Relude_Extensions_BoundedEnum.fromThenToAsList` | bug fix diverging from upstream (PR #2) | Loops forever on zero step, overshoots interior `finish`, walks past `finish` on wrong direction, and wraps 32-bit `int` | Exhaustive `switch` on `E.compare`, stops at `finish`, returns `list{}` on zero-step/wrong direction, uses overflow-free float stepping | Guaranteed termination, exact bounds, and 32-bit safety | Z3 + Node suite (`verification/bounded-enum-from-then-to/verify.mjs`) and `Relude_Extensions_Enum_test.res` |
| `Relude_Throttle.throttle` | bug fix diverging from upstream (PR #3) | Separate `isThrottled` ref not cleared by `cancel()`; `f()` runs before `setTimeout`, so `cancel()`, exceptions in `f()`, or re-entrant `cancel()` leave flag/timer state incoherent or bricked | Derives `isThrottled()` from `timerId` (`Option.isSome`) and arms `setTimeout` before invoking `f()` | `cancel()`, thrown callbacks, and re-entrant `cancel()` keep throttle state coherent and unbricked | Z3 + Node suite (`verification/throttle-debounce-state/verify.mjs`) and `Relude_Throttle_test.res` |
| `Relude_Debounce.debounce` | bug fix diverging from upstream (PR #3) | Clears `timerId := None` after `f()` in timer callback; re-entrant calls leak an uncancellable timer and exceptions leave `isScheduled()` stuck `true` | Clears `timerId := None` before invoking `f()` in the `setTimeout` callback | Re-entrant calls stay scheduled/cancellable and thrown callbacks leave `isScheduled()` `false` | Z3 + Node suite (`verification/throttle-debounce-state/verify.mjs`) and `Relude_Debounce_test.res` |
| `Relude_Float.bottom` / `fractionalPart` / `round` | bug fix diverging from upstream (PR #4) | `bottom` is smallest positive float (`min_float`/`Number.MIN_VALUE`), `fractionalPart` wraps 32-bit `int` for `\|v\| > 2^31 - 1`, and `round` rounds negative non-half floats in the wrong direction (`round(-1.2) == -2.0`) | `bottom` is `-.Float.Constants.maxValue`, `fractionalPart` uses `absV -. Math.floor(absV)`, and `round` delegates to `Math.round` | Finite bounds `bottom <= x <= top`, `0 <= fractionalPart(v) < 1`, and `\|round(v) - v\| <= 0.5` hold for all finite IEEE-754 `Float64` values | Z3 `QF_FP` + Node suite (`verification/float-rounding-bounds/verify.mjs`) and `Relude_Float_test.res` |
| `Relude_Timer.repeatTimes` | bug fix diverging from upstream (PR #5) | Schedules an infinite interval for `times <= 0`, invokes `f()` before incrementing `callCount`/cancelling (so throwing callbacks overshoot `times`), and `cancel()` leaves `timerId` set to `Some(id)` | Returns a no-op cancel without scheduling when `times <= 0`, increments `callCount` and cancels on `>= times` before invoking `f()`, and resets `timerId := None` in `cancel()` | Prevents infinite interval leaks on non-positive `times`, bounds invocations under thrown callbacks, and makes `cancel()` idempotent | Z3 `QF_LIA` + Node suite (`verification/timer-repeat-times/verify.mjs`) and `Relude_Timer_test.res` |
| `Relude_SequenceZipper.WithSequence.moveToIndexWithMod` | bug fix diverging from upstream (PR #6) | Uses truncated `mod` (`Caml_int32.mod_`), so negative targets not divisible by `length(z)` remain negative and throw in `Option.getOrThrow` despite returning `t<'a>` | Uses overflow-free Euclidean modulo (`rem < 0 ? rem + len : rem`), keeping `modTarget` in `[0, len)` for all 32-bit signed `int` targets | Eliminates crashes on negative indices (including `Int.bottom`) for `ListZipper` and `ArrayZipper` while preserving non-negative behavior | Z3 `QF_NIA` + Node suite (`verification/zipper-mod-and-list-chunk/verify.mjs`) and `Relude_ListZipper_test.res` |
| `Relude_List_Base.chunk` | bug fix diverging from upstream (PR #6) | Lacks `size < 1` guard, causing infinite recursion (`RangeError: Maximum call stack size exceeded`) on `size <= 0` for non-empty lists and `size < 0` for `list{}` | Guards `size < 1` or `length <= size` via exhaustive `switch`, returning `list{xs}` for `size <= 0` (matching `Relude_Array_Base.chunk`) | Guarantees termination on non-positive chunk sizes and matches `Array.chunk` | Z3 `QF_LIA` + Node suite (`verification/zipper-mod-and-list-chunk/verify.mjs`) and `Relude_List_test.res` |
| `Relude_IO.debounce` | v12-port bug fix restoring upstream parity (`3bc0c11`) | Uses physical identity `(===)(debouncedIO)` on `Async` tokens | Initial v12 port mistakenly used structural `\"=="` (`Primitive_object.equal`), throwing `Invalid_argument("equal: functional value")` on distinct `Async` tokens; fixed to `x => debouncedIO === x` | Eliminates runtime `Invalid_argument` crash when comparing distinct `delay` tokens and restores upstream parity | Z3 `QF_LIA` + Node suite (`verification/io-debounce-equality/verify.mjs`) and `Relude_IO_test.res` |
| `Relude_IO.debounce` / `Relude_IO.throttle` | v12-port bug fix restoring upstream staged-handle semantics (`2d8678e`) | Curried application `let debounced = IO.debounce(io)` / `let throttled = IO.throttle(io)` allocates `ref` state once per handle | Initial v12 uncurried port collapsed `'r` into the outer parameter list, allocating a fresh `ref` per call so `debounce` never cancelled and `throttle` never throttled; fixed by staging both to return `'r => t<option<'a>, 'e>` | Restores per-handle debounce cancellation and throttle suppression with independent handle isolation; callers invoke `IO.debounce(io)(arg)` / `IO.throttle(io)(arg)` | Z3 `QF_LIA` + Node suite (`verification/io-debounce-throttle-staging/verify.mjs`) and `Relude_IO_test.res` |
| `Relude_IO.debounce(~immediate=true)` | bug fix diverging from upstream (`c18372b`) | On leading `(true, None)` calls, `immediatelyRanIO->getOrElse(debouncedIO)` discards the cooldown timer after mutating `currentlyDebouncedIO := Some(...)`, leaving the ref permanently stuck if no second call arrives within `intervalMs` | Exhaustive `switch` runs `startDebouncedIO()->unsafeRunAsync(ignore, _)` on `(true, None)` so the cooldown timer always resets `currentlyDebouncedIO := None` after `intervalMs` | Prevents permanent lock-up after solo leading calls while preserving burst trailing and non-immediate semantics | Z3 `QF_LIA` + Node suite (`verification/io-debounce-immediate/verify.mjs`) and `Relude_IO_test.res` |
| `Relude_NonEmpty.WithSequence.mkString` (and `showBy` / `show`) | bug fix diverging from upstream (`ed2268a`) | Unconditionally concatenates `y ++ delim ++ TailSequence.mkString(delim, ys)`, appending a trailing delimiter on singleton `NonEmpty` values (`mkString(",", one("a")) == "a,"`, `show` == `"[!1, !]"`) | Exhaustive `switch TailSequence.isEmpty(ys)` returns `y` for empty tails and `y ++ delim ++ TailSequence.mkString(delim, ys)` for non-empty tails | Omits trailing delimiter on singleton `NonEmpty.List`/`NonEmpty.Array` while preserving delimiters for non-empty tails including empty-string elements (`make("a", [""])` -> `"a,"`) | Z3 `QF_SLIA` + Node suite (`verification/nonempty-mkstring/verify.mjs`) and `Relude_NonEmpty_test.res` |

## Test Differences

| Test area | Difference | Status |
|---|---|---|
| `Relude_Int_test` parser failures | Two original runnable parser tests are retained as `Skip.test` entries | documented runtime difference |
| `Relude_Float_test` parser failures | One original runnable parser test is retained as `Skip.test` | documented runtime difference |
| `Relude_String_test` parser failures | Two original runnable parser tests are retained as `Skip.test` entries | documented runtime difference |
| `Relude_Array_test` | Five port-only regression tests cover `setAt`, `shuffle`, and `shuffleInPlace` | additive port regression coverage |
| `Relude_RWST_test` | Port-only RWST regression suite | additive coverage for ported transformer behavior |
| `Relude_IO_test` | Five post-port regression tests for `Par2`/`Par3` duplicate callbacks and `Apply` error precedence (PR #1) | additive bug-fix regression coverage |
| `Relude_Extensions_Enum_test` | Post-port regression tests for `fromThenToAsList` zero step, interior finish, wrong direction, and 32-bit bounds (PR #2) | additive bug-fix regression coverage |
| `Relude_Throttle_test` | Three post-port regression tests for `cancel`, exception in callback, and re-entrant `cancel` (PR #3) | additive bug-fix regression coverage |
| `Relude_Debounce_test` | Two post-port regression tests for re-entrant call in callback and exception in callback (PR #3) | additive bug-fix regression coverage |
| `Relude_Float_test` | Three post-port regression tests for `bottom`/`top` bounds, large-float `fractionalPart`, and negative non-half/large-float `round` (PR #4) | additive bug-fix regression coverage |
| `Relude_Timer_test` | Three post-port regression tests for non-positive `times`, throwing callback bounds/cleanup, and manual/re-entrant `cancel()` (PR #5) | additive bug-fix regression coverage |
| `Relude_ListZipper_test` | Post-port regression test `moveToIndexWithMod negative indices` covering `ListZipper` and `ArrayZipper` (PR #6) | additive bug-fix regression coverage |
| `Relude_List_test` | Post-port regression test `chunk non-positive size` (PR #6) | additive bug-fix regression coverage |
| `Relude_IO_test` (`IO debounce`) | Post-port regression test `debounce uses physical equality without throwing on functional Async tokens` (`3bc0c11`) | additive bug-fix regression coverage |
| `Relude_IO_test` (`IO debounce`, `IO throttle`) | Two post-port fake-timer regression tests for staged debounce burst cancellation, throttle window suppression, and independent handle isolation (`2d8678e`) | additive bug-fix regression coverage |
| `Relude_IO_test` (`IO debounce`) | Two post-port fake-timer regression tests for `debounce(~immediate=true)` solo leading cooldown recovery, burst within `intervalMs`, and post-burst leading calls (`c18372b`) | additive bug-fix regression coverage |
| `Relude_NonEmpty_test` | Post-port regression tests for `mkString` and `show`/`showBy` singleton and empty-string tail elements on `NonEmpty.List` and `NonEmpty.Array` (`ed2268a`) | additive bug-fix regression coverage |

## Conclusion

Most function bodies are direct ReasonML-to-ReScript translations or ReScript v12 API migrations. The differences above are the known places where the port is not merely the same implementation in another syntax.
