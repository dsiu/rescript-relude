# Divergences from Original Relude

This document records every intentional behavioral change in this ReScript v12 port that diverges from original Relude (`reazen/relude`, `upstream/v1` commit `5bb30c6`) and from the initial port.

For the initial port's syntax, API-migration, and parser differences (such as `Int.fromString`, `Js_Promise.toIO`, `Function.*` call shape, and `Array.setAt`), see [audit/relude-function-and-test-differences.md](audit/relude-function-and-test-differences.md).

## Post-Port Bug Fixes (Diverging from Upstream)

### 1. `Relude_IO`: Parallel join duplicate-callback guard and `Apply` error precedence

- **PR / Commits:** [PR #1](https://github.com/dsiu/rescript-relude/pull/1) (`b08accb`, merged in `2031186`)
- **Affected functions:**
  - `Relude_IO.unsafeRunAsyncPar2` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.unsafeRunAsyncPar3` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.catchErrorApply` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.flipApply` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.summonErrorApply` ([src/Relude_IO.res](src/Relude_IO.res))
- **Upstream & initial port behavior (verified at runtime against upstream `Relude_IO.bs.js`):**
  - `unsafeRunAsyncPar2` and `unsafeRunAsyncPar3` had no completion guard (`isDone`). If a branch's `Async` callback fired more than once after the other branch(es) completed, `onDone` was invoked multiple times.
  - `catchErrorApply`, `flipApply`, and `summonErrorApply` rewrote `Apply` ASTs via `>>>` (`composeAsync`) or `flatMap`, which serialized parallel branches and short-circuited on a left-hand `Throw`, disagreeing with `unsafeRunAsync` (which uses `Relude_Result.apply`, where the right-hand error wins when both branches fail).
    - `catchError` and `flip` on `Apply(Throw("eLeft"), Apply(Async(Error("ef2")), Pure(1)))` observed `"eLeft"` instead of `"ef2"`.
    - `summonError` on `Apply(Throw("eLeft"), SuspendIO(() => Throw("e3")))` returned `Ok(Error("eLeft"))` instead of `Ok(Error("e3"))`.
- **New behavior in this port:**
  - `unsafeRunAsyncPar2` and `unsafeRunAsyncPar3` guard completion with `isDone`, invoking `onDone` at most once.
  - `catchErrorApply`, `flipApply`, and `summonErrorApply` delegate directly to `unsafeRunAsyncPar2` + `Relude_Result.apply`, matching `unsafeRunAsync` by construction and preserving parallelism.
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/io-parallel-error/verify.mjs` (16/16 checks, Z3 + Node; skill `.claude/skills/verify-io-parallel-error/SKILL.md`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`IO parallel join & Apply error precedence regressions`, 5 tests).

---

### 2. `Relude_Extensions_BoundedEnum.fromThenToAsList`: Termination, bounds, direction, and 32-bit overflow

- **PR / Commits:** [PR #2](https://github.com/dsiu/rescript-relude/pull/2) (`1c5e999`, `bca0667`, merged in `9cc949f`)
- **Affected function:**
  - `Relude_Extensions_BoundedEnum.BoundedEnumExtensions.fromThenToAsList` ([src/extensions/Relude_Extensions_BoundedEnum.res](src/extensions/Relude_Extensions_BoundedEnum.res))
- **Upstream & initial port behavior (verified at runtime against upstream `Relude_Extensions_BoundedEnum.bs.js`):**
  - **Infinite loop on zero step:** `fromThenToAsList(~start=Jan, ~next=Jan, ~finish=Dec)` computed `stepInt = 0` and looped forever.
  - **Boundary overshoot:** `fromThenToAsList(~start=Jan, ~next=Mar, ~finish=Apr)` stepped past `Apr` and emitted `list{Jan, Mar, May, Jul, Sep, Nov}` because the loop stopped only on `#equal_to` or `toEnum == None`.
  - **Wrong direction:** `fromThenToAsList(~start=Jun, ~next=Jul, ~finish=Jan)` walked upward to `Dec` instead of returning `list{}`.
  - **32-bit signed integer wraparound:** `nextInt - startInt` and `currentInt + stepInt` wrapped 32-bit signed `int` near `Int.bottom`/`Int.top`.
- **New behavior in this port:**
  - Dispatches exhaustively on `(E.compare(start, finish), E.compare(next, start))`:
    - `start == finish` returns `list{start}`.
    - Zero step (`start != finish` and `next == start`) or wrong direction returns `list{}`.
    - Valid forward/backward progressions step with exact 53-bit `Float.fromInt` arithmetic, stop before crossing `finish`, and accumulate in O(n) with `List.reverse`.
- **Public signature impact:** None. Exported names and types (including `listAppend`) are unchanged.
- **Formal verification:** `node verification/bounded-enum-from-then-to/verify.mjs` (10/10 checks, Z3 + Node; skill `.claude/skills/verify-bounded-enum-from-then-to/SKILL.md`).
- **Regression tests:** `__tests__/extensions/Relude_Extensions_Enum_test.res` (`fromThenToAsList` zero-step/interior/direction cases + `fromThenToAsList extreme 32-bit bounds`).

---

### 3. `Relude_Throttle` and `Relude_Debounce`: Timer state-machine coherence, cancel, exception, and re-entrancy safety

- **PR / Commits:** [PR #3](https://github.com/dsiu/rescript-relude/pull/3) (`dd801b0`)
- **Affected functions:**
  - `Relude_Throttle.throttle` ([src/Relude_Throttle.res](src/Relude_Throttle.res))
  - `Relude_Debounce.debounce` ([src/Relude_Debounce.res](src/Relude_Debounce.res))
- **Upstream & initial port behavior (verified at runtime against compiled `Relude_Throttle.res.mjs` and `Relude_Debounce.res.mjs`):**
  - `Relude_Throttle.throttle` maintained a separate `isThrottled` ref alongside `timerId` and invoked `f()` before arming `setTimeout`:
    - `cancel()` cleared `timerId` without resetting `isThrottled := false`, permanently bricking the handle (`isThrottled() == true` with `0` active timers).
    - If `f()` threw an exception, `isThrottled` remained `true` with no timer armed, permanently bricking the handle.
    - If `f()` re-entrantly called `cancel()`, `attempt()` still armed `setTimeout` afterward, leaving a live timer armed and the handle throttled.
  - `Relude_Debounce.debounce` cleared `timerId := None` *after* invoking `f()` inside the `setTimeout` callback:
    - If `f()` re-entrantly called `debounced.f()`, the outer callback overwrote the newly scheduled `timerId` with `None`, leaking an uncancellable live timer (`isScheduled() == false` with `1` active timer).
    - If `f()` threw an exception inside the timer callback, `timerId := None` never ran, leaving `isScheduled() == true` with `0` active timers.
- **New behavior in this port:**
  - `Relude_Throttle.throttle` removes the redundant `isThrottled` ref, derives `isThrottled()` from `timerId.contents->Relude_Option.isSome`, and arms `setTimeout` before invoking `f()` inside `attempt` (matching on `switch timerId.contents`).
  - `Relude_Debounce.debounce` clears `timerId := None` before invoking `f()` inside the `setTimeout` callback in `schedule`.
- **Public signature impact:** None. Exported `throttled` / `debounced` record types and `throttle` / `debounce` signatures are unchanged.
- **Formal verification:** `node verification/throttle-debounce-state/verify.mjs` (10/10 checks, Z3 + Node; skill `.claude/skills/verify-throttle-debounce-state/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Throttle_test.res` (3 tests: `cancel`, thrown callback, re-entrant `cancel`) and `__tests__/Relude_Debounce_test.res` (2 tests: re-entrant call in callback, thrown callback).

---

### 4. `Relude_Float`: `bottom`, `fractionalPart`, and `round` numeric correctness

- **PR / Commits:** PR #4 (`615a32d`)
- **Affected values and functions:**
  - `Relude_Float.bottom` ([src/Relude_Float.res](src/Relude_Float.res))
  - `Relude_Float.fractionalPart` ([src/Relude_Float.res](src/Relude_Float.res))
  - `Relude_Float.round` ([src/Relude_Float.res](src/Relude_Float.res))
- **Upstream & initial port behavior (verified against upstream `src/Relude_Float.re` and compiled `Relude_Float.bs.js`):**
  - `bottom` was `Stdlib.min_float` upstream (`~2.225e-308`) and `Float.Constants.minValue` (`5e-324`) in the initial port — the smallest *positive* float, violating `bottom <= x` for `0.0` and all negative finite floats.
  - `fractionalPart` truncated via 32-bit `toInt(v)` (`v | 0`), wrapping all floats with `|v| > 2^31 - 1` (e.g., `fractionalPart(3000000000.25)` returned `4294967296.25` instead of `0.25`).
  - `round` branched on `fractionalPart(v) >= 0.5 ? ceil(v) : floor(v)`, rounding negative non-half floats in the wrong direction (e.g., `round(-1.2)` returned `-2.0` and `round(-1.8)` returned `-1.0`, error `0.8 > 0.5`).
- **New behavior in this port:**
  - `bottom` is `-.Float.Constants.maxValue` (`-Number.MAX_VALUE`), satisfying `bottom <= x <= top` for all finite IEEE-754 `Float64` values.
  - `fractionalPart` computes `let absV = abs(v); absV -. Math.floor(absV)`, staying in `[0.0, 1.0)` for all finite `Float64` values without 32-bit integer truncation.
  - `round` delegates directly to `Math.round`, returning the nearest integral float with `|round(v) - v| <= 0.5` and half-ties rounding toward `+infinity` (preserving existing `round(0.5) == 1.0` and `round(-1.5) == -1.0` semantics).
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/float-rounding-bounds/verify.mjs` (9/9 checks, Z3 `QF_FP` + Node; skill `.claude/skills/verify-float-rounding-bounds/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Float_test.res` (3 tests: `bottom and top finite bounds`, `fractionalPart (large floats beyond 32-bit int range)`, and `round (negative non-half and large floats)`).

---

### 5. `Relude_Timer.repeatTimes`: Non-positive `times` guard, exception-safe counting/cleanup, and idempotent `cancel()`

- **PR / Commits:** PR #5 (`e60f03c`, `945ada1`)
- **Affected function:**
  - `Relude_Timer.repeatTimes` ([src/Relude_Timer.res](src/Relude_Timer.res))
- **Upstream & initial port behavior (verified against upstream `src/Relude_Timer.re:30-51` and pre-fix `src/Relude_Timer.res.mjs`):**
  - `times <= 0` unconditionally scheduled `setInterval`; `callCount` incremented from `0` to `1`, so `callCount == times` was never reached and the interval leaked indefinitely.
  - The interval callback invoked `f()` *before* incrementing `callCount` and checking `cancel()`; if `f()` threw an exception, the invocation was not counted and `cancel()` was skipped, allowing `f()` to run past `times` (or indefinitely).
  - `cancel()` called `clearInterval` via `Relude_Option.forEach` without resetting `timerId := None`, causing repeated, post-completion, or re-entrant `cancel()` calls to invoke `clearInterval` redundantly on an already-cleared handle.
- **New behavior in this port:**
  - `times <= 0` returns a no-op cancel function `() => ()` without calling `setInterval`.
  - `cancel()` clears the interval via `Relude_Option.forEach` and resets `timerId := None`.
  - The interval callback increments `callCount` and checks `callCount.contents >= times` (calling `cancel()` when reached) *before* invoking `f()`, ensuring `f()` runs at most `max(0, times)` times and the interval is cleared even if `f()` throws or re-entrantly calls `cancel()`.
- **Public signature impact:** None. Exported names and types (`delay`, `repeat`, `repeatTimes`) are unchanged.
- **Formal verification:** `node verification/timer-repeat-times/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-timer-repeat-times/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Timer_test.res` (3 tests: non-positive `times`, throwing callback bounds/cleanup, and manual/re-entrant `cancel()`).

---

### 6. `Relude_SequenceZipper.moveToIndexWithMod` and `Relude_List_Base.chunk`: Euclidean modulo for negative targets and non-positive chunk size guard

- **PR / Commits:** PR #6 (`b367e07`)
- **Affected functions:**
  - `Relude_SequenceZipper.WithSequence.moveToIndexWithMod` ([src/Relude_SequenceZipper.res](src/Relude_SequenceZipper.res), inherited by `Relude_ListZipper` and `Relude_ArrayZipper`)
  - `Relude_List_Base.chunk` ([src/list/Relude_List_Base.res](src/list/Relude_List_Base.res), re-exported as `Relude_List.chunk` / `Relude.List.chunk`)
- **Upstream & initial port behavior (verified at runtime against upstream `Relude_SequenceZipper.bs.js` and `Relude_List_Base.bs.js`):**
  - `moveToIndexWithMod` used truncated `mod` (`Caml_int32.mod_`), so negative targets not divisible by `length(z)` (e.g., `-1`, `-5`) remained negative, causing `moveToIndex` to return `None` and `Relude_Option.getOrThrow` to throw `Not_found` (upstream) / `TypeError` (v12 port) despite returning `t<'a>`.
  - `List.chunk` lacked the `size < 1` guard present in `Relude_Array_Base.chunk`, causing infinite recursion (`RangeError: Maximum call stack size exceeded`) on `size <= 0` for non-empty lists and `size < 0` for `list{}`.
- **New behavior in this port:**
  - `moveToIndexWithMod` computes overflow-free Euclidean modulo (`let len = length(z); let rem = mod(target, len); switch rem < 0 { | true => rem + len | false => rem }`), keeping `modTarget` in `[0, len)` for all 32-bit signed `int` targets (including negative values and `Int.bottom`) while preserving identical behavior for all non-negative targets.
  - `List.chunk` guards `size < 1 || xs->Relude_List_Instances.length <= size` (using exhaustive `switch`), returning `list{xs}` for `size <= 0` — matching `Relude_Array_Base.chunk` and guaranteeing termination.
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/zipper-mod-and-list-chunk/verify.mjs` (11/11 checks, Z3 `QF_NIA` + `QF_LIA` + Node; skill `.claude/skills/verify-zipper-mod-and-list-chunk/SKILL.md`).
- **Regression tests:** `__tests__/Relude_ListZipper_test.res` (`moveToIndexWithMod negative indices`, covering `ListZipper` and `ArrayZipper`) and `__tests__/Relude_List_test.res` (`chunk non-positive size`).

---

### 7. `Relude_IO.debounce`: Restore physical equality (`===`) on functional `Async` tokens (v12-port bug fix)

- **PR / Commits:** `fix/io-debounce-physical-equality` (`3bc0c11`, PR 1 of 3 in the `Relude_IO.debounce`/`throttle` stack)
- **Affected function:**
  - `Relude_IO.debounce` ([src/Relude_IO.res](src/Relude_IO.res))
- **Initial v12 port behavior (diverging from upstream `relude/src/Relude_IO.re:1522`):**
  - Line 1342 used structural equality `\"=="(debouncedIO, ...)` (compiling to `Primitive_object.equal(debouncedIO, extra)`) instead of upstream's physical identity `(===)(debouncedIO)`. Because `delay(intervalMs)` returns an `Async(onDone => ...)` record containing a function closure, comparing two distinct `delay` tokens threw `Invalid_argument("equal: functional value")` at runtime.
- **New behavior in this port (restores upstream parity):**
  - Uses physical identity `x => debouncedIO === x` (compiling directly to `debouncedIO === x` with zero `Primitive_object.equal` calls), which is total on functional `Async` values and matches upstream Relude.
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/io-debounce-equality/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-io-debounce-equality/SKILL.md`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`debounce uses physical equality without throwing on functional Async tokens`).

---

### 8. `Relude_IO.debounce` and `Relude_IO.throttle`: Stage uncurried signatures to preserve per-handle `ref` state (v12-port bug fix)

- **PR / Commits:** `fix/io-debounce-throttle-staging` (`2d8678e`, PR 2 of 3 in the `Relude_IO.debounce`/`throttle` stack)
- **Affected functions:**
  - `Relude_IO.debounce` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.throttle` ([src/Relude_IO.res](src/Relude_IO.res))
- **Initial v12 port behavior (diverging from upstream `relude/src/Relude_IO.re:1508-1586`):**
  - ReScript v12 uncurried mode collapsed the final `'r` argument into the outer parameter list (`(~immediate=?, ~intervalMs=?, 'r => t<'a, 'e>, 'r) => t<option<'a>, 'e>` and `(~intervalMs=?, 'r => t<'a, 'e>, 'r) => t<option<'a>, 'e>`), freshly allocating `currentlyDebouncedIO = ref(None)` / `currentlyThrottled = ref(false)` and invoking `f(a)` / `f(r)` on every call. Consequently, `debounce` never cancelled prior calls and `throttle` never throttled subsequent calls.
- **New behavior in this port (restores upstream staged-handle semantics):**
  - Both functions are staged to return `'r => t<option<'a>, 'e>`:
    - `debounce: 'r 'a 'e. (~immediate: bool=?, ~intervalMs: int=?, 'r => t<'a, 'e>) => 'r => t<option<'a>, 'e>`
    - `throttle: 'r 'a 'e. (~intervalMs: int=?, 'r => t<'a, 'e>) => 'r => t<option<'a>, 'e>`
  - Mutable `ref` state is allocated once per debounced/throttled handle (`let debounced = IO.debounce(io)` / `let throttled = IO.throttle(io)`), matching upstream Relude's documented and tested usage.
- **Public signature impact:** Intentional user-approved v12 uncurried signature change from flat `(..., io, a) => t<option<'a>, 'e>` to staged `(..., io) => 'r => t<option<'a>, 'e>` (restoring upstream curried partial-application semantics).
- **Formal verification:** `node verification/io-debounce-throttle-staging/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-io-debounce-throttle-staging/SKILL.md`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`debounce cancels prior rapid calls and isolates independent handles`, `throttle suppresses calls within intervalMs and isolates independent handles`).

---

### 9. `Relude_IO.debounce(~immediate=true)`: Run leading-edge cooldown timer to prevent permanent lock-up (upstream bug fix)

- **PR / Commits:** `fix/io-debounce-immediate` (`c18372b`, PR 3 of 3 in the `Relude_IO.debounce`/`throttle` stack)
- **Affected function:**
  - `Relude_IO.debounce` ([src/Relude_IO.res](src/Relude_IO.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_IO.re:1530-1548`):**
  - On a leading call (`immediate = true`, `currentlyDebouncedIO.contents == None`), `startDebouncedIO()` mutated `currentlyDebouncedIO := Some(debouncedIO)` and returned a lazy `delay(intervalMs)` IO intended to reset `currentlyDebouncedIO := None` when run. However, `immediatelyRanIO->Relude_Option_Base.getOrElse(debouncedIO, _)` returned `immediatelyRanIO` and discarded `debouncedIO` without ever running its cooldown timer. If no second call arrived within `intervalMs`, `currentlyDebouncedIO` remained permanently stuck at `Some(...)`, so any later call after `intervalMs` was delayed instead of firing immediately.
- **New behavior in this port:**
  - Uses an exhaustive `switch (immediate, currentlyDebouncedIO.contents)`: on `(true, None)`, explicitly runs the cooldown timer via `startDebouncedIO()->unsafeRunAsync(ignore, _)` and returns `suspendIO(() => a->io->map(Relude_Option_Instances.pure, _))`. After `intervalMs` with no intervening calls, the cooldown timer resets `currentlyDebouncedIO := None` so the next call fires immediately; if trailing calls arrive during `intervalMs`, physical identity (`===`) ensures the leading cooldown expiry is a no-op and only the latest trailing call runs and resets the ref. `~immediate=false` behavior is unchanged.
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/io-debounce-immediate/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node including 120-trace exhaustive recovery check; skill `.claude/skills/verify-io-debounce-immediate/SKILL.md`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`debounce immediate solo leading call recovers after intervalMs`, `debounce immediate handles burst within intervalMs and post-burst leading call`).

---

### 10. `Relude_Option_Base.getOrThrow`: Throw on `None` and unbox nested `Some` via `Option.getOrThrow` (v12-port bug fix)

- **PR / Commits:** `fix/option-get-or-throw` (`15cf4c8`)
- **Affected function:**
  - `Relude_Option_Base.getOrThrow` ([src/option/Relude_Option_Base.res](src/option/Relude_Option_Base.res), re-exported as `Relude_Option.getOrThrow` / `Relude.Option.getOrThrow`)
- **Initial v12 port behavior (diverging from upstream `relude/src/option/Relude_Option_Base.re:119`):**
  - Line 121 called `Option.getUnsafe(o)` (`%identity`, compiling to `function getOrThrow(o) { return o; }`) instead of a throwing unwrap (upstream used `Belt.Option.getExn`). On `None`, it silently returned `undefined` instead of throwing — breaking ReScript type soundness — and on nested `option<option<'a>>` values such as `Some(None)`, it skipped `Primitive_option.valFromOption` and leaked the internal boxed sentinel `{ BS_PRIVATE_NESTED_SOME_NONE: 0 }`.
- **New behavior in this port (restores upstream throwing unwrap semantics):**
  - Calls ReScript v12 stdlib `Option.getOrThrow(o)` (compiling to `Stdlib_Option.getOrThrow(o, undefined)`), which throws `Panic` (`Option.getOrThrow called for None value`) on `None` and properly unboxes `Some(v)` via `Primitive_option.valFromOption` (including nested `Some(None)` and `Some(Some(v))`).
- **Public signature impact:** None (`'a. option<'a> => 'a`). Exported names and types are unchanged.
- **Formal verification:** `node verification/option-get-or-throw/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-option-get-or-throw/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Option_test.res` (`getOrThrow extracts value when option is Some`, `getOrThrow unboxes nested option`, `getOrThrow throws when option is None`).

---

### 11. `Relude_NonEmpty.WithSequence.mkString` (and `showBy` / `show`): Omit trailing delimiter for empty tail (upstream bug fix)

- **PR / Commits:** `fix/nonempty-mkstring` (`ed2268a`)
- **Affected functions:**
  - `Relude_NonEmpty.WithSequence.mkString` ([src/Relude_NonEmpty.res](src/Relude_NonEmpty.res), inherited by `Relude_NonEmpty.List` and `Relude_NonEmpty.Array`)
  - `Relude_NonEmpty.WithSequence.showBy` / `show` / `Show.show` (delegates to `mkString`)
- **Upstream & initial port behavior (verified against `relude/src/Relude_NonEmpty.re:231-235`):**
  - `mkString` unconditionally computed `y ++ delim ++ TailSequence.mkString(delim, ys)` even when `ys` was empty, producing a trailing delimiter on singleton `NonEmpty` values (e.g., `NonEmpty.List.mkString(",", NonEmpty.List.one("a"))` returned `"a,"` and `showBy`/`show` returned `"[!a, !]"`).
- **New behavior in this port:**
  - Dispatches exhaustively on `switch TailSequence.isEmpty(ys)`: returns `y` when `ys` is empty, and `y ++ delim ++ TailSequence.mkString(delim, ys)` when `ys` is non-empty. Checking `TailSequence.isEmpty(ys)` (rather than `tailStr == ""`) ensures `mkString(",", one("a")) == "a"` and `showBy(Int.toString, one(1)) == "[!1!]"` while preserving delimiters for non-empty tails containing empty strings (`mkString(",", make("a", list{""})) == "a,"` and `mkString(",", make("", list{""})) == ","`).
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/nonempty-mkstring/verify.mjs` (11/11 checks, Z3 `QF_SLIA` + Node including 1,344-case join equivalence matrix; skill `.claude/skills/verify-nonempty-mkstring/SKILL.md`).
- **Regression tests:** `__tests__/Relude_NonEmpty_test.res` (`mkString` and `show and showBy singleton` for both `NonEmpty.List` and `NonEmpty.Array`).

---

### 12. `Relude_AsyncResult.apply`: Return `Loading` for `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))` (upstream bug fix)

- **PR / Commits:** `fix/async-result-apply` (`240f0a1`)
- **Affected function:**
  - `Relude_AsyncResult.apply` ([src/Relude_AsyncResult.res](src/Relude_AsyncResult.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_AsyncResult.re:412, 414`):**
  - Due to a copy-paste error from the `Init` cases, `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))` returned `Init` instead of `Loading`, breaking symmetry with `(Reloading(Ok(_)), Loading) => Loading` and `(Complete(Ok(_)), Loading) => Loading`, breaking homomorphism with `Relude_AsyncData.apply`, and violating the Applicative Interchange and Composition laws.
- **New behavior in this port:**
  - `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))` return `Loading`. All 36 pairs now satisfy left-biased error precedence, `AsyncData.apply` homomorphism on error-free states, meet-semilattice symmetry (`Loading < Init < Reloading(Ok) < Complete(Ok)`), and all Applicative laws (Identity, Interchange, Composition).
- **Public signature impact:** None. Exported names and types (`let apply: 'a 'b 'e. (t<'a => 'b, 'e>, t<'a, 'e>) => t<'b, 'e>`) are unchanged.
- **Formal verification:** `node verification/async-result-apply/verify.mjs` (11/11 checks, Z3 algebraic-datatype proofs over all 36 pairs / 216 triples + Node runtime suite; skill `.claude/skills/verify-async-result-apply/SKILL.md`).
- **Regression tests:** `__tests__/Relude_AsyncResult_test.res` (updated `apply Loading & Reloading Ok = Loading` and `apply Loading & Complete Ok = Loading`, plus `apply Loading symmetry and Applicative Interchange/Composition regressions`).

---

### 13. `Relude_SequenceZipper` and `Relude_TreeZipper`: `move*TimesWithClamp` no-op on non-positive `times` (upstream bug fix)

- **PR / Commits:** `fix/zipper-move-times-clamp` (`687b52f`)
- **Affected functions:**
  - `Relude_SequenceZipper.WithSequence.moveLeftTimesWithClamp` and `moveRightTimesWithClamp` ([src/Relude_SequenceZipper.res](src/Relude_SequenceZipper.res), inherited by `Relude_ListZipper` and `Relude_ArrayZipper`)
  - `Relude_TreeZipper.moveLeftTimesWithClamp`, `moveRightTimesWithClamp`, `moveUpTimesWithClamp`, and `moveDownTimesWithClamp` ([src/Relude_TreeZipper.res](src/Relude_TreeZipper.res), also used by `moveOnceBy` / `moveBy`)
- **Upstream & initial port behavior (verified against upstream `relude/src/Relude_SequenceZipper.re:635-647` and `relude/src/Relude_TreeZipper.re:303-489`):**
  - `move*Times` returned `None` for both `times < 0` and boundary overshoot. Because `move*TimesWithClamp` unconditionally fell back on `None` via `Relude_Option.getOrElseLazy` to `moveStart` / `moveEnd` / `moveLeftToStart` / `moveRightToEnd` / `moveUpToTop` / `moveDownToBottom`, passing a negative count (e.g., `-1`) jumped all the way to the far boundary instead of performing 0 moves.
- **New behavior in this port:**
  - All six `move*TimesWithClamp` functions guard `switch times <= 0 { | true => z | false => ... }`, returning the zipper unchanged for non-positive `times` while preserving exact in-bounds stepping and boundary clamping for `times > 0`.
- **Public signature impact:** None. Exported names and types (`'a. (int, t<'a>) => t<'a>`) are unchanged.
- **Formal verification:** `node verification/zipper-move-times-clamp/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-zipper-move-times-clamp/SKILL.md`).
- **Regression tests:** `__tests__/Relude_ListZipper_test.res` (`moveLeftTimesWithClamp and moveRightTimesWithClamp non-positive times`, covering `ListZipper` and `ArrayZipper`) and `__tests__/Relude_TreeZipper_test.res` (`move*TimesWithClamp non-positive times`, covering all 4 functions and `moveOnceBy` `#*WithClamp`).

---

### 14. `Relude_Extensions_BoundedEnum.inverseMap*`: Stage uncurried signatures to build lookup structures once per handle (v12-port bug fix)

- **PR / Commits:** `fix/bounded-enum-inverse-map-staging` (`801f513`)
- **Affected functions:**
  - `Relude_Extensions_BoundedEnum.BoundedEnumExtensions.inverseMapEqBy`, `inverseMapEq`, `inverseMapOrdBy`, `inverseMapOrd`, and `inverseMapString` ([src/extensions/Relude_Extensions_BoundedEnum.res](src/extensions/Relude_Extensions_BoundedEnum.res), inherited by `Relude_Bool`, `Relude_Ordering`, and `Relude_Unit`)
- **Initial v12 port behavior (diverging from upstream `relude/src/extensions/Relude_Extensions_BoundedEnum.re:59-182`):**
  - ReScript v12 uncurried mode collapsed the final lookup key `a`/`str` into the outer parameter list (`(..., eToA, a) => option<E.t>`), so every lookup call re-enumerated `upFromIncludingAsList(E.bottom)`, re-evaluated `eToA` for every enum element, and rebuilt `lookupList` or re-instantiated `Map.Make(...)` + `lookupMap` from scratch (turning promised O(log n) / O(n) staged lookups into repeated O(n log n) / O(n) work).
- **New behavior in this port (restores upstream staged lookup semantics):**
  - All five functions are staged to return an explicit lookup closure `a => option<E.t>` (or `string => option<E.t>` for `inverseMapString`):
    - `inverseMapEqBy: type a. ((a, a) => bool, E.t => a) => a => option<E.t>`
    - `inverseMapEq: type a. (~eqA: module(BsBastet.Interface.EQ with type t = a), E.t => a) => a => option<E.t>`
    - `inverseMapOrdBy: type a. ((a, a) => BsBastet.Interface.ordering, E.t => a) => a => option<E.t>`
    - `inverseMapOrd: type a. (~ordA: module(BsBastet.Interface.ORD with type t = a), E.t => a) => a => option<E.t>`
    - `inverseMapString: (E.t => string) => string => option<E.t>`
  - Lookup structures (`lookupList` and `Map.Make` + `lookupMap`) are constructed once when creating the lookup handle (`let parse = inverseMapString(show)`), with 0 `eToA` or `E.succ` calls during subsequent lookups (`parse("Jan")`).
- **Public signature impact:** Intentional user-approved v12 uncurried signature change from flat `(..., eToA, a) => option<E.t>` to staged `(..., eToA) => a => option<E.t>` (restoring upstream curried partial-application semantics, consistent with PR #8).
- **Formal verification:** `node verification/bounded-enum-inverse-map-staging/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-bounded-enum-inverse-map-staging/SKILL.md`).
- **Regression tests:** `__tests__/extensions/Relude_Extensions_Enum_test.res` (updated staged calls `inverseMap*` without `...` placeholders, plus `inverseMap* stages lookup construction once per handle`).

---

### 15. `Relude_Ordering.BoundedEnum.toEnum`: Return `None` for out-of-range ints (upstream bug fix)

- **PR / Commits:** `fix/ordering-to-enum-bijection` (`6bbbde6`)
- **Affected function:**
  - `Relude_Ordering.BoundedEnum.toEnum` ([src/Relude_Ordering.res](src/Relude_Ordering.res))
- **Upstream & initial port behavior (verified against upstream `relude/src/Relude_Ordering.re:112-118`):**
  - `BoundedEnum.toEnum` was defined as `i => Some(fromInt(i))`, which mapped every `i < 0` to `Some(#less_than)` and every `i > 0` to `Some(#greater_than)` and never returned `None`. This violated the `BOUNDED_ENUM` partial-bijection invariant (`toEnum(i) == Some(x) <=> fromEnum(x) == i` and `|{i | toEnum(i) != None}| == cardinality == 3`).
- **New behavior in this port:**
  - `BoundedEnum.toEnum` matches exhaustively on `{-1, 0, 1}` (`-1 => Some(#less_than)`, `0 => Some(#equal_to)`, `1 => Some(#greater_than)`, `_ => None`), satisfying the `BOUNDED_ENUM` partial-bijection, injectivity, cardinality, and order-preservation laws while keeping `Ordering.fromInt` clamping semantics unchanged.
- **Public signature impact:** None. Exported `BoundedEnum: Relude_Interface.BOUNDED_ENUM with type t = t` module signature (`toEnum: int => option<t>`) and `fromInt: int => t` are unchanged.
- **Formal verification:** `node verification/ordering-to-enum-bijection/verify.mjs` (10/10 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-ordering-to-enum-bijection/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Ordering_test.res` (`Ordering` `fromInt`/`toInt` and `Ordering BoundedEnum` `cardinality`, `fromEnum`, `toEnum`, and `toEnum(fromEnum(x))` round-trip).

---

### 16. `Relude_Js_Promise.toIO` and `toIOLazy`: Guarantee single-shot `onDone` callback when `onDone(Ok(v))` throws (upstream bug fix)

- **PR / Commits:** `fix/js-promise-to-io-single-shot` (`9bf4619`)
- **Affected functions:**
  - `Relude_Js_Promise.toIO` ([src/js/Relude_Js_Promise.res](src/js/Relude_Js_Promise.res))
  - `Relude_Js_Promise.toIOLazy` ([src/js/Relude_Js_Promise.res](src/js/Relude_Js_Promise.res))
- **Upstream & initial port behavior (verified against upstream `relude/src/js/Relude_Js_Promise.re:15-38` and pre-fix `src/js/Relude_Js_Promise.res.mjs`):**
  - Both `toIO` and `toIOLazy` chained `promise->Promise.then(v => Promise.resolve(onDone(Ok(v))))->Promise.catch(e => Promise.resolve(onDone(Error(e))))->ignore`.
  - When a promise resolved and `onDone(Ok(v))` threw an exception, the `.then` promise rejected with that exception and the chained `.catch` intercepted it, invoking `onDone(Error(e))` a second time and violating `Relude_IO.async`'s single-shot callback contract.
- **New behavior in this port:**
  - `toIO` guards `onDone` with a `settled = ref(false)` state flag inside a local `finish` helper using exhaustive `switch settled.contents` so `onDone` is invoked at most once (never both `Ok` and `Error`), and `.catch` settles cleanly (`Promise.resolve()`) when `onDone(Ok(v))` throws.
  - `toIOLazy` delegates to `Relude_IO.suspendIO(() => runPromise()->toIO)`, preserving lazy thunk evaluation and inheriting the same single-shot guarantee without duplication.
- **Public signature impact:** None. Exported names (`toIO`, `toIOLazy`, `fromIOWithResult`, `fromIO`, `fromIOExn`, `fromIOJsExn`) and types are unchanged.
- **Formal verification:** `node verification/js-promise-to-io-single-shot/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-js-promise-to-io-single-shot/SKILL.md`).
- **Regression tests:** `__tests__/js/Relude_Js_Promise_test.res` (`toIO invokes onDone once when onDone(Ok) throws`, `toIOLazy invokes onDone once when onDone(Ok) throws`).

---

### 17. `Relude_SequenceZipper.WithSequence.Traversable.traverse`: Visit `left` sequence in logical order (upstream bug fix)

- **PR / Commits:** `fix/sequence-zipper-traverse-order` (`05ce354`)
- **Affected functions:**
  - `Relude_SequenceZipper.WithSequence.Traversable.traverse` and `sequence` ([src/Relude_SequenceZipper.res](src/Relude_SequenceZipper.res), inherited by `Relude_ListZipper` and `Relude_ArrayZipper`)
- **Upstream & initial port behavior (verified against upstream `relude/src/Relude_SequenceZipper.re:263-269`):**
  - `Zipper(left, focus, right)` stores `left` in reverse order (so `head(left)` is immediately left of `focus`). While `foldLeft`, `foldRight`, `Foldable.foldMap`, and `toSequence` reverse `left` to visit elements in logical order `reverse(left) ++ [focus] ++ right`, `Traversable.traverse` called `STraversable.traverse(f, left)` directly on the reversed storage sequence. This violated the Traversable-Foldable consistency law (`foldMapDefault(f, z) != Foldable.foldMap(f, z)`) and made traversal effect order depend on focus position for any non-commutative `Applicative` (`List`, `Validation`, `Writer`, `State`, `Result`, `IO`).
- **New behavior in this port:**
  - `Traversable.traverse` traverses `S.reverse(left)` in logical order and reverses the traversed left sequence back when reconstructing the zipper (`make(S.reverse(x), y, z)`). Effect order now equals `reverse(left) ++ [focus] ++ right`, matches `Foldable.foldMap`, is invariant under `moveLeft`/`moveRight`, and preserves the internal reversed `left` storage invariant.
- **Public signature impact:** None. Exported module shapes, functor signatures, and `.res.mjs` exports are unchanged.
- **Formal verification:** `node verification/sequence-zipper-traverse-order/verify.mjs` (11/11 checks, Z3 `QF_SLIA` + Node; skill `.claude/skills/verify-sequence-zipper-traverse-order/SKILL.md`).
- **Regression tests:** `__tests__/Relude_ListZipper_test.res` (`traverse visits left in logical order for ListZipper and ArrayZipper`).

---

### 18. `Relude_String.replaceFirst`: Literal replacement without JS `$` pattern expansion (upstream bug fix)

- **PR / Commits:** `fix/string-replace-first-literal` (`3f0f991`)
- **Affected functions:**
  - `Relude_String.replaceFirst` ([src/Relude_String.res](src/Relude_String.res))
  - `Relude_String.removeFirst` (delegates to `replaceFirst(~search, ~replaceWith="", input)`)
- **Upstream & initial port behavior (verified against `relude/src/Relude_String.re:693-695`):**
  - `replaceFirst` delegated to `Js.String.replace` / `String.replace` (JS `String.prototype.replace`), which silently interprets `$` replacement patterns (`$&`, `$$`, `` $` ``, `$'`) in `replaceWith` (e.g., `replaceFirst(~search="b", ~replaceWith="$&", "abc")` returned `"abc"` instead of `"a$&c"`, `replaceWith="$$100"` returned `"a$100c"` instead of `"a$$100c"`, `replaceWith="$`"` returned `"aac"`, and `replaceWith="$'"` returned `"acc"`), disagreeing with `replaceEach` on single-match inputs.
- **New behavior in this port:**
  - Dispatches exhaustively on `switch indexOf(~search, input)`: returns `input` when `None`, and `slice(0, index, input) ++ replaceWith ++ sliceToEnd(index + length(search), input)` when `Some(index)`. All `$` patterns in `replaceWith` are preserved literally, `search == ""` prepends `replaceWith` literally (`replaceWith ++ input`), and `replaceFirst` agrees with `replaceEach` on all single-match inputs with non-empty `search`.
- **Public signature impact:** None. Exported name and type (`let replaceFirst: (~search: string, ~replaceWith: string, string) => string`) are unchanged.
- **Formal verification:** `node verification/string-replace-first-literal/verify.mjs` (12/12 checks, Z3 `QF_SLIA` + Node including 621-case single-match `replaceEach` agreement matrix; skill `.claude/skills/verify-string-replace-first-literal/SKILL.md`).
- **Regression tests:** `__tests__/Relude_String_test.res` (`replaceFirst treats JS $ replacement patterns literally` and `replaceFirst edge cases and agreement with replaceEach`).

---

### 19. `Relude_Decimal.show`: Accurate sign placement and zero-padding for negative exponents and negative mantissas (upstream bug fix)

- **PR / Commits:** `fix/decimal-show-negative-exponent` (`398a977`)
- **Affected function:**
  - `Relude_Decimal.show` ([src/Relude_Decimal.res](src/Relude_Decimal.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_Decimal.re:69-84`):**
  - For `exponent < 0`, `show` called `Relude_String.splitAt(exponent, Int.toString(mantissa))` and concatenated `whole ++ "." ++ fractional` without extracting the sign or zero-padding when `|mantissa|` had `<= -exponent` digits.
  - This produced numerically wrong and syntactically malformed strings: `Decimal(5, -2) -> ".5"` (10× wrong), `Decimal(5, -3) -> ".5"` (100× wrong), `Decimal(-5, -2) -> ".-5"`, `Decimal(-12, -2) -> "-.12"`, `Decimal(-12, -3) -> ".-12"`, and `Decimal(0, -2) -> ".0"`.
- **New behavior in this port:**
  - Dispatches exhaustively on `Relude_Int.compare(exponent, 0)`:
    - `#equal_to` and `#greater_than` preserve existing formatting (`"12345"`, `"0"`, `"1234500"`).
    - `#less_than` extracts `(sign, digits)` from `Int.toString(mantissa)` via `mantissa < 0` and `String.sliceToEnd(raw, ~start=1)` (avoiding `Int.abs(Int.bottom)` 32-bit overflow), then emits `sign ++ "0." ++ Relude_String.repeat(scale - digitCount, "0") ++ digits` when `digitCount <= scale`, or `sign ++ whole ++ "." ++ fractional` from `Relude_String.splitAt(digitCount - scale, digits)` when `digitCount > scale`.
- **Public signature impact:** None. Exported names and types (`let show: t => string`) are unchanged.
- **Formal verification:** `node verification/decimal-show-negative-exponent/verify.mjs` (11/11 checks, Z3 `QF_SLIA` + Node including 266-case BigInt rational-equivalence matrix; skill `.claude/skills/verify-decimal-show-negative-exponent/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Decimal_test.res` (`show negative exponents, negative mantissas, zero, and Int.bottom/top`, 18 parameterized cases).

---

### 20. `Relude_IO.compose` (`<<<` / `andThen` / `>>>`): Eagerly evaluate composed IO thunks once during `unsafeRunAsync` (v12-port bug fix)

- **PR / Commits:** `fix/io-compose-staging` (`7d60e79`)
- **Affected functions:**
  - `Relude_IO.compose`, `Relude_IO.andThen`, `Relude_IO.\"<<<"`, `Relude_IO.\">>>"`, and internal specializations `composePure`, `composeSuspend`, `composeSuspendIO`, `composeAsync`, `composeMap`, `composeApply`, `composeFlatMap` ([src/Relude_IO.res](src/Relude_IO.res))
- **Initial v12 port behavior (diverging from upstream `relude/src/Relude_IO.re:503-765`):**
  - Partial application of the 3-arg uncurried `Relude_Function.Infix.\">>"` (`\">>"(aToB, getBToC(), ...)`) compiled to `extra => $great$great(aToB, getBToC(), extra)`, deferring `getBToC()` and `r0ToBToC(r0)` out of `unsafeRunAsync` into every call of the returned pure function `'a => 'c`.
  - `composeSuspend` and `composeMap` also wrapped `getAToB()` / `r0ToAToB(r0)` inside `x => getAToB()(x)` / `x => r0ToAToB(r0)(x)`, and `composeApply` deferred `r0ToAToB(r0)` inside `\">>"(r0ToAToB(r0), bToC, _)`.
  - Consequently, running `IO.compose(IO.suspend(...), IO.suspend(...))` via `unsafeRunAsync` left both effect counters at `0`, then incremented both counters on every invocation of the returned pure function `fn(x)`.
- **New behavior in this port (restores upstream eager-on-run semantics):**
  - Every `compose*` branch binds `let aToB = ...` / `let bToC = ...` during `unsafeRunAsync` before returning the pure closure `x => bToC(aToB(x))`.
  - Reached `Suspend`, `Map`, and `Apply` thunks execute exactly once during `unsafeRunAsync` and `0` times across subsequent invocations of `fn(x)`, while RHS `Throw` continues to short-circuit with `0` LHS thunk evaluations.
- **Public signature impact:** None. Exported names, types, and `.res.mjs` exports are unchanged.
- **Formal verification:** `node verification/io-compose-staging/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node 23-case runtime matrix; skill `.claude/skills/verify-io-compose-staging/SKILL.md`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`IO compose > thunk staging regressions`, 3 tests covering `Suspend`/`Suspend`, `Map`/`Apply`, `Pure`/`SuspendIO`/`Async`, and `>>>`).

---

### 21. `Relude_IO`: Preserve `Apply` parallelism and error precedence in nested `Map`/`FlatMap`/`unsummonError`/`compose` combinators (PR #1 follow-up)

- **PR / Commits:** `fix/io-nested-apply-rewrites` (`c330d6c`)
- **Affected functions:**
  - `Relude_IO.composeSuspendIO`, `composeAsync`, `composeApply` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.catchErrorMap`, `catchErrorFlatMap` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.flipMap`, `flipFlatMap` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.summonErrorMap`, `summonErrorFlatMap` ([src/Relude_IO.res](src/Relude_IO.res))
  - `Relude_IO.unsummonErrorMap`, `unsummonErrorApply`, `unsummonErrorFlatMap` ([src/Relude_IO.res](src/Relude_IO.res))
- **Upstream & initial port behavior (verified against upstream `relude/src/Relude_IO.re:580-1400` and pre-fix `src/Relude_IO.res.mjs`):**
  - `catchErrorMap`, `flipMap`, `summonErrorMap`, and `unsummonErrorMap` rewrote `Apply(ioR1ToR0, ioR1)` via `ioR1ToR0 >>> pure(...)`, hitting `composeApply`, which serialized inner `Apply` nodes into left-biased `flatMap` (e.g., `Map(x => x + 1, Apply(Apply(Throw("e1"), Throw("e2")), Pure(1)))` observed `"e1"` under `catchError`/`flip`/`summonError` instead of `"e2"` as in `unsafeRunAsync`).
  - `catchErrorFlatMap`, `flipFlatMap`, `summonErrorFlatMap`, `unsummonErrorApply`, and `unsummonErrorFlatMap` rewrote `Apply` into sequential `flatMap`, destroying parallel async branch launch and skipping side effects in the function branch when the argument branch failed.
  - `composeSuspendIO` and `composeAsync` matched `| Throw(_) as t => t`, skipping `SuspendIO`/`Async` and returning the RHS error `"e2"` instead of running `ioAToB` first and observing `"e1"` (disagreeing with `composeThrow`/`composeMap`/`composeFlatMap`), and rewrote RHS `Apply` into left-biased sequential `flatMap`.
- **New behavior in this port:**
  - All `*Map`, `*FlatMap`, and `unsummonErrorApply` `Apply` branches delegate directly to `unsafeRunAsyncPar2` + `Relude_Result.apply`, preserving parallel branch execution and matching `unsafeRunAsync` error precedence.
  - `composeSuspendIO` and `composeAsync` execute `ioAToB` before `Throw` (uniform left-to-right error precedence across all constructors) and preserve RHS `Apply` nodes intact; `composeApply` preserves LHS `Apply` via `Apply(ioR0ToAToB, ioR0)->flatMap(...)`.
- **Public signature impact:** None. Exported names and types are unchanged.
- **Formal verification:** `node verification/io-nested-apply-rewrites/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node; skill `.claude/skills/verify-io-nested-apply-rewrites/SKILL.md`) and `node verification/io-parallel-error/verify.mjs` (16/16 checks, synced to `c330d6c`).
- **Regression tests:** `__tests__/Relude_IO_test.res` (`IO parallel join & Apply error precedence regressions`, 5 new tests covering nested `Map`/`FlatMap`/`unsummonError`/`compose`).

---

### 22. `Relude_Tree.foldLeft`: Use pre-order traversal consistent with `foldRight`, `toNonEmptyList`, and `Traversable` (upstream bug fix)

- **PR / Commits:** `fix/tree-fold-left-preorder` (`4bde60d`)
- **Affected functions:**
  - `Relude_Tree.foldLeft` and its `Foldable` / `FoldableExtensions` consumers (`Fold_Map`, `Fold_Map_Any`, `Fold_Map_Plus`, `toArray`, `find`, `findWithIndex`, `indexOf`, `indexOfBy`, `forEach`, `forEachWithIndex`, `intercalate`) ([src/Relude_Tree.res](src/Relude_Tree.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_Tree.re:256-262` and `relude/__tests__/Relude_Tree_test.re:231-259`):**
  - `foldLeft` folded `children` first and applied `f(acc, value)` last (post-order), while `foldRight`, `toNonEmptyList`, `toNonEmptyArray`, `toList`, and `Traversable.traverse` all used pre-order (root value first, then children left-to-right).
  - Consequently, `Tree.toArray(t)` disagreed with `Tree.toList(t)` and `Tree.toNonEmptyArray(t)` on every non-singleton tree, `foldLeft` violated `Foldable` duality with `foldRight`, `Fold_Map` violated `Traversable`/`Foldable` consistency with `Traversable.traverse`, and `Fold_Map_Plus`/`find` visited children before the root.
- **New behavior in this port:**
  - `foldLeft` applies `let acc = f(init, value)` first and then folds `children` left-to-right with `acc`, matching the pre-order traversal of `foldRight`, `toNonEmptyList`, `toNonEmptyArray`, `toList`, and `Traversable.traverse`.
  - `Tree.toList(t) == List.fromArray(Tree.toArray(t))`, `Foldable` duality holds, and `Fold_Map`/`Fold_Map_Any`/`Fold_Map_Plus` match `Traversable.traverse` order.
- **Public signature impact:** None. Exported names and types (`let foldLeft: (('b, 'a) => 'b, 'b, t<'a>) => 'b`) are unchanged.
- **Formal verification:** `node verification/tree-fold-left-preorder/verify.mjs` (11/11 checks, Z3 `QF_SLIA` + Node; skill `.claude/skills/verify-tree-fold-left-preorder/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Tree_test.res` (updated `foldLeft`, `Fold_Map`, and `Fold_Map_Any` expectations to pre-order; added `toList and toArray match toNonEmptyList in pre-order` and `foldLeft and foldRight duality and Fold_Map_Plus root-first order`).

---

### 23. `Relude_Ior.bind` & `Relude_Ior.WithThats.Monad.flat_map`: Preserve and append `That` values on `Both` (upstream bug fix)

- **PR / Commits:** `fix/ior-monad-preserve-that` (`f7d615e`)
- **Affected functions:**
  - `Relude_Ior.bind`, `Relude_Ior.flatMap` ([src/Relude_Ior.res](src/Relude_Ior.res))
  - `Relude_Ior.WithThats.Monad.flat_map`, `Relude_Ior.WithThats.bind`, and inherited `MonadExtensions` / `Infix` (`flatMap`, `flatten`, `composeKleisli`, `>>=`, `=<<`, etc.) ([src/Relude_Ior.res](src/Relude_Ior.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_Ior.re:270-276, 411-415`):**
  - Top-level `bind` matched `| Both(a, _) => f(a)`, silently discarding the `That` warning payload whenever a `Both` value was bound, and `WithThats.Monad` directly aliased `let flat_map = bind` without using `Thats.append`.
  - Consequently, `bind(Both(a, w), pure)` returned `This(a)` instead of `Both(a, w)` (violating Monad Right Identity), and `WithThats.Monad.flat_map` disagreed with `WithThats.Apply.apply` on all `Both(f, b1)` function values (violating Monad-Apply coherence).
- **New behavior in this port:**
  - `WithThats.Monad.flat_map` matches `Both(a, b1)` exhaustively on `f(a)`:
    - `This(a2) => Both(a2, b1)` (preserves `b1`)
    - `That(b2) => That(Thats.append(b1, b2))` (combines `b1` and `b2` via `Thats.append`)
    - `Both(a2, b2) => Both(a2, Thats.append(b1, b2))` (combines `b1` and `b2` via `Thats.append`)
  - Top-level `Relude_Ior.bind` (which retains its unparameterized signature `(t<'a, 'b>, 'a => t<'c, 'b>) => t<'c, 'b>`) preserves `b1` when `f(a)` returns `This(a2)` and returns `f(a)` on `That`/`Both` (equivalent to the associative `Last` semigroup), satisfying Left Identity, Right Identity, and Associativity.
- **Public signature impact:** None. Exported names, functor shapes, `rescript-tools doc` signatures, and `.res.mjs` exports are unchanged.
- **Formal verification:** `node verification/ior-monad-preserve-that/verify.mjs` (11/11 checks, quantifier-free Z3 ADT + `String`/`str.++` semigroup proofs + Node runtime suites; skill `.claude/skills/verify-ior-monad-preserve-that/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Ior_test.res` (updated `bind` / `flatMap` `Both` expectations from `This(2)` to `Both(2, "Warning")`, plus 4 new tests covering top-level Right Identity & Associativity, `WithThats` `Both` preservation/append, Monad laws, and Monad-Apply coherence).

---

### 24. `Relude_Free_Applicative.foldFree`: Preserve Applicative Homomorphism and left-to-right effect/error order (upstream bug fix)

- **PR / Commits:** `fix/free-applicative-foldfree-order` (`ca3c0e4`)
- **Affected functions:**
  - `Relude_Free_Applicative.WithFunctor.WithApplicative.WithNT.foldFree` ([src/Relude_Free_Applicative.res](src/Relude_Free_Applicative.res))
  - `Relude_Free_Applicative.WithFunctor.WithApplicativeAndNT.foldFree` ([src/Relude_Free_Applicative.res](src/Relude_Free_Applicative.res), delegates to `WithApplicative(A).WithNT(NT)`)
- **Upstream & initial port behavior (verified against `relude/src/Relude_Free_Applicative.re:83-88`):**
  - The `Apply(fx, freeXToA)` arm called `A.apply(foldFree(freeXToA), NT.f(fx))`, evaluating the continuation `foldFree(freeXToA)` on the left and the head effect `NT.f(fx)` on the right.
  - This violated the Free Applicative Homomorphism law (`foldFree(apply(u, v)) != A.apply(foldFree(u), foldFree(v))`) and reversed accumulated errors/effects for every non-commutative target `Applicative` (noted by a `// TODO` in upstream `Relude_Free_Applicative_test.re:117` where `validateUser("", "", "abc")` returned errors in `[age, last, first]` order).
- **New behavior in this port:**
  - The `Apply(fx, freeXToA)` arm executes `A.apply(A.map(x => xToA => xToA(x), NT.f(fx)), foldFree(freeXToA))`, placing `NT.f(fx)` on the left of `A.apply` and `foldFree(freeXToA)` on the right.
  - Restores the Free Applicative Homomorphism law (`foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))`), `Pure`/`liftF`/`map` preservation, and left-to-right effect and error accumulation order (`[first, last, age]` for `validateUser("", "", "abc")`).
- **Public signature impact:** None. Exported module shapes, functor signatures (`let foldFree: 'a. t<'a> => A.t<'a>`), and `.res.mjs` exports are unchanged.
- **Formal verification:** `node verification/free-applicative-foldfree-order/verify.mjs` (11/11 checks, Z3 `QF_SLIA` + Node; skill `.claude/skills/verify-free-applicative-foldfree-order/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Free_Applicative_test.res` (updated `validateUser error` resolving upstream `// TODO`, plus 3 new tests covering Applicative Homomorphism, left-to-right effect evaluation trace, partial error order, and `Pure`/`liftF`/`map` laws).

---

### 25. `Relude_Int.rangeAsList` / `rangeAsArray` & `Relude_Extensions_Enum`: Tail-recursive $O(1)$-stack, $O(n)$-time builders (upstream bug fix)

- **PR / Commits:** `fix/int-range-and-enum-tail-rec` (`14adf7f`)
- **Affected functions:**
  - `Relude_Int.rangeAsList`, `Relude_Int.rangeAsArray` ([src/Relude_Int.res](src/Relude_Int.res))
  - `Relude_Extensions_Enum.EnumExtensions.{fromToAsList,upFromAsList,upFromIncludingAsList,downFromAsList,downFromIncludingAsList}` ([src/extensions/Relude_Extensions_Enum.res](src/extensions/Relude_Extensions_Enum.res))
  - Inherited by `Relude_Int`, `Relude_Bool`, `Relude_Ordering`, `Relude_Unit`, `Relude_Extensions_BoundedEnum` (including `inverseMap*` staging), `Relude_Array.zipWithIndex`, and `Relude_SequenceZipper`.
- **Upstream & initial port behavior (verified against `relude/src/Relude_Int.re:94-120` and `relude/src/extensions/Relude_Extensions_Enum.re:1-97`):**
  - `Relude_Int.rangeAsList` used non-tail-recursive `list{start, ...rangeAsList(start + 1, end_)}` and `Relude_Int.rangeAsArray` used non-tail-recursive `Relude_Array_Instances.concat([start], rangeAsArray(start + 1, end_))`, throwing `RangeError: Maximum call stack size exceeded` at ~10k–20k elements and performing $O(n^2)$ array copies in `rangeAsArray`.
  - All five list builders in `Relude_Extensions_Enum.EnumExtensions` appended to the tail of the accumulator via `listAppend(current, acc)` (`List.concat(acc, list{current})`) on every iteration, causing $O(n^2)$ time and cons-cell allocations (contradicting `BoundedEnum.inverseMap*`'s documented $O(n)$ staging).
- **New behavior in this port:**
  - `Relude_Int.rangeAsList` iterates tail-recursively backwards from `end_ - 1` down to `start`, stopping when `current <= start` before decrementing (safe at `Int.bottom` and `Int.top`, single-pass $O(n)$ time, $O(1)$ stack, no `List.reverse` needed).
  - `Relude_Int.rangeAsArray` guards `start >= end_` and builds the array in a single $O(n)$ pass via `Array.fromInitializer(~length=end_ - start, i => start + i)` ($O(1)$ stack).
  - All five `Relude_Extensions_Enum.EnumExtensions` functions accumulate via $O(1)$ prepend (`let nextAcc = list{current, ...acc}`) and call `List.reverse(nextAcc)` once upon termination ($O(n)$ time and $O(1)$ stack); top-level `listAppend` is retained to preserve `.res.mjs` export parity.
- **Public signature impact:** None. Exported names, functor signatures, and `.res.mjs` exports are unchanged.
- **Formal verification:** `node verification/int-range-and-enum-tail-rec/verify.mjs` (10/10 checks, Z3 `QF_NIA` + Node including 50,000-element stack-safety and linear-scaling checks; skill `.claude/skills/verify-int-range-and-enum-tail-rec/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Int_test.res` (`rangeAsList and rangeAsArray boundary and empty ranges`, `rangeAsList and rangeAsArray large ranges are stack-safe`) and `__tests__/extensions/Relude_Extensions_Enum_test.res` (`large enum builders are stack-safe and O(n)`).

---

### 26. `Relude_StateT.apply` & `Relude_RWST.applyWithAppendLog`: Sequential state threading via `M.flat_map` (upstream bug fix)

- **PR / Commits:** `fix/statet-rwst-apply-state-threading` (`717f362`)
- **Affected functions:**
  - `Relude_StateT.WithMonad.apply` (and derived `State`, `WithState.Apply`, `Applicative`, `Monad`, `<*>`, `*>`, `<*`, `map2..5`, `tuple2..5`) ([src/Relude_StateT.res](src/Relude_StateT.res))
  - `Relude_RWST.WithMonad.applyWithAppendLog` (and derived `WithEnvAndStateAndLog.Apply`, `Applicative`, `Monad`, `<*>`, `*>`, `<*`, `map2..5`, `tuple2..5`) ([src/Relude_RWST.res](src/Relude_RWST.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_StateT.re:86-99` and `relude/src/Relude_RWST.re:84-98`):**
  - Both `StateT.WithMonad.apply` and `RWST.WithMonad.applyWithAppendLog` evaluated the function computation and argument computation on the same initial state `s`, combined them with `M.apply`, and discarded `_s1`.
  - This silently lost left-hand state mutations under `<*>`, `*>`, `<*`, and `map2` (upstream `__tests__/Relude_StateT_test.re:94-104` even had `test("*> loses state")` asserting `Stack.push(1) *> Stack.push(2) *> Stack.push(3)` returned `(3, [3])` with a comment questioning whether this matched Haskell/PureScript), violated Applicative Interchange (`apply(u, pure(y)) != apply(pure(f => f(y)), u)`) and Monad-Apply coherence (`apply(ff, fa) != bind(ff, f => map(f, fa))`), produced stale logs in `RWST`, and eagerly invoked `fa` even when `ff` failed in `M`.
- **New behavior in this port (matches Haskell `Control.Monad.Trans.State` / `RWS` & PureScript `StateT` / `RWST`):**
  - `Relude_StateT.WithMonad.apply` sequences `sToMAToBS(s)` into `sToMAS(s1)` via `M.flat_map` and `M.map`, returning `(aToB(a), s2)`.
  - `Relude_RWST.WithMonad.applyWithAppendLog` sequences `runAToB(r, s)` into `runA(r, s1)` via `M.flat_map` and `M.map`, returning `RWSResult(aToB(a), s2, appendLog(w1, w2))`.
  - Restores Monad-Apply coherence, Applicative Interchange & Composition, sequential `*>`/`<*`/`map2` state threading, and inner-monad short-circuiting when `ff` fails in `M`.
- **Public signature impact:** None. Exported module shapes, functor signatures, and `.res.mjs` exports are unchanged (verified via `npx rescript-tools doc`).
- **Formal verification:** `node verification/statet-rwst-apply-state-threading/verify.mjs` (12/12 checks, Z3 `QF_UFLIA` + Node; skill `.claude/skills/verify-statet-rwst-apply-state-threading/SKILL.md`).
- **Regression tests:** `__tests__/Relude_StateT_test.res` (updated `*> threads state sequentially` + 3 new tests for `<*>`/`<*`/`map2`/Monad-Apply coherence, Applicative Interchange & Composition, and `StateT(Option)` short-circuiting) and `__tests__/Relude_RWST_test.res` (3 new tests for `apply`/`*>` state & log threading, Applicative Interchange & Composition, and `RWST(Option)` short-circuiting).

---

### 27. `Relude_Float.toPrecision`: Prevent overflow/underflow to `NaN` and `±Infinity` (upstream bug fix)

- **PR / Commits:** `fix/float-to-precision-overflow` (`f8dc99c`)
- **Affected function:**
  - `Relude_Float.toPrecision` ([src/Relude_Float.res](src/Relude_Float.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_Float.re:243-247`):**
  - Computed `pow = 10.0 ** fromInt(decimals)` (`Math.pow(10.0, ~exp=fromInt(decimals))`) and `multiplied /. pow` without bounds guards:
    - For `decimals >= 309`, `pow` overflowed to `Infinity`, yielding `Infinity / Infinity == NaN` for every finite float (and `NaN` for `0.0` and `±Infinity`).
    - For `decimals <= -324`, `pow` underflowed to `0.0`, yielding `0.0 / 0.0 == NaN` for every finite float (and `NaN` for `0.0` and `±Infinity`).
    - For large finite floats with positive `decimals` (e.g., `toPrecision(~decimals=2, 1e307)`), `pow *. num` overflowed to `±Infinity`, returning `±Infinity` instead of `num`.
    - For `decimals = -308`, `Math.pow(10.0, -308)` was subnormal and rounded slightly down, so `toPrecision(~decimals=-308, 1e308)` returned `0.0` instead of `1e308`.
- **New behavior in this port:**
  - Preserves non-finite inputs (`NaN`, `+Infinity`, `-Infinity`) and signed zeros (`+0.0`, `-0.0`) unchanged across all `decimals`.
  - For `decimals == 0`, returns `Math.trunc(num)`.
  - For `decimals > 324`, returns `num` (since `10^(-decimals) < 0.5 * Number.MIN_VALUE <= 0.5 * ulp(num)` for every binary64 float).
  - For `1 <= decimals <= 308`, computes `scaled = num *. factor` and returns `num` if `!Float.isFinite(scaled) || Math.abs(scaled) >= 2^52`, else `Math.trunc(scaled) /. factor`.
  - For `309 <= decimals <= 324`, splits `10^d` into `10^162` and `10^(d - 162)` so neither power overflows, handling subnormals accurately (e.g., `toPrecision(~decimals=312, 1.2345e-310) == 1.23e-310`, `toPrecision(~decimals=310, 1e-320) == 0.0`).
  - For `decimals <= -309`, returns `0.0` (for `num >= 0.0`) or `-0.0` (for `num < 0.0`) without negating `decimals` (safe for `Int.bottom`).
  - For `-308 <= decimals <= -1`, divides by normal `scale = 10^(-decimals)`, returning `num` if `Math.abs(num /. scale) >= 2^52` (preventing `Number.MAX_VALUE` overflow and rounding drift), else `Math.trunc(num /. scale) *. scale`.
- **Public signature impact:** None. Exported name and type (`let toPrecision: (~decimals: int, float) => float`) are unchanged.
- **Formal verification:** `node verification/float-to-precision-overflow/verify.mjs` (11/11 checks, Z3 `QF_FP` + Node; skill `.claude/skills/verify-float-to-precision-overflow/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Float_test.res` (`toPrecision (large positive decimals and intermediate product overflow)`, `toPrecision (large negative decimals and underflow)`, and `toPrecision (non-finite inputs and signed zero)`).

---

### 28. `Relude_Set.subset`: Fix inverted upstream docstring and add unit tests (docstring-only fix; runtime behavior matches upstream)

- **PR / Commits:** `fix/set-subset-doc-and-tests` (`eb74bfc`)
- **Affected function:**
  - `Relude_Set.subset` and `Relude_Set.WithOrd.subset` ([src/Relude_Set.res](src/Relude_Set.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_Set.re:150-155` and `relude/__tests__/Relude_Set_test.re`):**
  - The runtime implementation delegates directly to `Belt.Set.subset(a, b)`, which returns `true` iff `a` is a subset of `b` (`a ⊆ b`, matching pipe-first `s1->Set.subset(s2)`).
  - However, upstream's docstring stated `[subset(s1, s2)] will return [true] if [s2] is a subset of [s1].` (inverted argument order), and upstream `__tests__/Relude_Set_test.re` had zero tests for `subset`.
- **New behavior in this port:**
  - **Runtime behavior is unchanged** and preserves 100% upstream parity (`Belt.Set.subset(a, b)` checks `a ⊆ b`).
  - Fixed `@ocaml.doc` on `Relude_Set.subset` to state `[subset(s1, s2)] will return [true] if [s1] is a subset of [s2].` with `{[ ... ]}` examples demonstrating both `subset(s1, s2) == true` and `subset(s2, s1) == false`.
- **Public signature impact:** None. Exported name, type (`let subset: (t<'value, 'id>, t<'value, 'id>) => bool`), and compiled `src/Relude_Set.res.mjs` are unchanged.
- **Formal verification:** `node verification/set-subset/verify.mjs` (11/11 checks, Z3 `QF_BV` + Node; skill `.claude/skills/verify-set-subset/SKILL.md`).
- **Regression tests:** `__tests__/Relude_Set_test.res` (5 new tests covering empty sets, equal sets, strict subset/superset argument order, disjoint sets, and partial overlap).

---

### 29. `Relude_Int.fromString`, `Relude_Float.fromString`, `Relude_String.toInt`, and `Relude_String.toFloat`: Keep ReScript `Stdlib` numeric parsing (JavaScript semantics)

- **PR / Branch:** PR #33 (`fix/strict-numeric-parsing`)
- **Affected functions:**
  - `Relude_Int.fromString` ([src/Relude_Int.res](src/Relude_Int.res))
  - `Relude_Float.fromString` ([src/Relude_Float.res](src/Relude_Float.res))
  - `Relude_String.toInt`, `Relude_String.toFloat` ([src/Relude_String.res](src/Relude_String.res))
- **Upstream behavior (verified against `relude/src/Relude_{Int,Float,String}.re`):**
  - Upstream Relude wrapped OCaml `int_of_string` and `float_of_string`, which reject trailing non-numeric characters and return `None` for inputs such as `"3z"`, `"57.3"`, `"3.14a"`, and `"3.4.5"`.
- **Intentional behavior in this port:**
  - All four functions delegate directly to ReScript `Stdlib`'s `Int.fromString` (JavaScript `parseInt` with 32-bit signed integer bounds `[-2147483648, 2147483647]`) and `Float.fromString` (JavaScript `parseFloat`) to keep runtime behavior close to JavaScript with zero custom parser overhead.
  - Leading numeric prefixes parse as `Some(...)` (for example `Int.fromString("3z") == Some(3)`, `Int.fromString("3.14") == Some(3)`, `Float.fromString("3.14a") == Some(3.14)`, `Float.fromString("3.4.5") == Some(3.4)`).
  - Updated `@ocaml.doc` comments in `src/Relude_Int.res`, `src/Relude_Float.res`, and `src/Relude_String.res`, added a summary in [README.md](README.md), and replaced the 5 skipped upstream parser tests (plus 2 commented `toFloat` tests) with active Jest tests covering ReScript `Stdlib` semantics.
- **Public signature impact:** None. Exported names, types (`string => option<int>` and `string => option<float>`), and compiled `.res.mjs` runtime behavior are unchanged from `rescript-v12`.
- **Tests:** `__tests__/Relude_Int_test.res`, `__tests__/Relude_Float_test.res`, and `__tests__/Relude_String_test.res`.

---

### 30. `Relude_TreeZipper.findUp`, `findDown`, and `find`: Eliminate redundant subtree re-traversal (upstream bug fix)

- **PR / Commits:** `fix/tree-zipper-find-up` (`d62a824`)
- **Affected functions:**
  - `Relude_TreeZipper.findUp` ([src/Relude_TreeZipper.res](src/Relude_TreeZipper.res))
  - `Relude_TreeZipper.findDown` ([src/Relude_TreeZipper.res](src/Relude_TreeZipper.res))
  - `Relude_TreeZipper.find` ([src/Relude_TreeZipper.res](src/Relude_TreeZipper.res))
- **Upstream & initial port behavior (verified against `relude/src/Relude_TreeZipper.re:671-709`):**
  - `findUp` called `parentZipper->findLeftOrRight(pred)` (with default `~checkFocus=true`), which invoked `findInFocusAndChildren(pred, parentZipper)` at every ancestor level — re-searching the parent's entire subtree including the starting focus, its siblings, and every previously searched lower-level subtree ($O(h \cdot N)$ redundant predicate evaluations on misses; upstream even noted `// TODO: I think this is repeatedly searching some of the same values as we move up`), and causing `findUp` to return same-level siblings or the starting focus itself.
  - `findDown` called `childZipper->findRight(pred)` (which already searches every descendant of `zipper` via `findInFocusAndChildren` across all children) and then fell back on a miss to `childZipper->findDown(pred)`, redundantly re-traversing the leftmost spine.
  - `find` called `findLeftOrRight(pred)` (which already searches `zipper`, all of `zipper`'s descendants, and all of `zipper`'s siblings), then `findUp(pred)`, and then fell back on a miss to `findDown(pred)`, redundantly re-searching `zipper`'s descendants.
- **New behavior in this port:**
  - `findUp` checks `parentZipper->findInFocus(pred, _)`, then `parentZipper->findLeftOrRight(~checkFocus=false, pred, _)` (parent's left and right sibling subtrees only, never descending back into `parentZipper`'s children), then recurses upward via `parentZipper->findUp(pred, _)`. Every node above `zipper`'s level is visited at most once, and `findLeftOrRight(z)` ⊔ `findUp(z)` forms an exact disjoint partition of the entire tree.
  - `findDown` delegates directly to `zipper->moveDown->Relude_Option.flatMap(findRight(pred, ...), _)`, visiting every strict descendant of `zipper` exactly once in DFS pre-order.
  - `find` delegates to `findLeftOrRight(pred, _)` followed by `findUp(pred, _)`, visiting every node in the tree **exactly once** on a miss (`visits == Tree.size(tree)`) while preserving identical hit results and search order.
- **Public signature impact:** None. Exported names, types, docstrings, and `.res.mjs` exports are unchanged (verified via `npx rescript-tools doc`).
- **Formal verification:** `node verification/tree-zipper-find-up/verify.mjs` (11/11 checks, Z3 `QF_LIA` + Node across 53 focus positions; skill `.claude/skills/verify-tree-zipper-find-up/SKILL.md`).
- **Regression tests:** `__tests__/Relude_TreeZipper_test.res` (`findUp avoids redundant visits and does not re-enter focus level`, `findDown visits strict descendants once in DFS order`, `find visits every node in the tree exactly once on miss`).
