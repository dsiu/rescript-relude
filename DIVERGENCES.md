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
