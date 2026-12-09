---
name: verify-io-parallel-error
description: "Formally verify Relude_IO (src/Relude_IO.res) parallel join state machines (unsafeRunAsyncPar2, unsafeRunAsyncPar3) and AST-rewriting error combinators (catchError, flip, summonError, unsummonError) using Z3 SMT-LIB2 and bounded real-code checks. Use whenever modifying src/Relude_IO.res, src/Relude_Result.res (apply), or reviewing PRs touching IO execution, parallelism, or error handling."
---

# Verify `Relude_IO` Parallel Joins and Error Combinators

## Property & Harm

- **Property:** `Relude_IO.unsafeRunAsyncPar2` and `unsafeRunAsyncPar3` must invoke `onDone` exactly once with the exact branch results across every completion order (and at most once even if a branch callback fires more than once), and `catchError`, `flip`, `summonError`, and `unsummonError` must produce the exact same final `result` as running the underlying `IO` with `unsafeRunAsync` and transforming the result afterward.
- **Harm if broken:** Callers suffer silent double-execution of `onDone` callbacks (duplicate side effects, corrupted state) or receive the wrong error value / wrong recovery branch whenever parallel `Apply` pipelines fail on multiple branches.

## Coverage and Sync Commit

- **Sync commit:** `c330d6c` (`fix(io): preserve Apply parallelism and error precedence in nested IO combinators`)
- **Covered source file and functions:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `unsafeRunAsync` (`src/Relude_IO.res:359-393`)
    - `unsafeRunAsyncPar2` (`src/Relude_IO.res:402-431`)
    - `unsafeRunAsyncPar3` (`src/Relude_IO.res:441-483`)
    - `compose` / `composeSuspendIO` / `composeAsync` (`src/Relude_IO.res:490-764`, exercised indirectly via `>>>` in `*Map` combinators)
    - `catchError`, `catchErrorMap`, `catchErrorApply`, `catchErrorFlatMap` (`src/Relude_IO.res:818-910`)
    - `flip`, `flipMap`, `flipApply`, `flipFlatMap` (`src/Relude_IO.res:1053-1112`)
    - `summonError`, `summonErrorMap`, `summonErrorApply`, `summonErrorFlatMap` (`src/Relude_IO.res:1119-1185`)
    - `unsummonError`, `unsummonErrorMap`, `unsummonErrorApply`, `unsummonErrorFlatMap` (`src/Relude_IO.res:1191-1271`)
- **Verification artifacts:**
  - `verification/io-parallel-error/io_parallel.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) model of `unsafeRunAsyncPar2` and `unsafeRunAsyncPar3`
  - `verification/io-parallel-error/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs sync check, Z3 model checks, real-code exhaustive parallel join checks, and real-code bounded AST semantic equivalence checks)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff c330d6c -- src/Relude_IO.res
```

If the diff touches any of the covered functions above (or `Relude_Result.apply` in `src/Relude_Result.res`), run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `src/Relude_IO.res`, then run the verification suite:

```bash
yarn build && node verification/io-parallel-error/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 2 seconds (typically ~20–50ms).

## Step 3: Interpret Results

The suite runs 16 checks and exits `0` only when all 16 pass, or `1` when any check fails.

### Baseline at sync commit `c330d6c` (16 PASS, 0 FAIL)

**All 16 checks must stay `[PASS]` — any failure is a regression:**
1. `code_to_model_sync` — confirms `src/Relude_IO.res` and `src/Relude_IO.res.mjs` match the modeled `refA`/`refB`/`refC`/`isDone` guards and `unsafeRunAsyncPar2` delegation in `catchErrorApply`, `flipApply`, `summonErrorApply`, and `unsummonErrorApply`.
2. `z3:par2_single_shot_exactly_once` (`unsat`) — proves `unsafeRunAsyncPar2` calls `onDone` exactly once with `(a, b)` for all single-shot orders and values.
3. `z3:par2_multi_shot_at_most_once` (`unsat`) — proves `unsafeRunAsyncPar2` calls `onDone` at most once (`doneCount <= 1`) even when a branch callback fires multiple times.
4. `z3:par3_single_shot_exactly_once` (`unsat`) — proves `unsafeRunAsyncPar3` calls `onDone` exactly once with `(a, b, c)` for all 6 single-shot permutations and values.
5. `z3:par3_multi_shot_at_most_once` (`unsat`) — proves `unsafeRunAsyncPar3` calls `onDone` at most once (`doneCount <= 1`) even when a branch callback fires multiple times.
6. `real_par2_exhaustive_32` — all 32 combinations of completion order × sync/async × `Ok`/`Error` on real `Relude_IO.res.mjs`.
7. `real_par3_exhaustive_384` — all 384 combinations of completion order × sync/async × `Ok`/`Error` on real `Relude_IO.res.mjs`.
8. `real_par2_multi_shot_at_most_once` — confirms multi-shot trace `A(Ok(1)) -> B(Ok(2)) -> B(Ok(3))` invokes `onDone` once on real `Relude_IO.res.mjs`.
9. `real_par3_multi_shot_at_most_once` — confirms multi-shot trace `A(Ok(1)) -> B(Ok(2)) -> C(Ok(3)) -> C(Ok(4))` invokes `onDone` once on real `Relude_IO.res.mjs`.
10. `ast_catchError_non_apply` — all 64 non-`Apply` ASTs up to depth 2 match the reference spec.
11. `ast_catchError_full_with_apply` — all 176 ASTs up to depth 2 (including `Apply`) match the reference spec.
12. `ast_flip_non_apply` — all 64 non-`Apply` ASTs up to depth 2 match the reference spec.
13. `ast_flip_full_with_apply` — all 176 ASTs up to depth 2 (including `Apply`) match the reference spec.
14. `ast_summonError_non_apply` — all 64 non-`Apply` ASTs up to depth 2 match the reference spec.
15. `ast_summonError_full_with_apply` — all 176 ASTs up to depth 2 (including `Apply`) match the reference spec.
16. `ast_unsummonError_full_with_apply` — all 92 `Void`-error ASTs up to depth 2 (including `Apply`) match the reference spec.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** The source code in `src/Relude_IO.res` changed in a way the Z3 model in `io_parallel.smt2` does not yet reflect (for example, someone added a `done` ref guard to `unsafeRunAsyncPar2`/`Par3`, or refactored `*Apply`). Do **not** trust Z3 results until `io_parallel.smt2` is updated to match the new code.
- **If a `real_*` or `ast_*` check fails:** Those run directly against the compiled `src/Relude_IO.res.mjs` with no hand model — a failure is either a real bug in `Relude_IO` (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 transition relation in `io_parallel.smt2` has drifted from `src/Relude_IO.res`. Inspect `unsafeRunAsyncPar2`/`Par3` line by line and fix the model, never weaken the property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies covered functions in `src/Relude_IO.res`:
1. Update `verification/io-parallel-error/io_parallel.smt2` so `par2_step` and `par3_step` match the exact new state variables and branches in `src/Relude_IO.res`.
2. Update the structural checks in section 1 of `verification/io-parallel-error/verify.mjs` if function structure intentionally changed (e.g., adding a `done` guard).
3. Run `yarn build && node verification/io-parallel-error/verify.mjs` and confirm every check matches the actual code behavior (e.g., if a known bug was fixed, its check should now flip from `[FAIL]` to `[PASS]`).
4. **Only after** confirming that both the SMT model and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comment of `io_parallel.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - `unsafeRunAsyncPar2` and `unsafeRunAsyncPar3` single-shot exactness for all completion orders and all integer payloads (unbounded via Z3 `QF_LIA`), plus exhaustive 32-case / 384-case sync/async/`Ok`/`Error` interleavings on real `Relude_IO.res.mjs`.
  - Multi-shot callback safety (`doneCount <= 1`) for 3-step (`Par2`) and 4-step (`Par3`) traces in Z3 and replayed on real `Relude_IO.res.mjs`.
  - Semantic equivalence of `catchError`, `flip`, `summonError`, and `unsummonError` against `unsafeRunAsync` over a bounded AST family up to depth 2 covering all 8 `IO.t` constructors (`Pure`, `Throw`, `Suspend`, `SuspendIO`, `Async`, `Map`, `Apply`, `FlatMap`) with a deterministic FIFO deferred-callback driver.
- **Left out (not covered by this suite):**
  - Uncaught JavaScript exceptions thrown synchronously inside user thunks or `onDone` callbacks.
  - Timer-based and stateful combinators (`IO.delay`, `IO.debounce`, `IO.throttle`).
  - `Async` cancellation, resource cleanup, or memory leaks from uncalled callbacks.
  - ASTs deeper than depth 2, or non-deterministic / stateful side effects inside `Suspend`/`SuspendIO`/`Map`/`FlatMap` callbacks.
  - Static ReScript type-level guarantees (the JS runner tests runtime behavior of compiled `.res.mjs`).
