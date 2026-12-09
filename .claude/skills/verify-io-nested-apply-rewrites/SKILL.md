---
name: verify-io-nested-apply-rewrites
description: "Formally verify Relude_IO (src/Relude_IO.res) nested Apply AST-rewriting combinators (catchError/flip/summonError/unsummonError Map/FlatMap/Apply) and compose error-precedence / Apply parallelism using Z3 SMT-LIB2 and real compiled .res.mjs checks. Use whenever modifying src/Relude_IO.res error combinators or compose."
---

# Verify `Relude_IO` Nested `Apply` Rewrites & `compose` Semantics

## Property & Harm

- **Property:** `catchError`, `flip`, `summonError`, and `unsummonError` on nested `Map(_, Apply)`, `FlatMap(_, Apply)`, and `Apply` nodes must preserve `unsafeRunAsync` error precedence (`Relude_Result.apply`, right-hand error wins) AND parallel execution of both `Apply` branches (running side effects and launching both async branches concurrently). `compose(ioBToC, ioAToB)` must have uniform left-to-right error precedence across all constructors (`Throw`, `SuspendIO`, `Async`, `Map`, `Apply`, `FlatMap`) and preserve `Apply` parallelism on both LHS and RHS.
- **Harm if broken:** Callers receive the wrong error value when nested `Apply` nodes fail on both branches, suffer silently skipped side effects or serialized async execution when wrapping `Apply` in `Map`/`FlatMap`/`unsummonError`, or observe inconsistent error precedence in `compose(Throw, SuspendIO/Async)`.

## Coverage and Sync Commit

- **Sync commit:** `c330d6c` (`fix(io): preserve Apply parallelism and error precedence in nested IO combinators`)
- **Covered source file and functions:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `composeSuspendIO` (`src/Relude_IO.res:583-625`)
    - `composeAsync` (`src/Relude_IO.res:630-735`)
    - `composeApply` (`src/Relude_IO.res:750-756`)
    - `catchErrorMap`, `catchErrorFlatMap` (`src/Relude_IO.res:842-933`)
    - `flipMap`, `flipFlatMap` (`src/Relude_IO.res:1088-1158`)
    - `summonErrorMap`, `summonErrorFlatMap` (`src/Relude_IO.res:1177-1251`)
    - `unsummonErrorMap`, `unsummonErrorApply`, `unsummonErrorFlatMap` (`src/Relude_IO.res:1278-1378`)
- **Verification artifacts:**
  - `verification/io-nested-apply-rewrites/model.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) semantic-equivalence and parallelism model
  - `verification/io-nested-apply-rewrites/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync, 5 Z3 checks, and 5 real-code checks on compiled `src/Relude_IO.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff c330d6c -- src/Relude_IO.res
```

If the diff touches any of the covered functions above, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `src/Relude_IO.res`, then run the verification suite:

```bash
yarn build && node verification/io-nested-apply-rewrites/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `c330d6c` (11 PASS, 0 FAIL)

**All 11 checks must stay `[PASS]` — any failure is a regression:**
1. `code_to_model_sync` — confirms `src/Relude_IO.res` and `src/Relude_IO.res.mjs` match the modeled `unsafeRunAsyncPar2` + `Relude_Result.apply` delegation and `Apply`/left-to-right `Throw` preservation in `compose`.
2. `z3:map_apply_error_precedence` (`unsat`) — proves `*Map` on nested `Apply` preserves `Relude_Result.apply` right-hand error precedence and executes both branches.
3. `z3:flatmap_apply_parallelism_and_error` (`unsat`) — proves `*FlatMap` on `Apply` preserves parallel execution of both branches and `Relude_Result.apply` error precedence.
4. `z3:unsummon_apply_and_flatmap_parallelism` (`unsat`) — proves `unsummonErrorApply`/`unsummonErrorMap`/`unsummonErrorFlatMap` launch both branches concurrently via `unsafeRunAsyncPar2`.
5. `z3:compose_throw_observational_equivalence` (`unsat`) — proves `compose(Throw(e2), ioAToB)` runs `ioAToB` first for `SuspendIO`/`Async`, matching `Throw`/`Map`/`FlatMap`.
6. `z3:compose_apply_rhs_and_lhs_parallelism` (`unsat`) — proves `composeApply`, `composeSuspendIO(_, Apply)`, and `composeAsync(_, Apply)` preserve `Apply` parallelism and right-hand error precedence.
7. `real_map_nested_apply_error_precedence` — verifies `catchError`, `flip`, and `summonError` on `Map(_, Apply(Apply(Throw("e1"), Throw("e2")), Pure(1)))` on compiled `src/Relude_IO.res.mjs`.
8. `real_flatmap_apply_parallelism_and_effects` — verifies side-effect execution (`ran=1`) and concurrent async launch under `catchError`, `flip`, and `summonError` on `FlatMap(_, Apply)`.
9. `real_unsummon_apply_and_flatmap_parallelism` — verifies concurrent async launch and `Ok(42)` result for `unsummonError` on `Apply`, `Map(_, Apply)`, and `FlatMap(_, Apply)`.
10. `real_compose_throw_observational_equivalence` — verifies `compose(Throw("e2"), ioAToB)` consistently observes `Error("e1")` and runs `SuspendIO`/`Async` across all 6 failing constructors.
11. `real_compose_apply_lhs_and_rhs_parallelism` — verifies LHS `composeApply` and RHS `composeSuspendIO`/`composeAsync` on `Apply` run both branches and preserve right-hand error `"e2"`.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies covered functions in `src/Relude_IO.res`:
1. Update `verification/io-nested-apply-rewrites/model.smt2` and `code_to_model_sync` in `verify.mjs` to match the new code.
2. Run `yarn build && node verification/io-nested-apply-rewrites/verify.mjs` and confirm all 11 checks pass.
3. Update the sync commit hash in `SKILL.md`, `model.smt2`, and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Error precedence (`Relude_Result.apply` right-hand error wins) and side-effect execution counts for nested `Map(_, Apply)`, `FlatMap(_, Apply)`, `unsummonError` on `Apply`/`Map`/`FlatMap`, and `compose` on `Throw`/`Apply` (unbounded symbolic `QF_LIA` in Z3 + concrete runtime replay on compiled `src/Relude_IO.res.mjs`).
- **Left out (not covered by this suite):**
  - Uncurried staging of `compose` (`>>` / `x => getAToB()(x)` deferred thunk execution — tracked separately as Candidate #1).
  - Uncaught synchronous JS exceptions thrown inside user callbacks.
  - Parallel join `unsafeRunAsyncPar2`/`Par3` multi-shot guards (covered by `verification/io-parallel-error/verify.mjs`).
