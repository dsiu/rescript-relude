---
name: verify-io-nested-apply-rewrites
description: "Formally verify Relude_IO (src/Relude_IO.res) nested Apply AST-rewriting combinators (catchError/flip/summonError/unsummonError Map/FlatMap/Apply) and compose error-precedence / Apply parallelism using Z3 SMT-LIB2 and real compiled .res.mjs checks. Use whenever modifying src/Relude_IO.res error combinators or compose."
---

# Verify `Relude_IO` Nested `Apply` Rewrites & `compose` Semantics

## Property & Harm

- **Property:** `catchError`, `flip`, `summonError`, and `unsummonError` on nested `Map(_, Apply)`, `FlatMap(_, Apply)`, and `Apply` nodes must preserve `unsafeRunAsync` error precedence (`Relude_Result.apply`, right-hand error wins) AND parallel execution of both `Apply` branches (running side effects and launching both async branches concurrently). `compose(ioBToC, ioAToB)` must have uniform left-to-right error precedence across all constructors (`Throw`, `SuspendIO`, `Async`, `Map`, `Apply`, `FlatMap`) and preserve `Apply` parallelism on both LHS and RHS.
- **Harm if broken:** Callers receive the wrong error value when nested `Apply` nodes fail on both branches, suffer silently skipped side effects or serialized async execution when wrapping `Apply` in `Map`/`FlatMap`/`unsummonError`, or observe inconsistent error precedence in `compose(Throw, SuspendIO/Async)`.

## Coverage and Sync Commit

- **Sync commit:** `af9fba9` (`docs: save prioritized formal verification audit candidates in PROGRESS.md` — pre-fix baseline)
- **Covered source file and functions:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `composeSuspendIO` (`src/Relude_IO.res:583-628`)
    - `composeAsync` (`src/Relude_IO.res:633-727`)
    - `composeApply` (`src/Relude_IO.res:742-753`)
    - `catchErrorMap`, `catchErrorFlatMap` (`src/Relude_IO.res:839-910`)
    - `flipMap`, `flipFlatMap` (`src/Relude_IO.res:1065-1112`)
    - `summonErrorMap`, `summonErrorFlatMap` (`src/Relude_IO.res:1131-1185`)
    - `unsummonErrorMap`, `unsummonErrorApply`, `unsummonErrorFlatMap` (`src/Relude_IO.res:1212-1271`)
- **Verification artifacts:**
  - `verification/io-nested-apply-rewrites/model.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) semantic-equivalence and parallelism model
  - `verification/io-nested-apply-rewrites/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync, 5 Z3 checks, and 5 real-code checks on compiled `src/Relude_IO.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff af9fba9 -- src/Relude_IO.res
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

### Pre-Fix Baseline at `af9fba9` (1 PASS, 10 FAIL)

- `code_to_model_sync` — `[PASS]` (confirms `src/Relude_IO.res` and `src/Relude_IO.res.mjs` match the pre-fix modeled AST rewriters).
- `z3:map_apply_error_precedence` — `[FAIL]` (`sat` counterexample: `*Map` via `composeApply` returns left error and skips right branch).
- `z3:flatmap_apply_parallelism_and_error` — `[FAIL]` (`sat` counterexample: `*FlatMap` serializes `Apply` and skips `ioFn` when `ioArg` fails).
- `z3:unsummon_apply_and_flatmap_parallelism` — `[FAIL]` (`sat` counterexample: `unsummonErrorApply`/`unsummonErrorFlatMap` does not launch `ioArg` until `ioFn` completes).
- `z3:compose_throw_observational_equivalence` — `[FAIL]` (`sat` counterexample: `composeSuspendIO`/`composeAsync` on `Throw(e2)` skips `ioAToB` and returns `e2` instead of `e1`).
- `z3:compose_apply_rhs_and_lhs_parallelism` — `[FAIL]` (`sat` counterexample: `composeApply` and `composeSuspendIO`/`composeAsync` on `Apply` rewrite `Apply` into left-biased sequential `flatMap`).
- `real_map_nested_apply_error_precedence` — `[FAIL]` on pre-fix `Relude_IO.res.mjs`.
- `real_flatmap_apply_parallelism_and_effects` — `[FAIL]` on pre-fix `Relude_IO.res.mjs`.
- `real_unsummon_apply_and_flatmap_parallelism` — `[FAIL]` on pre-fix `Relude_IO.res.mjs`.
- `real_compose_throw_observational_equivalence` — `[FAIL]` on pre-fix `Relude_IO.res.mjs`.
- `real_compose_apply_lhs_and_rhs_parallelism` — `[FAIL]` on pre-fix `Relude_IO.res.mjs`.

## Step 4: Update Verification and Move the Sync Commit

After fixing `src/Relude_IO.res`:
1. Update `verification/io-nested-apply-rewrites/model.smt2` to reflect the fixed `unsafeRunAsyncPar2` / `Apply`-preserving implementations.
2. Update `code_to_model_sync` in `verification/io-nested-apply-rewrites/verify.mjs` to assert the fixed structure.
3. Run `yarn build && node verification/io-nested-apply-rewrites/verify.mjs` and confirm all 11/11 checks `[PASS]`.
4. Update the sync commit hash in `SKILL.md`, `model.smt2`, and `verify.mjs` to the fix commit SHA.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Error precedence (`Relude_Result.apply` right-hand error wins) and side-effect execution counts for nested `Map(_, Apply)`, `FlatMap(_, Apply)`, `unsummonError` on `Apply`/`Map`/`FlatMap`, and `compose` on `Throw`/`Apply` (unbounded symbolic `QF_LIA` in Z3 + concrete runtime replay on compiled `src/Relude_IO.res.mjs`).
- **Left out (not covered by this suite):**
  - Uncurried staging of `compose` (`>>` / `x => getAToB()(x)` deferred thunk execution — tracked separately as Candidate #1).
  - Uncaught synchronous JS exceptions thrown inside user callbacks.
  - Parallel join `unsafeRunAsyncPar2`/`Par3` multi-shot guards (covered by `verification/io-parallel-error/verify.mjs`).
