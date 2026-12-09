---
name: verify-io-compose-staging
description: "Formally verify Relude_IO.compose (`<<<` / `andThen` / `>>>`) in src/Relude_IO.res evaluates composed IO thunks and effects exactly once during unsafeRunAsync and 0 times during subsequent invocations of the returned pure function, using Z3 SMT-LIB2 (QF_LIA) and runtime checks against compiled src/Relude_IO.res.mjs. Use whenever modifying Relude_IO.compose* or reviewing PRs touching src/Relude_IO.res."
---

# Verify `Relude_IO.compose` (`<<<` / `andThen` / `>>>`) Staging

## Property & Harm

- **Property:** All `compose*` specializations in `src/Relude_IO.res:508-765` (`composePure`, `composeThrow`, `composeSuspend`, `composeSuspendIO`, `composeAsync`, `composeMap`, `composeApply`, `composeFlatMap`) must evaluate their IO thunks and mappers (`getAToB()`, `getBToC()`, `r0ToAToB(r0)`, `r0ToBToC(r0)`) exactly once during `unsafeRunAsync` before returning the composed pure function `'a => 'c`:
  1. Immediately after `unsafeRunAsync` settles with `Ok(fn)`, every reached `Suspend`/`Map`/`Apply` thunk has executed exactly `1` time.
  2. Calling the returned pure function `fn` any `K >= 0` times executes those thunks `0` additional times (total count remains `1`).
  3. When `ioBToC` is `Throw(e)`, deferred LHS thunks are short-circuited and execute `0` times.
- **Harm if broken:** In ReScript v12 uncurried mode, partial application of the 3-arg uncurried `Relude_Function.Infix.\">>"` (`\">>"(aToB, getBToC(), ...)`) compiles to `extra => $great$great(aToB, getBToC(), extra)`, and `composeSuspend` / `composeMap` additionally wrap `getAToB()` / `r0ToAToB(r0)` in `x => getAToB()(x)` / `x => r0ToAToB(r0)(x)`. This leaks IO side effects out of `unsafeRunAsync` into every call of the returned pure function (`count == 0` after `unsafeRunAsync`, then `count == K` after `K` calls to `fn`).

## Coverage and Sync Commit

- **Sync commit:** `af9fba9` (pre-fix baseline on `rescript-v12`)
- **Covered source file and functions:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `compose` (`src/Relude_IO.res:490-503`)
    - `composePure`, `composeThrow`, `composeSuspend`, `composeSuspendIO`, `composeAsync`, `composeMap`, `composeApply`, `composeFlatMap` (`src/Relude_IO.res:508-765`)
    - `<<<`, `andThen`, `>>>` (`src/Relude_IO.res:771-786`)
- **Verification artifacts:**
  - `verification/io-compose-staging/model.smt2` — Z3 SMT-LIB2 (`QF_LIA`) effect-execution-count model over symbolic call counts `K >= 0`
  - `verification/io-compose-staging/verify.mjs` — Standalone zero-dependency Node ESM runner (code-to-model sync check, Z3 proofs, and compiled `src/Relude_IO.res.mjs` runtime matrix)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff af9fba9 -- src/Relude_IO.res
```

If the diff touches `compose*`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/io-compose-staging/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `af9fba9` (pre-fix: 1 PASS, 10 FAIL)

At pre-fix commit `af9fba9`, `impl_evaluates_eagerly` is `false` and 10 checks fail as expected (catching the uncurried staging bug):
- `code_to_model_sync` — FAIL (detects deferred thunks inside `>>` / `x => getAToB()(x)` / `x => r0ToAToB(r0)(x)`).
- `z3:suspend_rhs_evals_once_on_run`, `z3:suspend_lhs_evals_once_on_run`, `z3:suspend_both_eval_once_on_run`, `z3:map_rhs_evals_once_on_run`, `z3:apply_rhs_evals_once_on_run`, `z3:map_apply_lhs_evals_once_on_run` — FAIL (`sat`, counterexample: `0` on run, `K` on calls).
- `z3:throw_rhs_skips_lhs_thunk` — PASS (`unsat`).
- `real_compose_suspend_matrix`, `real_compose_map_and_apply_matrix`, `real_compose_infix_and_throw` — FAIL (counts are `0` after `unsafeRunAsync` and `3` after 3 calls to `fn`).

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** A `compose*` branch in `src/Relude_IO.res` or `src/Relude_IO.res.mjs` defers a thunk/mapper call inside a partial application or returned closure.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `compose*` functions in `src/Relude_IO.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_evaluates_eagerly` in `model.smt2` matches `src/Relude_IO.res`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_IO.compose*`:
1. Update `impl_evaluates_eagerly` in `verification/io-compose-staging/model.smt2` to match `src/Relude_IO.res`.
2. Update structural assertions in section 1 of `verification/io-compose-staging/verify.mjs` if needed.
3. Run `yarn build && node verification/io-compose-staging/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over all symbolic invocation counts `K >= 0` for `Suspend`, `Map`, and `Apply` staging on LHS and RHS of `compose`, plus `Throw` short-circuiting.
  - Real-code runtime checks against compiled `src/Relude_IO.res.mjs` covering 23 `compose` combinations across `Pure`, `Throw`, `Suspend`, `SuspendIO`, `Async`, `Map`, `Apply`, `FlatMap`, `<<<`, and `>>>`.
- **Left out (not covered by this suite):**
  - Nested `Apply` AST-rewriting / parallelism preservation in `composeApply` (tracked separately as Tier 1 Issue #7).
