---
name: verify-js-promise-to-io-single-shot
description: "Formally verify Relude_Js_Promise.toIO and toIOLazy (src/js/Relude_Js_Promise.res) single-shot onDone callback contract using Z3 SMT-LIB2 and real compiled .res.mjs runtime checks. Use whenever modifying src/js/Relude_Js_Promise.res or reviewing PRs touching Promise-to-IO interop."
---

# Verify `Relude_Js_Promise.toIO` & `toIOLazy` Single-Shot `onDone` Contract

## Property & Harm

- **Property:** `Relude_Js_Promise.toIO` and `Relude_Js_Promise.toIOLazy` must invoke `IO.async`'s `onDone` callback at most once (never both `Ok` and `Error`), delivering `Ok(v)` on resolution and `Error(e)` on rejection even when `onDone(Ok(v))` throws an exception.
- **Harm if broken:** When a downstream `onDone(Ok(v))` callback throws inside `.then`, chaining `.catch` after `.then` intercepts the thrown exception and invokes `onDone(Error(e))` a second time, violating `IO.async`'s single-shot contract and causing duplicate side effects or corrupted downstream state.

## Coverage and Sync Commit

- **Sync commit:** `9bf4619` (`fix(js-promise): guarantee single-shot onDone in toIO and toIOLazy`)
- **Covered source file and functions:**
  - `src/js/Relude_Js_Promise.res` (compiled to `src/js/Relude_Js_Promise.res.mjs`):
    - `toIO` (`src/js/Relude_Js_Promise.res:12-26`)
    - `toIOLazy` (`src/js/Relude_Js_Promise.res:31-32`)
- **Verification artifacts:**
  - `verification/js-promise-to-io-single-shot/model.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) transition model of the `settled`-guarded `.then` -> `.catch` chain
  - `verification/js-promise-to-io-single-shot/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs sync check, Z3 model checks, and real compiled `.res.mjs` runtime checks)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 9bf4619 -- src/js/Relude_Js_Promise.res
```

If the diff touches `toIO` or `toIOLazy`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/js/Relude_Js_Promise.res.mjs` reflects the current `src/js/Relude_Js_Promise.res`, then run the verification suite:

```bash
yarn build && node verification/js-promise-to-io-single-shot/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `9bf4619` (11 PASS, 0 FAIL)

**All 11 checks must stay `[PASS]` — any failure is a regression:**
1. `code_to_model_sync` — confirms `src/js/Relude_Js_Promise.res` and `src/js/Relude_Js_Promise.res.mjs` match the modeled `settled`-guarded `toIO` and `Relude_IO.suspendIO` delegation in `toIOLazy`.
2. `z3:single_shot_at_most_once` (`unsat`) — proves `ok_calls2 + err_calls2 <= 1` for all `outcome` × `ok_throws` × `err_throws`.
3. `z3:mutually_exclusive_ok_error` (`unsat`) — proves `onDone` is never called with both `Ok` and `Error`.
4. `z3:exact_outcome_delivery` (`unsat`) — proves resolution delivers `(ok=1, err=0)` and rejection delivers `(ok=0, err=1)` regardless of whether `onDone` throws.
5. `z3:non_throwing_exact_once` (`unsat`) — proves exact-once delivery for non-throwing `onDone`.
6. `z3:no_unhandled_rejection_on_ok_throw` (`unsat`) — proves `.catch` settles cleanly without unhandled rejection when `onDone(Ok(v))` throws.
7. `real_toIO_non_throwing_resolve_and_reject` — real compiled `.res.mjs` check for `toIO` resolve and reject.
8. `real_toIOLazy_non_throwing_and_laziness` — real compiled `.res.mjs` check for `toIOLazy` laziness, resolve, and reject.
9. `real_toIO_throwing_onDone_single_shot` — real compiled `.res.mjs` check confirming `toIO` invokes `onDone` once (`Ok`) with 0 unhandled rejections when `onDone(Ok(v))` throws.
10. `real_toIOLazy_throwing_onDone_single_shot` — real compiled `.res.mjs` check confirming `toIOLazy` invokes `onDone` once (`Ok`) with 0 unhandled rejections when `onDone(Ok(v))` throws.
11. `real_exhaustive_matrix_8` — all 8 combinations (`toIO`/`toIOLazy` × resolve/reject × throwing/non-throwing `onDone`) invoke `onDone` exactly once with the exact tag.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `toIO` or `toIOLazy` in `src/js/Relude_Js_Promise.res`:
1. Update `verification/js-promise-to-io-single-shot/model.smt2` to match the exact transition relation in `src/js/Relude_Js_Promise.res`.
2. Update section 1 (`code_to_model_sync`) in `verification/js-promise-to-io-single-shot/verify.mjs` to match the new structure.
3. Run `yarn build && node verification/js-promise-to-io-single-shot/verify.mjs` and confirm all 11 checks pass.
4. Update the sync commit hash in this `SKILL.md`, `model.smt2`, and `verify.mjs` so `git diff <sync-sha> -- src/js/Relude_Js_Promise.res` is empty.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Single-shot `onDone` invocation (`ok_calls + err_calls <= 1`), mutual exclusion (`not (ok_calls > 0 && err_calls > 0)`), exact outcome delivery, and absence of unhandled rejections when `onDone(Ok(v))` throws across all combinations of promise resolution/rejection and throwing/non-throwing `onDone` callbacks (Z3 `QF_LIA` + real compiled `.res.mjs` runtime checks).
  - Laziness of `toIOLazy` thunk evaluation until `IO.unsafeRunAsync` is invoked.
- **Left out (not covered by this suite):**
  - Synchronous exceptions thrown inside `runPromise()` itself before returning a promise.
  - Promise cancellation or never-settling pending promises.
