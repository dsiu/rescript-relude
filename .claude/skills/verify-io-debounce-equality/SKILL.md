---
name: verify-io-debounce-equality
description: "Formally verify Relude_IO.debounce (src/Relude_IO.res) uses physical identity (===) rather than structural equality (== / Primitive_object.equal) on functional Async IO tokens using Z3 SMT-LIB2 (QF_LIA) and runtime checks against compiled src/Relude_IO.res.mjs. Use whenever modifying Relude_IO.debounce or reviewing PRs touching src/Relude_IO.res."
---

# Verify `Relude_IO.debounce` Physical Equality (`===`)

## Property & Harm

- **Property:** Inside `Relude_IO.debounce` (`src/Relude_IO.res:1330-1366`), comparing the completing `debouncedIO = delay(intervalMs)` token against `currentlyDebouncedIO.contents` must:
  1. Be total and never throw an exception on any `Async(onDone => ...)` IO token.
  2. Return `shouldRunIO = true` when `currentlyDebouncedIO.contents == Some(debouncedIO)` (identical object reference).
  3. Return `shouldRunIO = false` without throwing when `currentlyDebouncedIO.contents == Some(otherIO)` (a distinct superseding `delay(intervalMs)` token) or `None`.
- **Harm if broken:** Using structural equality `==` compiles to `Primitive_object.equal(debouncedIO, extra)`. Because `delay(intervalMs)` returns an `Async(onDone => ...)` record containing a JavaScript function closure, comparing two distinct `delay` tokens with `Primitive_object.equal` throws `Invalid_argument("equal: functional value")` at runtime instead of returning `false`.

## Coverage and Sync Commit

- **Sync commit:** `c18372b` (`fix(io): run cooldown timer for Relude_IO.debounce(~immediate=true) leading calls`)
- **Covered source file and function:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `debounce` (`src/Relude_IO.res:1330-1366`, compiled to `src/Relude_IO.res.mjs:1905-1964`)
- **Verification artifacts:**
  - `verification/io-debounce-equality/debounce_equality.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) model comparing physical identity (`===`) vs structural equality (`Primitive_object.equal`) on functional `Async` tokens
  - `verification/io-debounce-equality/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and runtime checks against compiled `src/Relude_IO.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff c18372b -- src/Relude_IO.res
```

If the diff touches `debounce`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/io-debounce-equality/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `c18372b` (10 PASS, 0 FAIL)

**All 10 checks pass (10 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_IO.{res,res.mjs}` `debounce` uses physical `===` with zero `Primitive_object.equal` calls.
2. `z3:totality_no_throw` (`unsat`) — proved for all symbolic states and token IDs: debounce identity check never throws.
3. `z3:exact_token_identity_match` (`unsat`) — proved for all symbolic token IDs: `Some(id) === Some(id)` returns `shouldRunIO = true` without throwing.
4. `z3:superseding_token_rejection` (`unsat`) — proved for all symbolic token IDs: `Some(otherId) !== Some(id)` returns `shouldRunIO = false` without throwing.
5. `z3:none_state_rejection` (`unsat`) — proved for all symbolic token IDs: `None` returns `shouldRunIO = false` without throwing.
6. `z3:structural_vs_physical_divergence` (`unsat`) — proved for all distinct functional `Async` token IDs: structural equality throws while physical `===` returns `false` without throwing.
7. `real_debounce_compiled_no_structural_equal` — compiled `debounce` in `src/Relude_IO.res.mjs` uses physical `===` and never calls `Primitive_object.equal`.
8. `real_delay_physical_vs_structural_equality` — `d1 === d1` is `true`, `d1 === d2` is `false` (no throw), while `Primitive_object.equal(d1, d2)` throws `Invalid_argument("equal: functional value")`.
9. `real_debounce_runs_cleanly_without_throw` — `IO.debounce(~immediate=false, ~intervalMs=100, ...)` completes with `Ok(Some(42))` without throwing.
10. `real_debounce_immediate_true_no_throw` — `IO.debounce(~immediate=true, ~intervalMs=100, ...)` completes with `Ok(Some(42))` without throwing.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_IO.res` or `src/Relude_IO.res.mjs` does not use physical `===` (or still calls `Primitive_object.equal`).
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `function debounce` in `src/Relude_IO.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_eq_throws` / `impl_eq_result` in `debounce_equality.smt2` matches the equality operator used in `src/Relude_IO.res:1341`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_IO.debounce`:
1. Update `impl_eq_throws` and `impl_eq_result` in `verification/io-debounce-equality/debounce_equality.smt2` to match `src/Relude_IO.res`.
2. Update structural assertions in section 1 of `verification/io-debounce-equality/verify.mjs` if needed.
3. Run `yarn build && node verification/io-debounce-equality/verify.mjs` and confirm every check passes (10 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `debounce_equality.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over all symbolic token IDs and `Option` states for totality (no throw), exact token identity match, superseding token rejection, `None` rejection, and structural vs. physical equality divergence on functional `Async` values.
  - Real-code checks against compiled `src/Relude_IO.res.mjs` verifying absence of `Primitive_object.equal` in `debounce`, runtime behavior of `===` vs `Primitive_object.equal` on `IO.delay(100)`, and clean execution of `IO.debounce`.
- **Left out (not covered by this suite):**
  - Per-handle `ref` staging in uncurried v12 `debounce`/`throttle` (covered by `verification/io-debounce-throttle-staging/verify.mjs`) and `~immediate=true` cooldown behavior (covered by `verification/io-debounce-immediate/verify.mjs`).
