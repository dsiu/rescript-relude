---
name: verify-io-debounce-throttle-staging
description: "Formally verify Relude_IO.debounce and Relude_IO.throttle (src/Relude_IO.res) are staged to return `'r => t<option<'a>, 'e>` so mutable ref state persists across calls per handle using Z3 SMT-LIB2 (QF_LIA) and runtime checks against compiled src/Relude_IO.res.mjs. Use whenever modifying Relude_IO.debounce or Relude_IO.throttle or reviewing PRs touching src/Relude_IO.res."
---

# Verify `Relude_IO.debounce` and `Relude_IO.throttle` Staging

## Property & Harm

- **Property:** `Relude_IO.debounce` and `Relude_IO.throttle` (`src/Relude_IO.res:1330-1409`) must stage their final `'r` argument into a returned closure `'r => t<option<'a>, 'e>` so that `currentlyDebouncedIO` and `currentlyThrottled` are allocated once per handle rather than per call:
  1. `debounce` (non-immediate): in a rapid burst of calls on the same handle within `intervalMs`, all superseded calls resolve to `Ok(None)` and only the latest call executes (`Ok(Some(v))`); after expiry, subsequent calls execute normally.
  2. `throttle`: the first call on a handle runs immediately (`Ok(Some(v))`), subsequent calls within `intervalMs` are suppressed (`Ok(None)`), and calls at or after `intervalMs` run again and re-arm the throttle window.
  3. Independent handles created by separate `IO.debounce(io)` or `IO.throttle(io)` calls maintain isolated state and do not interfere with one another.
- **Harm if broken:** In ReScript v12 uncurried mode, collapsing the final `'r` parameter into the outer parameter list (`(..., io, a)`) allocates a fresh `ref(None)` / `ref(false)` on every invocation. As a result, `debounce` never cancels prior calls and `throttle` never suppresses subsequent calls.

## Coverage and Sync Commit

- **Sync commit:** `af57a77` (pre-fix baseline on `fix/io-debounce-physical-equality`)
- **Covered source file and functions:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `debounce` (`src/Relude_IO.res:1330-1372`, compiled to `src/Relude_IO.res.mjs:1905-1960`)
    - `throttle` (`src/Relude_IO.res:1390-1409`, compiled to `src/Relude_IO.res.mjs:1962-1986`)
- **Verification artifacts:**
  - `verification/io-debounce-throttle-staging/debounce_throttle_staging.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model comparing per-call fresh `ref` allocation vs per-handle persistent `ref` allocation for `debounce` and `throttle`
  - `verification/io-debounce-throttle-staging/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and mocked-clock runtime checks against compiled `src/Relude_IO.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff af57a77 -- src/Relude_IO.res
```

If the diff touches `debounce` or `throttle`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/io-debounce-throttle-staging/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Pre-fix baseline at `af57a77` (3 PASS, 7 FAIL — expected red baseline)

Failing checks on pre-fix code:
- `code_to_model_sync` — `debounce` and `throttle` have flat uncurried signatures and immediately invoke `f(a)` / `f(r)`.
- `z3:debounce_cancels_superseded_calls` (`sat`) — per-call fresh `ref` lets all 3 rapid calls run.
- `z3:throttle_suppresses_within_interval` (`sat`) — per-call fresh `ref(false)` lets calls 2 & 3 run within `intervalMs`.
- `z3:throttle_allows_after_interval` (`sat`) — call 2 is not suppressed within `intervalMs`.
- `real_debounce_burst_and_post_expiry` — `IO.debounce(false, 100, io)` returns an IO value instead of a function.
- `real_throttle_window_and_post_expiry` — `IO.throttle(100, io)` returns an IO value instead of a function.
- `real_independent_handles_isolation` — `IO.debounce` / `IO.throttle` do not return functions.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_IO.res` or `src/Relude_IO.res.mjs` does not have staged closure-returning `debounce` / `throttle`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `function debounce` and `function throttle` in `src/Relude_IO.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_persists_ref_per_handle` in `debounce_throttle_staging.smt2` matches the ref allocation scope in `src/Relude_IO.res`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_IO.debounce` or `Relude_IO.throttle`:
1. Update `impl_persists_ref_per_handle` in `verification/io-debounce-throttle-staging/debounce_throttle_staging.smt2` to match `src/Relude_IO.res`.
2. Update structural assertions in section 1 of `verification/io-debounce-throttle-staging/verify.mjs` if needed.
3. Run `yarn build && node verification/io-debounce-throttle-staging/verify.mjs` and confirm every check passes (10 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `debounce_throttle_staging.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over symbolic tokens, handles, intervals, and timestamps for debounce burst cancellation, post-expiry execution, throttle window suppression/re-arming, and independent handle isolation.
  - Real-code mocked-clock checks against compiled `src/Relude_IO.res.mjs` for `debounce` (non-immediate), `throttle`, and independent handle isolation.
- **Left out (not covered by this suite):**
  - Physical vs structural equality in `debounce` (PR 1 of 3, `verification/io-debounce-equality/verify.mjs`).
  - `debounce(~immediate=true)` lock-up on first call (PR 3 of 3).
