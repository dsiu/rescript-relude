---
name: verify-io-debounce-immediate
description: "Formally verify Relude_IO.debounce(~immediate=true) (src/Relude_IO.res) runs its leading-edge cooldown timer so currentlyDebouncedIO recovers to None after intervalMs without locking up, using Z3 SMT-LIB2 (QF_LIA) and mocked-clock runtime checks against compiled src/Relude_IO.res.mjs. Use whenever modifying Relude_IO.debounce or reviewing PRs touching src/Relude_IO.res."
---

# Verify `Relude_IO.debounce(~immediate=true)` Cooldown Recovery

## Property & Harm

- **Property:** `Relude_IO.debounce(~immediate=true, ~intervalMs, io)` (`src/Relude_IO.res:1330-1369`) must run the cooldown timer returned by `startDebouncedIO()` on leading-edge `(true, None)` calls so that:
  1. **Solo leading call recovery (liveness):** After a leading call fires immediately (`Ok(Some(v1))`) and `intervalMs` elapses with no intervening calls, `currentlyDebouncedIO` resets to `None`, so the next call fires immediately (`Ok(Some(v2))`).
  2. **Leading + burst + post-burst leading:** When calls arrive within `intervalMs` of a leading call, superseded trailing calls yield `Ok(None)`, the final trailing call runs after `intervalMs` and resets `currentlyDebouncedIO := None`, and the next call after the burst fires immediately.
  3. **Cooldown non-interference:** When a trailing call supersedes a leading call within `intervalMs`, expiry of the leading call's cooldown timer is a no-op (`Some(d2) !== Some(d1)`) and does not prematurely clear the trailing call.
  4. **Non-immediate preservation:** `~immediate=false` retains unchanged trailing debounce semantics.
- **Harm if broken:** In upstream `relude/src/Relude_IO.re:1530-1548` (and the pre-fix port), the leading branch builds `debouncedIO = startDebouncedIO()->flatMap(...)` (which mutates `currentlyDebouncedIO := Some(d1)`) and then discards `debouncedIO` via `immediatelyRanIO->getOrElse(debouncedIO, _)` without ever executing its timer. If no second call arrives within `intervalMs`, `currentlyDebouncedIO` stays permanently stuck at `Some(d1)`, so all future calls are delayed instead of firing immediately.

## Coverage and Sync Commit

- **Sync commit:** `d069c12` (pre-fix baseline; pending fix commit)
- **Covered source file and function:**
  - `src/Relude_IO.res` (compiled to `src/Relude_IO.res.mjs`):
    - `debounce` (`src/Relude_IO.res:1330-1369`, compiled to `src/Relude_IO.res.mjs:1905-1962`)
- **Verification artifacts:**
  - `verification/io-debounce-immediate/debounce_immediate.smt2` — Z3 SMT-LIB2 (`QF_LIA`) bounded model check of the `debounce` state machine over `{call, tick_timer}` traces
  - `verification/io-debounce-immediate/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 5 Z3 model checks, and 5 mocked-clock runtime checks including exhaustive 120-trace recovery check against compiled `src/Relude_IO.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff d069c12 -- src/Relude_IO.res
```

If the diff touches `debounce`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_IO.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/io-debounce-immediate/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Pre-fix baseline at `d069c12` (4 PASS, 7 FAIL — red baseline)

- **Failing checks (7):**
  1. `code_to_model_sync` — pre-fix `debounce` discards `debouncedIO` via `getOrElse`.
  2. `z3:solo_leading_cooldown_liveness` (`sat` counterexample) — `currentlyDebouncedIO` stays stuck at `Some(t1)`.
  3. `z3:leading_burst_trailing_and_post_burst_leading` (`sat` counterexample) — post-burst leading call 4 locks up.
  4. `z3:bounded_trace_drain_recovers_to_none` (`sat` counterexample) — 1-call leading trace locks up after drain.
  5. `real_solo_leading_recovers_after_interval` — call 2 after 100ms does not fire immediately.
  6. `real_leading_burst_and_post_burst_leading` — post-cooldown call 5 does not fire immediately.
  7. `real_exhaustive_small_trace_recovery` — traces ending in a solo leading call lock up.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_IO.res` or `src/Relude_IO.res.mjs` does not start the cooldown timer via `startDebouncedIO()->unsafeRunAsync(ignore, _)` on `(true, None)`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `function debounce` in `src/Relude_IO.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_runs_leading_cooldown` in `debounce_immediate.smt2` matches `src/Relude_IO.res`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_IO.debounce`:
1. Update `impl_runs_leading_cooldown` in `verification/io-debounce-immediate/debounce_immediate.smt2` to match `src/Relude_IO.res`.
2. Update structural assertions in section 1 of `verification/io-debounce-immediate/verify.mjs` if needed.
3. Run `yarn build && node verification/io-debounce-immediate/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `debounce_immediate.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` proofs over symbolic tokens and 0..3-call traces for solo leading cooldown recovery, burst + post-burst leading, cooldown non-interference, bounded trace drain recovery, and non-immediate regression safety.
  - Real-code mocked-clock checks against compiled `src/Relude_IO.res.mjs`, including exhaustive exploration of all 120 action traces of length 1..4.
- **Left out (covered by sibling suites):**
  - Physical vs structural equality in `debounce` (PR 1 of 3, `verification/io-debounce-equality/verify.mjs`).
  - Staged closure signatures for `debounce` and `throttle` (PR 2 of 3, `verification/io-debounce-throttle-staging/verify.mjs`).
