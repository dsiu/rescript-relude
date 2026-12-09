---
name: verify-timer-repeat-times
description: "Formally verify Relude_Timer.repeatTimes (src/Relude_Timer.res) for non-positive times termination, invocation upper bound under exceptions, and cancel() idempotency/re-entrancy using Z3 SMT-LIB2 (QF_LIA) and mocked-interval state-space exploration. Use whenever modifying src/Relude_Timer.res or reviewing PRs touching interval scheduling."
---

# Verify `Relude_Timer.repeatTimes` Interval State Machine

## Property & Harm

- **Property:** For any `times: int`, `Relude_Timer.repeatTimes(~delayMS, ~times, f)` must:
  1. Schedule no interval (`activeIntervals == 0`) and invoke `f()` `0` times when `times <= 0`.
  2. Invoke `f()` at most `max(0, times)` times and stop the interval once `times` invocations have occurred, even if `f()` throws an exception or re-entrantly calls `cancel()`.
  3. Keep `Option.isSome(timerId.contents) == (activeIntervals == 1)` with `activeIntervals <= 1`, and never call `clearInterval` redundantly on an already-cleared handle.
- **Harm if broken:** Calling `repeatTimes(~delayMS, ~times=0, f)` or with negative `times` leaks an infinite `setInterval` that runs forever because `callCount` starts at `1` and never equals `times`; throwing inside `f()` skips counting and cancellation so `f()` can execute unboundedly past `times`; and `cancel()` leaves `timerId` populated, issuing redundant `clearInterval` calls on repeated or post-completion cancellation.

## Coverage and Sync Commit

- **Sync commit:** `e60f03c` (`fix(timer): fix repeatTimes non-positive times, throw safety, and cancel state`)
- **Covered source file and function:**
  - `src/Relude_Timer.res` (compiled to `src/Relude_Timer.res.mjs`):
    - `repeatTimes` (`src/Relude_Timer.res:28-51`, compiled to `src/Relude_Timer.res.mjs:19-45`)
- **Verification artifacts:**
  - `verification/timer-repeat-times/repeat_times.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) bounded model check of the `Relude_Timer.repeatTimes` state machine over symbolic `times` and `{tick_normal, tick_throw, tick_reenter_cancel, cancel}` traces
  - `verification/timer-repeat-times/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and mocked-interval state-space exploration against compiled `src/Relude_Timer.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff e60f03c -- src/Relude_Timer.res
```

If the diff touches `repeatTimes`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Timer.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/timer-repeat-times/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `e60f03c` (10 PASS, 0 FAIL)

**All 10 checks pass (10 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_Timer.{res,res.mjs}` matches the modeled `repeatTimes` state machine.
2. `z3:non_positive_times_no_interval` (`unsat`) — proved for all symbolic `times <= 0` over all 2-step traces: no interval scheduled, `0` invocations, `0` redundant clears.
3. `z3:positive_times_invocation_bound_and_termination` (`unsat`) — proved for all symbolic `times >= 1` over all 4-step traces including throws and re-entrant `cancel()`: `inv <= times` and `(inv == times) => (at == 0)`.
4. `z3:cancel_coherence_and_idempotency` (`unsat`) — proved for all symbolic `times` over all 4-step traces: `ht == (at == 1)`, `0 <= at <= 1`, and `redundantClears == 0`.
5. `z3:normal_positive_exact_count` (`unsat`) — proved for all `times` in `[1, 4]`: 4 normal ticks invoke `f()` exactly `times` times and stop the interval.
6. `real_normal_positive_times` — `times` in `{1, 2, 3, 5}` each schedule 1 interval, invoke `f()` exactly `times` times, and clear the interval.
7. `real_non_positive_times` — `times` in `{-10, -1, 0}` schedule 0 intervals, invoke `f()` 0 times, and return a no-op `cancel()`.
8. `real_throw_bounds_and_cleanup` — thrown callbacks still count toward `times` and clear the interval on the final allowed tick.
9. `real_cancel_idempotency_and_reentrancy` — `cancel()` is idempotent across repeated calls, post-completion calls, and re-entrant calls inside `f()` (`0` redundant `clearInterval` calls).
10. `real_state_space_exhaustive` — all 1,280 length-4 traces across `times` in `{-1, 0, 1, 2, 3}` (5,120 transitions) preserve `0 <= active <= 1`, `calls <= max(0, times)`, `redundantClears === 0`, and interval completion.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_Timer.res` changed in a way `repeat_times.smt2` does not yet reflect (for example, when applying a fix). Do **not** trust Z3 results until `repeat_times.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `src/Relude_Timer.res.mjs` directly with a mocked interval clock — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 transition relation (`rt_init` / `rt_step`) in `repeat_times.smt2` has drifted from `src/Relude_Timer.res`. Inspect `src/Relude_Timer.res` line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_Timer.res`:
1. Update `rt_init` and `rt_step` in `verification/timer-repeat-times/repeat_times.smt2` so every action matches the exact statement ordering in `src/Relude_Timer.res`.
2. Update the structural assertions in section 1 of `verification/timer-repeat-times/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/timer-repeat-times/verify.mjs` and confirm every check passes (10 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that both `repeat_times.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `repeat_times.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` bounded model checking over symbolic `times: Int` (all negative, zero, and positive integers) for 2-step non-positive traces and 4-step traces over `{tick_normal, tick_throw, tick_reenter_cancel, cancel}`.
  - Real-code mocked-interval exploration against compiled `src/Relude_Timer.res.mjs` covering positive `times`, non-positive `times`, thrown callbacks, idempotent/re-entrant `cancel()`, and all 1,280 length-4 traces across `times in {-1, 0, 1, 2, 3}`.
- **Assumptions:**
  - Single-threaded JavaScript event-loop execution where `setInterval` allocates a unique interval handle and `clearInterval` stops future callbacks for that handle.
- **Left out (not covered by this suite):**
  - Wall-clock delay accuracy, `delayMS <= 0` / negative delay clamping, and `Relude_Timer.delay` / `Relude_Timer.repeat`.
