---
name: verify-throttle-debounce-state
description: "Formally verify Relude_Throttle and Relude_Debounce timer state machines (src/Relude_Throttle.res and src/Relude_Debounce.res) for timer/flag coherence, cancel safety, exception safety, and re-entrancy using Z3 SMT-LIB2 (QF_LIA) and mocked-clock state-space exploration. Use whenever modifying src/Relude_Throttle.res or src/Relude_Debounce.res or reviewing PRs touching timer scheduling."
---

# Verify `Relude_Throttle` and `Relude_Debounce` Timer State Machines

## Property & Harm

- **Property:** At every observable point outside a synchronous call or timer callback, `Relude_Throttle` must maintain `isThrottled() == (activeTimers == 1)` with `activeTimers <= 1` (and honor `cancel()` even when invoked re-entrantly from `f()`), and `Relude_Debounce` must maintain `isScheduled() == (activeTimers == 1)` with `activeTimers <= 1` across `call`, `cancel`, `flush`, timer expiry, exceptions in `f()`, and re-entrant calls.
- **Harm if broken:** Calling `cancel()` or throwing inside `f()` permanently bricks a `Relude_Throttle` handle (`isThrottled()` stays `true` with no timer to reset it, silently dropping all future calls forever); re-entering `debounced.f()` inside a `Relude_Debounce` callback leaks an uncancellable live timer (`isScheduled() == false` while a timer is still pending), and throwing inside the callback leaves `isScheduled() == true` forever with no active timer.

## Coverage and Sync Commit

- **Sync commit:** `ffeb25d` (`docs: record post-port divergences from original Relude and require ongoing tracking`)
- **Covered source files and functions:**
  - `src/Relude_Throttle.res` (compiled to `src/Relude_Throttle.res.mjs`):
    - `throttle` (`src/Relude_Throttle.res:22-57`, compiled to `src/Relude_Throttle.res.mjs:6-52`)
  - `src/Relude_Debounce.res` (compiled to `src/Relude_Debounce.res.mjs`):
    - `debounce` (`src/Relude_Debounce.res:43-77`, compiled to `src/Relude_Debounce.res.mjs:6-47`)
- **Verification artifacts:**
  - `verification/throttle-debounce-state/timer_state.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) bounded model check of the discrete timer state machines in `Relude_Throttle` (2-step traces) and `Relude_Debounce` (3-step traces)
  - `verification/throttle-debounce-state/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and mocked-clock state-space exploration against compiled `.res.mjs` modules)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff ffeb25d -- src/Relude_Throttle.res src/Relude_Debounce.res
```

If the diff touches `throttle` or `debounce`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Throttle.res.mjs` and `src/Relude_Debounce.res.mjs` reflect the current `.res` sources, then run the verification suite:

```bash
yarn build && node verification/throttle-debounce-state/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 2 seconds (typically ~15ms).

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `ffeb25d` (4 PASS, 6 FAIL — known findings before fix)

**Passing checks at baseline (4 PASS):**
1. `code_to_model_sync` — confirms `src/Relude_Throttle.{res,res.mjs}` and `src/Relude_Debounce.{res,res.mjs}` match the modeled timer state machines.
2. `z3:debounce_normal_coherence` (`unsat`) — proved that normal debounce traces (`call`, `cancel`, `flush`, `timer_fire_normal`) up to 3 steps preserve `hasTimerRef == (activeTimers == 1)` and `activeTimers <= 1`.
3. `real_throttle_normal_liveness` — all 16 length-4 `{call, timer_fire}` sequences (64 transitions) against compiled `Relude_Throttle.res.mjs` preserve `isThrottled() === (activeTimers === 1)` and `activeTimers <= 1`.
4. `real_debounce_normal_coherence` — all 256 length-4 `{call, cancel, flush, timer_fire}` sequences (1,024 transitions) against compiled `Relude_Debounce.res.mjs` preserve `isScheduled() === (activeTimers === 1)` and `activeTimers <= 1`.

**Known failing baseline findings at `ffeb25d` (6 FAIL):**
5. `z3:throttle_coherence_after_cancel` (`sat`) — `call_normal -> cancel` leaves `isThrottled=true, activeTimers=0` because `cancel` clears `timerId` but does not reset `isThrottled := false`.
6. `z3:throttle_exception_and_reenter_safety` (`sat`) — `call_throw` leaves `isThrottled=true, activeTimers=0` because `f()` runs before `setTimeout` is armed; `call_reenter_cancel` still arms `setTimeout` after `f()` called `cancel()`.
7. `z3:debounce_reenter_and_throw_safety` (`sat`) — `call -> timer_fire_reenter_call` overwrites the newly scheduled `timerId` with `None` (`hasTimerRef=false, activeTimers=1`, uncancellable leaked timer); `call -> timer_fire_throw` leaves `hasTimerRef=true, activeTimers=0`.
8. `real_throttle_cancel_coherence` — `call -> cancel -> call` on `Relude_Throttle.res.mjs` leaves `isThrottled()=true, activeTimers=0` and permanently suppresses the second call.
9. `real_throttle_throw_and_reenter` — throwing in `f()` leaves `isThrottled()=true, activeTimers=0` and permanently bricks the handle; re-entrantly calling `cancel()` inside `f()` still leaves a live timer armed.
10. `real_debounce_reenter_and_throw` — re-entrantly calling `debounced.f()` inside the timer callback leaks an uncancellable active timer (`isScheduled()=false, activeTimers=1` even after `cancel()`); throwing in the timer callback leaves `isScheduled()=true, activeTimers=0`.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_Throttle.res` or `src/Relude_Debounce.res` changed in a way `timer_state.smt2` does not yet reflect (for example, when applying a fix). Do **not** trust Z3 results until `timer_state.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `Relude_Throttle.res.mjs` and `Relude_Debounce.res.mjs` directly with a mocked clock — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 transition relations (`th_step` / `db_step`) in `timer_state.smt2` have drifted from the `.res` source. Inspect `src/Relude_Throttle.res` and `src/Relude_Debounce.res` line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_Throttle.res` or `src/Relude_Debounce.res`:
1. Update `th_step` and/or `db_step` in `verification/throttle-debounce-state/timer_state.smt2` so every action matches the exact statement ordering in `src/Relude_Throttle.res` and `src/Relude_Debounce.res`.
2. Update the structural assertions in section 1 of `verification/throttle-debounce-state/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/throttle-debounce-state/verify.mjs` and confirm every check matches actual behavior (once all timer state bugs are fixed, all 10 checks must report `[PASS]` and exit `0`).
4. **Only after** confirming that both `timer_state.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `timer_state.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` bounded model checking of all 2-step traces for `Relude_Throttle` (`{call_normal, call_throw, call_reenter_cancel, cancel, timer_fire}`) and all 3-step traces for `Relude_Debounce` (`{call, cancel, flush, timer_fire_normal, timer_fire_reenter_call, timer_fire_throw}`) starting from the initial idle state.
  - Real-code mocked-clock exploration against compiled `Relude_Throttle.res.mjs` (all 16 length-4 normal `{call, timer_fire}` sequences plus targeted cancel, throw, and re-entrant cancel traces) and `Relude_Debounce.res.mjs` (all 256 length-4 normal `{call, cancel, flush, timer_fire}` sequences plus targeted re-entrant schedule and thrown callback traces).
- **Assumptions:**
  - Single-threaded JavaScript event-loop execution where `setTimeout` allocates a unique timer handle, `clearTimeout` cancels an un-fired timer handle (and is a no-op on an already-fired handle), and a firing timer is removed from the runtime queue before its callback executes.
- **Left out (not covered by this suite):**
  - `leading=true` first-call edge behavior: upstream Relude test parity for `leading=true` is preserved outside the state-coherence invariants verified here (the model and explorer focus on the post-leading/default `leading=false` timer state machine).
  - Wall-clock delay accuracy, `delayMS <= 0` / negative delay clamping, and timer ordering across multiple distinct `throttle`/`debounce` handles.
  - Re-entrant calls from `flush()` in `Relude_Debounce` when `f()` calls `debounced.f()` or `cancel()`.
