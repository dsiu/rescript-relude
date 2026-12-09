---
name: verify-zipper-move-times-clamp
description: "Formally verify Relude_SequenceZipper (moveLeftTimesWithClamp, moveRightTimesWithClamp) and Relude_TreeZipper (moveLeftTimesWithClamp, moveRightTimesWithClamp, moveUpTimesWithClamp, moveDownTimesWithClamp) clamping semantics across negative, zero, in-bounds, and overshoot counts using Z3 SMT-LIB2 (QF_LIA) and compiled JS checks. Use whenever modifying src/Relude_SequenceZipper.res or src/Relude_TreeZipper.res."
---

# Verify `Relude_SequenceZipper` and `Relude_TreeZipper` `move*TimesWithClamp`

## Property & Harm

- **Properties:**
  1. **Non-positive count no-op:** For any zipper `z` (sequence length `len >= 1`, focus `0 <= pos < len`, or tree zipper with available distance `dist >= 0` to any boundary) and any `times <= 0`, `move*TimesWithClamp(times, z)` must perform `0` moves and return `z` unchanged.
  2. **In-bounds exact movement:** For `0 <= times <= dist`, `move*TimesWithClamp(times, z)` must move exactly `times` steps in the requested direction (`pos - times` for left, `pos + times` for right, `times` steps for tree directions).
  3. **Overshoot clamping:** For `times > dist`, `move*TimesWithClamp(times, z)` must clamp to the boundary in the requested direction (`0` for sequence left, `len - 1` for sequence right, `dist` steps to leftmost sibling / rightmost sibling / root / leftmost leaf for tree zipper).
- **Harm if broken:**
  - `move*Times` returns `None` for both `times < 0` and overshoot (`times > dist`). Without guarding `times <= 0` in `move*TimesWithClamp`, passing a negative count (e.g. `-1`) falls into the `None` fallback (`moveStart`, `moveEnd`, `moveLeftToStart`, `moveRightToEnd`, `moveUpToTop`, `moveDownToBottom`) and jumps all the way to the far boundary instead of performing 0 moves.

## Coverage and Sync Commit

- **Sync commit:** `6ad545b` (pre-fix baseline on `rescript-v12`)
- **Covered source files and functions:**
  - `src/Relude_SequenceZipper.res` (compiled to `src/Relude_SequenceZipper.res.mjs`, inherited by `Relude_ListZipper` and `Relude_ArrayZipper`):
    - `moveLeftTimesWithClamp` (`src/Relude_SequenceZipper.res:616-617`)
    - `moveRightTimesWithClamp` (`src/Relude_SequenceZipper.res:623-624`)
  - `src/Relude_TreeZipper.res` (compiled to `src/Relude_TreeZipper.res.mjs`, also used by `moveOnceBy` / `moveBy`):
    - `moveLeftTimesWithClamp` (`src/Relude_TreeZipper.res:314-317`)
    - `moveRightTimesWithClamp` (`src/Relude_TreeZipper.res:368-371`)
    - `moveUpTimesWithClamp` (`src/Relude_TreeZipper.res:429-432`)
    - `moveDownTimesWithClamp` (`src/Relude_TreeZipper.res:482-485`)
- **Verification artifacts:**
  - `verification/zipper-move-times-clamp/zipper_clamp.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model checking clamping invariants for `SequenceZipper` and all 4 directions of `TreeZipper`
  - `verification/zipper-move-times-clamp/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `Relude_ListZipper.res.mjs`, `Relude_ArrayZipper.res.mjs`, and `Relude_TreeZipper.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 6ad545b -- src/Relude_SequenceZipper.res src/Relude_TreeZipper.res
```

If the diff touches any `move*TimesWithClamp` function, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so the `.res.mjs` outputs reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/zipper-move-times-clamp/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `6ad545b` (6 PASS, 5 FAIL — pre-fix red baseline)

**Passing checks (6):**
1. `code_to_model_sync` — confirms source and compiled JS match the modeled pre-fix baseline.
2. `z3:seq_left_clamp_in_bounds_and_overshoot` (`unsat`)
3. `z3:seq_right_clamp_in_bounds_and_overshoot` (`unsat`)
4. `z3:tree_clamp_in_bounds_and_overshoot` (`unsat`)
5. `real_seq_clamp_non_negative`
6. `real_tree_clamp_non_negative`

**Failing checks (5 — real upstream bug):**
1. `z3:seq_left_clamp_non_positive` (`sat`) — negative `times` jumps to start (`0`) instead of staying at `pos`.
2. `z3:seq_right_clamp_non_positive` (`sat`) — negative `times` jumps to end (`len - 1`) instead of staying at `pos`.
3. `z3:tree_clamp_non_positive` (`sat`) — negative `times` jumps `dist` steps to boundary instead of `0`.
4. `real_seq_clamp_negative` — `ListZipper` and `ArrayZipper` jump to start/end on negative `times`.
5. `real_tree_clamp_negative` — `TreeZipper` jumps to boundary on negative `times`.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_SequenceZipper.res` or `src/Relude_TreeZipper.res` changed in a way `zipper_clamp.smt2` does not yet reflect. Do **not** trust Z3 results until the `.smt2` model is updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `.res.mjs` modules directly — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definitions in `zipper_clamp.smt2` have drifted from the ReScript implementation. Inspect the source line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_SequenceZipper.res` or `src/Relude_TreeZipper.res`:
1. Update `verification/zipper-move-times-clamp/zipper_clamp.smt2` to match the new code.
2. Update the structural assertions in section 1 of `verification/zipper-move-times-clamp/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/zipper-move-times-clamp/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that `zipper_clamp.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` and in the header comments of `zipper_clamp.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over all symbolic `len >= 1`, `0 <= pos < len`, `dist >= 0`, and `times: Int`.
  - Real-code checks against compiled `Relude_ListZipper.res.mjs`, `Relude_ArrayZipper.res.mjs`, and `Relude_TreeZipper.res.mjs` (including `moveOnceBy`).
- **Assumptions:**
  - `moveLeftTimes` / `moveRightTimes` / `moveUpTimes` / `moveDownTimes` return `Some` after `times` steps when `0 <= times <= dist`, and `None` when `times < 0` or `times > dist`.
- **Left out (not covered by this suite):**
  - `moveToIndexWithMod` (covered by `verification/zipper-mod-and-list-chunk/verify.mjs`).
