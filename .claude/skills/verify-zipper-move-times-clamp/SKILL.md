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

- **Sync commit:** `687b52f` (`fix(zipper): no-op on non-positive times in move*TimesWithClamp`)
- **Covered source files and functions:**
  - `src/Relude_SequenceZipper.res` (compiled to `src/Relude_SequenceZipper.res.mjs`, inherited by `Relude_ListZipper` and `Relude_ArrayZipper`):
    - `moveLeftTimesWithClamp` (`src/Relude_SequenceZipper.res:616-620`, compiled `src/Relude_SequenceZipper.res.mjs:336-342`)
    - `moveRightTimesWithClamp` (`src/Relude_SequenceZipper.res:626-630`, compiled `src/Relude_SequenceZipper.res.mjs:343-349`)
  - `src/Relude_TreeZipper.res` (compiled to `src/Relude_TreeZipper.res.mjs`, also used by `moveOnceBy` / `moveBy`):
    - `moveLeftTimesWithClamp` (`src/Relude_TreeZipper.res:314-321`, compiled `src/Relude_TreeZipper.res.mjs:189-195`)
    - `moveRightTimesWithClamp` (`src/Relude_TreeZipper.res:372-379`, compiled `src/Relude_TreeZipper.res.mjs:238-244`)
    - `moveUpTimesWithClamp` (`src/Relude_TreeZipper.res:437-444`, compiled `src/Relude_TreeZipper.res.mjs:296-302`)
    - `moveDownTimesWithClamp` (`src/Relude_TreeZipper.res:494-501`, compiled `src/Relude_TreeZipper.res.mjs:349-355`)
- **Verification artifacts:**
  - `verification/zipper-move-times-clamp/zipper_clamp.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model checking clamping invariants for `SequenceZipper` and all 4 directions of `TreeZipper`
  - `verification/zipper-move-times-clamp/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `Relude_ListZipper.res.mjs`, `Relude_ArrayZipper.res.mjs`, and `Relude_TreeZipper.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 687b52f -- src/Relude_SequenceZipper.res src/Relude_TreeZipper.res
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

### Baseline at sync commit `687b52f` (11 PASS, 0 FAIL)

**Passing checks (11):**
1. `code_to_model_sync` — confirms `src/Relude_SequenceZipper.{res,res.mjs}` and `src/Relude_TreeZipper.{res,res.mjs}` match the modeled implementations.
2. `z3:seq_left_clamp_non_positive` (`unsat`) — proved for all `len >= 1`, `0 <= pos < len`, `times <= 0`: `moveLeftTimesWithClamp` is a no-op.
3. `z3:seq_left_clamp_in_bounds_and_overshoot` (`unsat`) — proved for all `len >= 1`, `0 <= pos < len`, `times >= 0`: clamps cleanly to `max(0, pos - times)`.
4. `z3:seq_right_clamp_non_positive` (`unsat`) — proved for all `len >= 1`, `0 <= pos < len`, `times <= 0`: `moveRightTimesWithClamp` is a no-op.
5. `z3:seq_right_clamp_in_bounds_and_overshoot` (`unsat`) — proved for all `len >= 1`, `0 <= pos < len`, `times >= 0`: clamps cleanly to `min(len - 1, pos + times)`.
6. `z3:tree_clamp_non_positive` (`unsat`) — proved for all `dist >= 0`, `times <= 0`: all 4 `TreeZipper` `move*TimesWithClamp` functions perform `0` moves.
7. `z3:tree_clamp_in_bounds_and_overshoot` (`unsat`) — proved for all `dist >= 0`, `times >= 0`: all 4 `TreeZipper` `move*TimesWithClamp` functions move `min(times, dist)` steps.
8. `real_seq_clamp_non_negative` — 504/504 `ListZipper` & `ArrayZipper` non-negative cases clamped accurately.
9. `real_seq_clamp_negative` — 420/420 `ListZipper` & `ArrayZipper` negative cases returned zipper unchanged.
10. `real_tree_clamp_non_negative` — 16/16 `TreeZipper` non-negative cases clamped accurately.
11. `real_tree_clamp_negative` — 40/40 `TreeZipper` negative cases (all 4 functions + `moveOnceBy` `#*WithClamp`) returned zipper unchanged.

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
