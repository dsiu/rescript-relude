---
name: verify-zipper-mod-and-list-chunk
description: "Formally verify Relude_SequenceZipper.moveToIndexWithMod (src/Relude_SequenceZipper.res) for Euclidean modulo index wrapping without 32-bit overflow, and Relude_List_Base.chunk (src/list/Relude_List_Base.res) for termination and Array.chunk parity on non-positive chunk sizes, using Z3 SMT-LIB2 (QF_NIA and QF_LIA) and compiled JS checks. Use whenever modifying src/Relude_SequenceZipper.res or src/list/Relude_List_Base.res."
---

# Verify `Relude_SequenceZipper.moveToIndexWithMod` and `Relude_List_Base.chunk`

## Property & Harm

- **Properties:**
  1. **Zipper modulo index wrapping (`Relude_SequenceZipper.moveToIndexWithMod`):** For every 32-bit signed integer `target` and every non-empty zipper of length `len > 0`, the computed index `modTarget` must satisfy `0 <= modTarget < len` and equal the exact mathematical Euclidean modulo `target mod len` without 32-bit signed overflow, while preserving non-negative compatibility (`modTarget == rem(target, len)` for `target >= 0`).
  2. **List chunking termination and parity (`Relude_List_Base.chunk`):** For every list of length `n >= 0` and every `size: int`:
     - Any non-base recursive call must strictly decrease list length (`0 <= drop_len(size, n) < n`), guaranteeing termination.
     - For `size <= 0`, `chunk(size, xs)` must hit the base case immediately and return `list{xs}`, matching `Relude_Array_Base.chunk`.
     - For `size >= 1` and `n > size`, each recursive step takes `size` elements and drops `size` elements, preserving `take_len + drop_len == n` and `drop_len >= 1`.
- **Harm if broken:**
  - `Relude_SequenceZipper.moveToIndexWithMod` uses truncated `mod(target, length(z))`, which returns a negative index when `target < 0` is not divisible by `len`; `moveToIndex` then returns `None` and `Relude_Option.getOrThrow` throws a runtime exception.
  - `Relude_List_Base.chunk` omits the `size < 1` guard present in `Relude_Array_Base.chunk`; for `size <= 0` and any non-empty list, `drop(size, xs)` returns `xs` unchanged and `chunk` recurses infinitely until `RangeError: Maximum call stack size exceeded`.

## Coverage and Sync Commit

- **Sync commit:** `b367e07` (`fix(zipper,list): use Euclidean modulo in moveToIndexWithMod and guard size < 1 in List.chunk`)
- **Covered source files and functions:**
  - `src/Relude_SequenceZipper.res` (compiled to `src/Relude_SequenceZipper.res.mjs`):
    - `moveToIndexWithMod` (`src/Relude_SequenceZipper.res:644-652`, compiled to `src/Relude_SequenceZipper.res.mjs:357-362`)
  - `src/list/Relude_List_Base.res` (compiled to `src/list/Relude_List_Base.res.mjs`):
    - `chunk` (`src/list/Relude_List_Base.res:558-562`, compiled to `src/list/Relude_List_Base.res.mjs:505-517`)
- **Verification artifacts:**
  - `verification/zipper-mod-and-list-chunk/zipper_mod.smt2` — Z3 SMT-LIB2 (`QF_NIA`) model checking `moveToIndexWithMod` over exact 32-bit signed integer bounds `[-2^31, 2^31 - 1]` for `[0, len)` bounds, exact Euclidean modulo equivalence, and 32-bit signed no-overflow
  - `verification/zipper-mod-and-list-chunk/list_chunk.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model checking `Relude_List_Base.chunk` termination measure, non-positive base case, and positive step invariants
  - `verification/zipper-mod-and-list-chunk/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `Relude_ListZipper.res.mjs`, `Relude_ArrayZipper.res.mjs`, `Relude_List_Base.res.mjs`, and `Relude_Array_Base.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff b367e07 -- src/Relude_SequenceZipper.res src/list/Relude_List_Base.res
```

If the diff touches `moveToIndexWithMod` or `chunk`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so the `.res.mjs` outputs reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/zipper-mod-and-list-chunk/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `b367e07` (11 PASS, 0 FAIL)

**Passing checks (11):**
1. `code_to_model_sync` — confirms `src/Relude_SequenceZipper.{res,res.mjs}` and `src/list/Relude_List_Base.{res,res.mjs}` match the modeled implementations.
2. `z3:zipper_mod_in_bounds` (`unsat`) — proved for all 32-bit signed `target` and `len > 0`: `0 <= modTarget < len`.
3. `z3:zipper_mod_exact_euclidean_no_overflow` (`unsat`) — proved for all 32-bit signed `target` and `len >= 1`: `modTarget` is the unique Euclidean modulo without 32-bit overflow.
4. `z3:zipper_mod_non_negative_compat` (`unsat`) — proved for all 32-bit signed `target >= 0` and `len >= 1`: `modTarget == rem(target, len)`.
5. `z3:chunk_termination_measure` (`unsat`) — proved for all `n >= 0` and all `size`: non-base recursive call strictly decreases list length (`0 <= drop_len < n`).
6. `z3:chunk_non_positive_single_chunk` (`unsat`) — proved for all `n >= 0` and `size <= 0`: `base_case` holds immediately, returning `list{xs}`.
7. `z3:chunk_positive_step_invariants` (`unsat`) — proved for all `n >= 0`, `size >= 1`, `n > size`: `take_len == size`, `drop_len == n - size >= 1`, `take_len + drop_len == n`.
8. `real_zipper_mod_non_negative` — `ListZipper` and `ArrayZipper` `moveToIndexWithMod` on non-negative targets `0..20` across lengths `1..7` move to exact focus and preserve the sequence.
9. `real_zipper_mod_negative_and_extremes` — `ListZipper` and `ArrayZipper` `moveToIndexWithMod` on negative and extreme 32-bit targets (including `-1` and `-2147483648`) across lengths `1..7` move to Euclidean focus without throwing.
10. `real_list_chunk_positive` — `Relude_List_Base.chunk` for positive sizes `{1, 2, 3, 4, 5, 10}` across lengths `0..16` preserves flatten, chunk size bounds, and `Relude_Array_Base.chunk` parity.
11. `real_list_chunk_non_positive` — `Relude_List_Base.chunk` for non-positive sizes `{0, -1, -2, -100, -2147483648}` across lengths `0..5` terminates and matches `Relude_Array_Base.chunk` (`list{xs}`).

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_SequenceZipper.res` or `src/list/Relude_List_Base.res` changed in a way `zipper_mod.smt2` or `list_chunk.smt2` does not yet reflect (for example, when applying Fix #1). Do **not** trust Z3 results until the `.smt2` models are updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `.res.mjs` modules directly — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definitions in `zipper_mod.smt2` or `list_chunk.smt2` have drifted from the ReScript implementation. Inspect the source line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_SequenceZipper.res` or `src/list/Relude_List_Base.res`:
1. Update `modTarget` in `verification/zipper-mod-and-list-chunk/zipper_mod.smt2` and `base_case` in `verification/zipper-mod-and-list-chunk/list_chunk.smt2` to match the new code.
2. Update the structural assertions in section 1 of `verification/zipper-mod-and-list-chunk/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/zipper-mod-and-list-chunk/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that both `.smt2` files and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `zipper_mod.smt2`, `list_chunk.smt2`, and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_NIA` universal proofs over all 32-bit signed integers `target in [-2^31, 2^31 - 1]` and `len in [1, 2^31 - 1]` for `Relude_SequenceZipper.moveToIndexWithMod`.
  - Z3 `QF_LIA` proofs over all symbolic list lengths `n >= 0` and `size: Int` for `Relude_List_Base.chunk`.
  - Real-code checks against compiled `Relude_ListZipper.res.mjs`, `Relude_ArrayZipper.res.mjs`, `Relude_List_Base.res.mjs`, and `Relude_Array_Base.res.mjs`.
- **Assumptions:**
  - `Relude_SequenceZipper` is always non-empty (`length(z) >= 1`) by construction of `Zipper(left, focus, right)`.
  - `Relude_List_Base.take` and `Relude_List_Base.drop` satisfy the length equations modeled by `take_len` and `drop_len`.
- **Left out (not covered by this suite):**
  - Other zipper movement functions (`moveToIndexWithClamp`, `moveLeftWithWrap`, `moveRightWithWrap`) and non-`chunk` list functions.
