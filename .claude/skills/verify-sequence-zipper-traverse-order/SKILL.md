---
name: verify-sequence-zipper-traverse-order
description: "Formally verify Relude_SequenceZipper.WithSequence.Traversable.traverse (inherited by Relude_ListZipper and Relude_ArrayZipper) logical left-to-right traversal order, Foldable.foldMap consistency, Traversable identity/storage preservation, and focus-shift invariance using Z3 SMT-LIB2 (QF_SLIA) and compiled JS checks. Use whenever modifying src/Relude_SequenceZipper.res."
---

# Verify `Relude_SequenceZipper.WithSequence.Traversable.traverse`

## Property & Harm

- **Properties:**
  1. **Traversable-Foldable consistency:** For any `Zipper(left, focus, right)` (where `left` is stored in reverse order), `Traversable.traverse` must combine applicative effects in logical left-to-right order `reverse(left) ++ [focus] ++ right`, matching `Foldable.foldMap` and `toSequence`.
  2. **Traversable identity / storage preservation:** Traversing with `pure` (or `id`) must reconstruct `Zipper(left, focus, right)` with `left` preserved in reversed storage order (`S.reverse(S.reverse(left)) == left`).
  3. **Focus-shift invariance:** Moving focus via `moveLeft` or `moveRight` must not change traversal effect order.
  4. **Reverse duality:** Reversing a zipper (`Zipper(r, f, l)`) must reverse its traversal effect order.
- **Harm if broken:**
  - Traversing `left` directly in reversed storage order violates the Traversable-Foldable consistency law (`foldMapDefault(f, z) != Foldable.foldMap(f, z)`) and makes traversal effect order depend on focus position for any non-commutative `Applicative` (`List`, `Validation`, `Writer`, `State`, `Result`, `IO`).

## Coverage and Sync Commit

- **Sync commit:** `05ce354` (`fix(zipper): traverse left sequence in logical order in SequenceZipper.Traversable`)
- **Covered source files and functions:**
  - `src/Relude_SequenceZipper.res` (compiled to `src/Relude_SequenceZipper.res.mjs`, inherited by `Relude_ListZipper` and `Relude_ArrayZipper`):
    - `WithSequence.Traversable.traverse` (`src/Relude_SequenceZipper.res:253-260`, compiled `src/Relude_SequenceZipper.res.mjs:138-143`)
    - `WithSequence.Traversable.sequence` (`src/Relude_SequenceZipper.res:262`, compiled `src/Relude_SequenceZipper.res.mjs:144`)
- **Verification artifacts:**
  - `verification/sequence-zipper-traverse-order/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) model checking Traversable-Foldable consistency, storage preservation, `moveLeft`/`moveRight` invariance, and reverse duality
  - `verification/sequence-zipper-traverse-order/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `Relude_ListZipper.res.mjs` and `Relude_ArrayZipper.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 05ce354 -- src/Relude_SequenceZipper.res
```

If the diff touches `Traversable.traverse` or `Traversable.sequence`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so the `.res.mjs` outputs reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/sequence-zipper-traverse-order/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `05ce354` (11 PASS, 0 FAIL)

**Passing checks (11):**
1. `code_to_model_sync` — confirms `src/Relude_SequenceZipper.{res,res.mjs}` matches the fixed model (`S.reverse(left)` + `make(S.reverse(x), y, z)`).
2. `z3:traverse_matches_fold_map` (`unsat`) — proved: `traverse` effect order equals `Foldable.foldMap` order `rev(left) ++ focus ++ right`.
3. `z3:traverse_preserves_zipper_storage` (`unsat`) — proved: `traverse` preserves internal reversed `left` storage (`rev(rev(left)) == left`).
4. `z3:traverse_move_left_invariance` (`unsat`) — proved: `traverse` effect order is invariant under `moveLeft`.
5. `z3:traverse_move_right_invariance` (`unsat`) — proved: `traverse` effect order is invariant under `moveRight`.
6. `z3:traverse_reverse_duality` (`unsat`) — proved: `traverse(reverse(z))` reverses traversal effect order.
7. `z3:traverse_empty_or_singleton_left` (`unsat`) — proved: for `len(left) <= 1`, `traverse` order agrees with `foldMap` order.
8. `real_traverse_matches_fold_map` — 42/42 `ListZipper` & `ArrayZipper` Writer traversals matched `Foldable.foldMap` order and preserved zipper identity.
9. `real_traverse_focus_invariance_validation` — 42/42 `ListZipper` & `ArrayZipper` `Validation` traversals accumulated errors in logical order across all focus positions.
10. `real_traverse_focus_invariance_list` — 8/8 `ListZipper` & `ArrayZipper` `List.Applicative` `traverse` & `sequence` Cartesian orders matched across all focus positions.
11. `real_traverse_option_structure` — 30/30 `ListZipper` & `ArrayZipper` `Option.Applicative` traversals preserved zipper structure and `None` propagation.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_SequenceZipper.res` changed in a way `model.smt2` does not yet reflect. Do **not** trust Z3 results until `model.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `.res.mjs` modules directly — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definitions in `model.smt2` have drifted from the ReScript implementation. Inspect the source line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_SequenceZipper.res`:
1. Update `verification/sequence-zipper-traverse-order/model.smt2` to match the new code.
2. Update the structural assertions in section 1 of `verification/sequence-zipper-traverse-order/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/sequence-zipper-traverse-order/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that `model.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over symbolic element sequences with exact algebraic reversal laws.
  - Real-code checks against compiled `Relude_ListZipper.res.mjs` and `Relude_ArrayZipper.res.mjs` with Writer, `Validation.WithErrors(NonEmpty.List.SemigroupAny)`, `List.Applicative`, and `Option.Applicative`.
- **Assumptions:**
  - Backing sequence `S.Traversable(A).traverse` visits elements of `S.t<'a>` in forward order and `S.reverse` is an involution (`S.reverse(S.reverse(xs)) == xs`).
- **Left out (not covered by this suite):**
  - `moveToIndexWithMod` (covered by `verification/zipper-mod-and-list-chunk/verify.mjs`).
  - `move*TimesWithClamp` (covered by `verification/zipper-move-times-clamp/verify.mjs`).
