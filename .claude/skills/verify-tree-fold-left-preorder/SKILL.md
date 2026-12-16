---
name: verify-tree-fold-left-preorder
description: "Formally verify Relude_Tree.foldLeft pre-order traversal consistency with foldRight, toList, toArray, toNonEmptyList, Fold_Map/Fold_Map_Any/Fold_Map_Plus, and Traversable.traverse using Z3 SMT-LIB2 (QF_SLIA) and compiled JS checks. Use whenever modifying src/Relude_Tree.res."
---

# Verify `Relude_Tree.foldLeft` Pre-Order Traversal

## Property & Harm

- **Properties:**
  1. **Foldable `toArray`/`toList` consistency:** `Tree.toList(t) == List.fromArray(Tree.toArray(t))`, and both match `Tree.toNonEmptyList(t)` and `Tree.toNonEmptyArray(t)` in pre-order (root value first, then children left-to-right).
  2. **Foldable `foldLeft`/`foldRight` duality:** `foldLeft`'s left-to-right visitation order must be the exact reverse of `foldRight`'s right-to-left application order, and `foldLeft(f, init, t) == List.foldLeft(f, init, Tree.toList(t))`.
  3. **Traversable-Foldable consistency:** `Foldable.Fold_Map`, `Fold_Map_Any`, and `Fold_Map_Plus` (which delegate to `foldLeft`) must visit elements in the same pre-order as `Traversable.traverse`.
  4. **Root-first search/short-circuit order:** `Fold_Map_Plus` (e.g., `Option.Plus`) and `Foldable.find` must visit the root value before any child subtree.
- **Harm if broken:**
  - Post-order `foldLeft` makes `Tree.toArray(t)` disagree with `Tree.toList(t)`, `Tree.toNonEmptyList(t)`, and `Tree.toNonEmptyArray(t)`, breaks `Foldable` duality with `foldRight`, violates `Traversable`/`Foldable` consistency (`foldMapDefault != Fold_Map.fold_map`), and causes `find`, `indexOf`, `forEach`, and `Fold_Map_Plus` to visit children before the root.

## Coverage and Sync Commit

- **Sync commit:** `4bde60d` (`fix(tree): use pre-order traversal in Relude_Tree.foldLeft`)
- **Covered source files and functions:**
  - `src/Relude_Tree.res` (compiled to `src/Relude_Tree.res.mjs`):
    - `foldLeft` (`src/Relude_Tree.res:241-244`, compiled `src/Relude_Tree.res.mjs:232-235`)
    - `foldRight` (`src/Relude_Tree.res:249-252`, compiled `src/Relude_Tree.res.mjs:237-240`)
    - `Foldable.Fold_Map`, `Foldable.Fold_Map_Any`, `Foldable.Fold_Map_Plus` (`src/Relude_Tree.res:254-274`)
- **Verification artifacts:**
  - `verification/tree-fold-left-preorder/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) model checking `toArray`/`toList` consistency, nested `toNonEmptyList` consistency, `foldLeft`/`foldRight` duality, `Fold_Map`/`Traversable` consistency, root-first ordering, and singleton agreement
  - `verification/tree-fold-left-preorder/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `src/Relude_Tree.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 4bde60d -- src/Relude_Tree.res
```

If the diff touches `foldLeft`, `foldRight`, or `Foldable`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so the `.res.mjs` outputs reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/tree-fold-left-preorder/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `4bde60d` (11 PASS, 0 FAIL)

**Passing checks (11):**
1. `code_to_model_sync` — confirms `src/Relude_Tree.{res,res.mjs}` matches the fixed pre-order model (`let acc = f(init, value)` then `Relude_List.foldLeft` over `children`).
2. `z3:fold_left_matches_to_list` (`unsat`) — proved: `toArray`/`foldLeft` visitation order equals `toList` pre-order.
3. `z3:fold_left_matches_to_non_empty_list` (`unsat`) — proved: 2-level nested `foldLeft` matches `toNonEmptyList` pre-order.
4. `z3:fold_left_fold_right_duality` (`unsat`) — proved: `rev(foldLeft order)` equals `foldRight` right-to-left visit order.
5. `z3:fold_map_matches_traverse` (`unsat`) — proved: `Foldable.Fold_Map` order equals `Traversable.traverse` pre-order.
6. `z3:fold_left_root_first_monoid_plus` (`unsat`) — proved: `foldLeft` visits root value first before any children.
7. `z3:fold_left_singleton_agrees` (`unsat`) — proved: for singleton leaf trees, `foldLeft` agrees with `toList`.
8. `real_to_list_equals_to_array_and_nel` — 6/6 test trees agreed across `toList`, `toArray`, `toNonEmptyList`, and `toNonEmptyArray`.
9. `real_fold_left_fold_right_duality` — 6/6 test trees satisfied `foldLeft`/`foldRight` duality and non-associative left-fold order.
10. `real_fold_map_matches_traverse` — 6/6 test trees matched `Fold_Map`/`Fold_Map_Any`/`Fold_Map_Plus`/`find` with `Traversable.traverse` pre-order.
11. `real_singleton_and_commutative_folds` — 6/6 test trees agreed on singleton conversions and commutative `foldLeft`/`foldRight` sums.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_Tree.res` changed in a way `model.smt2` does not yet reflect. Do **not** trust Z3 results until `model.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those drive the compiled `.res.mjs` module directly — a failure is either a real bug in the ReScript code (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definitions in `model.smt2` have drifted from the ReScript implementation. Inspect the source line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_Tree.res`:
1. Update `verification/tree-fold-left-preorder/model.smt2` to match the new code.
2. Update the structural assertions in section 1 of `verification/tree-fold-left-preorder/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/tree-fold-left-preorder/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that `model.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over symbolic element sequences with exact algebraic reversal laws.
  - Real-code checks against compiled `src/Relude_Tree.res.mjs` covering `toList`, `toArray`, `toNonEmptyList`, `toNonEmptyArray`, `foldLeft`, `foldRight`, `Fold_Map`, `Fold_Map_Any`, `Fold_Map_Plus`, `find`, and `WithApplicative(WriterApplicative).Traversable.traverse`.
- **Assumptions:**
  - `Relude_List.foldLeft` and `Relude_List.foldRight` fold child lists left-to-right and right-to-left respectively.
- **Left out (not covered by this suite):**
  - `Relude_TreeZipper` (covered by `verification/zipper-move-times-clamp/verify.mjs`).
