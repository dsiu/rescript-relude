---
name: verify-tree-zipper-find-up
description: "Formally verify Relude_TreeZipper.findUp, findDown, and find single-visit / no-reentry traversal invariants using Z3 SMT-LIB2 (QF_LIA) and compiled JS checks. Use whenever modifying search functions in src/Relude_TreeZipper.res."
---

# Verify `Relude_TreeZipper.findUp` / `findDown` / `find` Single-Visit Traversal

## Property & Harm

- **Properties:**
  1. **No re-entry into focus level (`findUp`):** `findUp(pred, z)` never visits `z`, `z`'s descendants, or `z`'s same-level siblings (and their descendants).
  2. **Single visit per ancestor level (`findUp`):** Climbing through ancestors `p_1, ..., p_d`, `findUp` visits each ancestor's focus and each ancestor-level sibling subtree at most once.
  3. **Disjoint tree partition (`findLeftOrRight` ⊔ `findUp`):** `findLeftOrRight(pred, z)` and `findUp(pred, z)` visit disjoint subsets of the tree whose union is the entire tree.
  4. **Single visit per strict descendant (`findDown`):** `findDown(pred, z)` visits every strict descendant of `z` at most once (no leftmost-spine re-traversal).
  5. **Exact tree-size traversal (`find`):** On a miss, `find(pred, z)` evaluates `pred` once per node (`visits == Tree.size(tree)`), and on a hit finds every node in the tree from any starting focus.
- **Harm if broken:**
  - Calling `findLeftOrRight(~checkFocus=true, pred, parentZipper)` inside `findUp` re-searches `parentZipper`'s entire subtree at every ancestor level, causing $O(h \cdot N)$ redundant predicate evaluations on misses, re-visiting the starting focus and its siblings (contrary to `findUp`'s upward semantics), and causing `findDown` and `find` to re-traverse descendants on misses.

## Coverage and Sync Commit

- **Sync commit:** `d62a824` (`fix(tree-zipper): avoid redundant subtree traversal in findUp`)
- **Covered source files and functions:**
  - `src/Relude_TreeZipper.res` (compiled to `src/Relude_TreeZipper.res.mjs`):
    - `findUp` (`src/Relude_TreeZipper.res:682-695`, compiled `src/Relude_TreeZipper.res.mjs:462-469`)
    - `findDown` (`src/Relude_TreeZipper.res:701-702`, compiled `src/Relude_TreeZipper.res.mjs:484-487`)
    - `find` (`src/Relude_TreeZipper.res:707-710`, compiled `src/Relude_TreeZipper.res.mjs:489-492`)
- **Verification artifacts:**
  - `verification/tree-zipper-find-up/model.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model checking no-reentry, single-visit ancestors, disjoint partition with `findLeftOrRight`, single-visit `findDown`, exact tree-size `find`, and root zero-visit base case
  - `verification/tree-zipper-find-up/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and real-code checks against compiled `src/Relude_TreeZipper.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff d62a824 -- src/Relude_TreeZipper.res
```

If the diff touches `findUp`, `findDown`, `find`, or the helper search functions (`findInFocus`, `findInFocusAndChildren`, `findLeft`, `findRight`, `findLeftOrRight`), run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so the `.res.mjs` outputs reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/tree-zipper-find-up/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `d62a824` (11 PASS, 0 FAIL)

**Passing checks (11):**
1. `code_to_model_sync` — confirms `src/Relude_TreeZipper.{res,res.mjs}` matches the modeled fixed implementation (`findUp` uses `findInFocus` + `findLeftOrRight(~checkFocus=false, ...)`, `findDown` delegates to `moveDown` + `findRight`, and `find` delegates to `findLeftOrRight` + `findUp`).
2. `z3:find_up_no_reentry_focus_level` (`unsat`) — proved: `findUp` never re-enters focus subtree or focus-level siblings.
3. `z3:find_up_single_visit_ancestors` (`unsat`) — proved: `findUp` visits each ancestor and ancestor-level sibling subtree at most once.
4. `z3:find_up_complements_find_left_or_right` (`unsat`) — proved: `findLeftOrRight` and `findUp` form a disjoint partition of the entire tree.
5. `z3:find_down_single_visit_descendants` (`unsat`) — proved: `findDown` visits every strict descendant exactly once.
6. `z3:find_exact_tree_size_on_miss` (`unsat`) — proved: `find` on a miss visits every node in the tree exactly once.
7. `z3:find_up_root_zero_visits` (`unsat`) — proved: `findUp` at root performs 0 visits.
8. `real_find_up_single_visit_and_no_reentry` — 53/53 positions across 4 trees had 0 duplicate visits and exact complement of `findLeftOrRight`.
9. `real_find_up_hits_and_search_order` — 12/12 hit/miss and search-order checks passed.
10. `real_find_down_single_visit_and_hits` — 53/53 positions visited every strict descendant exactly once in DFS order.
11. `real_find_exact_partition_all_positions` — 53/53 positions visited every node exactly once on miss and found every target.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `src/Relude_TreeZipper.res`:
1. Update `verification/tree-zipper-find-up/model.smt2` to match the new code.
2. Update the structural assertions in section 1 of `verification/tree-zipper-find-up/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/tree-zipper-find-up/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming that `model.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` and in the header comments of `model.smt2` and `verify.mjs`.
