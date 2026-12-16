---
name: verify-set-subset
description: "Formally verify Relude_Set.subset (src/Relude_Set.res) partial-order laws (reflexivity, antisymmetry, transitivity, empty-set bottom, algebraic characterizations, argument-order non-commutativity) and docstring-to-implementation contract alignment (s1 <= s2) using Z3 SMT-LIB2 (QF_BV) and runtime checks against compiled src/Relude_Set.res.mjs. Use whenever modifying Relude_Set.subset or reviewing PRs touching src/Relude_Set.res."
---

# Verify `Relude_Set.subset` Semantics & Docstring Contract

## Property & Harm

- **Property:** `Relude_Set.subset: (t<'value, 'id>, t<'value, 'id>) => bool` (`src/Relude_Set.res:137-142`) delegates to `Belt.Set.subset(a, b)` and checks whether the first argument `s1` is a subset of the second argument `s2` (`s1 ⊆ s2`, matching pipe-first `s1->Set.subset(s2)`):
  1. Partial-order laws: reflexivity (`subset(a, a) == true`), antisymmetry (`subset(a, b) && subset(b, a) <=> eq(a, b)`), transitivity (`subset(a, b) && subset(b, c) => subset(a, c)`).
  2. Empty-set bottom: `subset(empty, a) == true` and `subset(a, empty) <=> isEmpty(a)`.
  3. Algebraic characterizations: `subset(a, b) <=> isEmpty(diff(a, b)) <=> eq(intersect(a, b), a) <=> eq(union(a, b), b)`.
  4. Argument-order non-commutativity: for every strict subset `a ⊂ b`, `subset(a, b) == true` and `subset(b, a) == false`.
  5. Docstring-to-implementation agreement: the `@ocaml.doc` comment accurately documents `s1 ⊆ s2` (not `s2 ⊆ s1`).
- **Harm if broken:** An inverted docstring (`[subset(s1, s2)] will return [true] if [s2] is a subset of [s1]`) misleads callers into passing arguments in reverse order, silently inverting every non-equal subset check (e.g., returning `false` when checking `{1, 2} ⊆ {1, 2, 3}` if arguments are swapped to follow the docstring).

## Coverage and Sync Commit

- **Sync commit:** `ac98a3d` (pre-fix baseline on `rescript-v12`)
- **Covered source file and function:**
  - `src/Relude_Set.res` (compiled to `src/Relude_Set.res.mjs`):
    - `subset` (`src/Relude_Set.res:137-142`, compiled to `src/Relude_Set.res.mjs:64`)
- **Verification artifacts:**
  - `verification/set-subset/model.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_BV`) model over 64-element bitvector sets proving partial-order laws, empty-set bottom, algebraic characterizations, non-commutativity, and docstring-to-implementation contract agreement
  - `verification/set-subset/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code/docstring sync checks, Z3 model checks, and exhaustive 16-set / 256-pair / 4096-triple runtime checks against compiled `src/Relude_Set.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff ac98a3d -- src/Relude_Set.res
```

If the diff touches `subset` or its docstring, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Set.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/set-subset/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Pre-fix baseline at sync commit `ac98a3d` (9 PASS, 2 FAIL)

**Expected failures before the docstring fix (2 FAIL):**
1. `docstring_contract_sync` — `src/Relude_Set.res:138` states `[subset(s1, s2)] will return [true] if [s2] is a subset of [s1].` (inverted from `Belt.Set.subset(s1, s2)`).
2. `z3:doc_contract_matches_impl` (`sat`) — counterexample: `s1 = {}`, `s2 = {1}` (`impl_subset(s1, s2) = true`, `doc_subset(s1, s2) = false`).

**Passing checks (9 PASS):**
1. `code_to_model_sync`
2. `z3:reflexivity` (`unsat`)
3. `z3:antisymmetry` (`unsat`)
4. `z3:transitivity` (`unsat`)
5. `z3:empty_set_bottom` (`unsat`)
6. `z3:algebraic_characterizations` (`unsat`)
7. `z3:argument_order_non_commutative` (`unsat`)
8. `real_preorder_and_empty_laws`
9. `real_argument_order_and_overlap_cases`

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` or `docstring_contract_sync` fails:** `src/Relude_Set.res` or `src/Relude_Set.res.mjs` has drifted from the modeled implementation or docstring contract.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `let subset` in `src/Relude_Set.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_subset` and `doc_subset` in `model.smt2` match `src/Relude_Set.res`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_Set.subset` or its docstring:
1. Update `doc_subset` / `impl_subset` in `verification/set-subset/model.smt2` to match `src/Relude_Set.res`.
2. Update structural assertions in section 1 of `verification/set-subset/verify.mjs` if needed.
3. Run `yarn build && node verification/set-subset/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_BV` universal proofs over all $2^{64}$ 64-element bitvector sets for partial-order laws, empty-set bottom, algebraic characterizations (`diff`, `intersect`, `union`), strict-subset non-commutativity, and docstring-to-implementation equivalence.
  - Real-code checks against compiled `src/Relude_Set.res.mjs` covering both top-level `Relude_Set.subset` and `Relude_Set.WithOrd(Relude_Int.Ord).subset` across all 16 subsets of `{1, 2, 3, 4}` (256 pairs, 4,096 triples) plus explicit argument-order and overlap cases.
- **Left out (not covered by this suite):**
  - Comparator reflexivity/transitivity bugs in caller-supplied `BsBastet.Interface.ORD` instances, and other `Relude_Set` operations covered by Jest tests in `__tests__/Relude_Set_test.res`.
