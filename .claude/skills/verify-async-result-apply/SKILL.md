---
name: verify-async-result-apply
description: "Formally verify Relude_AsyncResult.apply (src/Relude_AsyncResult.res) over its complete 6x6 state matrix (Init, Loading, Reloading Ok/Error, Complete Ok/Error), proving left-error precedence, AsyncData.apply homomorphism, meet-semilattice symmetry, and Applicative laws (Identity, Interchange, Composition) using Z3 SMT-LIB2 and exhaustive runtime checks against compiled src/Relude_AsyncResult.res.mjs. Use whenever modifying Relude_AsyncResult.apply or reviewing PRs touching src/Relude_AsyncResult.res."
---

# Verify `Relude_AsyncResult.apply` 6×6 State Matrix & Applicative Laws

## Property & Harm

- **Property:** `Relude_AsyncResult.apply` (`src/Relude_AsyncResult.res:407-448`) must satisfy:
  1. **Left-biased error precedence (all 36 pairs):** If `ff` is `Reloading(Error(e))` or `Complete(Error(e))`, return `ff`; else if `fa` is an `Error`, return `fa`; else never produce an `Error`.
  2. **`AsyncData.apply` homomorphism (all 16 error-free pairs):** Forgetting the `Ok` wrapper matches `Relude_AsyncData.apply` (`forgetOk(AsyncResult.apply(ff, fa)) == AsyncData.apply(forgetOk(ff), forgetOk(fa))`).
  3. **Meet-semilattice & symmetry (all 16 error-free pairs):** Error-free `apply` computes the meet (`min`) in the total order `Loading < Init < Reloading(Ok) < Complete(Ok)` and is symmetric in its constructor tag (`tag(apply(ff, fa)) == tag(apply(fa, ff))`).
  4. **Applicative laws (all 6 states / 216 triples):**
     - Identity: `apply(pure(id), v) == v`
     - Interchange: `apply(u, pure(y)) == apply(pure(f => f(y)), u)`
     - Composition: `apply(apply(apply(pure(compose), u), v), w) == apply(u, apply(v, w))`
- **Harm if broken:** In upstream `relude/src/Relude_AsyncResult.re:412, 414` (and the pre-fix port `src/Relude_AsyncResult.res:418, 420`), a copy-paste error from the `Init` cases caused `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))` to return `Init` instead of `Loading`. This silently downgrades an in-flight `Loading` UI state back to `Init`, breaks symmetry with `(Complete(Ok(_)), Loading) => Loading` and `(Reloading(Ok(_)), Loading) => Loading`, breaks homomorphism with `Relude_AsyncData.apply`, and violates both the Applicative Interchange and Composition laws.

## Coverage and Sync Commit

- **Sync commit:** `240f0a1` (`fix(async-result): return Loading for (Loading, Complete/Reloading Ok) in apply`)
- **Covered source file and function:**
  - `src/Relude_AsyncResult.res` (compiled to `src/Relude_AsyncResult.res.mjs`):
    - `apply` (`src/Relude_AsyncResult.res:407-448`, compiled to `src/Relude_AsyncResult.res.mjs:304-405`)
- **Verification artifacts:**
  - `verification/async-result-apply/async_result_apply.smt2` — Z3 SMT-LIB2 algebraic-datatype proof over all 36 pairs and 216 triples with symbolic `Int` payloads
  - `verification/async-result-apply/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 6 Z3 proofs, and 4 exhaustive runtime checks against compiled `src/Relude_AsyncResult.res.mjs` and `src/Relude_AsyncData.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 240f0a1 -- src/Relude_AsyncResult.res
```

If the diff touches `apply`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_AsyncResult.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/async-result-apply/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `240f0a1` (11 PASS, 0 FAIL)

**All 11 checks pass (11 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_AsyncResult.{res,res.mjs}` `apply` returns `Loading` for `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))`.
2. `z3:error_precedence` (`unsat`) — proved over all 36 pairs with symbolic payloads: left error always wins, right error propagates when left is non-error.
3. `z3:async_data_homomorphism` (`unsat`) — proved over all 16 error-free pairs: `forgetOk(AsyncResult.apply(ff, fa)) == AsyncData.apply(forgetOk(ff), forgetOk(fa))`.
4. `z3:state_lattice_and_symmetry` (`unsat`) — proved over all 16 error-free pairs: meet in `Loading < Init < Reloading(Ok) < Complete(Ok)` and symmetric constructor tags.
5. `z3:applicative_identity` (`unsat`) — proved over all 6 states with symbolic payloads: `apply(pure(id), v) == v`.
6. `z3:applicative_interchange` (`unsat`) — proved over all 6 states with symbolic payloads: `apply(u, pure(y)) == apply(pure(f => f(y)), u)`.
7. `z3:applicative_composition` (`unsat`) — proved over all 216 triples with symbolic payloads: `apply(apply(apply(pure(compose), u), v), w) == apply(u, apply(v, w))`.
8. `real_exhaustive_36_matrix` — all 36/36 `(ff, fa)` combinations match the 6×6 specification.
9. `real_async_data_homomorphism` — all 16/16 error-free pairs satisfy `forgetOk(AsyncResult.apply) == AsyncData.apply(forgetOk)`.
10. `real_error_free_symmetry` — all 16/16 error-free pairs have symmetric result state tags.
11. `real_applicative_laws` — Identity (6/6), Interchange (6/6), and Composition (216/216) all hold at runtime.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_AsyncResult.res` or `src/Relude_AsyncResult.res.mjs` does not map `(Loading, Reloading(Ok(_)))` and `(Loading, Complete(Ok(_)))` to `Loading`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `function apply` in `src/Relude_AsyncResult.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_loading_ok_returns_loading` in `async_result_apply.smt2` matches `src/Relude_AsyncResult.res`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_AsyncResult.apply`:
1. Update `impl_loading_ok_returns_loading` (and any changed cases) in `verification/async-result-apply/async_result_apply.smt2` to match `src/Relude_AsyncResult.res`.
2. Update structural assertions in section 1 of `verification/async-result-apply/verify.mjs` if needed.
3. Run `yarn build && node verification/async-result-apply/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `async_result_apply.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Exhaustive Z3 proofs over all 36 pairs and 216 triples with symbolic `Int` payloads for left-biased error precedence, `AsyncData.apply` homomorphism, meet-semilattice & symmetry, and Applicative Identity, Interchange, and Composition laws.
  - Exhaustive runtime checks against compiled `src/Relude_AsyncResult.res.mjs` and `src/Relude_AsyncData.res.mjs` (36 matrix cases, 16 homomorphism pairs, 16 symmetry pairs, 6 Identity + 6 Interchange + 216 Composition cases).
- **Left out:**
  - Other `Relude_AsyncResult` combinators (`bind`, `alt`, `eqBy`, etc.), which are covered by `__tests__/Relude_AsyncResult_test.res`.
