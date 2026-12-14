---
name: verify-free-applicative-foldfree-order
description: "Formally verify Relude_Free_Applicative.foldFree satisfies the Free Applicative Homomorphism law (foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))) and preserves left-to-right effect/error accumulation order using Z3 SMT-LIB2 (QF_SLIA) and runtime checks against compiled src/Relude_Free_Applicative.res.mjs. Use whenever modifying Relude_Free_Applicative.foldFree or reviewing PRs touching src/Relude_Free_Applicative.res."
---

# Verify `Relude_Free_Applicative.foldFree` (Applicative Homomorphism & Left-to-Right Order)

## Property & Harm

- **Property:** `Relude_Free_Applicative.WithFunctor(F).WithApplicative(A).WithNT(NT).foldFree` (and `WithApplicativeAndNT(A, NT).foldFree`) (`src/Relude_Free_Applicative.res:106-111`) must be a lawful Applicative homomorphism from `FreeAp<F>` to `A`:
  1. **Applicative Homomorphism:** `foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))` for all Free Applicative programs `u` and `v`.
  2. **Left-to-Right Step Order:** For `Apply(fx, freeXToA)`, `NT.f(fx)` must be evaluated/accumulated on the LEFT of `A.apply` before `foldFree(freeXToA)` on the RIGHT (`A.apply(A.map(x => xToA => xToA(x), NT.f(fx)), foldFree(freeXToA))`).
  3. **Multi-Field Left-to-Right Accumulation:** A chain `make <$> liftF(e1) <*> liftF(e2) <*> liftF(e3)` accumulates errors/effects in order `[e1, e2, e3]` (not `[e3, e2, e1]`).
  4. **Associativity & Reassociation Invariance:** Left- and right-associated compositions of `apply` produce identical effect order and values.
  5. **Pure & Singleton `liftF` Identity:** `foldFree(Pure(a)) == A.pure(a)` and `foldFree(liftF(fa)) == NT.f(fa)`.
- **Harm if broken:** In upstream `relude/src/Relude_Free_Applicative.re:83-88` (and the pre-fix port), the `Apply(fx, freeXToA)` arm executes `A.apply(foldFree(freeXToA), NT.f(fx))`, placing the continuation `foldFree(freeXToA)` on the left and the head effect `NT.f(fx)` on the right. This violates the Free Applicative Homomorphism law and reverses all accumulated errors/effects for every non-commutative target `Applicative` (e.g., `Validation` with `NonEmptyList`, `Writer`, `Const`, `List`, `IO`, `Result`).

## Coverage and Sync Commit

- **Sync commit:** `ca3c0e4` (`fix(free-applicative): preserve applicative homomorphism order in foldFree`)
- **Covered source file and functions:**
  - `src/Relude_Free_Applicative.res` (compiled to `src/Relude_Free_Applicative.res.mjs`):
    - `WithFunctor.WithApplicative.WithNT.foldFree` (`src/Relude_Free_Applicative.res:106-111`, compiled to `src/Relude_Free_Applicative.res.mjs:65-71`)
    - `WithFunctor.WithApplicativeAndNT.foldFree` (`src/Relude_Free_Applicative.res:115-121`, compiled to `src/Relude_Free_Applicative.res.mjs:82-102`)
- **Verification artifacts:**
  - `verification/free-applicative-foldfree-order/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) proofs for Applicative Homomorphism, left-to-right `Apply` step order, 3-field chain order, associativity/reassociation invariance, and `Pure`/singleton `liftF` identity
  - `verification/free-applicative-foldfree-order/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 5 Z3 `QF_SLIA` checks, and 5 real-code runtime checks against compiled `src/Relude_Free_Applicative.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff ca3c0e4 -- src/Relude_Free_Applicative.res
```

If the diff touches `foldFree` (or `apply`/`map`/`liftF`), run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Free_Applicative.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/free-applicative-foldfree-order/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `ca3c0e4` (11 PASS, 0 FAIL)

**All 11 checks pass (11 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_Free_Applicative.{res,res.mjs}` `foldFree` interprets `NT.f(fx)` on the left of `A.apply` via `A.map(x => xToA => xToA(x), NT.f(fx))` before `foldFree(freeXToA)` (all 3 compiled blocks verified).
2. `z3:applicative_homomorphism` (`unsat`) — proved for all non-empty symbolic `u, v`: `foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))`.
3. `z3:apply_step_left_to_right` (`unsat`) — proved for all symbolic `fx` and `rest`: `fold_step(fx, fold_eff(rest)) == fx ++ rest`.
4. `z3:multi_field_left_to_right_order` (`unsat`) — proved for all symbolic `e1, e2, e3`: 3-step `foldFree` preserves exact `e1 ++ e2 ++ e3` order.
5. `z3:associativity_reassociation_invariance` (`unsat`) — proved for all symbolic `u, v, w`: left- and right-associated `apply` satisfy homomorphism and preserve `u ++ v ++ w`.
6. `z3:pure_and_singleton_liftf_identity` (`unsat`) — proved for `Pure` and singleton `liftF`: `foldFree(Pure(a)) == A.pure(a)` and `foldFree(liftF(e)) == NT.f(e)`.
7. `real_applicative_homomorphism_writer` — `foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))` with exact log `[u1, v1, v2]` and value `A+B+C`.
8. `real_validation_error_order` — all 6 Validation success & left-to-right error accumulation cases matched across `WithNT` and `WithApplicativeAndNT`.
9. `real_effect_evaluation_order` — strict `NT.f` evaluation trace and accumulated log both match `[e1, e2, e3, e4]` with value `1-2-3-4`.
10. `real_functor_map_and_pure_laws` — `Pure`, `liftF`, and `Functor.map` homomorphism laws all hold with left-to-right log `[m1, m2]`.
11. `real_exhaustive_homomorphism_matrix` — all 18 exhaustive (`len 0..3 x len 0..3` + associativity) homomorphism checks matched.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_Free_Applicative.res` or `src/Relude_Free_Applicative.res.mjs` still calls `A.apply(foldFree(freeXToA), NT.f(fx))` instead of `A.apply(A.map(..., NT.f(fx)), foldFree(freeXToA))`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `foldFree` in `src/Relude_Free_Applicative.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_left_to_right` in `model.smt2` matches `src/Relude_Free_Applicative.res`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_Free_Applicative.foldFree`:
1. Update `impl_left_to_right` in `verification/free-applicative-foldfree-order/model.smt2` to match `src/Relude_Free_Applicative.res`.
2. Update structural assertions in section 1 of `verification/free-applicative-foldfree-order/verify.mjs` if needed.
3. Run `yarn build && node verification/free-applicative-foldfree-order/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over arbitrary symbolic effect sequences proving Applicative Homomorphism (`foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))`), left-to-right `Apply` step order, 3-field chain order, associativity/reassociation invariance, and `Pure`/singleton `liftF` identity.
  - Real-code runtime checks against compiled `src/Relude_Free_Applicative.res.mjs` covering `Writer`, `Validation` (mirroring `User.schema`), strict `NT.f` evaluation trace, `Pure`/`liftF`/`map` laws, and an 18-case exhaustive homomorphism & associativity matrix across `WithApplicative(A).WithNT(NT)` and `WithApplicativeAndNT(A, NT)`.
- **Assumptions:**
  - Target `Applicative` `A` satisfies standard Applicative laws (Identity, Homomorphism, Interchange, Composition) and combines effects left-to-right in `A.apply(lhs, rhs)`.
