---
name: verify-ior-monad-preserve-that
description: "Formally verify Relude_Ior.bind and Relude_Ior.WithThats.Monad.flat_map (src/Relude_Ior.res), proving Monad Left Identity, Right Identity, Associativity, Both That-preservation/Semigroup-append semantics, and Monad-Apply coherence using Z3 SMT-LIB2 and runtime checks against compiled src/Relude_Ior.res.mjs. Use whenever modifying Relude_Ior.bind, Relude_Ior.flatMap, or Relude_Ior.WithThats.Monad."
---

# Verify `Relude_Ior.bind` & `Relude_Ior.WithThats.Monad.flat_map`

## Property & Harm

- **Property:** `Relude_Ior.WithThats.Monad.flat_map` (`src/Relude_Ior.res:395-400`) and top-level `Relude_Ior.bind` (`src/Relude_Ior.res:252-262`) must satisfy:
  1. **`WithThats.Monad` `Both` semantics:** When input is `Both(a, b1)` and `f(a)` returns:
     - `This(a2)` -> `Both(a2, b1)` (preserve `b1`)
     - `That(b2)` -> `That(Thats.append(b1, b2))` (combine `b1` and `b2` in order)
     - `Both(a2, b2)` -> `Both(a2, Thats.append(b1, b2))` (combine `b1` and `b2` in order)
  2. **`WithThats.Monad` laws:**
     - Left Identity: `flat_map(pure(a), f) == f(a)`
     - Right Identity: `flat_map(m, pure) == m`
     - Associativity: `flat_map(flat_map(m, f), g) == flat_map(m, a => flat_map(f(a), g))`
  3. **`WithThats` Monad-Apply coherence:** For all non-`That`-collecting `(ff, fa)` pairs (i.e. all 7 pairs except `(That, That)` and `(That, Both)` where `applyWithAppendThats` intentionally collects warnings), `apply(ff, fa) == flat_map(ff, f => map(f, fa))`.
  4. **Top-level `Relude_Ior.bind` / `flatMap` Monad laws:** Preserving the unparameterized signature `(t<'a, 'b>, 'a => t<'c, 'b>) => t<'c, 'b>`, `Both(a, b1)` preserves `b1` when `f(a)` returns `This(a2)` (implicit `Last` semigroup), satisfying Left Identity, Right Identity, and Associativity.
- **Harm if broken:** In upstream `relude/src/Relude_Ior.re:270-276, 411-415` (and pre-fix `src/Relude_Ior.res:252-257, 395-400`), `bind` matched `| Both(a, _) => f(a)` and `WithThats.Monad` aliased `let flat_map = bind`. This silently dropped all accumulated `That` warnings whenever a `Both` value was bound, violating Monad Right Identity (`bind(Both(a, w), pure) == This(a) != Both(a, w)`) and breaking coherence with `WithThats.Apply.apply`.

## Coverage and Sync Commit

- **Sync commit:** `f7d615e` (`fix(ior): preserve and append That values in WithThats.Monad.flat_map`)
- **Covered source file and functions:**
  - `src/Relude_Ior.res` (compiled to `src/Relude_Ior.res.mjs`):
    - `bind` / `flatMap` (`src/Relude_Ior.res:252-267`)
    - `WithThats.Monad.flat_map` / `WithThats.bind` (`src/Relude_Ior.res:400-416`)
- **Verification artifacts:**
  - `verification/ior-monad-preserve-that/model.smt2` — Quantifier-free Z3 SMT-LIB2 proof using algebraic datatypes and `String`/`str.++` as a free non-commutative associative semigroup
  - `verification/ior-monad-preserve-that/verify.mjs` — Standalone zero-dependency Node ESM runner (code-to-model sync check, 6 Z3 proofs, and 4 runtime check suites against compiled `src/Relude_Ior.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff f7d615e -- src/Relude_Ior.res
```

If the diff touches `bind`, `flatMap`, or `WithThats.Monad`, run Step 2.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Ior.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/ior-monad-preserve-that/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `f7d615e` (11 PASS, 0 FAIL)

**All 11 checks pass (11 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_Ior.{res,res.mjs}` top-level `bind` preserves `b1` on `This` and `WithThats.Monad.flat_map` preserves/appends via `Thats.append`.
2. `z3:with_thats_monad_left_identity` (`unsat`) — proved `flat_map(pure(a), f) == f(a)`.
3. `z3:with_thats_monad_right_identity` (`unsat`) — proved `flat_map(m, pure) == m` for all `This`/`That`/`Both`.
4. `z3:with_thats_monad_associativity` (`unsat`) — proved `flat_map(flat_map(m, f), g) == flat_map(m, a => flat_map(f(a), g))` under an associative non-commutative Semigroup.
5. `z3:with_thats_both_semantics` (`unsat`) — proved `Both(a, b1)` maps `This(a2) => Both(a2, b1)`, `That(b2) => That(b1 ++ b2)`, and `Both(a2, b2) => Both(a2, b1 ++ b2)`.
6. `z3:with_thats_monad_apply_coherence` (`unsat`) — proved `apply(ff, fa) == flat_map(ff, f => map(f, fa))` on all 7 non-`That`-collecting pairs.
7. `z3:top_level_bind_monad_laws` (`unsat`) — proved top-level `Relude_Ior.bind` satisfies Left Identity, Right Identity, and Associativity.
8. `real_with_thats_both_matrix` — all 7 `WithThats.{bind,flatMap,>>=}` cases + `NonEmptyList.SemigroupAny` match specification.
9. `real_with_thats_monad_laws` — Left Identity (3/3), Right Identity (3/3), and Associativity (27/27) hold at runtime.
10. `real_with_thats_monad_apply_coherence` — all 7/7 non-`That`-collecting pairs match at runtime.
11. `real_top_level_bind_monad_laws` — top-level `Relude_Ior.{bind,flatMap}` satisfy Right Identity (3/3) and Associativity (27/27) at runtime.

## Step 4: Update Verification and Move the Sync Commit

When `src/Relude_Ior.res` is fixed:
1. Set `impl_top_bind_preserves_that` and `impl_with_thats_appends` to `true` in `verification/ior-monad-preserve-that/model.smt2`.
2. Run `yarn build && node verification/ior-monad-preserve-that/verify.mjs` and confirm all 11 checks pass (11 PASS, 0 FAIL, exit `0`).
3. Update the sync commit hash in this `SKILL.md` and in the header comments of `model.smt2` and `verify.mjs`.
