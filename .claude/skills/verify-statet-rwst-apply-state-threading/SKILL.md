---
name: verify-statet-rwst-apply-state-threading
description: "Formally verify Relude_StateT.apply and Relude_RWST.applyWithAppendLog thread state sequentially via M.flat_map + M.map (satisfying Monad-Apply coherence, Applicative Interchange/Composition, and inner-monad short-circuiting) using Z3 SMT-LIB2 (QF_UFLIA) and runtime checks against compiled src/Relude_StateT.res.mjs and src/Relude_RWST.res.mjs. Use whenever modifying StateT or RWST Apply/Applicative/Monad instances."
---

# Verify `Relude_StateT.apply` & `Relude_RWST.applyWithAppendLog` (Sequential State Threading)

## Property & Harm

- **Property:** Both `Relude_StateT.WithMonad(M).apply` (`src/Relude_StateT.res:78-86`) and `Relude_RWST.WithMonad(M).applyWithAppendLog` (`src/Relude_RWST.res:69-78`) must sequence the function computation `ff` before the argument computation `fa` via `M.flat_map` and `M.map`, threading the updated state `s1` from `ff` into `fa`:
  1. **Monad-Apply coherence (`ap`):** `apply(ff, fa) == bind(ff, f => map(f, fa))` for all initial states `s`, reader environments `r`, and monoid logs `w`.
  2. **Applicative Interchange:** `apply(u, pure(y)) == apply(pure(f => f(y)), u)` — state mutations in `u` must be preserved on both sides.
  3. **Applicative Composition & Sequencing (`*>` / `<*` / `map2`):** `((pure(compose) <*> u) <*> v) <*> w == u <*> (v <*> w)`, and `u *> v *> w` threads `s -> s1 -> s2 -> s3`.
  4. **Inner-monad short-circuiting:** When `ff` fails in the inner monad `M` (e.g., `Option.None`, `Result.Error`), `fa` must not be invoked (`0` calls), matching `bind`.
- **Harm if broken:** In upstream `relude/src/Relude_StateT.re:86-99` and `relude/src/Relude_RWST.re:84-98` (and the pre-fix port), both functions evaluate `ff` and `fa` on the same initial state `s`, combine them with `M.apply`, and discard `_s1`. This silently drops all state mutations from the left side of `<*>`, `*>`, `<*`, and `map2` (e.g., `Stack.push(1) *> Stack.push(2) *> Stack.push(3)` yields `(3, list{3})` instead of `(3, list{3, 2, 1})`), violates Applicative Interchange and Monad-Apply coherence, produces stale logs in `RWST`, and eagerly runs `fa` even when `ff` fails in `M`.

## Coverage and Sync Commit

- **Sync commit:** `717f362` (`fix(statet,rwst): thread state sequentially in StateT.apply and RWST.applyWithAppendLog`)
- **Covered source files and functions:**
  - `src/Relude_StateT.res` (compiled to `src/Relude_StateT.res.mjs`):
    - `WithMonad.apply` (`src/Relude_StateT.res:78-86`, compiled to `src/Relude_StateT.res.mjs:80-93`)
  - `src/Relude_RWST.res` (compiled to `src/Relude_RWST.res.mjs`):
    - `WithMonad.applyWithAppendLog` (`src/Relude_RWST.res:69-78`, compiled to `src/Relude_RWST.res.mjs:58-75`)
- **Verification artifacts:**
  - `verification/statet-rwst-apply-state-threading/model.smt2` — Z3 SMT-LIB2 (`QF_UFLIA`) proofs for `StateT` and `RWST` Monad-Apply coherence, Applicative Interchange, Composition & sequencing, and inner-monad short-circuiting
  - `verification/statet-rwst-apply-state-threading/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 6 Z3 `QF_UFLIA` checks, and 5 real-code runtime checks against compiled `src/Relude_StateT.res.mjs` and `src/Relude_RWST.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 717f362 -- src/Relude_StateT.res src/Relude_RWST.res
```

If the diff touches `apply` or `applyWithAppendLog`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `.res.mjs` files reflect the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/statet-rwst-apply-state-threading/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 12 checks and exits `0` only when all 12 pass, or `1` when any check fails.

### Baseline at sync commit `717f362` (12 PASS, 0 FAIL)

**All 12 checks pass (12 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `Relude_StateT.apply` and `Relude_RWST.applyWithAppendLog` (`.res` & `.res.mjs`) sequence via `M.flat_map` + `M.map` without calling `M.apply` or discarding `_s1`.
2. `z3:statet_monad_apply_coherence` (`unsat`) — proved for all states and arbitrary `StateT` computations: `apply(u, v) == bind(u, f => map(f, v))`.
3. `z3:statet_applicative_interchange` (`unsat`) — proved for all states, arbitrary `u`, and `y`: `apply(u, pure(y)) == apply(pure(f => f(y)), u)`.
4. `z3:statet_applicative_composition_and_sequencing` (`unsat`) — proved for all states and arbitrary `u`, `v`, `w`: Composition and `u *> v *> w` thread `s -> s1 -> s2 -> s3`.
5. `z3:rwst_monad_apply_coherence` (`unsat`) — proved for all envs, states, and arbitrary `RWST` computations: `applyWithAppendLog == bindWithAppendLog(f => map(f, _))`.
6. `z3:rwst_applicative_interchange_and_composition` (`unsat`) — proved for all envs, states, arbitrary `ru`, `rv`, `rw`, and Monoid logs: Interchange and Composition hold.
7. `z3:inner_monad_short_circuit_coherence` (`unsat`) — proved for both `StateT` and `RWST`: failing `ff` in `M` never invokes `fa`.
8. `real_statet_sequencing_and_monad_coherence` — `*>`, `<*`, `map2`, and Monad-Apply coherence all thread state sequentially.
9. `real_statet_applicative_laws` — Identity, Homomorphism, Interchange, and Composition hold across all test states.
10. `real_statet_inner_monad_short_circuit` — `StateT(Option)` short-circuits `fa` on `None` (0 calls) and passes `s1` on `Some`.
11. `real_rwst_state_log_threading_and_coherence` — `RWST` `apply`, `*>`, and Monad-Apply coherence thread state, env, and logs sequentially.
12. `real_rwst_applicative_laws_and_short_circuit` — `RWST` Interchange, Composition, and `Option` short-circuiting all hold.

## Step 4: Update Verification and Move the Sync Commit

After fixing `Relude_StateT.apply` and `Relude_RWST.applyWithAppendLog`:
1. Update `impl_statet_threads_state` and `impl_rwst_threads_state` to `true` in `verification/statet-rwst-apply-state-threading/model.smt2`.
2. Run `yarn build && node verification/statet-rwst-apply-state-threading/verify.mjs` and confirm every check passes (12 PASS, 0 FAIL, exit `0`).
3. Update the sync commit hash in this `SKILL.md` and in the header comments of `model.smt2` and `verify.mjs`.
