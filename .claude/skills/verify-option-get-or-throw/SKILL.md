---
name: verify-option-get-or-throw
description: "Formally verify Relude_Option_Base.getOrThrow (src/option/Relude_Option_Base.res) throws on None and properly unboxes Some(v) (including nested Some(None)) via Option.getOrThrow rather than Option.getUnsafe using Z3 SMT-LIB2 (QF_LIA) and runtime checks against compiled src/option/Relude_Option_Base.res.mjs. Use whenever modifying Relude_Option_Base.getOrThrow or reviewing PRs touching src/option/Relude_Option_Base.res."
---

# Verify `Relude_Option_Base.getOrThrow` Soundness

## Property & Harm

- **Property:** `Relude_Option_Base.getOrThrow: 'a. option<'a> => 'a` (`src/option/Relude_Option_Base.res:116-121`) must:
  1. Throw an exception when given `None` (never silently returning `undefined` as `'a`).
  2. Return `v` without throwing when given unboxed `Some(v)`.
  3. Unbox via `Primitive_option.valFromOption` and return `v` without throwing when given nested boxed `Some(v)` (e.g., `Some(None)` -> `None`, `Some(Some(42))` -> `Some(42)`).
- **Harm if broken:** Using `Option.getUnsafe(o)` (`%identity`, compiling to `function getOrThrow(o) { return o; }`) silently returns `undefined` on `None` — violating ReScript's type soundness — and leaks internal ReScript option boxing sentinels (`{ BS_PRIVATE_NESTED_SOME_NONE: 0 }`) on nested `Some(None)` values.

## Coverage and Sync Commit

- **Sync commit:** `15cf4c8` (`fix(option): throw on None in Relude_Option_Base.getOrThrow`)
- **Covered source file and function:**
  - `src/option/Relude_Option_Base.res` (compiled to `src/option/Relude_Option_Base.res.mjs`):
    - `getOrThrow` (`src/option/Relude_Option_Base.res:116-121`, compiled to `src/option/Relude_Option_Base.res.mjs:51-53`)
- **Verification artifacts:**
  - `verification/option-get-or-throw/option_get_or_throw.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) model comparing `Option.getUnsafe` vs `Option.getOrThrow` across `None`, unboxed `Some(v)`, and nested boxed `Some(v)`
  - `verification/option-get-or-throw/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and runtime checks against compiled `src/option/Relude_Option_Base.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 15cf4c8 -- src/option/Relude_Option_Base.res
```

If the diff touches `getOrThrow`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/option/Relude_Option_Base.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/option-get-or-throw/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `15cf4c8` (10 PASS, 0 FAIL)

**All 10 checks pass (10 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/option/Relude_Option_Base.{res,res.mjs}` `getOrThrow` delegates to `Option.getOrThrow` / `Stdlib_Option.getOrThrow` with zero `Option.getUnsafe` calls.
2. `z3:none_must_throw` (`unsat`) — proved: `getOrThrow(None)` always throws and never returns `undefined`.
3. `z3:some_unboxed_returns_value` (`unsat`) — proved for all symbolic unboxed `Some(v)`: returns exact `v` without throwing.
4. `z3:some_nested_boxed_unboxes_value` (`unsat`) — proved for all symbolic nested boxed `Some(v)` (e.g., `Some(None)`): unboxes via `Primitive_option.valFromOption` and returns exact `v`.
5. `z3:no_silent_undefined_leak` (`unsat`) — proved for all option states: `getOrThrow` never silently leaks `undefined` as `'a`.
6. `z3:get_unsafe_vs_get_or_throw_divergence` (`unsat`) — proved: `Option.getUnsafe` leaks `undefined` on `None` and fails to unbox nested `Some`, whereas `Option.getOrThrow` throws on `None` and unboxes nested `Some`.
7. `real_compiled_uses_stdlib_getOrThrow` — compiled `getOrThrow` in `src/option/Relude_Option_Base.res.mjs` delegates to `Stdlib_Option.getOrThrow`.
8. `real_some_returns_inner_value` — `getOrThrow` unwraps `Some(42)`, `Some(0)`, `Some("")`, `Some(false)`, and `Some(obj)` accurately without throwing.
9. `real_nested_some_none_unboxes` — `getOrThrow(Some(None))` unboxes to `None` (`undefined`) and `getOrThrow(Some(Some(42)))` unboxes to `Some(42)`.
10. `real_none_throws_exception` — `getOrThrow(None)` throws `Option.getOrThrow called for None value`.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/option/Relude_Option_Base.res` or `src/option/Relude_Option_Base.res.mjs` has drifted from the implementation modeled in `option_get_or_throw.smt2`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `function getOrThrow` in `src/option/Relude_Option_Base.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_*` in `option_get_or_throw.smt2` matches the implementation in `src/option/Relude_Option_Base.res:121`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_Option_Base.getOrThrow`:
1. Update `impl_throws`, `impl_returns_undefined`, `impl_unboxes_correctly`, and `impl_result` in `verification/option-get-or-throw/option_get_or_throw.smt2` to match `src/option/Relude_Option_Base.res`.
2. Update structural assertions in section 1 of `verification/option-get-or-throw/verify.mjs` if needed.
3. Run `yarn build && node verification/option-get-or-throw/verify.mjs` and confirm every check passes (10 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `option_get_or_throw.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over all symbolic option states (`None`, unboxed `Some(v)`, nested boxed `Some(v)`) for throwing on `None`, never silently leaking `undefined`, exact value return on `Some(v)`, unboxing on nested `Some(v)`, and divergence between `Option.getUnsafe` and `Option.getOrThrow`.
  - Real-code checks against compiled `src/option/Relude_Option_Base.res.mjs` verifying delegation to `Stdlib_Option.getOrThrow`, unwrapping of primitive/object `Some` values, unboxing of `Some(None)` and `Some(Some(42))`, and throwing on `None`.
- **Left out (not covered by this suite):**
  - Other `Relude_Option_Base` functions (`fold`, `getOrElse`, `filter`, etc.), which are covered by Jest tests in `__tests__/Relude_Option_test.res`.
