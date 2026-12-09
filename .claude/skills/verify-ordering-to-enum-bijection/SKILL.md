---
name: verify-ordering-to-enum-bijection
description: "Formally verify Relude_Ordering.BoundedEnum.toEnum and fromEnum (src/Relude_Ordering.res) for BOUNDED_ENUM partial-bijection laws, exact domain {-1, 0, 1}, cardinality == 3, injectivity, and order preservation using Z3 SMT-LIB2 (QF_LIA) and compiled runtime checks. Use whenever modifying src/Relude_Ordering.res or reviewing PRs touching Ordering.BoundedEnum."
---

# Verify `Relude_Ordering.BoundedEnum.toEnum`

## Property & Harm

- **Property:** `Relude_Ordering.BoundedEnum` must satisfy the `BOUNDED_ENUM` partial-bijection laws between `Ordering.t` (`#less_than`, `#equal_to`, `#greater_than`) and the exact integer domain `{-1, 0, 1}`:
  - `toEnum(fromEnum(x)) == Some(x)` for all `x: Ordering.t`,
  - `toEnum(i) == Some(x) <=> fromEnum(x) == i` for all 32-bit signed `int` `i`,
  - `toEnum(i) != None <=> i in {-1, 0, 1}` with `|{i | toEnum(i) != None}| == cardinality == 3`,
  - `toEnum` is injective and strictly order-preserving on its domain, while `Ordering.fromInt` retains its clamping conversion semantics (`< 0 => #less_than`, `0 => #equal_to`, `> 0 => #greater_than`).
- **Harm if broken:** Because `toEnum` previously delegated to `i => Some(fromInt(i))`, it never returned `None`, collapsing all negative integers to `Some(#less_than)` and all positive integers to `Some(#greater_than)`. Generic `BOUNDED_ENUM` consumers relying on `toEnum` returning `None` for out-of-range indices (such as range/step enumeration or deserialization bounds checks) silently accept invalid integers as valid ordering values.

## Coverage and Sync Commit

- **Sync commit:** `6bbbde6` (`fix(ordering): return None for out-of-range ints in BoundedEnum.toEnum`)
- **Covered source file and module:**
  - `src/Relude_Ordering.res` (compiled to `src/Relude_Ordering.res.mjs`):
    - `BoundedEnum` (`src/Relude_Ordering.res:114-126`, compiled to `src/Relude_Ordering.res.mjs:116-139`)
    - `fromInt` (`src/Relude_Ordering.res:18-23`, compiled to `src/Relude_Ordering.res.mjs:9-17`)
- **Verification artifacts:**
  - `verification/ordering-to-enum-bijection/model.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_LIA`) model of `BoundedEnum.toEnum`, `BoundedEnum.fromEnum`, and `BoundedEnum.cardinality` over all 32-bit signed integers
  - `verification/ordering-to-enum-bijection/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync check, 5 Z3 `QF_LIA` proofs, and 4 runtime checks against compiled `src/Relude_Ordering.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 6bbbde6 -- src/Relude_Ordering.res
```

If the diff touches `BoundedEnum`, `toInt`, or `fromInt`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Ordering.res.mjs` reflects the current `src/Relude_Ordering.res`, then run the verification suite:

```bash
yarn build && node verification/ordering-to-enum-bijection/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `6bbbde6` (10 PASS, 0 FAIL)

**All 10 checks must report `[PASS]`:**
1. `code_to_model_sync` — confirms `src/Relude_Ordering.res` and `src/Relude_Ordering.res.mjs` match the modeled exhaustive `switch` for `BoundedEnum.toEnum`, `fromEnum = toInt`, and `cardinality = 3`.
2. `z3:roundtrip_from_to` (`unsat`) — proved `toEnum(fromEnum(x)) == Some(x)` for all `x: Ordering.t`.
3. `z3:roundtrip_to_from` (`unsat`) — proved `toEnum(i) == Some(x) => fromEnum(x) == i` for all 32-bit signed `int` `i`.
4. `z3:exact_domain_bounds` (`unsat`) — proved `toEnum(i) != None <=> i in {-1, 0, 1}` for all 32-bit signed `int` `i`.
5. `z3:injectivity_and_cardinality` (`unsat`) — proved `toEnum` is injective on its domain and `|{i | toEnum(i) != None}| == cardinality == 3`.
6. `z3:order_preservation` (`unsat`) — proved `i < j <=> toEnum(i) < toEnum(j)` on the defined domain.
7. `real_roundtrip_from_to` — all 3 `Ordering.t` values round-trip via `toEnum(fromEnum(x)) == Some(x)`.
8. `real_roundtrip_to_from` — all 2,007 tested ints (`[-1000..1000]` + 32-bit extremes) satisfy `toEnum(i) == Some(x) => fromEnum(x) == i`.
9. `real_exact_domain_and_cardinality` — exact domain `{-1, 0, 1}` (`definedCount == cardinality == 3`) across all 2,007 tested ints.
10. `real_fromInt_preserved` — `Ordering.fromInt` clamping semantics (`< 0`, `0`, `> 0`) remain unchanged.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** The source code in `src/Relude_Ordering.res` changed in a way `model.smt2` does not yet reflect. Do **not** trust Z3 results until `model.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those run directly against compiled `src/Relude_Ordering.res.mjs` with no hand model — a failure is either a real bug in `Relude_Ordering` (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definition of `to_enum_is_some` / `to_enum_val` / `from_enum` in `model.smt2` has drifted from `src/Relude_Ordering.res`. Inspect `BoundedEnum` line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `BoundedEnum` in `src/Relude_Ordering.res`:
1. Update `verification/ordering-to-enum-bijection/model.smt2` so `to_enum_is_some`, `to_enum_val`, `from_enum`, and `cardinality` match `src/Relude_Ordering.res` exactly.
2. Update the structural assertions in section 1 of `verification/ordering-to-enum-bijection/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/ordering-to-enum-bijection/verify.mjs` and confirm all 10 checks report `[PASS]` and exit `0`.
4. **Only after** confirming that both `model.smt2` and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - All 32-bit signed integers `[-2147483648, 2147483647]` and all 3 `Ordering.t` constructors in Z3 `QF_LIA` for round-trip bijection, exact domain `{-1, 0, 1}`, injectivity, cardinality (`3`), and order preservation.
  - Real-code runtime execution on compiled `src/Relude_Ordering.res.mjs` across `[-1000..1000]` plus 32-bit signed extremes (`-2147483648`, `-2147483647`, `-100000`, `100000`, `2147483646`, `2147483647`).
- **Assumptions:**
  - ReScript `int` is 32-bit signed integer.
- **Left out (not covered by this suite):**
  - Other `Ordering` functions (`reverse`, `compare`, `pred`, `succ`) and `BoundedEnumExtensions` functions (`fromThenToAsList`, `inverseMap*`), which are covered by their own verification suites and Jest tests.
