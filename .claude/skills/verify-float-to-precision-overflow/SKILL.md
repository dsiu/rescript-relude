---
name: verify-float-to-precision-overflow
description: "Formally verify Relude_Float.toPrecision overflow/underflow safety in src/Relude_Float.res over IEEE-754 binary64 using Z3 SMT-LIB2 (QF_FP) and real-code checks against compiled src/Relude_Float.res.mjs. Use whenever modifying Relude_Float.toPrecision or reviewing PRs touching Float precision/truncation."
---

# Verify `Relude_Float.toPrecision` Overflow & Underflow Safety

## Property & Harm

- **Property:** For every finite IEEE-754 `Float64` `num` and every 32-bit `int` `decimals`, `Relude_Float.toPrecision(~decimals, num)` returns a finite `Float64` (never `NaN` or `±Infinity`); for `decimals <= -309`, every finite `num` truncates to `0.0`/`-0.0`; for non-finite inputs (`NaN`, `+Infinity`, `-Infinity`) and signed zeros (`+0.0`, `-0.0`), the input is preserved unchanged across all `decimals`.
- **Harm if broken:** Computing `pow = Math.pow(10.0, decimals)` and `floor/ceil(pow * num) / pow` without bounds checks overflows `pow` to `Infinity` for `decimals >= 309` (`Infinity / Infinity = NaN`), underflows `pow` to `0.0` for `decimals <= -324` (`0.0 / 0.0 = NaN`), overflows the intermediate product `pow * num` to `±Infinity` for large finite floats (e.g., `toPrecision(~decimals=2, 1e307) == Infinity`), and corrupts `±Infinity`/`±0.0` to `NaN` at extreme `decimals`.

## Coverage and Sync Commit

- **Sync commit:** `1a42d09` (pre-fix baseline)
- **Covered source file and functions:**
  - `src/Relude_Float.res` (compiled to `src/Relude_Float.res.mjs`):
    - `toPrecision` (`src/Relude_Float.res:241-245`, compiled to `src/Relude_Float.res.mjs:153-157`)
- **Verification artifacts:**
  - `verification/float-to-precision-overflow/model.smt2` — Z3 SMT-LIB2 (`QF_FP` with `qffp` tactic) IEEE-754 `Float64` model of `toPrecision`
  - `verification/float-to-precision-overflow/verify.mjs` — Standalone Node ESM runner (zero external npm dependencies; runs code-to-model sync check, 5 Z3 `Float64` checks, and 5 real-code test suites against compiled `src/Relude_Float.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 1a42d09 -- src/Relude_Float.res
```

If the diff touches `toPrecision`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Float.res.mjs` reflects the current `src/Relude_Float.res`, then run the verification suite:

```bash
yarn build && node verification/float-to-precision-overflow/verify.mjs
```

Requirements: `z3` (compatible with Z3 4.8.12 and Z3 5.5.0) and `node`.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Pre-fix baseline at commit `1a42d09` (red baseline)

Expected failing checks at baseline:
1. `z3:pow_overflow_returns_finite` (`sat`) — `decimals=309` yields `pow=Infinity` -> `NaN`.
2. `z3:pow_underflow_returns_zero` (`sat`) — `decimals=-324` yields `pow=0.0` -> `NaN`.
3. `z3:product_overflow_returns_finite` (`sat`) — `decimals=2`, `num=1e307` yields `Infinity`.
4. `z3:nonfinite_and_zero_preserved` (`sat`) — `±Infinity`/`±0.0` at `decimals=309`/`-324` yield `NaN`.
5. `real_pow_overflow_large_decimals`, `real_pow_underflow_negative_decimals`, `real_product_overflow_and_max_value`, `real_nonfinite_and_signed_zero` — fail against compiled pre-fix `src/Relude_Float.res.mjs`.

## Step 4: Update Verification and Move the Sync Commit

When fixing `toPrecision` in `src/Relude_Float.res`:
1. Update `verification/float-to-precision-overflow/model.smt2` to faithfully model the fixed implementation without weakening any of the 5 properties.
2. Update `code_to_model_sync` in `verification/float-to-precision-overflow/verify.mjs` to validate the new implementation structure.
3. Run `yarn build && node verification/float-to-precision-overflow/verify.mjs` and confirm all 11/11 checks report `[PASS]` and exit `0`.
4. Update the sync commit hash in this `SKILL.md` and in the headers of `model.smt2` and `verify.mjs` to the fix commit SHA.
