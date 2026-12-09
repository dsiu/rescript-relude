---
name: verify-decimal-show-negative-exponent
description: "Formally verify Relude_Decimal.show formats negative-exponent and negative-mantissa decimals accurately (sign placement, zero-padding length, Int.bottom safety, and exact decimal-value preservation) using Z3 SMT-LIB2 (QF_SLIA) and runtime checks against compiled src/Relude_Decimal.res.mjs. Use whenever modifying Relude_Decimal.show or reviewing PRs touching src/Relude_Decimal.res."
---

# Verify `Relude_Decimal.show` (Negative Exponents & Negative Mantissas)

## Property & Harm

- **Property:** `Relude_Decimal.show(Decimal(mantissa, exponent))` (`src/Relude_Decimal.res:65-91`) must render the exact base-10 decimal representation of `mantissa * 10^exponent`:
  1. **Sign placement & decimal syntax (`exponent < 0`):** Output matches `-[0-9]+\.[0-9]+` when `mantissa < 0`, and `[0-9]+\.[0-9]+` when `mantissa >= 0`. No `"-"` ever appears after `"."` or at an interior position.
  2. **Fractional length & zero-padding (`exponent < 0`):** With `scale = -exponent >= 1`, the fractional part after `"."` has length strictly equal to `scale`. When `|mantissa|` has `<= scale` digits, the unsigned whole part is `"0"` and the fractional part is `"0"^(scale - len(digits)) ++ digits`.
  3. **Exact decimal-value preservation (`exponent < 0`):** Stripping `"."` from the unsigned body `whole ++ "." ++ frac` yields a digit string representing `|mantissa|`, so `sign * int(whole ++ frac) / 10^scale == mantissa * 10^exponent`.
  4. **`Int.bottom` (`-2147483648`) safety:** Sign extraction must not call `Int.abs(mantissa)` (which overflows 32-bit signed `Int.bottom` back to `-2147483648`).
  5. **Non-negative exponents (`exponent >= 0`):** Preserves existing formatting (`Decimal(m, 0) == Int.toString(m)`, `Decimal(0, e > 0) == "0"`, `Decimal(m != 0, e > 0) == Int.toString(m) ++ "0"^e`).
- **Harm if broken:** In upstream `relude/src/Relude_Decimal.re:69-84` (and the pre-fix port), the `exponent < 0` branch directly calls `Relude_String.splitAt(exponent, Int.toString(mantissa))` and concatenates `whole ++ "." ++ fractional`, producing numerically wrong and syntactically invalid strings: `Decimal(5, -2) -> ".5"` (10× wrong), `Decimal(5, -3) -> ".5"` (100× wrong), `Decimal(-5, -2) -> ".-5"`, `Decimal(-12, -2) -> "-.12"`, `Decimal(-12, -3) -> ".-12"`, and `Decimal(0, -2) -> ".0"`.

## Coverage and Sync Commit

- **Sync commit:** `398a977` (`fix(decimal): format negative-exponent and negative-mantissa decimals accurately in show`)
- **Covered source file and functions:**
  - `src/Relude_Decimal.res` (compiled to `src/Relude_Decimal.res.mjs`):
    - `show` (`src/Relude_Decimal.res:65-91`, compiled to `src/Relude_Decimal.res.mjs:23-55`)
- **Verification artifacts:**
  - `verification/decimal-show-negative-exponent/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) proofs for sign placement & syntax, fractional length & zero-padding, exact decimal-value preservation, `Int.bottom`/counterexamples, and non-negative exponent preservation
  - `verification/decimal-show-negative-exponent/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 5 Z3 `QF_SLIA` checks, and 5 real-code runtime checks including a 266-case BigInt rational-equivalence matrix against compiled `src/Relude_Decimal.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 398a977 -- src/Relude_Decimal.res
```

If the diff touches `show`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Decimal.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/decimal-show-negative-exponent/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 1 second.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Baseline at sync commit `398a977` (11 PASS, 0 FAIL)

**All 11 checks pass (11 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms `src/Relude_Decimal.{res,res.mjs}` `show` safely extracts sign/digits without `Int.abs` and zero-pads negative exponents.
2. `z3:sign_placement_and_syntax` (`unsat`) — proved for all canonical mantissas and `scale >= 1`: matches `^-?[0-9]+\.[0-9]+$` with `"-"` iff negative.
3. `z3:fractional_length_and_padding` (`unsat`) — proved for all canonical mantissas and `scale >= 1`: exact fractional length `== scale` and exact zero-padding.
4. `z3:exact_decimal_value_preservation` (`unsat`) — proved for all canonical mantissas and `scale >= 1`: `sign * int(whole ++ frac) / 10^scale == mantissa * 10^(-scale)`.
5. `z3:int_bottom_and_counterexamples` (`unsat`) — proved all 12 concrete cases including `Int.bottom` (`-2147483648`) and `Int.top` (`2147483647`).
6. `z3:non_negative_exponent_preserved` (`unsat`) — proved for all canonical mantissas and `exp >= 0`: `exp == 0` and `exp > 0` preserved.
7. `real_counterexamples_negative_exponent` — all 11 negative-exponent small/zero/negative mantissa cases matched.
8. `real_int_bottom_and_top_boundaries` — all 12 `Int.bottom` (`-2147483648`) & `Int.top` (`2147483647`) cases matched without overflow.
9. `real_non_negative_exponents` — all 9 `exponent == 0` and `exponent > 0` cases preserved.
10. `real_large_mantissa_negative_exponent` — all 10 multi-digit positive & negative mantissa cases matched across the split/pad boundary.
11. `real_exhaustive_bigint_rational_equivalence` — all 266 exhaustive BigInt rational-equivalence & syntax checks matched.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_Decimal.res` or `src/Relude_Decimal.res.mjs` does not safely extract sign/digits without `Int.abs` or does not zero-pad negative exponents.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `show` in `src/Relude_Decimal.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_handles_negative_and_padding` in `model.smt2` matches `src/Relude_Decimal.res`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_Decimal.show`:
1. Update `impl_handles_negative_and_padding` in `verification/decimal-show-negative-exponent/model.smt2` to match `src/Relude_Decimal.res`.
2. Update structural assertions in section 1 of `verification/decimal-show-negative-exponent/verify.mjs` if needed.
3. Run `yarn build && node verification/decimal-show-negative-exponent/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over all canonical decimal digit strings of arbitrary length and all `scale = -exponent >= 1` (and `exp >= 0`), proving sign placement & decimal syntax, exact fractional digit count & zero-padding, exact base-10 value preservation, and concrete `Int.bottom`/`Int.top` cases.
  - Real-code runtime checks against compiled `src/Relude_Decimal.res.mjs` covering all counterexamples, `Int.bottom` (`-2147483648`) & `Int.top` (`2147483647`), non-negative exponents, split/pad boundaries, and a 266-case BigInt rational-equivalence matrix.
- **Assumptions:**
  - `Int.toString(mantissa)` produces `"-"` followed by canonical decimal digits for `mantissa < 0`, and canonical decimal digits for `mantissa >= 0` (including `Int.bottom = -2147483648 -> "-2147483648"`, verified at runtime).
  - `Relude_String.repeat(n, "0")` returns `"0"` repeated `max(0, n)` times (verified at runtime).
