---
name: verify-float-rounding-bounds
description: "Formally verify Relude_Float bounds and rounding invariants (top, bottom, fractionalPart, round, roundAsInt in src/Relude_Float.res) over IEEE-754 binary64 using Z3 SMT-LIB2 (QF_FP) and real-code checks against compiled src/Relude_Float.res.mjs. Use whenever modifying src/Relude_Float.res or reviewing PRs touching Float bounds, fractionalPart, or rounding."
---

# Verify `Relude_Float` Bounds, `fractionalPart`, and `round`

## Property & Harm

- **Property:** For every finite IEEE-754 `Float64` `x`, `Relude_Float.bottom <= x <= Relude_Float.top`; `Relude_Float.fractionalPart(x)` is finite and lies in `[0.0, 1.0)` matching `|x| - trunc(|x|)`; and `Relude_Float.round(x)` returns a finite integral float with `|round(x) - x| <= 0.5` (with half ties rounding toward `+infinity`, e.g., `round(0.5) == 1.0` and `round(-1.5) == -1.0`, and `roundAsInt(x) == toInt(round(x))`).
- **Harm if broken:** Using `bottom = Number.MIN_VALUE` (`5e-324`) silently breaks clamping, minimum-fold accumulators, and `Bounded` bounds for zero and all negative floats; using 32-bit `toInt` (`v | 0`) inside `fractionalPart` wraps floats with `|v| > 2^31 - 1` into huge values `>= 1.0`; and branching `fractionalPart(v) >= 0.5 ? ceil(v) : floor(v)` rounds negative non-half floats (such as `-1.2` to `-2.0` and `-1.8` to `-1.0`) in the wrong direction with error up to `1.0`.

## Coverage and Sync Commit

- **Sync commit:** `f8f485f` (`Merge pull request #3 from dsiu/fix/throttle-debounce-state-machines`)
- **Covered source file and functions:**
  - `src/Relude_Float.res` (compiled to `src/Relude_Float.res.mjs`):
    - `top` (`src/Relude_Float.res:90`, compiled to `src/Relude_Float.res.mjs:47`)
    - `bottom` (`src/Relude_Float.res:96`, compiled to `src/Relude_Float.res.mjs:49`)
    - `fractionalPart` (`src/Relude_Float.res:197-200`, compiled to `src/Relude_Float.res.mjs:124-127`)
    - `round` (`src/Relude_Float.res:225`, compiled to `src/Relude_Float.res.mjs:145-151`)
    - `roundAsInt` (`src/Relude_Float.res:230`, compiled to `src/Relude_Float.res.mjs:153-155`)
- **Verification artifacts:**
  - `verification/float-rounding-bounds/float_rounding.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_FP` with `qffp` tactic) IEEE-754 `Float64` model of `top`, `bottom`, `fractionalPart`, and `round`
  - `verification/float-rounding-bounds/verify.mjs` — Standalone Node ESM runner (zero external npm dependencies; runs code-to-model sync check, all 4 Z3 `Float64` proofs/checks, and 4 real-code test suites against compiled `src/Relude_Float.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff f8f485f -- src/Relude_Float.res
```

If the diff touches `top`, `bottom`, `toInt`, `fractionalPart`, `floor`, `ceil`, `round`, or `roundAsInt`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_Float.res.mjs` reflects the current `src/Relude_Float.res`, then run the verification suite:

```bash
yarn build && node verification/float-rounding-bounds/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 3 seconds (typically ~400ms).

## Step 3: Interpret Results

The suite runs 9 checks and exits `0` only when all 9 pass, or `1` when any check fails.

### Baseline at sync commit `f8f485f` (3 PASS, 6 FAIL — captures pre-fix bugs)

**Passing checks at baseline (3):**
1. `code_to_model_sync` — confirms `src/Relude_Float.res` and `src/Relude_Float.res.mjs` match the modeled `top`, `bottom`, `fractionalPart`, `round`, and `roundAsInt`.
2. `z3:top_is_maximum_finite` (`unsat`) — proved that `x <= top` (`Number.MAX_VALUE`) for all finite IEEE-754 `Float64` `x`.
3. `real_fractional_part_small_range` — all 223/223 finite floats in `[-1000, 1000]` satisfy `0 <= fractionalPart(v) < 1` and match `|v| - trunc(|v|)` within `1e-12`.

**Failing checks at baseline (6 — real bugs in `src/Relude_Float.res`):**
4. `z3:bottom_is_minimum_finite` (`sat`) — `bottom` is `Number.MIN_VALUE` (`5e-324`), so `bottom <= x` fails for `x = 0.0` and all negative finite floats.
5. `z3:fractional_part_in_unit_interval` (`sat`) — `toInt(v)` (`v | 0`) wraps `|v| > 2^31 - 1` (e.g. `3000000000.25` wraps to `-1294967296`), yielding `fractionalPart(v) >= 1.0`.
6. `z3:round_nearest_integer` (`sat`) — even within `|v| <= 2^31 - 1`, negative non-half floats (e.g. `-1.2` -> `-2.0`, `-1.8` -> `-1.0`) violate `|round(v) - v| <= 0.5`.
7. `real_top_and_bottom_bounds` — fails on zero and negative finite floats because `bottom = 5e-324`.
8. `real_fractional_part_large_floats` — fails on floats with `|v| > 2^31 - 1` (e.g. `fractionalPart(2147483648.25) = 4294967296.25`).
9. `real_round_negative_and_positive` — fails on negative non-half floats (e.g. `-5e-324` -> `-1`, `-1.2` -> `-2`, `-1.8` -> `-1`) and large floats.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** The source code in `src/Relude_Float.res` changed in a way `float_rounding.smt2` does not yet reflect (for example, after fixing `bottom`, `fractionalPart`, or `round`). Do **not** trust Z3 results until `float_rounding.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those execute compiled `src/Relude_Float.res.mjs` directly with no hand model — a failure is either a real bug in `Relude_Float` (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 definitions in `float_rounding.smt2` have drifted from `src/Relude_Float.res`. Inspect `Relude_Float.res` and `Relude_Float.res.mjs` line by line and update the model; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `top`, `bottom`, `fractionalPart`, `round`, or `roundAsInt` in `src/Relude_Float.res`:
1. Update `verification/float-rounding-bounds/float_rounding.smt2` so `relude_top`, `relude_bottom`, `relude_fractional_part`, and `relude_round` faithfully model the new implementation (e.g., `bottom = -Number.MAX_VALUE`, `Math.trunc` = `fp.roundToIntegral RTZ` for `fractionalPart`, and `Math.round` for `round`).
2. Update the structural assertions in section 1 of `verification/float-rounding-bounds/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/float-rounding-bounds/verify.mjs` and confirm every check matches actual behavior (after fixing all three bug classes, all 9 checks should report `[PASS]` and exit `0`).
4. **Only after** confirming that both the SMT model and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `float_rounding.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - All finite IEEE-754 binary64 (`Float64`) values in Z3 `QF_FP` for `bottom <= x` (`bottom_is_minimum_finite`), `x <= top` (`top_is_maximum_finite`), and `0.0 <= fractionalPart(v) < 1.0` (`fractional_part_in_unit_interval`).
  - All finite IEEE-754 `Float64` values with `|v| <= 2^31 - 1` in Z3 `QF_FP` for `round_nearest_integer` (`is_integral(round(v))` and `|round(v) - v| <= 0.5`).
  - Real-code execution against compiled `src/Relude_Float.res.mjs` across finite bound samples, 223 small-range floats in `[-1000, 1000]`, 12 large floats with `|v| > 2^31 - 1`, and 165 rounding/tie-break cases (positive, negative, half, non-half, `-0.0`, `0.0`, and large floats).
- **Assumptions:**
  - JavaScript runtime follows IEEE-754 binary64 arithmetic, ECMAScript `ToInt32` (`| 0`), and `Math.floor`/`Math.ceil`/`Math.trunc`/`Math.round` semantics.
  - In the pre-fix `float_rounding.smt2` model, `relude_to_int_fp` is exact on `[-2^32, 2^32)` and approximates `|trunc(v)| >= 2^32` with `0.0` (exact for `|v| >= 2^84`) to avoid slow `QF_FP` division while preserving exactness inside 32-bit range and the exact wraparound boundary.
- **Left out (not covered by this suite):**
  - Non-finite inputs (`NaN`, `+Infinity`, `-Infinity`) and signed-zero identity (`Object.is(round(-0.1), -0)` vs `+0`).
  - `toPrecision`, `approximatelyEqual`, `floorAsInt`, `ceilAsInt`, and 32-bit overflow behavior of `roundAsInt` when `|v| > 2^31 - 1` (inherent to 32-bit `int`).
  - Static ReScript type-level guarantees (the JS runner tests runtime behavior of compiled `.res.mjs`).
