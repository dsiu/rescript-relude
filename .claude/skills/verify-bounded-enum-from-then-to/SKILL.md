---
name: verify-bounded-enum-from-then-to
description: "Formally verify Relude_Extensions_BoundedEnum.fromThenToAsList (src/extensions/Relude_Extensions_BoundedEnum.res) for termination, boundary overshoot, direction guards, and 32-bit signed integer overflow using Z3 SMT-LIB2 (QF_BV) and exhaustive real-code checks. Use whenever modifying src/extensions/Relude_Extensions_BoundedEnum.res or reviewing PRs touching BoundedEnum range generation."
---

# Verify `Relude_Extensions_BoundedEnum.fromThenToAsList`

## Property & Harm

- **Property:** For any `BOUNDED_ENUM` domain `[lo, hi]` within 32-bit signed integers and any `(start, next, finish)` in `[lo, hi]`, `Relude_Extensions_BoundedEnum.fromThenToAsList(~start, ~next, ~finish)` must always terminate, return `[start]` when `start == finish`, return `[]` when `step = next - start` is zero or points away from `finish`, and otherwise emit the exact arithmetic progression from `start` with step `next - start` stopping at or before `finish` without overshooting or wrapping around 32-bit signed integer bounds.
- **Harm if broken:** Callers hit an infinite loop (hanging the process or exhausting memory) when `start == next != finish` or when 32-bit step arithmetic wraps around, or silently receive wrong lists that overshoot `finish` or march to the enum boundary in the wrong direction.

## Coverage and Sync Commit

- **Sync commit:** `2031186` (`Merge pull request #1 from dsiu/feat/formal-verification-skill`)
- **Covered source file and function:**
  - `src/extensions/Relude_Extensions_BoundedEnum.res` (compiled to `src/extensions/Relude_Extensions_BoundedEnum.res.mjs`):
    - `BoundedEnumExtensions.fromThenToAsList` (`src/extensions/Relude_Extensions_BoundedEnum.res:12-37`, compiled to `src/extensions/Relude_Extensions_BoundedEnum.res.mjs:26-51`)
- **Verification artifacts:**
  - `verification/bounded-enum-from-then-to/bounded_enum.smt2` — Z3 5.5.0 SMT-LIB2 (`QF_BV`) 32-bit signed bitvector model of the `fromThenToAsList` loop
  - `verification/bounded-enum-from-then-to/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync check, Z3 model checks, exhaustive 1,728-triple check on a guarded 12-element enum, and extreme 32-bit signed bounds check)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 2031186 -- src/extensions/Relude_Extensions_BoundedEnum.res
```

If the diff touches `fromThenToAsList` (or `listAppend` used by it), run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/extensions/Relude_Extensions_BoundedEnum.res.mjs` reflects the current `src/extensions/Relude_Extensions_BoundedEnum.res`, then run the verification suite:

```bash
yarn build && node verification/bounded-enum-from-then-to/verify.mjs
```

Requirements: `z3` (tested with Z3 5.5.0) and `node` (tested with Node 26). Runtime is under 2 seconds (typically ~250ms).

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `2031186` (2 PASS, 8 FAIL — known pre-fix findings)

**Checks that pass at baseline (must stay `[PASS]`):**
1. `code_to_model_sync` — confirms `src/extensions/Relude_Extensions_BoundedEnum.res` and `src/extensions/Relude_Extensions_BoundedEnum.res.mjs` match the modeled `stepInt = nextInt - startInt`, `E.compare(current, finish)`, `currentInt + stepInt`, and `E.toEnum(nextInt)` loop structure.
2. `real_valid_exact_endpoints` — all 456/456 triples in `{1..12}^3` where `start == finish` or `(finish - start)` is a positive multiple of `step` match the mathematical reference spec.

**Checks that fail at baseline (known bugs in current `fromThenToAsList`):**
3. `z3:termination_ranking` (`sat`) — when `start == next != finish` (`stepInt = 0`), the loop does not stop and `nextInt' = currentInt`, so `|finish - next'| == |finish - current|` (infinite loop).
4. `z3:no_boundary_overshoot` (`sat`) — when `start < finish` and `current < finish`, the loop only stops on `current == finish` or `E.toEnum(nextInt') == None`, so e.g. `start=1, next=3, finish=4, hi=12` steps from `3` to `5 > 4`.
5. `z3:direction_guard` (`sat`) — when `start > finish` and `next >= start` (or `start < finish` and `next <= start`), the loop still steps away from `finish` (e.g. `start=6, next=7, finish=1` steps to `7`).
6. `z3:no_32bit_overflow` (`sat`) — over full 32-bit signed `[lo, hi]`, `bvsub(next, start)` or `bvadd(current, step)` can wrap around 32-bit signed integer bounds and land back inside `[lo, hi]` on the wrong side of `current`/`finish` (e.g. `start=0, next=1500000000, finish=2147483647, current=1500000000` wraps `1500000000 + 1500000000` to `-1294967296`).
7. `real_zero_step_terminates` — 132/132 zero-step triples in `{1..12}^3` fail by hitting `LOOP_LIMIT_EXCEEDED` (e.g. `(1, 1, 2)` expected `[]`).
8. `real_interior_finish_no_overshoot` — 556/700 non-exact interior-finish triples fail by overshooting `finish` (e.g. `(1, 3, 2)` expected `[1]`, got `[1,3,5,7,9,11]`).
9. `real_wrong_direction_empty` — 440/440 wrong-direction triples fail by emitting values toward the opposite boundary (e.g. `(2, 1, 3)` expected `[]`, got `[2,1]`).
10. `real_32bit_extreme_bounds` — 546/711 extreme 32-bit triples fail due to wraparound/overshoot/zero-step (e.g. `(-2147483648, -1500000000, -1000000000)` expected `[-2147483648,-1500000000]`, got `THREW LOOP_LIMIT_EXCEEDED`).

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** The source code in `src/extensions/Relude_Extensions_BoundedEnum.res` changed in a way `bounded_enum.smt2` does not yet reflect (for example, after fixing `fromThenToAsList`). Do **not** trust Z3 results until `bounded_enum.smt2` is updated to match the new code.
- **If a `real_*` check fails:** Those run directly against compiled `src/extensions/Relude_Extensions_BoundedEnum.res.mjs` with no hand model — a failure is either a real bug in `fromThenToAsList` (if `yarn build` was run) or a stale `.res.mjs` file (re-run `yarn build`).
- **If a `z3:*` check disagrees with its matching `real_*` check:** The SMT-LIB2 loop transition in `bounded_enum.smt2` has drifted from `src/extensions/Relude_Extensions_BoundedEnum.res`. Inspect `fromThenToAsList` line by line and fix the model, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `fromThenToAsList` in `src/extensions/Relude_Extensions_BoundedEnum.res`:
1. Update `verification/bounded-enum-from-then-to/bounded_enum.smt2` so `loop_continues` and step arithmetic match the exact new guards and branches in `src/extensions/Relude_Extensions_BoundedEnum.res`.
2. Update the structural assertions in section 1 of `verification/bounded-enum-from-then-to/verify.mjs` so `code_to_model_sync` validates the new implementation structure.
3. Run `yarn build && node verification/bounded-enum-from-then-to/verify.mjs` and confirm every check matches actual behavior (after fixing all four bug classes, all 10 checks should report `[PASS]` and exit `0`).
4. **Only after** confirming that both the SMT model and `verify.mjs` accurately describe the code at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `bounded_enum.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - All 32-bit signed domains `[lo, hi]` and all 32-bit signed `(start, next, finish, current)` states in Z3 `QF_BV` for single-step termination ranking, boundary overshoot, direction guard, and 32-bit signed overflow.
  - Exhaustive real-code execution of all $12^3 = 1,728$ `(start, next, finish)` triples on a guarded 12-element enum (`1..12`), with a `toEnum` call cap of 50 to detect non-termination deterministically.
  - Real-code execution of 711 extreme 32-bit signed integer triples across `{-2147483648, -1500000000, -1000000000, -1, 0, 1, 1000000000, 1500000000, 2147483647}` (filtering out valid progressions longer than 20 elements) against a `BigInt` reference specification.
- **Assumptions:**
  - `E.fromEnum` and `E.toEnum` form an order-preserving bijection between `E.t` and a contiguous integer interval `[lo, hi]` within 32-bit signed `int`, and `E.compare` agrees with integer ordering on `E.fromEnum`.
- **Left out (not covered by this suite):**
  - Non-contiguous or law-breaking `BOUNDED_ENUM` instances where `toEnum` has holes inside `[lo, hi]` or `compare` disagrees with `fromEnum`.
  - Other functions in `Relude_Extensions_BoundedEnum.res` (`inverseMapEqBy`, `inverseMapEq`, `inverseMapOrdBy`, `inverseMapOrd`, `inverseMapString`) and `Relude_Extensions_Enum.res`.
  - Asymptotic performance (`listAppend` is $O(n)$ per element, making `fromThenToAsList` $O(n^2)$ on long lists).
  - Static ReScript type-level guarantees (the JS runner tests runtime behavior of compiled `.res.mjs`).
