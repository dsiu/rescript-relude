---
name: verify-int-range-and-enum-tail-rec
description: "Formally verify Relude_Int.rangeAsList / rangeAsArray (src/Relude_Int.res) and Relude_Extensions_Enum (src/extensions/Relude_Extensions_Enum.res) for O(1) stack depth, O(n) linear work, and 32-bit signed integer boundary safety using Z3 SMT-LIB2 (QF_NIA) and real-code checks. Use whenever modifying rangeAsList/rangeAsArray in src/Relude_Int.res or EnumExtensions in src/extensions/Relude_Extensions_Enum.res."
---

# Verify `Relude_Int.rangeAsList` / `rangeAsArray` & `Relude_Extensions_Enum`

## Property & Harm

- **Property:**
  1. `Relude_Int.rangeAsList(start, end_)` and `Relude_Int.rangeAsArray(start, end_)` run in $O(1)$ call-stack space and $O(n)$ time for all 32-bit signed inputs `(start, end_)`, returning `[start, start + 1, ..., end_ - 1]` (or empty when `start >= end_`) without 32-bit integer wraparound at `Int.bottom` (`-2147483648`) or `Int.top` (`2147483647`).
  2. All five list builders in `Relude_Extensions_Enum.EnumExtensions` (`fromToAsList`, `upFromAsList`, `upFromIncludingAsList`, `downFromAsList`, `downFromIncludingAsList`) run in $O(1)$ stack space and $O(n)$ time/allocations (using `list{current, ...acc}` + `List.reverse` instead of repeated $O(n)$ `listAppend`).
- **Harm if broken:** Callers hit `RangeError: Maximum call stack size exceeded` on ranges of ~10k–20k elements (e.g. `Relude_Int.rangeAsList(0, 50000)` or `Relude_Int.rangeAsArray(0, 50000)`, which also breaks `Relude_Array.zipWithIndex` and `Relude_SequenceZipper` on large collections), and suffer $O(n^2)$ time/memory blowups in `rangeAsArray` and `EnumExtensions` (contradicting `BoundedEnum.inverseMap*`'s documented $O(n)$ staging).

## Coverage and Sync Commit

- **Sync commit:** `1a42d09` (pre-fix baseline on `rescript-v12`)
- **Covered source files and functions:**
  - `src/Relude_Int.res` (compiled to `src/Relude_Int.res.mjs`):
    - `rangeAsList` (`src/Relude_Int.res:89-94`)
    - `rangeAsArray` (`src/Relude_Int.res:106-111`)
  - `src/extensions/Relude_Extensions_Enum.res` (compiled to `src/extensions/Relude_Extensions_Enum.res.mjs`):
    - `EnumExtensions.fromToAsList`, `upFromAsList`, `upFromIncludingAsList`, `downFromAsList`, `downFromIncludingAsList` (`src/extensions/Relude_Extensions_Enum.res:1-88`)
- **Verification artifacts:**
  - `verification/int-range-and-enum-tail-rec/model.smt2` — Z3 SMT-LIB2 (`QF_NIA`) model of stack depth, asymptotic work, and 32-bit signed boundary arithmetic
  - `verification/int-range-and-enum-tail-rec/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync check, Z3 model checks, small & INT32 boundary correctness, 50,000-element stack-safety checks, and O(n) linear scaling check)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 1a42d09 -- src/Relude_Int.res src/extensions/Relude_Extensions_Enum.res
```

If the diff touches `rangeAsList`, `rangeAsArray`, or `EnumExtensions`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

```bash
yarn build && node verification/int-range-and-enum-tail-rec/verify.mjs
```

Requirements: `z3` (compatible with Z3 4.8.12+ and Z3 5.5.0) and `node`.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `1a42d09` (4 PASS, 6 FAIL — pre-fix red baseline)

- **Passing (4):** `code_to_model_sync`, `z3:range_bounds_no_int32_wrap`, `real_int_range_correctness`, `real_enum_correctness`.
- **Failing (6 — known pre-fix bugs):**
  1. `z3:range_as_list_stack_o1` (`sat`) — non-tail-recursive `rangeAsList` uses $O(n)$ stack frames.
  2. `z3:range_as_array_stack_and_linear_work` (`sat`) — non-tail-recursive `rangeAsArray` uses $O(n)$ stack frames and $O(n^2)$ array copies.
  3. `z3:enum_list_work_linear` (`sat`) — `EnumExtensions` calls `listAppend` (`List.concat`) in a loop, doing $O(n^2)$ cons-cell allocations.
  4. `real_int_range_as_list_large_stack_safe` — throws `RangeError: Maximum call stack size exceeded` at 50,000 elements.
  5. `real_int_range_as_array_large_stack_safe` — throws `RangeError: Maximum call stack size exceeded` at 50,000 elements.
  6. `real_enum_large_linear_time` — quadratic $O(n^2)$ probe exceeds 25ms linear budget on 8,000 elements.

## Step 4: Update Verification and Move the Sync Commit

After applying the tail-recursive O(n) fix to `src/Relude_Int.res` and `src/extensions/Relude_Extensions_Enum.res`:
1. Update `verification/int-range-and-enum-tail-rec/model.smt2` to model the post-fix stack depth (`1`), linear work (`n` / `2*n`), and bounds.
2. Update `code_to_model_sync` in `verification/int-range-and-enum-tail-rec/verify.mjs` to match the post-fix `.res` and `.res.mjs` structure.
3. Run `yarn build && node verification/int-range-and-enum-tail-rec/verify.mjs` and confirm all 10/10 checks pass.
4. Sync the commit SHA in `SKILL.md`, `model.smt2`, and `verify.mjs` to the fix commit SHA.
