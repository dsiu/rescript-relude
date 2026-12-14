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

- **Sync commit:** `14adf7f` (`fix(int,enum): make range and enum list/array builders tail-recursive and O(n)`)
- **Covered source files and functions:**
  - `src/Relude_Int.res` (compiled to `src/Relude_Int.res.mjs`):
    - `rangeAsList` (`src/Relude_Int.res:89-102`)
    - `rangeAsArray` (`src/Relude_Int.res:114-119`)
  - `src/extensions/Relude_Extensions_Enum.res` (compiled to `src/extensions/Relude_Extensions_Enum.res.mjs`):
    - `EnumExtensions.fromToAsList`, `upFromAsList`, `upFromIncludingAsList`, `downFromAsList`, `downFromIncludingAsList` (`src/extensions/Relude_Extensions_Enum.res:1-98`)
- **Verification artifacts:**
  - `verification/int-range-and-enum-tail-rec/model.smt2` — Z3 SMT-LIB2 (`QF_NIA`) model of stack depth, asymptotic work, and 32-bit signed boundary arithmetic
  - `verification/int-range-and-enum-tail-rec/verify.mjs` — Standalone Node ESM runner (zero npm dependencies; runs code-to-model sync check, Z3 model checks, small & INT32 boundary correctness, 50,000-element stack-safety checks, and O(n) linear scaling check)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 14adf7f -- src/Relude_Int.res src/extensions/Relude_Extensions_Enum.res
```

If the diff touches `rangeAsList`, `rangeAsArray`, or `EnumExtensions`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

```bash
yarn build && node verification/int-range-and-enum-tail-rec/verify.mjs
```

Requirements: `z3` (compatible with Z3 4.8.12+ and Z3 5.5.0) and `node`.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `14adf7f` (10 PASS, 0 FAIL)

**All 10 checks must report `[PASS]`:**
1. `code_to_model_sync` — confirms `src/Relude_Int.res` / `.res.mjs` and `src/extensions/Relude_Extensions_Enum.res` / `.res.mjs` match the modeled tail-recursive `while (true)` loop, `Array.fromInitializer`, and prepend + `List.reverse` structure.
2. `z3:range_as_list_stack_o1` (`unsat`) — proved `rangeAsList` uses $O(1)$ call stack depth for all 32-bit signed inputs.
3. `z3:range_as_array_stack_and_linear_work` (`unsat`) — proved `rangeAsArray` uses $O(1)$ stack depth and $O(n)$ element writes for all lengths $n \ge 0$.
4. `z3:enum_list_work_linear` (`unsat`) — proved `EnumExtensions` list builders perform at most $2n$ cons-cell allocations ($O(n)$) for all lengths $n \ge 0$.
5. `z3:range_bounds_no_int32_wrap` (`unsat`) — proved backward iteration in `rangeAsList` and `start + idx` in `rangeAsArray` never overflow or underflow 32-bit signed integers (including `Int.bottom` and `Int.top`).
6. `real_int_range_correctness` — 130/130 small and `INT32_MIN`/`INT32_MAX` boundary pairs match reference spec for both `rangeAsList` and `rangeAsArray`.
7. `real_int_range_as_list_large_stack_safe` — `Relude_Int.rangeAsList(0, 50000)` returns exact 50,000 elements without stack overflow.
8. `real_int_range_as_array_large_stack_safe` — `Relude_Int.rangeAsArray(0, 50000)` returns exact 50,000 elements without stack overflow.
9. `real_enum_correctness` — 175/175 `EnumExtensions` and `Int.Enum` boundary cases match reference spec.
10. `real_enum_large_linear_time` — all 6 × 50,000-element `EnumExtensions` builders match exact elements within linear time budget.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `rangeAsList`/`rangeAsArray` in `src/Relude_Int.res` or `EnumExtensions` in `src/extensions/Relude_Extensions_Enum.res`:
1. Update `verification/int-range-and-enum-tail-rec/model.smt2` to reflect the updated stack depth, work, or bounds logic (never weaken properties).
2. Update `code_to_model_sync` in `verification/int-range-and-enum-tail-rec/verify.mjs`.
3. Run `yarn build && node verification/int-range-and-enum-tail-rec/verify.mjs` and confirm all 10/10 checks pass.
4. Sync the commit SHA in `SKILL.md`, `model.smt2`, and `verify.mjs` to the new commit SHA.
