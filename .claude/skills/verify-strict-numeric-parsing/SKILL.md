---
name: verify-strict-numeric-parsing
description: "Formally verify strict full-string numeric parsing in Relude_Int.fromString, Relude_Float.fromString, Relude_String.toInt, and Relude_String.toFloat using Z3 SMT-LIB2 (QF_SLIA) regular-language proofs and real-code checks against compiled .res.mjs. Use whenever modifying numeric string parsing in Relude_Int, Relude_Float, or Relude_String."
---

# Verify Strict Full-String Numeric Parsing

## Property & Harm

- **Property:** `Relude_Int.fromString` (and `Relude_String.toInt`) accepts only full-string decimal, hexadecimal (`0x`/`0X`), octal (`0o`/`0O`), and binary (`0b`/`0B`) integer literals within 32-bit signed `int` bounds `[-2147483648, 2147483647]`; `Relude_Float.fromString` (and `Relude_String.toFloat`) accepts only full-string decimal floating-point literals (with optional scientific exponent) or signed `Infinity`; `Relude_String.toInt` and `Relude_String.toFloat` agree identically with `Relude_Int.fromString` and `Relude_Float.fromString` on all inputs.
- **Harm if broken:** Delegating directly to ReScript v12 `Stdlib_Int.fromString` (`parseInt`) and `Stdlib_Float.fromString` (`parseFloat`) silently parses leading numeric prefixes and discards trailing junk (e.g., `Int.fromString("3z") == Some(3)`, `Int.fromString("57.3") == Some(57)`, `Int.fromString("0o17") == Some(0)`, `Float.fromString("3.14a") == Some(3.14)`, `Float.fromString("3.4.5") == Some(3.4)`, `Float.fromString("Infinitya") == Some(Infinity)`), violating Relude's documented contract and upstream `int_of_string`/`float_of_string` strictness.

## Coverage and Sync Commit

- **Sync commit:** `ac98a3d` (pre-fix baseline on `rescript-v12`)
- **Covered source files and functions:**
  - `src/Relude_Int.res` (`fromString`, compiled to `src/Relude_Int.res.mjs`)
  - `src/Relude_Float.res` (`fromString`, compiled to `src/Relude_Float.res.mjs`)
  - `src/Relude_String.res` (`toInt`, `toFloat`, compiled to `src/Relude_String.res.mjs`)
- **Verification artifacts:**
  - `verification/strict-numeric-parsing/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) regular-language model of strict vs. permissive parsing
  - `verification/strict-numeric-parsing/verify.mjs` — Standalone Node ESM runner (zero external npm dependencies; runs code-to-model sync check, 5 Z3 proofs, and 5 real-code test suites against compiled `.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff ac98a3d -- src/Relude_Int.res src/Relude_Float.res src/Relude_String.res
```

If the diff touches `fromString`, `toInt`, or `toFloat`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `.res.mjs` reflects the current `.res` sources, then run the verification suite:

```bash
yarn build && node verification/strict-numeric-parsing/verify.mjs
```

Requirements: `z3` (compatible with Z3 4.8.12 and Z3 5.5.0) and `node`.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Pre-fix baseline at `ac98a3d` (3 PASS, 8 FAIL)

1. `code_to_model_sync` — PASS (matches pre-fix permissive baseline).
2. `z3:int_rejects_trailing_junk` — FAIL (`sat`).
3. `z3:int_accepts_only_strict_grammar` — FAIL (`sat`).
4. `z3:float_rejects_trailing_junk` — FAIL (`sat`).
5. `z3:float_accepts_only_strict_grammar` — FAIL (`sat`).
6. `z3:string_delegation_equivalence` — FAIL (`sat`).
7. `real_int_valid_and_bounds` — FAIL (`0o17` -> `0`, `0b101` -> `0`).
8. `real_int_rejects_invalid_and_junk` — FAIL (accepts `"3z"`, `"57.3"`, whitespace, etc.).
9. `real_float_valid_and_special` — PASS.
10. `real_float_rejects_invalid_and_junk` — FAIL (accepts `"3.14a"`, `"3.4.5"`, `"Infinitya"`, etc.).
11. `real_string_delegation_parity` — PASS.
