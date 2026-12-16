---
name: verify-strict-numeric-parsing
description: "Formally verify strict full-string numeric parsing in Relude_Int.fromString, Relude_Float.fromString, Relude_String.toInt, and Relude_String.toFloat using Z3 SMT-LIB2 (QF_SLIA) regular-language proofs and real-code checks against compiled .res.mjs. Use whenever modifying numeric string parsing in Relude_Int, Relude_Float, or Relude_String."
---

# Verify Strict Full-String Numeric Parsing

## Property & Harm

- **Property:** `Relude_Int.fromString` (and `Relude_String.toInt`) accepts only full-string decimal, hexadecimal (`0x`/`0X`), octal (`0o`/`0O`), and binary (`0b`/`0B`) integer literals within 32-bit signed `int` bounds `[-2147483648, 2147483647]`; `Relude_Float.fromString` (and `Relude_String.toFloat`) accepts only full-string decimal floating-point literals (with optional scientific exponent) or signed `Infinity`; `Relude_String.toInt` and `Relude_String.toFloat` agree identically with `Relude_Int.fromString` and `Relude_Float.fromString` on all inputs.
- **Harm if broken:** Delegating directly to ReScript v12 `Stdlib_Int.fromString` (`parseInt`) and `Stdlib_Float.fromString` (`parseFloat`) silently parses leading numeric prefixes and discards trailing junk (e.g., `Int.fromString("3z") == Some(3)`, `Int.fromString("57.3") == Some(57)`, `Int.fromString("0o17") == Some(0)`, `Float.fromString("3.14a") == Some(3.14)`, `Float.fromString("3.4.5") == Some(3.4)`, `Float.fromString("Infinitya") == Some(Infinity)`), violating Relude's documented contract and upstream `int_of_string`/`float_of_string` strictness.

## Coverage and Sync Commit

- **Sync commit:** `8a00f21` (`fix(int,float,string): restore strict full-string numeric parsing`)
- **Covered source files and functions:**
  - `src/Relude_Int.res` (`fromString`, `src/Relude_Int.res:249-274`, compiled to `src/Relude_Int.res.mjs:182-206`)
  - `src/Relude_Float.res` (`fromString`, `src/Relude_Float.res:324-334`, compiled to `src/Relude_Float.res.mjs:206-212`)
  - `src/Relude_String.res` (`toInt`, `toFloat`, `src/Relude_String.res:761,788`, compiled to `src/Relude_String.res.mjs:399-401`)
- **Verification artifacts:**
  - `verification/strict-numeric-parsing/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) regular-language model of strict full-string numeric parsing
  - `verification/strict-numeric-parsing/verify.mjs` — Standalone Node ESM runner (zero external npm dependencies; runs code-to-model sync check, 5 Z3 proofs, and 5 real-code test suites against compiled `.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 8a00f21 -- src/Relude_Int.res src/Relude_Float.res src/Relude_String.res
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

### Verified state at sync commit `8a00f21` (11 PASS, 0 FAIL)

All 11 checks pass (pre-fix baseline at `ac98a3d` was 3 PASS, 8 FAIL):
1. `code_to_model_sync` — confirms `src/Relude_{Int,Float,String}.res` and `.res.mjs` match the modeled post-fix strict parsers and delegation.
2. `z3:int_rejects_trailing_junk` (`unsat`) — proved `Int.fromString` rejects every `decimal ++ junk` string with non-digit trailing suffix.
3. `z3:int_accepts_only_strict_grammar` (`unsat`) — proved `Int.fromString` accepts `s` iff `s` matches the strict full-string decimal/hex/octal/binary grammar.
4. `z3:float_rejects_trailing_junk` (`unsat`) — proved `Float.fromString` rejects every fractional float followed by invalid junk or a second decimal point.
5. `z3:float_accepts_only_strict_grammar` (`unsat`) — proved `Float.fromString` accepts `s` iff `s` matches the strict full-string decimal float / signed `Infinity` grammar.
6. `z3:string_delegation_equivalence` (`unsat`) — proved `String.toInt` and `String.toFloat` match `Int.fromString` and `Float.fromString` and enforce the exact strict grammars.
7. `real_int_valid_and_bounds` — 32/32 valid decimal, hex, octal, binary, and 32-bit bound/overflow cases match.
8. `real_int_rejects_invalid_and_junk` — 30/30 invalid, whitespace, float, incomplete-prefix, and trailing-junk int inputs return `None`.
9. `real_float_valid_and_special` — 22/22 valid decimal, scientific, and signed `Infinity` float cases match.
10. `real_float_rejects_invalid_and_junk` — 29/29 invalid, whitespace, multi-dot, incomplete-exponent, hex, `NaN`, and trailing-junk float inputs return `None`.
11. `real_string_delegation_parity` — 97/97 combined corpus inputs match identically across `String.toInt == Int.fromString` and `String.toFloat == Float.fromString`.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `fromString`, `toInt`, or `toFloat`:
1. Update `verification/strict-numeric-parsing/model.smt2` to faithfully model the new implementation without weakening any of the 5 properties.
2. Update `code_to_model_sync` in `verification/strict-numeric-parsing/verify.mjs` to validate the new implementation structure.
3. Run `yarn build && node verification/strict-numeric-parsing/verify.mjs` and confirm all 11/11 checks report `[PASS]` and exit `0`.
4. Update the sync commit hash in this `SKILL.md` and in the headers of `model.smt2` and `verify.mjs`.
