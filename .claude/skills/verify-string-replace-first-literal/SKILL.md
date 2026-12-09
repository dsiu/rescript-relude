---
name: verify-string-replace-first-literal
description: "Formally verify Relude_String.replaceFirst performs literal first-occurrence substitution without JS String.prototype.replace `$` pattern expansion (`$$`, `$&`, `` $` ``, `$'`) and agrees with `replaceEach` on single-match inputs, using Z3 SMT-LIB2 (QF_SLIA) and runtime checks against compiled src/Relude_String.res.mjs. Use whenever modifying Relude_String.replaceFirst or reviewing PRs touching src/Relude_String.res."
---

# Verify `Relude_String.replaceFirst` Literal Substitution

## Property & Harm

- **Property:** `Relude_String.replaceFirst(~search, ~replaceWith, input)` (`src/Relude_String.res:683-684`) must perform literal first-occurrence substitution:
  1. **Literal substitution:** When `search` first occurs at `index` in `input` (`input = pre ++ search ++ post` with `indexOf(~search, input) == Some(index)`), `replaceFirst` returns `pre ++ replaceWith ++ post` with zero `$`-pattern interpretation (`$$`, `$&`, `` $` ``, `$'`, `$1`, `$<name>` are preserved verbatim).
  2. **No-match & empty-search edge cases:** When `search` does not occur in `input`, returns `input` unchanged. When `search == ""`, returns `replaceWith ++ input` literally (matching JS `"".replace("", x)` / `"abc".replace("", x)` without `$` expansion).
  3. **Agreement with `replaceEach`:** For any non-empty `search` occurring 0 or 1 times in `input`, `replaceFirst(~search, ~replaceWith, input) == replaceEach(~search, ~replaceWith, input)`.
  4. **First-occurrence only:** When `search` occurs multiple times, only the first occurrence is replaced and output length equals `length(input) - length(search) + length(replaceWith)`.
- **Harm if broken:** In upstream `relude/src/Relude_String.re:693-695` (and the pre-fix port), `replaceFirst` delegates to `String.replace(input, search, replaceWith)` (JS `String.prototype.replace`), which silently interprets `$` replacement patterns in `replaceWith`:
  - `replaceFirst(~search="b", ~replaceWith="$&", "abc")` returns `"abc"` instead of `"a$&c"`.
  - `replaceFirst(~search="b", ~replaceWith="$$100", "abc")` returns `"a$100c"` instead of `"a$$100c"`.
  - `replaceFirst(~search="b", ~replaceWith="$`", "abc")` returns `"aac"` instead of `"a$`c"`.
  - `replaceFirst(~search="b", ~replaceWith="$'", "abc")` returns `"acc"` instead of `"a$'c"`.

## Coverage and Sync Commit

- **Sync commit:** `af9fba9` (pre-fix baseline)
- **Covered source file and functions:**
  - `src/Relude_String.res` (compiled to `src/Relude_String.res.mjs`):
    - `replaceFirst` (`src/Relude_String.res:683-684`, compiled to `src/Relude_String.res.mjs:304-306`)
    - `removeFirst` (`src/Relude_String.res:725-726`, delegates to `replaceFirst`)
- **Verification artifacts:**
  - `verification/string-replace-first-literal/model.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) string-theory proofs for literal first-occurrence substitution, `$`-pattern non-expansion, no-match/empty-search edge cases, agreement with `replaceEach` on single-match inputs, and multi-occurrence length preservation
  - `verification/string-replace-first-literal/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 6 Z3 `QF_SLIA` checks, and 5 real-code runtime checks against compiled `src/Relude_String.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff af9fba9 -- src/Relude_String.res
```

If the diff touches `replaceFirst` or `removeFirst`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_String.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/string-replace-first-literal/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 12 checks and exits `0` only when all 12 pass, or `1` when any check fails.

### Baseline at sync commit `af9fba9` (pre-fix baseline — expected FAIL)

At the pre-fix baseline `af9fba9`, `replaceFirst` still delegates to `String.replace`, so `code_to_model_sync`, 5 of 6 Z3 checks, and all 5 runtime checks fail with counterexamples.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_String.res` or `src/Relude_String.res.mjs` still calls JS `String.prototype.replace` or does not dispatch via `indexOf(~search, input)` + `slice`/`sliceToEnd`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `replaceFirst` in `src/Relude_String.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_is_literal` in `model.smt2` matches `src/Relude_String.res`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_String.replaceFirst`:
1. Update `impl_is_literal` in `verification/string-replace-first-literal/model.smt2` to match `src/Relude_String.res`.
2. Update structural assertions in section 1 of `verification/string-replace-first-literal/verify.mjs` if needed.
3. Run `yarn build && node verification/string-replace-first-literal/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `model.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over all symbolic strings (`pre`, `search`, `mid`, `post`, `replaceWith`, `input`) for literal first-occurrence substitution, non-expansion of `$$`/`$&`/`` $` ``/`$'`, no-match identity, empty-search literal prepending, `removeFirst`, single-match agreement with `replaceEach`, and multi-occurrence first-only replacement + length preservation.
  - Real-code runtime checks against compiled `src/Relude_String.res.mjs` covering JS `$` patterns, first-occurrence/no-match, empty search/input, `removeFirst`, single-match agreement matrix with `replaceEach`, regex metacharacters, and Unicode/emoji.
- **Assumptions:**
  - `String.indexOf`, `String.length`, and `String.slice` operate consistently on UTF-16 code units in JS/ReScript.
