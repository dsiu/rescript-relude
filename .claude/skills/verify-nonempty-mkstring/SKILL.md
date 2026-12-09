---
name: verify-nonempty-mkstring
description: "Formally verify Relude_NonEmpty.WithSequence.mkString (and showBy / show) omits trailing delimiters for empty tails while preserving delimiters for non-empty tails (including empty-string elements like make(\"a\", [\"\"])), using Z3 SMT-LIB2 (QF_SLIA) and runtime checks against compiled src/Relude_NonEmpty.res.mjs. Use whenever modifying Relude_NonEmpty.mkString/showBy or reviewing PRs touching src/Relude_NonEmpty.res."
---

# Verify `Relude_NonEmpty.WithSequence.mkString` (and `showBy` / `show`)

## Property & Harm

- **Property:** `Relude_NonEmpty.WithSequence.mkString(delim, NonEmpty(y, ys))` (`src/Relude_NonEmpty.res:223-226`, inherited by `NonEmpty.List`, `NonEmpty.Array`, and any `WithSequence(TailSequence)`) must join `y :: ys` with `delim`:
  1. **Singleton (empty tail):** When `TailSequence.isEmpty(ys)` is `true`, `mkString(delim, NonEmpty(y, ys)) == y` (no trailing delimiter), and `showBy(f, one(x)) == "[!" ++ f(x) ++ "!]"`.
  2. **Non-empty tail (including empty-string elements):** When `TailSequence.isEmpty(ys)` is `false`, `mkString(delim, NonEmpty(y, ys)) == y ++ delim ++ TailSequence.mkString(delim, ys)`. In particular, `make("a", [""])` has a non-empty tail whose `TailSequence.mkString` is `""`, so `mkString(",", make("a", [""])) == "a,"` (NOT `"a"` — must check `TailSequence.isEmpty(ys)`, NOT `tailStr == ""`).
  3. **Multi-element & edge cases:** Equivalence to `toArray(ne)->Array.join(delim)` for all lengths, empty strings (`one("")`, `make("", [""])`), and empty delimiter `""`.
- **Harm if broken:** In upstream `relude/src/Relude_NonEmpty.re:231-235` (and the pre-fix port), `mkString` unconditionally concatenates `y ++ delim ++ TailSequence.mkString(delim, ys)`, so `NonEmpty.List.mkString(",", NonEmpty.List.one("a"))` returns `"a,"` and `showBy` / `show` returns `"[!a, !]"`.

## Coverage and Sync Commit

- **Sync commit:** `pre-fix baseline` (to be updated after fix commit)
- **Covered source file and functions:**
  - `src/Relude_NonEmpty.res` (compiled to `src/Relude_NonEmpty.res.mjs`):
    - `WithSequence.mkString` (`src/Relude_NonEmpty.res:223-226`)
    - `WithSequence.showBy` / `show` / `Show` (`src/Relude_NonEmpty.res:273-291`)
    - `List` and `Array` specializations (`src/Relude_NonEmpty.res:320-339`)
- **Verification artifacts:**
  - `verification/nonempty-mkstring/nonempty_mkstring.smt2` — Z3 SMT-LIB2 (`QF_SLIA`) string-theory proofs for singleton, 2-element (including `""` tail element), multi-element, edge cases, and `showBy` formatting
  - `verification/nonempty-mkstring/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, 5 Z3 string-theory checks, and 5 real-code runtime checks against compiled `src/Relude_NonEmpty.res.mjs`)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff <sync-commit> -- src/Relude_NonEmpty.res
```

If the diff touches `mkString`, `showBy`, `show`, or `Show`, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/Relude_NonEmpty.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/nonempty-mkstring/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 11 checks and exits `0` only when all 11 pass, or `1` when any check fails.

### Pre-fix baseline (expected failures)

On the pre-fix baseline, `code_to_model_sync`, `z3:singleton_no_trailing_delimiter`, `z3:empty_strings_and_empty_delimiter_edges`, `z3:show_by_formatting`, `real_list_mkstring_singleton_and_multi`, `real_array_mkstring_singleton_and_multi`, `real_show_by_and_show`, and `real_custom_with_sequence_and_join_equivalence` fail as expected because `mkString` unconditionally appends `delim` even when `TailSequence.isEmpty(ys)` is `true`.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/Relude_NonEmpty.res` or `src/Relude_NonEmpty.res.mjs` does not dispatch on `TailSequence.isEmpty(ys)` in `mkString`.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `mkString` in `src/Relude_NonEmpty.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_checks_tail_is_empty` in `nonempty_mkstring.smt2` matches `src/Relude_NonEmpty.res`, never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_NonEmpty.WithSequence.mkString` or `showBy`:
1. Update `impl_checks_tail_is_empty` in `verification/nonempty-mkstring/nonempty_mkstring.smt2` to match `src/Relude_NonEmpty.res`.
2. Update structural assertions in section 1 of `verification/nonempty-mkstring/verify.mjs` if needed.
3. Run `yarn build && node verification/nonempty-mkstring/verify.mjs` and confirm every check passes (11 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `nonempty_mkstring.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_SLIA` proofs over all symbolic strings (`head`, `delim`, tail elements `t1..t3`, general `tail_str`) for singleton no-trailing-delimiter, 2-element including `make(h, [""])`, multi-element join equivalence, empty-string/empty-delimiter edge cases, and `showBy` formatting.
  - Real-code runtime checks against compiled `src/Relude_NonEmpty.res.mjs` covering `NonEmpty.List`, `NonEmpty.Array`, `NonEmpty.WithSequence(List)`, `NonEmpty.WithSequence(Array)`, `showBy`, `show`, `Show`, and an exhaustive 1,344-case matrix comparing `mkString` against `elems.join(delim)`.
- **Assumptions:**
  - `TailSequence.isEmpty` accurately returns `true` iff the tail sequence has 0 elements, and `TailSequence.mkString` accurately joins elements of the tail sequence (both verified at runtime for `Relude_Sequence.List` and `Relude_Sequence.Array`).
