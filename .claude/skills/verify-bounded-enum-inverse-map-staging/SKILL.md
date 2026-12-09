---
name: verify-bounded-enum-inverse-map-staging
description: "Formally verify Relude_Extensions_BoundedEnum.inverseMap* (src/extensions/Relude_Extensions_BoundedEnum.res) are staged to return `a => option<E.t>` so lookup lists and Map.Make lookup maps are built once per handle using Z3 SMT-LIB2 (QF_LIA) and runtime checks against compiled .res.mjs. Use whenever modifying Relude_Extensions_BoundedEnum.inverseMap* or reviewing PRs touching src/extensions/Relude_Extensions_BoundedEnum.res."
---

# Verify `Relude_Extensions_BoundedEnum.inverseMap*` Staging

## Property & Harm

- **Property:** All five `inverseMap*` functions in `Relude_Extensions_BoundedEnum.BoundedEnumExtensions` (`src/extensions/Relude_Extensions_BoundedEnum.res:69-188`) must stage their final lookup-key argument into a returned closure `a => option<E.t>` (or `string => option<E.t>` for `inverseMapString`) so that enum enumeration and lookup structure construction happen once per handle rather than per lookup call:
  1. `inverseMapEqBy` and `inverseMapEq`: enumerate `upFromIncludingAsList(E.bottom)` and build `lookupList` once at handle creation (`N` calls to `eToA`), with `0` additional `eToA` or `E.succ` calls during subsequent lookups.
  2. `inverseMapOrdBy`, `inverseMapOrd`, and `inverseMapString`: instantiate `Map.Make(...)` and build `lookupMap` once at handle creation (`N` calls to `eToA`), with `0` additional `Map.Make`, `eToA`, or `E.succ` calls during subsequent lookups.
  3. Independent handles created from the same `BoundedEnumExtensions` module maintain isolated lookup structures and do not interfere with one another; modules including `BoundedEnumExtensions` (`Relude_Bool`, `Relude_Ordering`, `Relude_Unit`) inherit the staged behavior.
- **Harm if broken:** In ReScript v12 uncurried mode, collapsing the final lookup key `a` into the outer parameter list (`(..., eToA, a) => option<E.t>`) rebuilds `lookupList` or re-runs `Map.Make` + `lookupMap` on every single lookup call, turning promised O(log n) / O(n) lookups into repeated O(n log n) / O(n) setup work and re-invoking `eToA` and `E.succ` `N` times per lookup.

## Coverage and Sync Commit

- **Sync commit:** `801f513` (`fix(bounded-enum): stage inverseMap* to build lookup structures once per handle`)
- **Covered source file and functions:**
  - `src/extensions/Relude_Extensions_BoundedEnum.res` (compiled to `src/extensions/Relude_Extensions_BoundedEnum.res.mjs`):
    - `inverseMapEqBy`, `inverseMapEq`, `inverseMapOrdBy`, `inverseMapOrd`, `inverseMapString` (`src/extensions/Relude_Extensions_BoundedEnum.res:69-188`, compiled to `src/extensions/Relude_Extensions_BoundedEnum.res.mjs:78-109`)
- **Verification artifacts:**
  - `verification/bounded-enum-inverse-map-staging/bounded_enum_inverse_map_staging.smt2` — Z3 SMT-LIB2 (`QF_LIA`) model comparing per-call rebuild vs one-time staged lookup construction
  - `verification/bounded-enum-inverse-map-staging/verify.mjs` — Standalone zero-dependency Node ESM runner (runs code-to-model sync check, Z3 model checks, and runtime checks against compiled `.res.mjs` modules)

## Step 1: Check Whether a Change Touches Covered Code

Run:

```bash
git diff 801f513 -- src/extensions/Relude_Extensions_BoundedEnum.res
```

If the diff touches any `inverseMap*` function, run Step 2. If `git diff` is empty, the verification is already in sync with the code.

## Step 2: Rebuild and Run the Verification

Always compile ReScript first so `src/extensions/Relude_Extensions_BoundedEnum.res.mjs` reflects the current `.res` source, then run the verification suite:

```bash
yarn build && node verification/bounded-enum-inverse-map-staging/verify.mjs
```

Requirements: `z3` and `node`. Runtime is under 2 seconds.

## Step 3: Interpret Results

The suite runs 10 checks and exits `0` only when all 10 pass, or `1` when any check fails.

### Baseline at sync commit `801f513` (10 PASS, 0 FAIL)

**All 10 checks pass (10 PASS, 0 FAIL):**
1. `code_to_model_sync` — confirms all 5 `inverseMap*` functions in `.res` and `.res.mjs` are staged to build lookup structures once and return lookup closures.
2. `z3:eq_staging_single_enumeration` (`unsat`) — proved for all `N >= 1`: `inverseMapEqBy`/`inverseMapEq` evaluate `eToA` exactly `N` times and build `lookupList` once across 3 lookups.
3. `z3:ord_staging_single_map_build` (`unsat`) — proved for all `N >= 1`: `inverseMapOrdBy`/`inverseMapOrd`/`inverseMapString` instantiate `Map.Make` once and evaluate `eToA` `N` times across 3 lookups.
4. `z3:staging_zero_lookup_cost_invariant` (`unsat`) — proved for all `N >= 1`: each lookup incurs `0` `eToA` evaluations and `0` structure rebuilds.
5. `z3:staging_strictly_beats_rebuild` (`unsat`) — proved for all `N >= 1`: 2 lookups cost `N < 2*N` `eToA` evaluations.
6. `z3:independent_handles_isolated` (`unsat`) — proved for all `N1, N2 >= 1`: independent handles stage once each with `0` cross-handle or per-lookup rebuilds.
7. `z3:lookup_result_semantics_preserved` (`unsat`) — proved for all distinct elements/keys: hits return `Some(e)` and misses return `None`.
8. `real_inverseMapEqBy_and_Eq_staged` — `inverseMapEqBy` and `inverseMapEq` each enumerate 12 months once at staging and perform `0` `eToA`/`succ` calls across 17 lookups.
9. `real_inverseMapOrdBy_Ord_String_staged` — `inverseMapOrdBy`, `inverseMapOrd`, and `inverseMapString` each build `Map` once (12 `eToA`/`succ` calls) and perform `0` during 17 lookups.
10. `real_independent_handles_and_inherited_modules` — independent handles stay isolated with 12 calls each; `Relude_Bool`, `Relude_Ordering`, and `Relude_Unit` inherit staged `inverseMapString`.

### Telling a Real Bug from a Modeling Error

- **If `code_to_model_sync` fails:** `src/extensions/Relude_Extensions_BoundedEnum.res` or `.res.mjs` does not have staged closure-returning `inverseMap*` functions.
- **If a `real_*` check fails:** Re-run `yarn build` first; if it still fails, inspect compiled `inverseMap*` bindings in `src/extensions/Relude_Extensions_BoundedEnum.res.mjs`.
- **If a `z3:*` check disagrees with `real_*`:** Ensure `impl_stages_lookup_once` in `bounded_enum_inverse_map_staging.smt2` matches the staging scope in `src/extensions/Relude_Extensions_BoundedEnum.res`; never weaken any property.

## Step 4: Update Verification and Move the Sync Commit

When an intended change modifies `Relude_Extensions_BoundedEnum.inverseMap*`:
1. Update `impl_stages_lookup_once` in `verification/bounded-enum-inverse-map-staging/bounded_enum_inverse_map_staging.smt2` to match `src/extensions/Relude_Extensions_BoundedEnum.res`.
2. Update structural assertions in section 1 of `verification/bounded-enum-inverse-map-staging/verify.mjs` if needed.
3. Run `yarn build && node verification/bounded-enum-inverse-map-staging/verify.mjs` and confirm every check passes (10 PASS, 0 FAIL, exit `0`).
4. **Only after** confirming all checks pass at the new commit, update the sync commit hash in this `SKILL.md` (in **Coverage and Sync Commit**, **Step 1**, and **Step 3**) and in the header comments of `bounded_enum_inverse_map_staging.smt2` and `verify.mjs`.

## Scope, Bounds, and Assumptions

- **Verified:**
  - Z3 `QF_LIA` universal proofs over symbolic enum sizes `N >= 1` for single-pass `eToA` enumeration, single `Map.Make` / `lookupList` construction, zero per-lookup rebuild cost, strict amortization over 2+ lookups, independent handle isolation, and lookup result preservation.
  - Real-code runtime checks against compiled `src/extensions/Relude_Extensions_BoundedEnum.res.mjs` (and inherited `Relude_Bool`, `Relude_Ordering`, `Relude_Unit`) counting exact `eToA` and `E.succ` invocations across staging and repeated lookups.
- **Left out (not covered by this suite):**
  - `fromThenToAsList` termination/overflow behavior (covered separately by `verification/bounded-enum-from-then-to/verify.mjs`).
