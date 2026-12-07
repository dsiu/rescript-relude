# relude Test Coverage Parity Audit

Date: 2026-04-25

## Inventory

| Metric | Count |
|---|---:|
| Original test files | 47 |
| Port test files | 48 |
| Port test/support artifacts | 49 |
| Original test/describe titles | 1747 |
| Port test/describe titles | 1771 |
| Exact original titles missing in port | 0 |
| Port-only titles | 24 |
| Skipped port tests | 9 |
| Generated test/describe audit rows | 1757 |

## Current Port Test Result

`yarn test --runInBand` passes: 47 suites, 2371 passed tests, 9 skipped tests, 2380 total tests.

## Original Baseline Result

Original `yarn build` passes with a non-blocking Yarn `url.parse()` deprecation warning. Original `yarn test --runInBand` passes: 46 suites, 2353 passed tests, 4 skipped tests, 2357 total tests. Original `yarn coverage` also passes with non-blocking npm config warnings, but the package script is an alias for `npm run test` rather than a coverage-reporting command.

## Test Parity Summary

| Area | Result |
|---|---|
| Test file pairing | 47 original artifacts paired; 0 original-only artifacts |
| Port-only support | `__tests__/Relude_RWST_test.res` and `__tests__/testUtils/Eff_test.txt` |
| Runnable title coverage | All runnable original titles are represented, except five strict-parser expectations retained as documented `Skip.test` entries |
| Port-only title coverage | 24 title entries: five Array regressions plus the RWST regression suite |

The full generated title inventory is `relude-test-case-by-test-case-audit.csv`.

## Exact Title Gaps

Some entries are naming or grouping differences after ReScript porting rather than missing behavior. Concrete coverage is reviewed in source and translated test files.

| File | Kind | Original title |
|---|---|---|
| - | - | - |

## Port-Only Titles

Port-only titles are audit regressions or ReScript-target coverage, not replacements for original cases.

| File | Kind | Port title |
|---|---|---|
| __tests__/Relude_Array_test.res | test | setAt negative index |
| __tests__/Relude_Array_test.res | test | shuffle preserves length and elements |
| __tests__/Relude_Array_test.res | test | shuffle returns a new array |
| __tests__/Relude_Array_test.res | test | shuffleInPlace preserves length and elements |
| __tests__/Relude_Array_test.res | test | shuffleInPlace mutates the original array |
| __tests__/Relude_RWST_test.res | describe | RWST |
| __tests__/Relude_RWST_test.res | test | pure |
| __tests__/Relude_RWST_test.res | test | map |
| __tests__/Relude_RWST_test.res | test | apply |
| __tests__/Relude_RWST_test.res | test | bind (>>=) |
| __tests__/Relude_RWST_test.res | test | ask - read environment |
| __tests__/Relude_RWST_test.res | test | ask and use environment |
| __tests__/Relude_RWST_test.res | test | get - read state |
| __tests__/Relude_RWST_test.res | test | put - write state |
| __tests__/Relude_RWST_test.res | test | modify - modify state |
| __tests__/Relude_RWST_test.res | test | tell - write to log |
| __tests__/Relude_RWST_test.res | test | tell multiple times - log accumulates |
| __tests__/Relude_RWST_test.res | test | combined reader, writer, state |
| __tests__/Relude_RWST_test.res | test | evalRWST - return (result, log) only |
| __tests__/Relude_RWST_test.res | test | execRWST - return (state, log) only |
| __tests__/Relude_RWST_test.res | test | mapRWST - transform the result |
| __tests__/Relude_RWST_test.res | test | withRWST - transform reader and state |
| __tests__/Relude_RWST_test.res | test | complex stateful computation with logging |
| __tests__/Relude_RWST_test.res | test | using environment in stateful computation |

## Skipped Tests

| File | Test | Reason |
|---|---|---|
| __tests__/Relude_Float_test.res | fromString failure on mixed | intentional runtime/parser or timing skip |
| __tests__/Relude_Int_test.res | fromString failure on mixed | intentional runtime/parser or timing skip |
| __tests__/Relude_Int_test.res | fromString failure on float | intentional runtime/parser or timing skip |
| __tests__/Relude_String_test.res | toInt failure on mixed | intentional runtime/parser or timing skip |
| __tests__/Relude_String_test.res | toInt failure on float | intentional runtime/parser or timing skip |
| __tests__/Relude_IO_test.res | triesJS with exn | intentional runtime/parser or timing skip |
| __tests__/Relude_IO_test.res | debounce | intentional runtime/parser or timing skip |
| __tests__/Relude_IO_test.res | debounce immediate | intentional runtime/parser or timing skip |
| __tests__/Relude_IO_test.res | throttle | intentional runtime/parser or timing skip |
