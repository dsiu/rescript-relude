# Relude ReScript v12 Semantic Audit

Date: 2026-04-25

## Session Summary

This audit compares the ReScript v12 port on branch `rescript-v12` against the original ReasonML/Melange repository on branch `rescript-port-start`. It uses official ReScript documentation at https://rescript-lang.org/llms/manual/llms.txt for syntax/API decisions.

## Major Conclusions

- Port build, test, and coverage commands pass.
- Original build, test, and package-defined coverage commands pass.
- Every original source declaration discovered by the audit scan is represented in the coverage matrix.
- Known semantic differences are documented and are ReScript-target/runtime differences, not silent port regressions.
- No unrelated local/editor files are included in the audit artifact set.

## Latest Verification Snapshot

| Command | Result |
|---|---|
| `yarn build` in port | pass |
| `yarn test --runInBand` in port | pass: 47 suites, 2371 passed, 9 skipped, 2380 total |
| `yarn coverage --runInBand` in port | pass: coverage table emitted |
| `yarn build` in original | pass: non-blocking Yarn `url.parse()` deprecation warning |
| `yarn test --runInBand` in original | pass: 46 suites, 2353 passed, 4 skipped, 2357 total |
| `yarn coverage` in original | pass: package script runs `npm run test`; 46 suites, 2353 passed, 4 skipped, 2357 total; non-blocking npm config warnings |

## Audit Files

1. `relude-semantic-audit.md`: top-level baseline, configuration review, conclusions, and verification snapshot.
2. `source-audit.md`: source signature, implementation, and semantic parity summary.
3. `relude-api-coverage-matrix.csv`: declaration-level API coverage matrix for modules, module types, functors, types, functions, externals, includes, and infix operators.
4. `relude-function-level-audit.md`: semantic review by module family and function behavior category.
5. `relude-function-by-function-audit.csv`: generated function-by-function signature, implementation, and semantic parity inventory.
6. `test-audit.md`: test title, expectation, and harness parity summary.
7. `relude-test-case-by-test-case-audit.csv`: generated test/describe title parity inventory.
8. `relude-test-coverage-audit.md`: test file/title parity, port-only tests, skipped tests, and original baseline results.
9. `relude-function-and-test-differences.md`: non-language-only source and test differences found by the per-function pass.
10. `relude-implementation-differences.md`: material implementation differences that are equivalent or intentional.
11. `relude-missing-features.md`: missing/omitted/port-only feature summary.
12. `relude-semantic-mismatches.md`: current and intentional semantic mismatches.

## Suggested Reading Order

Start with this README, then read `relude-semantic-audit.md`, `source-audit.md`, `test-audit.md`, the API/function/test CSV matrices, then `relude-function-and-test-differences.md` and the implementation/mismatch files.
