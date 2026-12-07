# relude Test Signature and Semantic Parity Audit

Date: 2026-04-25

## Scope

This report compares original and port tests at the test artifact and test-title level. It checks that original runnable expectations remain represented in the port and that port-only tests are additive regressions or ReScript-target witnesses, not replacements.

## Inventory

| Metric | Count |
|---|---:|
| Original test artifacts | 47 |
| Port test/support artifacts | 49 |
| Paired original-to-port test artifacts | 47 |
| Original-only test artifacts | 0 |
| Port-only test/support artifacts | 2 |
| Original test/describe titles | 1747 |
| Port test/describe titles | 1771 |
| Original runnable titles missing in port | 0 |
| Original titles represented only as documented skips | 5 |
| Port-only title entries | 24 |
| Generated test/describe audit rows | 1757 |

## Test Parity

Every original test artifact has a port counterpart. The only original titles not present as runnable `test` entries are strict parser expectations that are retained as documented `Skip.test` entries:

| File | Original expectation |
|---|---|
| `__tests__/Relude_Float_test.res` | `fromString failure on mixed` |
| `__tests__/Relude_Int_test.res` | `fromString failure on mixed` |
| `__tests__/Relude_Int_test.res` | `fromString failure on float` |
| `__tests__/Relude_String_test.res` | `toInt failure on mixed` |
| `__tests__/Relude_String_test.res` | `toInt failure on float` |

These skips correspond to the documented ReScript/JavaScript parser difference and are not replacements for missing tests.

## Port-Only Tests

Port-only titles are additive regression coverage:

- five Array regression tests for `setAt`, `shuffle`, and `shuffleInPlace`;
- the RWST regression suite;
- one support fixture under `__tests__/testUtils`.

## Verification

Original and port package-level test commands pass in the latest audit snapshot. The generated title inventory is `relude-test-case-by-test-case-audit.csv`; detailed command results and skipped-test inventory are in `relude-test-coverage-audit.md`.
