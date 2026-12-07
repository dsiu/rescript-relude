# relude Missing Features

Date: 2026-04-25

## Summary

No missing public source files, test files, or user-facing modules were found. The source audit has 0 original-only source artifacts, the test audit has 0 original-only test artifacts, and the API coverage matrix has no rows marked `missing`; syntax-reshaped declarations that cannot be text-paired exactly are marked `renamed-equivalent` with a manual validation rationale.

## Intentionally Omitted Items

No current source item is intentionally omitted. Runtime differences are documented in `relude-semantic-mismatches.md` instead of being treated as missing APIs.

## Port-Only Features

Port-only declarations are listed in `relude-api-coverage-matrix.csv` with status `port-only`. The important port-only implementation is `src/ocaml/ocaml_map.res`, an internal compatibility shim for ReScript v12. The important port-only tests/support artifacts are RWST coverage and ReScript regression witnesses documented in `relude-test-coverage-audit.md`.
