# relude Semantic Parity Audit

Date: 2026-04-25

## Repository Baseline

| Role | Repository | Branch | Source dirs | Test dirs |
|---|---|---|---|---|
| Original | https://github.com/dsiu/relude | rescript-port-start | `src`, `src/js` | `__tests__`, `__tests__/js` |
| Port | git@github.com:dsiu/rescript-relude.git | rescript-v12 | `src`, `src/js` | `__tests__`, `__tests__/js` |

ReScript target: `^12.2.0` from `package.json`. Official syntax/API reference used: https://rescript-lang.org/llms/manual/llms.txt.

## Configuration Review

Original uses `bsconfig.json` with Melange/CommonJS output, `esy mel build`, `@glennsl/bs-jest`, `bs-bastet`, and a Jest setup file generated under `_build/default`.

Port uses `rescript.json` with ReScript v12 ES module output, `.res.mjs` suffix, `rescript-bastet`, `@glennsl/rescript-jest`, and Jest configured to match `__tests__/**/*_test.res.mjs`.

## Verification Snapshot

| Command | Result | Notes |
|---|---|---|dfy
| Port: `yarn build` | pass | ReScript compiler reported no work after prior build. |
| Port: `yarn test --runInBand` | pass | 47 suites passed; 2371 passed; 9 skipped; 2380 total. |
| Port: `yarn coverage --runInBand` | pass | 47 suites passed; 2371 passed; 9 skipped; coverage table emitted. |
| Original: `yarn build` | pass | `esy mel build` completed through the package script; Yarn emitted a non-blocking `url.parse()` deprecation warning. |
| Original: `yarn test --runInBand` | pass | 46 suites passed; 2353 passed; 4 skipped; 2357 total. |
| Original: `yarn coverage` | pass | The package script runs `npm run test`; 46 suites passed; 2353 passed; 4 skipped; 2357 total. npm emitted non-blocking config warnings. |

## Major Conclusions

- Source file coverage is complete: 106 original source artifacts map to 106 port source artifacts, with two ReScript-only compatibility artifacts under `src/ocaml`.
- Public declaration matrix status counts: equivalent: 3991; renamed-equivalent: 74; port-only: 1225.
- All original test files have port counterparts. Title-level comparison found 0 original titles without exact title matches and 24 port-only titles; documented in `relude-test-coverage-audit.md`.
- Source signature and semantic parity are summarized in `source-audit.md`: 106 original source artifacts are paired, with no original-only source artifacts and two port-only compatibility artifacts.
- Test title and expectation parity are summarized in `test-audit.md`: 47 original test artifacts are paired, with no original-only test artifacts and two port-only test/support artifacts.
- Both original and port baseline build/test commands pass in the latest rerun.
- Known semantic differences are limited to ReScript/JavaScript runtime decisions documented in `relude-implementation-differences.md` and `relude-semantic-mismatches.md`.

## Matrix Sample

Full matrix: `relude-api-coverage-matrix.csv`.

| Original file | Original item | Kind | Port item | Status |
|---|---|---|---|---|
| src/Relude.re | Relude.Bool | module | Relude.Bool | equivalent |
| src/Relude.re | Relude.Decimal | module | Relude.Decimal | equivalent |
| src/Relude.re | Relude.Float | module | Relude.Float | equivalent |
| src/Relude.re | Relude.Function | module | Relude.Function | equivalent |
| src/Relude.re | Relude.Int | module | Relude.Int | equivalent |
| src/Relude.re | Relude.String | module | Relude.String | equivalent |
| src/Relude.re | Relude.Tuple | module | Relude.Tuple | equivalent |
| src/Relude.re | Relude.Tuple2 | module | Relude.Tuple2 | equivalent |
| src/Relude.re | Relude.Tuple3 | module | Relude.Tuple3 | equivalent |
| src/Relude.re | Relude.Tuple4 | module | Relude.Tuple4 | equivalent |
| src/Relude.re | Relude.Tuple5 | module | Relude.Tuple5 | equivalent |
| src/Relude.re | Relude.Unit | module | Relude.Unit | equivalent |
| src/Relude.re | Relude.Void | module | Relude.Void | equivalent |
| src/Relude.re | Relude.Array | module | Relude.Array | equivalent |
| src/Relude.re | Relude.ArrayZipper | module | Relude.ArrayZipper | equivalent |
| src/Relude.re | Relude.HList | module | Relude.HList | equivalent |
| src/Relude.re | Relude.HMap | module | Relude.HMap | equivalent |
| src/Relude.re | Relude.List | module | Relude.List | equivalent |
| src/Relude.re | Relude.ListZipper | module | Relude.ListZipper | equivalent |
| src/Relude.re | Relude.Map | module | Relude.Map | equivalent |
