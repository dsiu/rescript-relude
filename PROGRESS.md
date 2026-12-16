# Formal Verification & Bug-Fix Progress

**Last updated:** 2026-12-16
**Branch:** `rescript-v12` (synced with `origin/rescript-v12` after PRs #25–#29 merges `ffd1a6c`..`081faf8`)
**Original Relude reference repo:** `/Users/dsiu/code/playground/relude`

---

## Established Workflow & Decisions

Follow this exact workflow for every fix in subsequent sessions:

1. **Branch & PR:** Create a new branch off `rescript-v12` and open a PR targeting `rescript-v12`. Never merge until the PR is audited and the user approves.
2. **Use parallel subagents:** Parallelize upstream verification, formal verification suite creation, implementation, and independent PR auditing.
3. **Confirm upstream vs. v12-port origin:** Check `/Users/dsiu/code/playground/relude` (source `.re` and compiled `.bs.js`) to establish whether each bug exists in original Relude or was introduced by the ReScript v12 port.
4. **3-commit structure (red → green → sync/docs):**
   - **Commit 1 (`chore(verification): ...`):** Add Z3 SMT-LIB2 model + zero-dependency Node ESM verifier under `verification/<name>/` and project-local skill under `.claude/skills/verify-<name>/SKILL.md` capturing the failing pre-fix baseline.
   - **Commit 2 (`fix(...): ...`):** Apply the minimal, idiomatic functional ReScript v12 fix (exhaustive `switch` over `if`/`else`, standard library APIs, no `Belt`/`Js`, 0 compiler warnings) and add regression tests (strictly one `expect` per test, using tuples for multiple assertions).
   - **Commit 3 (`docs: ...` / `chore(verification): ...`):** Update the SMT model and `code_to_model_sync` checks for the fix, sync `SKILL.md` and file headers to Commit 2's SHA (so `git diff <fix-sha> -- <covered-files>` is empty), and record the behavioral divergence in both [DIVERGENCES.md](DIVERGENCES.md) and [audit/relude-function-and-test-differences.md](audit/relude-function-and-test-differences.md).
5. **Preserve public interfaces & intended behavior:**
   - Keep original Relude exported module shapes, function names, and signatures intact (verify via `npx rescript-tools doc` and compiled `.res.mjs` `export { ... }` blocks).
   - Never change a public signature without explicit user approval.
6. **Mandatory verification gate:**
   - `yarn clean && yarn build && yarn test` — 0 compiler warnings, all Jest suites passing.
   - `yarn verify` (runs all `verification/*/verify.mjs` suites) — all formal verification suites passing.
   - Inspect compiled `.res.mjs` output on core module refactors.
7. **Independent PR audit before merge:** Spawn an independent audit subagent to verify public signature parity, edge cases, Z3 model soundness (no weakened properties), empty sync diff, `AGENTS.md` compliance, no stray files committed, and green GitHub Actions `Node.js CI` (`build (22.x)`, `build (24.x)`, `build (26.x)`, including Z3 `yarn verify`).
8. **Post-merge cleanup:** Merge PR into `rescript-v12`, switch back to `rescript-v12`, `git pull --ff-only origin rescript-v12`, and delete the local feature branch.

### Key Design Decisions Recorded

- **Divergence tracking:** Every post-port bug fix that changes observable behavior from original Relude is recorded in [DIVERGENCES.md](DIVERGENCES.md) and [audit/relude-function-and-test-differences.md](audit/relude-function-and-test-differences.md) in the same PR (enforced in [AGENTS.md](AGENTS.md)).
- **Code style:** Prefer idiomatic functional ReScript v12 (`switch` over `if`/`else`, `Stdlib.Ordering`, tail recursion / `List.reverse` over repeated `List.concat`) when performance is not negatively impacted.
- **IEEE-754 edge cases (PR #4):** Confirmed standard across mainstream languages — `round(v)` returning `-0.0` for `v ∈ (-0.5, 0)` matches IEEE-754 / JS / C / Rust / OCaml / Go; `fractionalPart(±Infinity)` returning `NaN` matches Rust `f64::fract`, Go `math.Modf`, and IEEE-754 `∞ - ∞ = NaN`.
- **Upstream style fidelity (PR #5):** Prefer keeping original Relude idioms (e.g., `Relude_Option.forEach` in `Relude_Timer.repeatTimes` `cancel()`) when behavior is identical and performance impact is negligible.
- **Z3 division/remainder proofs (PR #6):** Bit-blasting 32-bit `bvsrem` in `QF_BV` for `unsat` is exponentially slow in SAT; use `QF_NIA` with exact 32-bit signed integer bounds `[-2^31, 2^31 - 1]` and explicit 32-bit signed no-overflow assertions to prove universal remainder/modulo properties in milliseconds.

- **Uncurried staging for stateful combinators (PR #8):** When upstream curried functions allocate closure state (`ref`) across invocations (e.g., `Relude_IO.debounce`, `Relude_IO.throttle`), ReScript v12 uncurried mode requires returning an explicit closure (`(...) => 'r => ...`) to preserve correctness and upstream's documented call pattern; document signature adaptations in `DIVERGENCES.md` and `audit/relude-*.md`.

---

## Completed Fixes (26 Bug-Fix PRs Merged, 282/282 Verification Checks Passing)

| PR | Merge Commit | Module / Scope | Upstream? | Formal Verification Suite | Checks |
|---|---|---|---|---|---|
| [#1](https://github.com/dsiu/rescript-relude/pull/1) | `2031186` | `Relude_IO`: `unsafeRunAsyncPar2`/`Par3` duplicate-callback guard, `Apply` error precedence (`catchErrorApply`, `flipApply`, `summonErrorApply`) | Yes | `verification/io-parallel-error/verify.mjs` | 16/16 PASS |
| [#2](https://github.com/dsiu/rescript-relude/pull/2) | `9cc949f` | `Relude_Extensions_BoundedEnum.fromThenToAsList`: zero-step termination, interior bounds, wrong direction, 32-bit overflow, exhaustive `switch` | Yes | `verification/bounded-enum-from-then-to/verify.mjs` | 10/10 PASS |
| [#3](https://github.com/dsiu/rescript-relude/pull/3) | `f8f485f` | `Relude_Throttle` & `Relude_Debounce`: timer state coherence, `cancel()`, thrown callbacks, re-entrancy | Yes | `verification/throttle-debounce-state/verify.mjs` | 10/10 PASS |
| [#4](https://github.com/dsiu/rescript-relude/pull/4) | `39ea972` | `Relude_Float`: `bottom` (`-.Float.Constants.maxValue`), `fractionalPart` (no 32-bit truncation), `round` (`Math.round`) | Yes | `verification/float-rounding-bounds/verify.mjs` | 9/9 PASS |
| [#5](https://github.com/dsiu/rescript-relude/pull/5) | `fc9aadb` | `Relude_Timer.repeatTimes`: `times <= 0` no-op guard, count/cancel before `f()` (throw & re-entrancy safety), idempotent `cancel()` (`timerId := None`) | Yes | `verification/timer-repeat-times/verify.mjs` | 10/10 PASS |
| [#6](https://github.com/dsiu/rescript-relude/pull/6) | `e4e6a0f` | `Relude_SequenceZipper.moveToIndexWithMod` (Euclidean modulo without 32-bit overflow) & `Relude_List_Base.chunk` (`size < 1` guard matching `Array.chunk`) | Yes | `verification/zipper-mod-and-list-chunk/verify.mjs` | 11/11 PASS |
| [#7](https://github.com/dsiu/rescript-relude/pull/7) | `27a10c5` | `Relude_IO.debounce`: physical equality `===` instead of structural `==` (`Primitive_object.equal` threw `Invalid_argument("equal: functional value")` on distinct `Async` tokens) | v12 port | `verification/io-debounce-equality/verify.mjs` | 10/10 PASS |
| [#8](https://github.com/dsiu/rescript-relude/pull/8) | `e2327c9` | `Relude_IO.debounce` & `Relude_IO.throttle`: staged uncurried signatures (`(...) => 'r => t<option<'a>, 'e>`) preserving `ref` state across calls | v12 port | `verification/io-debounce-throttle-staging/verify.mjs` | 10/10 PASS |
| [#9](https://github.com/dsiu/rescript-relude/pull/9) | `c5078b6` | `Relude_IO.debounce(~immediate=true)`: run leading-edge cooldown timer via exhaustive `switch` so `currentlyDebouncedIO` resets to `None` after `intervalMs` | Yes | `verification/io-debounce-immediate/verify.mjs` | 11/11 PASS |
| [#10](https://github.com/dsiu/rescript-relude/pull/10) | `b0a324f` | `Relude_Option_Base.getOrThrow`: replace `Option.getUnsafe(o)` (`%identity`) with `Option.getOrThrow(o)` so `None` throws and nested `Some(None)` unboxes soundly | v12 port | `verification/option-get-or-throw/verify.mjs` | 10/10 PASS |
| [#11](https://github.com/dsiu/rescript-relude/pull/11) | `aa7067b` | `Relude_NonEmpty.WithSequence.mkString` (`showBy`/`show`): omit delimiter when `TailSequence.isEmpty(ys)` while preserving delimiters for non-empty tails with `""` elements | Yes | `verification/nonempty-mkstring/verify.mjs` | 11/11 PASS |
| [#12](https://github.com/dsiu/rescript-relude/pull/12) | `b941da4` | `Relude_AsyncResult.apply`: return `Loading` instead of `Init` for `(Loading, Complete(Ok(_)))` and `(Loading, Reloading(Ok(_)))` (6×6 Z3 proof) | Yes | `verification/async-result-apply/verify.mjs` | 11/11 PASS |
| [#13](https://github.com/dsiu/rescript-relude/pull/13) | `17aea0e` | `Relude_SequenceZipper` & `Relude_TreeZipper` `move*TimesWithClamp`: no-op (`times <= 0` guard) instead of clamping to far boundary on negative counts | Yes | `verification/zipper-move-times-clamp/verify.mjs` | 11/11 PASS |
| [#15](https://github.com/dsiu/rescript-relude/pull/15) | `0e565ac` | `Relude_Extensions_BoundedEnum.inverseMap*`: staged uncurried signatures (`(...) => a => option<E.t>`) building `lookupList` / `Map.Make` once per handle (inherited by `Relude_{Bool,Ordering,Unit}`) | v12 port | `verification/bounded-enum-inverse-map-staging/verify.mjs` | 10/10 PASS |
| [#18](https://github.com/dsiu/rescript-relude/pull/18) | `7a90b86` | `Relude_Ordering.BoundedEnum.toEnum`: return `None` for out-of-range ints (`-1`/`0`/`1` only), restoring `BOUNDED_ENUM` partial bijection while keeping `fromInt` clamping | Yes | `verification/ordering-to-enum-bijection/verify.mjs` | 10/10 PASS |
| [#19](https://github.com/dsiu/rescript-relude/pull/19) | `18bc99d` | `Relude_Js_Promise.toIO` & `toIOLazy`: `settled` ref guard guaranteeing single-shot `onDone` even when `onDone(Ok(v))` throws | Yes | `verification/js-promise-to-io-single-shot/verify.mjs` | 11/11 PASS |
| [#20](https://github.com/dsiu/rescript-relude/pull/20) | `2dfcc38` | `Relude_SequenceZipper.WithSequence.Traversable.traverse`: traverse `S.reverse(left)` and re-reverse on reconstruction (inherited by `ListZipper` & `ArrayZipper`) | Yes | `verification/sequence-zipper-traverse-order/verify.mjs` | 11/11 PASS |
| [#21](https://github.com/dsiu/rescript-relude/pull/21) | `503d863` | `Relude_IO.compose` (`<<<`/`andThen`/`>>>`): eagerly bind composed thunks during `unsafeRunAsync` so effects run once instead of leaking into the returned pure function | v12 port | `verification/io-compose-staging/verify.mjs` | 11/11 PASS |
| [#22](https://github.com/dsiu/rescript-relude/pull/22) | `f1ebba9` | `Relude_String.replaceFirst`: literal first-occurrence substitution via `indexOf` + `slice`/`sliceToEnd`, preventing JS `$` pattern expansion (`$&`, `$$`, `` $` ``, `$'`, `$1`) | Yes | `verification/string-replace-first-literal/verify.mjs` | 12/12 PASS |
| [#23](https://github.com/dsiu/rescript-relude/pull/23) | `734c362` | `Relude_IO` nested `Apply` rewrites (`catchError`/`flip`/`summonError`/`unsummonError` + `compose` `Throw`/`Apply`): preserve `Apply` parallelism and right-hand error precedence | Yes | `verification/io-nested-apply-rewrites/verify.mjs` | 11/11 PASS |
| [#24](https://github.com/dsiu/rescript-relude/pull/24) | `7371955` | `Relude_Decimal.show`: accurate zero-padding, sign placement, and `Int.bottom`-safe formatting for `exponent < 0` using `String.slice` | Yes | `verification/decimal-show-negative-exponent/verify.mjs` | 11/11 PASS |
| [#25](https://github.com/dsiu/rescript-relude/pull/25) | `ffd1a6c` | `Relude_Tree.foldLeft`: pre-order traversal matching `foldRight`/`toNonEmptyList`/`Traversable` (`Tree.toList(t) == List.fromArray(Tree.toArray(t))`) | Yes | `verification/tree-fold-left-preorder/verify.mjs` | 11/11 PASS |
| [#26](https://github.com/dsiu/rescript-relude/pull/26) | `41a2453` | `Relude_Ior.WithThats.Monad` & `bind`: preserve `That` on `Both(a, b1) -> This(a2)` and combine via `Thats.append(b1, b2)` on `That`/`Both` | Yes | `verification/ior-monad-preserve-that/verify.mjs` | 11/11 PASS |
| [#27](https://github.com/dsiu/rescript-relude/pull/27) | `2e1e16c` | `Relude_Free_Applicative.foldFree`: preserve Free Applicative Homomorphism and left-to-right error/effect accumulation order | Yes | `verification/free-applicative-foldfree-order/verify.mjs` | 11/11 PASS |
| [#28](https://github.com/dsiu/rescript-relude/pull/28) | `bb3d3bf` | `Relude_Int.rangeAsList`/`rangeAsArray` & `Relude_Extensions_Enum`: tail-recursive $O(n)$ builders ($O(1)$ stack, 50k+ safe) eliminating $O(n^2)$ `listAppend` | Yes | `verification/int-range-and-enum-tail-rec/verify.mjs` | 10/10 PASS |
| [#29](https://github.com/dsiu/rescript-relude/pull/29) | `081faf8` | `Relude_StateT.apply` & `Relude_RWST.applyWithAppendLog`: thread state sequentially via `M.flat_map` + `M.map`, restoring Applicative Interchange & Monad-Apply coherence | Yes | `verification/statet-rwst-apply-state-threading/verify.mjs` | 12/12 PASS |

Current baseline on `rescript-v12` (`081faf8`):
- **Build:** 193/193 modules compiled, 0 warnings.
- **Jest:** 48/48 suites passed (2510 passed, 9 skipped, 2519 total).
- **Formal verifiers:** 282/282 checks passed across 26 suites (`yarn verify`), all 26 `SKILL.md` sync-commit diffs empty.
- **CI & Verification Infrastructure PRs Merged:**
  - [#14](https://github.com/dsiu/rescript-relude/pull/14) (`b61443b`): Added Node.js `26.x` to GitHub Actions CI matrix.
  - [#16](https://github.com/dsiu/rescript-relude/pull/16) (`6253bfd`): Added `yarn verify` script in `package.json` and Z3 installation + `yarn verify` gate in `.github/workflows/node.js.yml`.
  - [#17](https://github.com/dsiu/rescript-relude/pull/17) (`f79bdcb`): Re-synced all 5 drifted formal verification suites (`verify-io-debounce-equality`, `verify-io-debounce-throttle-staging`, `verify-io-parallel-error`, `verify-bounded-enum-from-then-to`, `verify-zipper-mod-and-list-chunk`) to current HEAD.

---

## Remaining Candidate Fixes (Prioritized)

All 7 Tier 1 candidates (PRs #18–#24) and 5 of 6 Tier 2 candidates (PRs #25–#29) have been implemented, formally verified, tested in Jest, and merged. Remaining candidates from the `1017f33` codebase audit:

### Tier 2 — Remaining (Open PR Pending Deeper Review)

10. **`Relude_Float.toPrecision` (`src/Relude_Float.res:241-245`) [Upstream]:** Overflows/underflows finite floats to `NaN`/`Infinity` (`decimals >= 309`, `<= -324`, or `1e307` with `decimals = 2`). *(Open PR [#30](https://github.com/dsiu/rescript-relude/pull/30) on `fix/float-to-precision-overflow`, pending further review before merge.)*

### Tier 3 — Secondary / Design-Decision Candidates

- **Strict parsing v12 regression:** `Int.fromString` (`src/Relude_Int.res:241`), `Float.fromString` (`src/Relude_Float.res:282`), `String.toInt`/`toFloat` (`src/Relude_String.res:757-784`) accept trailing junk (`"3z"`, `"3.14a"`; 5 `Skip.test`s).
- **`Relude_AsyncData.bind` (`src/Relude_AsyncData.res:460-466`) / `Relude_AsyncResult.bind` (`src/Relude_AsyncResult.res:458-466`):** Violate Monad Right Identity on `Reloading(a)` (explicitly tested upstream).
- **`Relude_TreeZipper.findUp` (`src/Relude_TreeZipper.res:682-712`):** Re-enters focus & descendants; O(h·N) redundant traversal on misses.
- **`Relude_Decimal.multiply` / `divide` (`src/Relude_Decimal.res:157-179`):** Unimplemented stubs silently returning `lhs`; `normalize` / `tenToThePowerOfPositive` 32-bit int overflow (`src/Relude_Decimal.res:95-118`).
- **`Relude_Set.subset` (`src/Relude_Set.res:137-142`):** Docstring says `s2 ⊆ s1`, implementation checks `s1 ⊆ s2` (untested).

---

## How to Resume in a New Session

Start a new session with:
> Read `PROGRESS.md`, `DIVERGENCES.md`, and `AGENTS.md`, then review open PR #30 (`Relude_Float.toPrecision`) and Tier 3 candidates following the established 3-commit PR workflow in `PROGRESS.md`.
