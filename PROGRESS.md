# Formal Verification & Bug-Fix Progress

**Last updated:** 2026-12-09
**Branch:** `rescript-v12` (synced with `origin/rescript-v12` after PRs #10–#13 merges `b0a324f`, `aa7067b`, `b941da4`, `17aea0e`)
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
   - `for f in verification/*/verify.mjs; do node "$f" || exit 1; done` — all formal verification suites passing.
   - Inspect compiled `.res.mjs` output on core module refactors.
7. **Independent PR audit before merge:** Spawn an independent audit subagent to verify public signature parity, edge cases, Z3 model soundness (no weakened properties), empty sync diff, `AGENTS.md` compliance, no stray files committed, and green GitHub Actions `Node.js CI` (`build (22.x)` & `build (24.x)`).
8. **Post-merge cleanup:** Merge PR into `rescript-v12`, switch back to `rescript-v12`, `git pull --ff-only origin rescript-v12`, and delete the local feature branch.

### Key Design Decisions Recorded

- **Divergence tracking:** Every post-port bug fix that changes observable behavior from original Relude is recorded in [DIVERGENCES.md](DIVERGENCES.md) and [audit/relude-function-and-test-differences.md](audit/relude-function-and-test-differences.md) in the same PR (enforced in [AGENTS.md](AGENTS.md)).
- **Code style:** Prefer idiomatic functional ReScript v12 (`switch` over `if`/`else`, `Stdlib.Ordering`, tail recursion / `List.reverse` over repeated `List.concat`) when performance is not negatively impacted.
- **IEEE-754 edge cases (PR #4):** Confirmed standard across mainstream languages — `round(v)` returning `-0.0` for `v ∈ (-0.5, 0)` matches IEEE-754 / JS / C / Rust / OCaml / Go; `fractionalPart(±Infinity)` returning `NaN` matches Rust `f64::fract`, Go `math.Modf`, and IEEE-754 `∞ - ∞ = NaN`.
- **Upstream style fidelity (PR #5):** Prefer keeping original Relude idioms (e.g., `Relude_Option.forEach` in `Relude_Timer.repeatTimes` `cancel()`) when behavior is identical and performance impact is negligible.
- **Z3 division/remainder proofs (PR #6):** Bit-blasting 32-bit `bvsrem` in `QF_BV` for `unsat` is exponentially slow in SAT; use `QF_NIA` with exact 32-bit signed integer bounds `[-2^31, 2^31 - 1]` and explicit 32-bit signed no-overflow assertions to prove universal remainder/modulo properties in milliseconds.

- **Uncurried staging for stateful combinators (PR #8):** When upstream curried functions allocate closure state (`ref`) across invocations (e.g., `Relude_IO.debounce`, `Relude_IO.throttle`), ReScript v12 uncurried mode requires returning an explicit closure (`(...) => 'r => ...`) to preserve correctness and upstream's documented call pattern; document signature adaptations in `DIVERGENCES.md` and `audit/relude-*.md`.

---

## Completed Fixes (13 PRs Merged, 140/140 Verification Checks Passing)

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

Current baseline on `rescript-v12` (`17aea0e`):
- **Build:** 192/192 modules compiled, 0 warnings.
- **Jest:** 47/47 suites passed (2430 passed, 9 skipped, 2439 total).
- **Formal verifiers:** 140/140 checks passed across 13 suites.

---

## Remaining Candidate Fixes (Prioritized)

### 1. `Relude_Extensions_BoundedEnum.inverseMap*`: Broken v12 uncurried staging rebuilds lookup list / `Map.Make` on every call
- **Location:** `src/extensions/Relude_Extensions_BoundedEnum.res:69-188` (`inverseMapEqBy`, `inverseMapEq`, `inverseMapOrdBy`, `inverseMapOrd`, `inverseMapString`)
- **Origin:** **v12-port-specific**
- **Requires user decision before implementing:** Staging lookup construction (`(...) => a => option<E.t>`) changes the v12 uncurried call shape (same tradeoff as PR #8).

---

## How to Resume in a New Session

Start a new session with:
> Read `PROGRESS.md`, `DIVERGENCES.md`, and `AGENTS.md`, then discuss or implement the remaining candidate fix in `PROGRESS.md` (`Relude_Extensions_BoundedEnum.inverseMap*`, which changes v12 uncurried call shape) or audit for any additional bugs.
