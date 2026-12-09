# Formal Verification & Bug-Fix Progress

**Last updated:** 2026-12-09
**Branch:** `rescript-v12` (synced with `origin/rescript-v12` after PRs #16–#17 merges `6253bfd`, `f79bdcb`)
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

## Completed Fixes (14 Bug-Fix PRs Merged, 150/150 Verification Checks Passing)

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

Current baseline on `rescript-v12` (`f79bdcb`):
- **Build:** 192/192 modules compiled, 0 warnings.
- **Jest:** 47/47 suites passed (2431 passed, 9 skipped, 2440 total).
- **Formal verifiers:** 150/150 checks passed across 14 suites (`yarn verify`), all 14 `SKILL.md` sync-commit diffs empty.
- **CI & Verification Infrastructure PRs Merged:**
  - [#14](https://github.com/dsiu/rescript-relude/pull/14) (`b61443b`): Added Node.js `26.x` to GitHub Actions CI matrix.
  - [#16](https://github.com/dsiu/rescript-relude/pull/16) (`6253bfd`): Added `yarn verify` script in `package.json` and Z3 installation + `yarn verify` gate in `.github/workflows/node.js.yml`.
  - [#17](https://github.com/dsiu/rescript-relude/pull/17) (`f79bdcb`): Re-synced all 5 drifted formal verification suites (`verify-io-debounce-equality`, `verify-io-debounce-throttle-staging`, `verify-io-parallel-error`, `verify-bounded-enum-from-then-to`, `verify-zipper-mod-and-list-chunk`) to current HEAD.

---

## Remaining Candidate Fixes (Prioritized)

Identified via full-codebase audit on `rescript-v12` (`1017f33`); every counterexample below was verified against compiled `.res.mjs` output.

### Tier 1 — Highest-Impact Unambiguous Bugs

1. **`Relude_IO.compose` (`<<<` / `>>>`) uncurried staging bug (`src/Relude_IO.res:512-750`) [v12 port]:**
   - Partial application of 3-arg uncurried `>>` and `x => getAToB()(x)` defers `Suspend`/`Map`/`Apply` thunks out of `unsafeRunAsync` into the returned pure function `'a => 'c` (`count == 0` after `unsafeRunAsync`, then increments on every `fn(x)` call).
   - **FV approach:** Z3 `QF_LIA` effect-execution-count model (1 during `unsafeRunAsync`, 0 during subsequent `fn(x)` calls) + Node runtime checks.
2. **`Relude_Js_Promise.toIO` & `toIOLazy` double `onDone` callback (`src/js/Relude_Js_Promise.res:12-30`) [Upstream]:**
   - `.catch` is chained *after* `.then(v => Promise.resolve(onDone(Ok(v))))`, so if `onDone(Ok(v))` throws, `.catch` fires `onDone(Error(e))` a second time, violating `IO.async`'s single-shot contract.
   - **FV approach:** Z3 finite-state / `QF_LIA` single-shot `onDone` proof + Node runtime checks.
3. **`Relude_Decimal.show` numerically wrong & malformed output for `exponent < 0` (`src/Relude_Decimal.res:65-79`) [Upstream]:**
   - `Decimal(5, -2)` (`0.05`) renders as `".5"` (10× wrong), `Decimal(5, -3)` as `".5"` (100× wrong), `Decimal(-5, -2)` as `".-5"` (invalid syntax + 10× wrong), `Decimal(0, -2)` as `".0"`.
   - **FV approach:** Z3 `QF_SLIA` (sign placement, zero-padding length, decimal-value preservation).
4. **`Relude_String.replaceFirst` silent JS `$` pattern expansion (`src/Relude_String.res:683-684`) [Upstream]:**
   - Delegates to JS `String.prototype.replace`, expanding `$&`, `$$`, `` $` ``, `$'` in `replaceWith` (e.g., `replaceWith="$$100"` -> `"$100"`), disagreeing with `replaceEach` on single-match inputs.
   - **FV approach:** Z3 `QF_SLIA` literal first-occurrence substitution + agreement with `replaceEach`.
5. **`Relude_Ordering.BoundedEnum.toEnum` never returns `None` (`src/Relude_Ordering.res:114-120`) [Upstream]:**
   - `toEnum = i => Some(fromInt(i))` maps every `i < 0` to `Some(#less_than)` and `i > 0` to `Some(#greater_than)`, violating `BOUNDED_ENUM` partial bijection (`toEnum(i) == Some(x) <=> fromEnum(x) == i`).
   - **FV approach:** Z3 `QF_LIA` bijection and cardinality proof.
6. **`Relude_SequenceZipper.WithSequence.Traversable.traverse` visits `left` in reversed storage order (`src/Relude_SequenceZipper.res:253-257`) [Upstream]:**
   - Inherited by `ListZipper` and `ArrayZipper`; breaks `Traversable`/`Foldable` consistency for any non-commutative `Applicative` (`List`, `Validation`, `Writer`, `State`, `Result`, `IO`).
   - **FV approach:** Z3 `QF_SLIA` / sequence-order equivalence with `Foldable.foldMap` and focus-shift invariance.
7. **`Relude_IO` remaining nested `Apply` AST-rewriting bugs (`src/Relude_IO.res:534-1268`) [Upstream, PR #1 follow-up]:**
   - `catchError{Map,FlatMap}`, `flip{Map,FlatMap}`, `summonError{Map,FlatMap}`, `unsummonError{Apply,FlatMap}`, and `compose{Apply,Throw,SuspendIO,Async}` rewrite nested `Apply` into sequential `FlatMap`, breaking error precedence and destroying parallelism / skipping side effects.
   - **FV approach:** Z3 ADT / `QF_LIA` AST-semantics equivalence model.

### Tier 2 — Algebraic Law Violations & Numeric/Performance Bugs

8. **`Relude_StateT.apply` (`src/Relude_StateT.res:78-96`) & `Relude_RWST.applyWithAppendLog` (`src/Relude_RWST.res:69-84`) [Upstream]:** Violate Applicative Interchange & Monad-Apply coherence by running both sides on initial `s` and discarding `_s1` (silently losing state mutations under `<*>`, `*>`, `map2`). *(Note: `__tests__/Relude_StateT_test.res` explicitly tests the broken behavior in `test("*> loses state")`.)*
9. **`Relude_Free_Applicative.foldFree` (`src/Relude_Free_Applicative.res:106-110`) [Upstream]:** Violates Free Applicative Homomorphism (`foldFree(apply(u, v)) != A.apply(foldFree(u), foldFree(v))`), reversing accumulated errors/effects. *(Note: upstream test has a `// TODO` noting the reversal.)*
10. **`Relude_Float.toPrecision` (`src/Relude_Float.res:241-245`) [Upstream]:** Overflows/underflows finite floats to `NaN`/`Infinity` (`decimals >= 309`, `<= -324`, or `1e307` with `decimals = 2`).
11. **`Relude_Tree.foldLeft` (`src/Relude_Tree.res:241-252`) [Upstream]:** Post-order while `foldRight`/`toNonEmptyList`/`Traversable` are pre-order (`Tree.toList(t) != Tree.toArray(t)`). *(Note: upstream `foldLeft`/`Fold_Map` tests encode post-order.)*
12. **`Relude_Ior.WithThats.Monad` (`src/Relude_Ior.res:252-257, 395-400`) [Upstream]:** Drops `That` warnings in `Both(a, _) => f(a)`, violating Monad Right Identity and Monad-Apply coherence. *(Note: upstream `Ior.bind` test encodes dropping `That`.)*
13. **`Relude_Int.rangeAsList` / `rangeAsArray` (`src/Relude_Int.res:89-111`) & `Relude_Extensions_Enum` (`src/extensions/Relude_Extensions_Enum.res:1-87`) [Upstream]:** Non-tail-recursive stack overflow (~20k elements) and O(n²) `listAppend` (contradicting `BoundedEnum.inverseMap*`'s documented O(n) staging).

### Tier 3 — Secondary / Design-Decision Candidates

- **Strict parsing v12 regression:** `Int.fromString` (`src/Relude_Int.res:241`), `Float.fromString` (`src/Relude_Float.res:282`), `String.toInt`/`toFloat` (`src/Relude_String.res:757-784`) accept trailing junk (`"3z"`, `"3.14a"`; 5 `Skip.test`s).
- **`Relude_AsyncData.bind` (`src/Relude_AsyncData.res:460-466`) / `Relude_AsyncResult.bind` (`src/Relude_AsyncResult.res:458-466`):** Violate Monad Right Identity on `Reloading(a)` (explicitly tested upstream).
- **`Relude_TreeZipper.findUp` (`src/Relude_TreeZipper.res:682-712`):** Re-enters focus & descendants; O(h·N) redundant traversal on misses.
- **`Relude_Decimal.multiply` / `divide` (`src/Relude_Decimal.res:157-179`):** Unimplemented stubs silently returning `lhs`; `normalize` / `tenToThePowerOfPositive` 32-bit int overflow (`src/Relude_Decimal.res:95-118`).
- **`Relude_Set.subset` (`src/Relude_Set.res:137-142`):** Docstring says `s2 ⊆ s1`, implementation checks `s1 ⊆ s2` (untested).

---

## How to Resume in a New Session

Start a new session with:
> Read `PROGRESS.md`, `DIVERGENCES.md`, and `AGENTS.md`, then implement and formally verify Candidate #1 (`Relude_IO.compose` uncurried staging bug) following the established 3-commit PR workflow in `PROGRESS.md`.
