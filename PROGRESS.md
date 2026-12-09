# Formal Verification & Bug-Fix Progress

**Last updated:** 2026-12-09
**Branch:** `rescript-v12` (synced with `origin/rescript-v12` after PR #4 merge `39ea972`)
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

---

## Completed Fixes (4 PRs Merged, 45/45 Verification Checks Passing)

| PR | Merge Commit | Module / Scope | Upstream? | Formal Verification Suite | Checks |
|---|---|---|---|---|---|
| [#1](https://github.com/dsiu/rescript-relude/pull/1) | `2031186` | `Relude_IO`: `unsafeRunAsyncPar2`/`Par3` duplicate-callback guard, `Apply` error precedence (`catchErrorApply`, `flipApply`, `summonErrorApply`) | Yes | `verification/io-parallel-error/verify.mjs` | 16/16 PASS |
| [#2](https://github.com/dsiu/rescript-relude/pull/2) | `9cc949f` | `Relude_Extensions_BoundedEnum.fromThenToAsList`: zero-step termination, interior bounds, wrong direction, 32-bit overflow, exhaustive `switch` | Yes | `verification/bounded-enum-from-then-to/verify.mjs` | 10/10 PASS |
| [#3](https://github.com/dsiu/rescript-relude/pull/3) | `f8f485f` | `Relude_Throttle` & `Relude_Debounce`: timer state coherence, `cancel()`, thrown callbacks, re-entrancy | Yes | `verification/throttle-debounce-state/verify.mjs` | 10/10 PASS |
| [#4](https://github.com/dsiu/rescript-relude/pull/4) | `39ea972` | `Relude_Float`: `bottom` (`-.Float.Constants.maxValue`), `fractionalPart` (no 32-bit truncation), `round` (`Math.round`) | Yes | `verification/float-rounding-bounds/verify.mjs` | 9/9 PASS |

Current baseline on `rescript-v12` (`39ea972`):
- **Build:** 192/192 modules compiled, 0 warnings.
- **Jest:** 47/47 suites passed (2398 passed, 9 skipped, 2407 total).
- **Formal verifiers:** 45/45 checks passed across 4 suites.

---

## Remaining Candidate Fixes (Prioritized)

### 1. Recommended Next: `Relude_Timer.repeatTimes`
- **Location:** `src/Relude_Timer.res:28-40` (upstream: `relude/src/Relude_Timer.re:30-51`)
- **Origin:** Upstream bug. **Zero signature change.**
- **Bugs:**
  1. `times <= 0` unconditionally schedules `setInterval`; `callCount` increments `0 → 1`, so `callCount == times` is never reached → infinite leaked interval.
  2. `f()` runs *before* incrementing `callCount` and checking `cancel()`; an exception in `f()` skips counting and cancellation.
  3. `cancel()` calls `clearInterval` without resetting `timerId := None`.
- **Formal verification fit:** High — Z3 bounded state-machine model + Node mocked-clock harness over `{tick, tick_throws, cancel}` and symbolic `times` (analogous to PR #3).

### 2. `Relude_SequenceZipper.moveToIndexWithMod` & `Relude_List_Base.chunk`
- **Locations:**
  - `src/Relude_SequenceZipper.res:644-647` (upstream: `relude/src/Relude_SequenceZipper.re:668-672`)
  - `src/list/Relude_List_Base.res:558-562` (upstream: `relude/src/list/Relude_List_Base.re:595-598`)
- **Origin:** Both are upstream bugs. **Zero signature change.**
- **Bugs:**
  1. `moveToIndexWithMod`: uses truncated `%` (`mod`), so negative indices (e.g., `-1`) stay negative and throw via `Relude_Option.getOrThrow` despite returning `t<'a>` (affects both `ListZipper` and `ArrayZipper`).
  2. `List.chunk`: missing `size < 1` guard (unlike `Relude_Array_Base.chunk:815-823`), causing stack overflow on `size <= 0` for non-empty lists (and `size < 0` on `list{}`).
- **Formal verification fit:** High — Z3 `QF_BV` proof over all 32-bit signed ints for Euclidean modulo (`0 <= modTarget < len`, no overflow) + Z3 termination proof and Node partition invariants for `chunk`.

### 3. `Relude_IO.debounce` & `Relude_IO.throttle`
- **Location:** `src/Relude_IO.res:1330-1409` (upstream: `relude/src/Relude_IO.re:1508-1586`)
- **Origin:** Primary bugs are **v12-port-specific**; `immediate=true` lock-up is **upstream**.
- **Bugs:**
  1. ReScript v12 uncurried mode collapsed `debounce` and `throttle` into flat functions `(..., io, a)` that allocate a fresh `ref` on every call — `debounce` never cancels prior calls and `throttle` never throttles.
  2. `debounce` line 1342 uses structural `==` instead of physical `===` on an `Async` record.
  3. `debounce(~immediate=true)` discards `debouncedIO` on the first call, leaving `currentlyDebouncedIO` stuck at `Some(...)`.
- **Requires user decision before implementing:** Fixing the fresh-ref bug in uncurried ReScript v12 requires changing the signature to return a closure (`(~immediate=?, ~intervalMs=?, 'r => t<'a, 'e>) => 'r => t<option<'a>, 'e>`), which changes the v12 uncurried call shape (restoring upstream's `let debounced = IO.debounce(io)` pattern).

---

## How to Resume in a New Session

Start a new session with:
> Read `PROGRESS.md`, `DIVERGENCES.md`, and `AGENTS.md`, then continue with fix #1 (`Relude_Timer.repeatTimes`) following the established multi-agent workflow.
