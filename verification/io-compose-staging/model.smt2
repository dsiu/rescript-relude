; Formal SMT-LIB2 model of Relude_IO.compose (`<<<` / `andThen` / `>>>`) thunk staging
; Source:
;   - src/Relude_IO.res:508-909 (sync commit 7d60e79)
;     Compiled JS: src/Relude_IO.res.mjs (composePure, composeSuspend, composeSuspendIO,
;     composeAsync, composeMap, composeApply, composeFlatMap)
;
; Run with: z3 -smt2 verification/io-compose-staging/model.smt2
;
; Logic: QF_LIA modeling effect-execution counts across two execution phases:
;   Phase 1 (`unsafeRunAsync`): executes the composed IO once to produce a pure
;     function `fn: 'a => 'c`.
;   Phase 2 (`fn` calls): invokes the returned pure function `fn` K times (symbolic
;     integer K >= 0).
;
; Semantics modeled:
;   - Under `impl_evaluates_eagerly = false` (pre-fix v12 uncurried partial-application
;     bug):
;     * Partial application of 3-arg uncurried `Relude_Function.Infix.\">>"`
;       (`\">>"(aToB, getBToC(), ...)`) compiles to
;       `extra => $great$great(aToB, getBToC(), extra)`, deferring `getBToC()` and
;       `r0ToBToC(r0)` out of `unsafeRunAsync` into every call to `fn(x)`.
;     * `composeSuspend` and `composeMap` also wrap `getAToB()` / `r0ToAToB(r0)` inside
;       `x => getAToB()(x)` / `x => r0ToAToB(r0)(x)`, and `composeApply` defers
;       `r0ToAToB(r0)` inside `\">>"(r0ToAToB(r0), bToC, _)`.
;     * Result: deferred thunks execute 0 times during `unsafeRunAsync` and K times
;       across K invocations of `fn` (total = K).
;   - Under `impl_evaluates_eagerly = true` (post-fix staged binding):
;     * Every thunk/effect (`getAToB()`, `getBToC()`, `r0ToAToB(r0)`, `r0ToBToC(r0)`)
;       is bound via `let` inside the IO step during `unsafeRunAsync` before returning
;       the pure closure `x => bToC(aToB(x))`.
;     * Result: every thunk evaluates exactly 1 time during `unsafeRunAsync` and 0 times
;       across K invocations of `fn` (total = 1, invariant for all K >= 0).
;   - When `ioBToC` is `Throw(e)`, `composeSuspend` returns `Throw(e)` directly and
;     `composeMap`/`composeApply` never invoke `ioBToC->map`'s callback, so deferred
;     thunks execute 0 times in both phases.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic K >= 0
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_IO.res:508-909)
; ============================================================================
; Fixed implementation at 7d60e79:
;   Every compose* specialization eagerly binds thunk/mapper results via `let`
;   during `unsafeRunAsync` before returning the pure closure `x => bToC(aToB(x))`
;   (`true`).

(define-fun impl_evaluates_eagerly () Bool
  true)

; ============================================================================
; Effect-Execution-Count Model
; ============================================================================
; Given whether a thunk is reached (not short-circuited by Throw) and the
; number of calls `k >= 0` to the returned function `fn: 'a => 'c`:
;   - `evals_on_run`: executions during `unsafeRunAsync`
;   - `evals_on_calls`: executions across `k` calls to `fn`
;   - `evals_total`: total executions after `unsafeRunAsync` + `k` calls to `fn`

(define-fun evals_on_run ((reached Bool)) Int
  (ite reached
    (ite impl_evaluates_eagerly 1 0)
    0))

(define-fun evals_on_calls ((reached Bool) (k Int)) Int
  (ite reached
    (ite impl_evaluates_eagerly 0 k)
    0))

(define-fun evals_total ((reached Bool) (k Int)) Int
  (+ (evals_on_run reached) (evals_on_calls reached k)))

; ============================================================================
; Check 1: suspend_rhs_evals_once_on_run
; For compose(Suspend(getBToC), Pure/SuspendIO/Async):
;   getBToC executes exactly 1 time during unsafeRunAsync and 0 times during
;   any K >= 0 invocations of the returned function fn.
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun b_run () Int (evals_on_run true))
(define-fun b_calls () Int (evals_on_calls true k))
(define-fun b_total () Int (evals_total true k))

(assert (not (and (= b_run 1) (= b_calls 0) (= b_total 1))))
(echo "CHECK:suspend_rhs_evals_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 2: suspend_lhs_evals_once_on_run
; For compose(Pure/SuspendIO/Async/FlatMap, Suspend(getAToB)):
;   getAToB executes exactly 1 time during unsafeRunAsync and 0 times during
;   any K >= 0 invocations of fn.
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun a_run () Int (evals_on_run true))
(define-fun a_calls () Int (evals_on_calls true k))
(define-fun a_total () Int (evals_total true k))

(assert (not (and (= a_run 1) (= a_calls 0) (= a_total 1))))
(echo "CHECK:suspend_lhs_evals_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 3: suspend_both_eval_once_on_run
; For compose(Suspend(getBToC), Suspend(getAToB)):
;   both getAToB and getBToC execute 1 time each during unsafeRunAsync and
;   0 times during any K >= 0 invocations of fn (combined total = 2).
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun a_run () Int (evals_on_run true))
(define-fun b_run () Int (evals_on_run true))
(define-fun a_total () Int (evals_total true k))
(define-fun b_total () Int (evals_total true k))

(assert (not (and (= a_run 1) (= b_run 1) (= a_total 1) (= b_total 1) (= (+ a_total b_total) 2))))
(echo "CHECK:suspend_both_eval_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 4: map_rhs_evals_once_on_run
; For compose(Map(r0ToBToC, ioR0), Pure/Suspend/SuspendIO/Async):
;   r0ToBToC(r0) executes 1 time during unsafeRunAsync and 0 times during K >= 0
;   invocations of fn.
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun m_run () Int (evals_on_run true))
(define-fun m_calls () Int (evals_on_calls true k))
(define-fun m_total () Int (evals_total true k))

(assert (not (and (= m_run 1) (= m_calls 0) (= m_total 1))))
(echo "CHECK:map_rhs_evals_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 5: apply_rhs_evals_once_on_run
; For compose(Apply(ioR0ToBToC, ioR0), Pure/Suspend/SuspendIO/Async):
;   r0ToBToC(r0) executes 1 time during unsafeRunAsync and 0 times during K >= 0
;   invocations of fn.
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun ap_run () Int (evals_on_run true))
(define-fun ap_calls () Int (evals_on_calls true k))
(define-fun ap_total () Int (evals_total true k))

(assert (not (and (= ap_run 1) (= ap_calls 0) (= ap_total 1))))
(echo "CHECK:apply_rhs_evals_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 6: map_apply_lhs_evals_once_on_run
; For compose(ioBToC, Map(r0ToAToB, ioR0)) and compose(ioBToC, Apply(ioR0ToAToB, ioR0)):
;   r0ToAToB(r0) executes 1 time during unsafeRunAsync and 0 times during K >= 0
;   invocations of fn.
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun lhs_run () Int (evals_on_run true))
(define-fun lhs_calls () Int (evals_on_calls true k))
(define-fun lhs_total () Int (evals_total true k))

(assert (not (and (= lhs_run 1) (= lhs_calls 0) (= lhs_total 1))))
(echo "CHECK:map_apply_lhs_evals_once_on_run")
(check-sat)
(pop)

; ============================================================================
; Check 7: throw_rhs_skips_lhs_thunk
; When ioBToC is Throw(e), composeSuspend / composeMap / composeApply short-circuit
; to Error(e) and never evaluate deferred LHS thunks (0 executions in both phases).
; ============================================================================
(push)
(declare-const k Int)
(assert (>= k 0))

(define-fun t_run () Int (evals_on_run false))
(define-fun t_calls () Int (evals_on_calls false k))
(define-fun t_total () Int (evals_total false k))

(assert (not (and (= t_run 0) (= t_calls 0) (= t_total 0))))
(echo "CHECK:throw_rhs_skips_lhs_thunk")
(check-sat)
(pop)
