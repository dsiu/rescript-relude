; Formal SMT-LIB2 model of Relude_IO nested Apply AST-rewriting & compose semantics
; Source: src/Relude_IO.res (sync commit af9fba9 — pre-fix baseline)
;   - composeSuspendIO: src/Relude_IO.res:583-628
;   - composeAsync: src/Relude_IO.res:633-727
;   - composeApply: src/Relude_IO.res:742-753
;   - catchErrorMap / catchErrorFlatMap: src/Relude_IO.res:839-910
;   - flipMap / flipFlatMap: src/Relude_IO.res:1065-1112
;   - summonErrorMap / summonErrorFlatMap: src/Relude_IO.res:1131-1185
;   - unsummonErrorMap / unsummonErrorApply / unsummonErrorFlatMap: src/Relude_IO.res:1212-1271
;
; Run with: z3 -smt2 verification/io-nested-apply-rewrites/model.smt2
;
; Each check asserts the NEGATION of the desired semantic-equivalence / parallelism property:
;   unsat => property PROVED for all modeled inputs and side-effect counts
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Ground-Truth Reference Helpers (unsafeRunAsync + Relude_Result.apply)
; ============================================================================

; Relude_Result.apply(resFn, resArg):
;   - Ok iff okFn && okArg
;   - Error value: right-hand error wins when both fail (ite (not okArg) valArg valFn)
(define-fun ref_apply_ok ((okFn Bool) (okArg Bool)) Bool
  (and okFn okArg))

(define-fun ref_apply_err ((okFn Bool) (valFn Int) (okArg Bool) (valArg Int)) Int
  (ite (not okArg) valArg valFn))

; Parallel Apply executes BOTH branches unconditionally:
;   ranFn = effFn, ranArg = effArg
; Sequential FlatMap(arg, fn) executes first branch unconditionally, second only if first succeeds:
;   ranSecond = ite(okFirst, effSecond, 0)

; ============================================================================
; Check 1: map_apply_error_precedence
; Models catchErrorMap / flipMap / summonErrorMap on:
;   Map(f, Apply(Apply(ioE1, ioE2), Pure(a)))
;
; Reference (unsafeRunAsync):
;   Inner Apply(ioE1, ioE2) uses Relude_Result.apply (right-hand error wins)
;   and runs both ioE1 and ioE2 in parallel (ran1 = eff1, ran2 = eff2).
;
; Pre-fix implementation (*Map -> ioR1ToR0 >>> pure(r0ToA) -> composeApply):
;   composeApply rewrites inner Apply(ioE1, ioE2) into:
;     ioE1->flatMap(_ => ioE2->flatMap(_ => ...))
;   which is left-biased on error (val1 wins when both fail) and skips ioE2
;   when ioE1 fails (ran2 = ite(ok1, eff2, 0)).
; ============================================================================
(push)
(declare-const ok1 Bool) (declare-const val1 Int) (declare-const eff1 Int)
(declare-const ok2 Bool) (declare-const val2 Int) (declare-const eff2 Int)
(assert (>= eff1 0))
(assert (>= eff2 0))

; Reference semantics for inner Apply(ioE1, ioE2) inside Map(f, Apply(_, Pure(a)))
(define-fun ref_ok () Bool (ref_apply_ok ok1 ok2))
(define-fun ref_err () Int (ref_apply_err ok1 val1 ok2 val2))
(define-fun ref_ran1 () Int eff1)
(define-fun ref_ran2 () Int eff2)

; Pre-fix *Map -> composeApply semantics (left-biased sequential flatMap)
(define-fun impl_ok () Bool (and ok1 ok2))
(define-fun impl_err () Int (ite (not ok1) val1 val2))
(define-fun impl_ran1 () Int eff1)
(define-fun impl_ran2 () Int (ite ok1 eff2 0))

; Negated equivalence property:
;   When failing, error must match; in all cases ok and side-effect counts must match.
(assert (not
  (and
    (= impl_ok ref_ok)
    (=> (not ref_ok) (= impl_err ref_err))
    (= impl_ran1 ref_ran1)
    (= impl_ran2 ref_ran2))))

(echo "CHECK:map_apply_error_precedence")
(check-sat)
(pop)

; ============================================================================
; Check 2: flatmap_apply_parallelism_and_error
; Models catchErrorFlatMap / flipFlatMap / summonErrorFlatMap on:
;   FlatMap(k, Apply(ioFn, ioArg))
;
; Reference (unsafeRunAsync):
;   Runs ioFn and ioArg in parallel (ranFn = effFn, ranArg = effArg);
;   right-hand error wins via Relude_Result.apply.
;
; Pre-fix implementation (*FlatMap on Apply):
;   Rewrites Apply(ioFn, ioArg) into:
;     ioArg->flatMap(r1 => ioFn->flatMap(r1ToR0 => ...))
;   which runs ioArg first and skips ioFn when ioArg fails (ranFn = ite(okArg, effFn, 0)).
; ============================================================================
(push)
(declare-const okFn Bool)  (declare-const valFn Int)  (declare-const effFn Int)
(declare-const okArg Bool) (declare-const valArg Int) (declare-const effArg Int)
(assert (>= effFn 0))
(assert (>= effArg 0))

; Reference semantics
(define-fun ref_ok () Bool (ref_apply_ok okFn okArg))
(define-fun ref_err () Int (ref_apply_err okFn valFn okArg valArg))
(define-fun ref_ranFn () Int effFn)
(define-fun ref_ranArg () Int effArg)

; Pre-fix *FlatMap semantics (sequential ioArg then ioFn)
(define-fun impl_ok () Bool (and okArg okFn))
(define-fun impl_err () Int (ite (not okArg) valArg valFn))
(define-fun impl_ranArg () Int effArg)
(define-fun impl_ranFn () Int (ite okArg effFn 0))

; Negated equivalence property
(assert (not
  (and
    (= impl_ok ref_ok)
    (=> (not ref_ok) (= impl_err ref_err))
    (= impl_ranFn ref_ranFn)
    (= impl_ranArg ref_ranArg))))

(echo "CHECK:flatmap_apply_parallelism_and_error")
(check-sat)
(pop)

; ============================================================================
; Check 3: unsummon_apply_and_flatmap_parallelism
; Models concurrent branch launch for unsummonErrorApply & unsummonErrorFlatMap
; on Apply(ioFn, ioArg) (Void outer error channel).
;
; Reference (unsafeRunAsyncPar2):
;   Both ioFn and ioArg are started immediately upon unsafeRunAsync,
;   even while ioFn has not yet completed (completedFn = false).
;
; Pre-fix implementation (unsummonErrorApply / unsummonErrorFlatMap):
;   Rewrites Apply into ioFn->flatMap(_ => ioArg->flatMap(...)):
;   ioArg is only started after ioFn completes (startedArg = ite(completedFn, 1, 0)).
; ============================================================================
(push)
(declare-const completedFn Bool)

; Reference launch counts before async callbacks fire
(define-fun ref_startedFn () Int 1)
(define-fun ref_startedArg () Int 1)

; Pre-fix sequential launch counts
(define-fun impl_startedFn () Int 1)
(define-fun impl_startedArg () Int (ite completedFn 1 0))

; Negated concurrent-launch property
(assert (not
  (and
    (= impl_startedFn ref_startedFn)
    (= impl_startedArg ref_startedArg))))

(echo "CHECK:unsummon_apply_and_flatmap_parallelism")
(check-sat)
(pop)

; ============================================================================
; Check 4: compose_throw_observational_equivalence
; Models compose(Throw(e2), ioAToB) where ioAToB is SuspendIO or Async
; compared against reference left-to-right compose semantics (matching
; composeThrow, composeMap, composeFlatMap):
;   Run ioAToB first (ranA = effA); if ioAToB fails with e1, return Error(e1);
;   if ioAToB succeeds, return Error(e2).
;
; Pre-fix implementation (composeSuspendIO / composeAsync on | Throw(_) as t => t):
;   Returns Throw(e2) immediately, skipping ioAToB (ranA = 0) and returning e2
;   even when ioAToB fails with e1.
; ============================================================================
(push)
(declare-const okA Bool)
(declare-const e1 Int)
(declare-const e2 Int)
(declare-const effA Int)
(assert (>= effA 0))

; Reference semantics: run ioAToB first, then Throw(e2)
(define-fun ref_err () Int (ite okA e2 e1))
(define-fun ref_ranA () Int effA)

; Pre-fix composeSuspendIO / composeAsync on Throw(e2)
(define-fun impl_err () Int e2)
(define-fun impl_ranA () Int 0)

; Negated observational equivalence property
(assert (not
  (and
    (= impl_err ref_err)
    (= impl_ranA ref_ranA))))

(echo "CHECK:compose_throw_observational_equivalence")
(check-sat)
(pop)

; ============================================================================
; Check 5: compose_apply_rhs_and_lhs_parallelism
; Models Apply inside compose:
;   (1) LHS Apply: compose(ioBToC, Apply(ioF, ioX)) via composeApply
;   (2) RHS Apply: compose(Apply(ioG, ioY), SuspendIO/Async) via composeSuspendIO/composeAsync
;
; Reference:
;   Every Apply(fn, arg) runs both branches in parallel (ranF = effF, ranX = effX)
;   with right-hand error precedence via Relude_Result.apply.
;
; Pre-fix implementation:
;   composeApply, composeSuspendIO(_, Apply), and composeAsync(_, Apply) rewrite
;   Apply(fn, arg) into fn->flatMap(_ => arg->map(...)), which is left-biased
;   on error and skips arg when fn fails.
; ============================================================================
(push)
(declare-const okF Bool) (declare-const valF Int) (declare-const effF Int)
(declare-const okX Bool) (declare-const valX Int) (declare-const effX Int)
(assert (>= effF 0))
(assert (>= effX 0))

; Reference semantics for Apply(ioF, ioX)
(define-fun ref_ok () Bool (ref_apply_ok okF okX))
(define-fun ref_err () Int (ref_apply_err okF valF okX valX))
(define-fun ref_ranF () Int effF)
(define-fun ref_ranX () Int effX)

; Pre-fix composeApply / composeSuspendIO(_, Apply) / composeAsync(_, Apply)
(define-fun impl_ok () Bool (and okF okX))
(define-fun impl_err () Int (ite (not okF) valF valX))
(define-fun impl_ranF () Int effF)
(define-fun impl_ranX () Int (ite okF effX 0))

; Negated equivalence property
(assert (not
  (and
    (= impl_ok ref_ok)
    (=> (not ref_ok) (= impl_err ref_err))
    (= impl_ranF ref_ranF)
    (= impl_ranX ref_ranX))))

(echo "CHECK:compose_apply_rhs_and_lhs_parallelism")
(check-sat)
(pop)
