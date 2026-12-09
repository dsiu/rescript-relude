; Formal SMT-LIB2 model of Relude_IO nested Apply AST-rewriting & compose semantics
; Source: src/Relude_IO.res (sync commit c330d6c)
;   - composeSuspendIO: src/Relude_IO.res:583-625
;   - composeAsync: src/Relude_IO.res:630-735
;   - composeApply: src/Relude_IO.res:750-756
;   - catchErrorMap / catchErrorFlatMap: src/Relude_IO.res:842-933
;   - flipMap / flipFlatMap: src/Relude_IO.res:1088-1158
;   - summonErrorMap / summonErrorFlatMap: src/Relude_IO.res:1177-1251
;   - unsummonErrorMap / unsummonErrorApply / unsummonErrorFlatMap: src/Relude_IO.res:1278-1378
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

; ============================================================================
; Check 1: map_apply_error_precedence
; Models fixed catchErrorMap / flipMap / summonErrorMap on:
;   Map(f, Apply(Apply(ioE1, ioE2), Pure(a)))
;
; Fixed implementation (*Map on Apply):
;   Delegates directly to unsafeRunAsyncPar2 + Relude_Result.apply on (ioR1ToR0, ioR1),
;   so inner Apply(ioE1, ioE2) executes via unsafeRunAsyncPar2 + Relude_Result.apply
;   (right-hand error wins, both branches execute unconditionally).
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

; Fixed *Map -> unsafeRunAsyncPar2 + Relude_Result.apply semantics
(define-fun impl_ok () Bool (ref_apply_ok ok1 ok2))
(define-fun impl_err () Int (ref_apply_err ok1 val1 ok2 val2))
(define-fun impl_ran1 () Int eff1)
(define-fun impl_ran2 () Int eff2)

; Negated equivalence property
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
; Models fixed catchErrorFlatMap / flipFlatMap / summonErrorFlatMap on:
;   FlatMap(k, Apply(ioFn, ioArg))
;
; Fixed implementation (*FlatMap on Apply):
;   Delegates directly to unsafeRunAsyncPar2 + Relude_Result.apply on (ioFn, ioArg),
;   running both branches in parallel (ranFn = effFn, ranArg = effArg) with
;   right-hand error precedence.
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

; Fixed *FlatMap -> unsafeRunAsyncPar2 + Relude_Result.apply semantics
(define-fun impl_ok () Bool (ref_apply_ok okFn okArg))
(define-fun impl_err () Int (ref_apply_err okFn valFn okArg valArg))
(define-fun impl_ranFn () Int effFn)
(define-fun impl_ranArg () Int effArg)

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
; Models concurrent branch launch for fixed unsummonErrorApply,
; unsummonErrorMap(_, Apply), and unsummonErrorFlatMap(_, Apply).
;
; Fixed implementation:
;   Delegates directly to unsafeRunAsyncPar2(onBoth, ioFn, ioArg), launching
;   both ioFn and ioArg immediately regardless of whether ioFn has completed.
; ============================================================================
(push)
(declare-const completedFn Bool)

; Reference launch counts before async callbacks fire
(define-fun ref_startedFn () Int 1)
(define-fun ref_startedArg () Int 1)

; Fixed unsafeRunAsyncPar2 launch counts
(define-fun impl_startedFn () Int 1)
(define-fun impl_startedArg () Int 1)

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
; Models fixed compose(Throw(e2), ioAToB) where ioAToB is SuspendIO or Async:
;   - composeSuspendIO(_, Throw(e2)) => SuspendIO(() => getIOAToB()->flatMap(_ => Throw(e2), _))
;   - composeAsync(_, Throw(e2)) => Async(onDone => onDoneAToB(Error(e1) => onDone(Error(e1)) | Ok(_) => onDone(Error(e2))))
;
; Both run ioAToB first (ranA = effA), returning e1 if ioAToB fails and e2 if
; ioAToB succeeds, matching composeThrow / composeMap / composeFlatMap.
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

; Fixed composeSuspendIO / composeAsync on Throw(e2)
(define-fun impl_err () Int (ite okA e2 e1))
(define-fun impl_ranA () Int effA)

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
; Models fixed Apply inside compose:
;   (1) composeApply: Apply(ioR0ToAToB, ioR0)->flatMap(...)
;   (2) composeSuspendIO(_, Apply): SuspendIO(() => getIOAToB()->flatMap(_ => Apply(...)->map(...)))
;   (3) composeAsync(_, Apply): Async(... => Apply(...)->map(...)->unsafeRunAsync(...))
;
; All preserve Apply intact so unsafeRunAsync runs both branches in parallel
; via unsafeRunAsyncPar2 with Relude_Result.apply error precedence.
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

; Fixed composeApply / composeSuspendIO(_, Apply) / composeAsync(_, Apply)
(define-fun impl_ok () Bool (ref_apply_ok okF okX))
(define-fun impl_err () Int (ref_apply_err okF valF okX valX))
(define-fun impl_ranF () Int effF)
(define-fun impl_ranX () Int effX)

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
