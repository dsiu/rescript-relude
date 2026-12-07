; Formal SMT-LIB2 model of Relude_IO parallel join state machines
; Source: src/Relude_IO.res (uncommitted fix over dc2e961; update to fix commit SHA once committed)
;   - unsafeRunAsyncPar2: src/Relude_IO.res:402-431
;   - unsafeRunAsyncPar3: src/Relude_IO.res:441-483
;
; Run with: z3 -smt2 verification/io-parallel-error/io_parallel.smt2
;
; Each check asserts the NEGATION of the desired safety property:
;   unsat => property PROVED for all modeled traces and values
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Model 1: unsafeRunAsyncPar2 (src/Relude_IO.res:402-431)
;
; State: (refA, refB, isDone, doneCount, valA, valB, doneA, doneB)
; Event ev in {0 (A), 1 (B)} with integer payload v:
;   If isDone: no-op (state unchanged)
;   Else:
;     Step A(v):
;       if refB then isDone' = true, doneCount' = doneCount + 1, doneA' = v, doneB' = valB (refs unchanged)
;       else refA' = true, valA' = v
;     Step B(v):
;       if refA then isDone' = true, doneCount' = doneCount + 1, doneA' = valA, doneB' = v (refs unchanged)
;       else refB' = true, valB' = v
; ============================================================================

(define-fun par2_step
  ((refA Bool) (refB Bool) (isDone Bool) (doneCount Int) (valA Int) (valB Int) (doneA Int) (doneB Int)
   (ev Int) (v Int)
   (refA_n Bool) (refB_n Bool) (isDone_n Bool) (doneCount_n Int) (valA_n Int) (valB_n Int) (doneA_n Int) (doneB_n Int))
  Bool
  (and
    (or (= ev 0) (= ev 1))
    (ite isDone
      ; isDone is true => callback ignored, state unchanged
      (and (= refA_n refA) (= refB_n refB) (= isDone_n isDone)
           (= doneCount_n doneCount)
           (= valA_n valA) (= valB_n valB)
           (= doneA_n doneA) (= doneB_n doneB))
      (and
        (=> (= ev 0)
          (ite refB
            ; refB is Some(valB) => isDone := true; onDone(v, valB), refs unchanged
            (and (= refA_n refA) (= refB_n refB) (= isDone_n true)
                 (= doneCount_n (+ doneCount 1))
                 (= valA_n valA) (= valB_n valB)
                 (= doneA_n v) (= doneB_n valB))
            ; refB is None => refA := Some(v)
            (and (= refA_n true) (= refB_n refB) (= isDone_n false)
                 (= doneCount_n doneCount)
                 (= valA_n v) (= valB_n valB)
                 (= doneA_n doneA) (= doneB_n doneB))))
        (=> (= ev 1)
          (ite refA
            ; refA is Some(valA) => isDone := true; onDone(valA, v), refs unchanged
            (and (= refA_n refA) (= refB_n refB) (= isDone_n true)
                 (= doneCount_n (+ doneCount 1))
                 (= valA_n valA) (= valB_n valB)
                 (= doneA_n valA) (= doneB_n v))
            ; refA is None => refB := Some(v)
            (and (= refA_n refA) (= refB_n true) (= isDone_n false)
                 (= doneCount_n doneCount)
                 (= valA_n valA) (= valB_n v)
                 (= doneA_n doneA) (= doneB_n doneB))))))))

; ----------------------------------------------------------------------------
; Check 1: par2_single_shot_exactly_once
; For all 2-step traces where A fires once and B fires once (in either order)
; with arbitrary (a, b), onDone is called exactly once with (a, b).
; ----------------------------------------------------------------------------
(push)
(declare-const a Int)
(declare-const b Int)
(declare-const ev1 Int)
(declare-const ev2 Int)
(declare-const v1 Int)
(declare-const v2 Int)

(declare-const refA0 Bool) (declare-const refB0 Bool) (declare-const isDone0 Bool) (declare-const dc0 Int)
(declare-const valA0 Int)  (declare-const valB0 Int)  (declare-const doneA0 Int) (declare-const doneB0 Int)

(declare-const refA1 Bool) (declare-const refB1 Bool) (declare-const isDone1 Bool) (declare-const dc1 Int)
(declare-const valA1 Int)  (declare-const valB1 Int)  (declare-const doneA1 Int) (declare-const doneB1 Int)

(declare-const refA2 Bool) (declare-const refB2 Bool) (declare-const isDone2 Bool) (declare-const dc2 Int)
(declare-const valA2 Int)  (declare-const valB2 Int)  (declare-const doneA2 Int) (declare-const doneB2 Int)

; Initial state
(assert (and (not refA0) (not refB0) (not isDone0) (= dc0 0)))
; A and B each fire once
(assert (distinct ev1 ev2))
(assert (= v1 (ite (= ev1 0) a b)))
(assert (= v2 (ite (= ev2 0) a b)))
; Transitions
(assert (par2_step refA0 refB0 isDone0 dc0 valA0 valB0 doneA0 doneB0 ev1 v1
                   refA1 refB1 isDone1 dc1 valA1 valB1 doneA1 doneB1))
(assert (par2_step refA1 refB1 isDone1 dc1 valA1 valB1 doneA1 doneB1 ev2 v2
                   refA2 refB2 isDone2 dc2 valA2 valB2 doneA2 doneB2))
; Negated property: violate doneCount == 1 && doneA == a && doneB == b
(assert (not (and (= dc2 1) (= doneA2 a) (= doneB2 b))))

(echo "CHECK:par2_single_shot_exactly_once")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 2: par2_multi_shot_at_most_once
; Allow a 3-step trace where one branch fires twice and the other once.
; Property: doneCount <= 1 (negated: doneCount > 1).
; ----------------------------------------------------------------------------
(push)
(declare-const ev1 Int) (declare-const v1 Int)
(declare-const ev2 Int) (declare-const v2 Int)
(declare-const ev3 Int) (declare-const v3 Int)

(declare-const refA0 Bool) (declare-const refB0 Bool) (declare-const isDone0 Bool) (declare-const dc0 Int)
(declare-const valA0 Int)  (declare-const valB0 Int)  (declare-const doneA0 Int) (declare-const doneB0 Int)

(declare-const refA1 Bool) (declare-const refB1 Bool) (declare-const isDone1 Bool) (declare-const dc1 Int)
(declare-const valA1 Int)  (declare-const valB1 Int)  (declare-const doneA1 Int) (declare-const doneB1 Int)

(declare-const refA2 Bool) (declare-const refB2 Bool) (declare-const isDone2 Bool) (declare-const dc2 Int)
(declare-const valA2 Int)  (declare-const valB2 Int)  (declare-const doneA2 Int) (declare-const doneB2 Int)

(declare-const refA3 Bool) (declare-const refB3 Bool) (declare-const isDone3 Bool) (declare-const dc3 Int)
(declare-const valA3 Int)  (declare-const valB3 Int)  (declare-const doneA3 Int) (declare-const doneB3 Int)

; Initial state
(assert (and (not refA0) (not refB0) (not isDone0) (= dc0 0)))
; One branch fires twice, the other fires once
(assert (or (= (+ ev1 ev2 ev3) 1) (= (+ ev1 ev2 ev3) 2)))
; Transitions
(assert (par2_step refA0 refB0 isDone0 dc0 valA0 valB0 doneA0 doneB0 ev1 v1
                   refA1 refB1 isDone1 dc1 valA1 valB1 doneA1 doneB1))
(assert (par2_step refA1 refB1 isDone1 dc1 valA1 valB1 doneA1 doneB1 ev2 v2
                   refA2 refB2 isDone2 dc2 valA2 valB2 doneA2 doneB2))
(assert (par2_step refA2 refB2 isDone2 dc2 valA2 valB2 doneA2 doneB2 ev3 v3
                   refA3 refB3 isDone3 dc3 valA3 valB3 doneA3 doneB3))
; Negated property: doneCount > 1
(assert (> dc3 1))

(echo "CHECK:par2_multi_shot_at_most_once")
(check-sat)
(pop)

; ============================================================================
; Model 2: unsafeRunAsyncPar3 (src/Relude_IO.res:441-483)
;
; State: (refA, refB, refC, isDone, doneCount, valA, valB, valC, doneA, doneB, doneC)
; Event ev in {0 (A), 1 (B), 2 (C)} with integer payload v:
;   If isDone: no-op (state unchanged)
;   Else:
;     Step A(v): if refB && refC => isDone' = true, onDone(v, valB, valC) else refA := Some(v)
;     Step B(v): if refA && refC => isDone' = true, onDone(valA, v, valC) else refB := Some(v)
;     Step C(v): if refA && refB => isDone' = true, onDone(valA, valB, v) else refC := Some(v)
; ============================================================================

(define-fun par3_step
  ((refA Bool) (refB Bool) (refC Bool) (isDone Bool) (doneCount Int)
   (valA Int) (valB Int) (valC Int) (doneA Int) (doneB Int) (doneC Int)
   (ev Int) (v Int)
   (refA_n Bool) (refB_n Bool) (refC_n Bool) (isDone_n Bool) (doneCount_n Int)
   (valA_n Int) (valB_n Int) (valC_n Int) (doneA_n Int) (doneB_n Int) (doneC_n Int))
  Bool
  (and
    (or (= ev 0) (= ev 1) (= ev 2))
    (ite isDone
      ; isDone is true => callback ignored, state unchanged
      (and (= refA_n refA) (= refB_n refB) (= refC_n refC) (= isDone_n isDone)
           (= doneCount_n doneCount)
           (= valA_n valA) (= valB_n valB) (= valC_n valC)
           (= doneA_n doneA) (= doneB_n doneB) (= doneC_n doneC))
      (and
        (=> (= ev 0)
          (ite (and refB refC)
            (and (= refA_n refA) (= refB_n refB) (= refC_n refC) (= isDone_n true)
                 (= doneCount_n (+ doneCount 1))
                 (= valA_n valA) (= valB_n valB) (= valC_n valC)
                 (= doneA_n v) (= doneB_n valB) (= doneC_n valC))
            (and (= refA_n true) (= refB_n refB) (= refC_n refC) (= isDone_n false)
                 (= doneCount_n doneCount)
                 (= valA_n v) (= valB_n valB) (= valC_n valC)
                 (= doneA_n doneA) (= doneB_n doneB) (= doneC_n doneC))))
        (=> (= ev 1)
          (ite (and refA refC)
            (and (= refA_n refA) (= refB_n refB) (= refC_n refC) (= isDone_n true)
                 (= doneCount_n (+ doneCount 1))
                 (= valA_n valA) (= valB_n valB) (= valC_n valC)
                 (= doneA_n valA) (= doneB_n v) (= doneC_n valC))
            (and (= refA_n refA) (= refB_n true) (= refC_n refC) (= isDone_n false)
                 (= doneCount_n doneCount)
                 (= valA_n valA) (= valB_n v) (= valC_n valC)
                 (= doneA_n doneA) (= doneB_n doneB) (= doneC_n doneC))))
        (=> (= ev 2)
          (ite (and refA refB)
            (and (= refA_n refA) (= refB_n refB) (= refC_n refC) (= isDone_n true)
                 (= doneCount_n (+ doneCount 1))
                 (= valA_n valA) (= valB_n valB) (= valC_n valC)
                 (= doneA_n valA) (= doneB_n valB) (= doneC_n v))
            (and (= refA_n refA) (= refB_n refB) (= refC_n true) (= isDone_n false)
                 (= doneCount_n doneCount)
                 (= valA_n valA) (= valB_n valB) (= valC_n v)
                 (= doneA_n doneA) (= doneB_n doneB) (= doneC_n doneC))))))))

; ----------------------------------------------------------------------------
; Check 3: par3_single_shot_exactly_once
; For all 3-step traces where A, B, C each fire once (all 6 permutations)
; with arbitrary (a, b, c), onDone is called exactly once with (a, b, c).
; ----------------------------------------------------------------------------
(push)
(declare-const a Int) (declare-const b Int) (declare-const c Int)
(declare-const ev1 Int) (declare-const ev2 Int) (declare-const ev3 Int)
(declare-const v1 Int)  (declare-const v2 Int)  (declare-const v3 Int)

(declare-const refA0 Bool) (declare-const refB0 Bool) (declare-const refC0 Bool) (declare-const isDone0 Bool) (declare-const dc0 Int)
(declare-const valA0 Int)  (declare-const valB0 Int)  (declare-const valC0 Int)
(declare-const doneA0 Int) (declare-const doneB0 Int) (declare-const doneC0 Int)

(declare-const refA1 Bool) (declare-const refB1 Bool) (declare-const refC1 Bool) (declare-const isDone1 Bool) (declare-const dc1 Int)
(declare-const valA1 Int)  (declare-const valB1 Int)  (declare-const valC1 Int)
(declare-const doneA1 Int) (declare-const doneB1 Int) (declare-const doneC1 Int)

(declare-const refA2 Bool) (declare-const refB2 Bool) (declare-const refC2 Bool) (declare-const isDone2 Bool) (declare-const dc2 Int)
(declare-const valA2 Int)  (declare-const valB2 Int)  (declare-const valC2 Int)
(declare-const doneA2 Int) (declare-const doneB2 Int) (declare-const doneC2 Int)

(declare-const refA3 Bool) (declare-const refB3 Bool) (declare-const refC3 Bool) (declare-const isDone3 Bool) (declare-const dc3 Int)
(declare-const valA3 Int)  (declare-const valB3 Int)  (declare-const valC3 Int)
(declare-const doneA3 Int) (declare-const doneB3 Int) (declare-const doneC3 Int)

; Initial state
(assert (and (not refA0) (not refB0) (not refC0) (not isDone0) (= dc0 0)))
; A, B, C each fire once (all 6 permutations)
(assert (distinct ev1 ev2 ev3))
(assert (= v1 (ite (= ev1 0) a (ite (= ev1 1) b c))))
(assert (= v2 (ite (= ev2 0) a (ite (= ev2 1) b c))))
(assert (= v3 (ite (= ev3 0) a (ite (= ev3 1) b c))))
; Transitions
(assert (par3_step refA0 refB0 refC0 isDone0 dc0 valA0 valB0 valC0 doneA0 doneB0 doneC0 ev1 v1
                   refA1 refB1 refC1 isDone1 dc1 valA1 valB1 valC1 doneA1 doneB1 doneC1))
(assert (par3_step refA1 refB1 refC1 isDone1 dc1 valA1 valB1 valC1 doneA1 doneB1 doneC1 ev2 v2
                   refA2 refB2 refC2 isDone2 dc2 valA2 valB2 valC2 doneA2 doneB2 doneC2))
(assert (par3_step refA2 refB2 refC2 isDone2 dc2 valA2 valB2 valC2 doneA2 doneB2 doneC2 ev3 v3
                   refA3 refB3 refC3 isDone3 dc3 valA3 valB3 valC3 doneA3 doneB3 doneC3))
; Negated property: violate doneCount == 1 && doneA == a && doneB == b && doneC == c
(assert (not (and (= dc3 1) (= doneA3 a) (= doneB3 b) (= doneC3 c))))

(echo "CHECK:par3_single_shot_exactly_once")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 4: par3_multi_shot_at_most_once
; Allow a 4-step trace where one branch fires twice and the other two once.
; Property: doneCount <= 1 (negated: doneCount > 1).
; ----------------------------------------------------------------------------
(push)
(declare-const ev1 Int) (declare-const v1 Int)
(declare-const ev2 Int) (declare-const v2 Int)
(declare-const ev3 Int) (declare-const v3 Int)
(declare-const ev4 Int) (declare-const v4 Int)

(declare-const refA0 Bool) (declare-const refB0 Bool) (declare-const refC0 Bool) (declare-const isDone0 Bool) (declare-const dc0 Int)
(declare-const valA0 Int)  (declare-const valB0 Int)  (declare-const valC0 Int)
(declare-const doneA0 Int) (declare-const doneB0 Int) (declare-const doneC0 Int)

(declare-const refA1 Bool) (declare-const refB1 Bool) (declare-const refC1 Bool) (declare-const isDone1 Bool) (declare-const dc1 Int)
(declare-const valA1 Int)  (declare-const valB1 Int)  (declare-const valC1 Int)
(declare-const doneA1 Int) (declare-const doneB1 Int) (declare-const doneC1 Int)

(declare-const refA2 Bool) (declare-const refB2 Bool) (declare-const refC2 Bool) (declare-const isDone2 Bool) (declare-const dc2 Int)
(declare-const valA2 Int)  (declare-const valB2 Int)  (declare-const valC2 Int)
(declare-const doneA2 Int) (declare-const doneB2 Int) (declare-const doneC2 Int)

(declare-const refA3 Bool) (declare-const refB3 Bool) (declare-const refC3 Bool) (declare-const isDone3 Bool) (declare-const dc3 Int)
(declare-const valA3 Int)  (declare-const valB3 Int)  (declare-const valC3 Int)
(declare-const doneA3 Int) (declare-const doneB3 Int) (declare-const doneC3 Int)

(declare-const refA4 Bool) (declare-const refB4 Bool) (declare-const refC4 Bool) (declare-const isDone4 Bool) (declare-const dc4 Int)
(declare-const valA4 Int)  (declare-const valB4 Int)  (declare-const valC4 Int)
(declare-const doneA4 Int) (declare-const doneB4 Int) (declare-const doneC4 Int)

; Initial state
(assert (and (not refA0) (not refB0) (not refC0) (not isDone0) (= dc0 0)))
; Each of A (0), B (1), C (2) fires at least once (so one fires twice in 4 steps)
(assert (or (= ev1 0) (= ev2 0) (= ev3 0) (= ev4 0)))
(assert (or (= ev1 1) (= ev2 1) (= ev3 1) (= ev4 1)))
(assert (or (= ev1 2) (= ev2 2) (= ev3 2) (= ev4 2)))
; Transitions
(assert (par3_step refA0 refB0 refC0 isDone0 dc0 valA0 valB0 valC0 doneA0 doneB0 doneC0 ev1 v1
                   refA1 refB1 refC1 isDone1 dc1 valA1 valB1 valC1 doneA1 doneB1 doneC1))
(assert (par3_step refA1 refB1 refC1 isDone1 dc1 valA1 valB1 valC1 doneA1 doneB1 doneC1 ev2 v2
                   refA2 refB2 refC2 isDone2 dc2 valA2 valB2 valC2 doneA2 doneB2 doneC2))
(assert (par3_step refA2 refB2 refC2 isDone2 dc2 valA2 valB2 valC2 doneA2 doneB2 doneC2 ev3 v3
                   refA3 refB3 refC3 isDone3 dc3 valA3 valB3 valC3 doneA3 doneB3 doneC3))
(assert (par3_step refA3 refB3 refC3 isDone3 dc3 valA3 valB3 valC3 doneA3 doneB3 doneC3 ev4 v4
                   refA4 refB4 refC4 isDone4 dc4 valA4 valB4 valC4 doneA4 doneB4 doneC4))
; Negated property: doneCount > 1
(assert (> dc4 1))

(echo "CHECK:par3_multi_shot_at_most_once")
(check-sat)
(pop)
