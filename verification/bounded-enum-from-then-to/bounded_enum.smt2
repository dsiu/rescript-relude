; Formal SMT-LIB2 model of Relude_Extensions_BoundedEnum.fromThenToAsList
; Source: src/extensions/Relude_Extensions_BoundedEnum.res:12-37 (sync commit 2031186)
; Compiled JS: src/extensions/Relude_Extensions_BoundedEnum.res.mjs:26-51
;
; Run with: z3 -smt2 verification/bounded-enum-from-then-to/bounded_enum.smt2
;
; Logic: QF_BV over 32-bit signed bitvectors (_ BitVec 32), matching ReScript's
; 32-bit signed `int` arithmetic (`| 0` in JS: bvsub / bvadd), widened to 64-bit
; signed bitvectors via sign_extend for exact mathematical distance & overflow checks.
;
; Each check asserts the NEGATION of the desired safety/termination property:
;   unsat => property PROVED for all 32-bit signed domains [lo, hi] and inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_BV)

; ============================================================================
; Helpers: 32-bit domain bounds & 64-bit exact mathematical arithmetic
; ============================================================================

(define-fun in_bounds ((x (_ BitVec 32)) (lo (_ BitVec 32)) (hi (_ BitVec 32))) Bool
  (and (bvsle lo x) (bvsle x hi)))

(define-fun se64 ((x (_ BitVec 32))) (_ BitVec 64)
  ((_ sign_extend 32) x))

(define-fun abs64 ((x (_ BitVec 64))) (_ BitVec 64)
  (ite (bvslt x #x0000000000000000) (bvneg x) x))

(define-fun dist64 ((a (_ BitVec 32)) (b (_ BitVec 32))) (_ BitVec 64)
  (abs64 (bvsub (se64 a) (se64 b))))

; ============================================================================
; Modeled current implementation of fromThenToAsList
; (src/extensions/Relude_Extensions_BoundedEnum.res:17-36):
;   let stepInt = nextInt - startInt           ; 32-bit signed bvsub
;   let nextInt' = currentInt + stepInt        ; 32-bit signed bvadd
;   Loop stops ONLY when:
;     1. E.compare(current, finish) == #equal_to   (currentInt == finishInt)
;     2. E.toEnum(nextInt') == None                (nextInt' < lo || nextInt' > hi)
; ============================================================================

(define-fun step_int ((startInt (_ BitVec 32)) (nextInt (_ BitVec 32))) (_ BitVec 32)
  (bvsub nextInt startInt))

(define-fun next_step ((currentInt (_ BitVec 32)) (stepInt (_ BitVec 32))) (_ BitVec 32)
  (bvadd currentInt stepInt))

(define-fun loop_continues
  ((lo (_ BitVec 32)) (hi (_ BitVec 32))
   (startInt (_ BitVec 32)) (nextInt (_ BitVec 32)) (finishInt (_ BitVec 32))
   (currentInt (_ BitVec 32)))
  Bool
  (let ((stepInt (step_int startInt nextInt)))
    (let ((nextInt_p (next_step currentInt stepInt)))
      (and
        (not (= currentInt finishInt))
        (in_bounds nextInt_p lo hi)))))

; ============================================================================
; Check 1: termination_ranking
; Property: Whenever the loop does NOT stop at `current`, the exact distance
;   |finishInt - currentInt| must strictly decrease:
;   |finishInt - nextInt'| < |finishInt - currentInt|.
; ============================================================================
(push)
(declare-const lo (_ BitVec 32))
(declare-const hi (_ BitVec 32))
(declare-const startInt (_ BitVec 32))
(declare-const nextInt (_ BitVec 32))
(declare-const finishInt (_ BitVec 32))
(declare-const currentInt (_ BitVec 32))

(assert (bvsle lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_1 () (_ BitVec 32)
  (next_step currentInt (step_int startInt nextInt)))

; Negation of strict decrease in distance to finishInt:
(assert (not (bvslt (dist64 finishInt nextInt_p_1) (dist64 finishInt currentInt))))

(echo "CHECK:termination_ranking")
(check-sat)
(pop)

; ============================================================================
; Check 2: no_boundary_overshoot
; Property:
;   - When start < finish and current < finish, if the loop steps to nextInt'
;     inside [lo, hi], then nextInt' <= finish.
;   - Symmetrically, when start > finish and current > finish, if the loop
;     steps to nextInt' inside [lo, hi], then nextInt' >= finish.
; ============================================================================
(push)
(declare-const lo (_ BitVec 32))
(declare-const hi (_ BitVec 32))
(declare-const startInt (_ BitVec 32))
(declare-const nextInt (_ BitVec 32))
(declare-const finishInt (_ BitVec 32))
(declare-const currentInt (_ BitVec 32))

(assert (bvsle lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_2 () (_ BitVec 32)
  (next_step currentInt (step_int startInt nextInt)))

; Negation of no-overshoot property:
(assert
  (or
    (and (bvslt startInt finishInt) (bvslt currentInt finishInt) (bvsgt nextInt_p_2 finishInt))
    (and (bvsgt startInt finishInt) (bvsgt currentInt finishInt) (bvslt nextInt_p_2 finishInt))))

(echo "CHECK:no_boundary_overshoot")
(check-sat)
(pop)

; ============================================================================
; Check 3: direction_guard
; Property:
;   When start < finish and next <= start (or start > finish and next >= start),
;   the loop must NOT step away from (or stall short of) finish.
; ============================================================================
(push)
(declare-const lo (_ BitVec 32))
(declare-const hi (_ BitVec 32))
(declare-const startInt (_ BitVec 32))
(declare-const nextInt (_ BitVec 32))
(declare-const finishInt (_ BitVec 32))

(assert (bvsle lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))

(assert
  (or
    (and (bvslt startInt finishInt) (bvsle nextInt startInt))
    (and (bvsgt startInt finishInt) (bvsge nextInt startInt))))

; Negation: the loop still continues from current = startInt
(assert (loop_continues lo hi startInt nextInt finishInt startInt))

(echo "CHECK:direction_guard")
(check-sat)
(pop)

; ============================================================================
; Check 4: no_32bit_overflow
; Property:
;   Over the full 32-bit signed domain [lo, hi], even for valid-direction
;   inputs (start < next <= finish with start <= current < finish, or
;   finish <= next < start with finish < current <= start), whenever the loop
;   continues to nextInt', 32-bit signed arithmetic (stepInt = next - start,
;   nextInt' = current + stepInt) must NOT overflow/wrap to the wrong side
;   of current/finish.
; ============================================================================
(push)
(declare-const lo (_ BitVec 32))
(declare-const hi (_ BitVec 32))
(declare-const startInt (_ BitVec 32))
(declare-const nextInt (_ BitVec 32))
(declare-const finishInt (_ BitVec 32))
(declare-const currentInt (_ BitVec 32))

(assert (bvsle lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert
  (or
    (and (bvslt startInt nextInt) (bvsle nextInt finishInt)
         (bvsle startInt currentInt) (bvslt currentInt finishInt))
    (and (bvsgt startInt nextInt) (bvsge nextInt finishInt)
         (bvsge startInt currentInt) (bvsgt currentInt finishInt))))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_4 () (_ BitVec 32)
  (next_step currentInt (step_int startInt nextInt)))

(define-fun exact_next_64 () (_ BitVec 64)
  (bvadd (se64 currentInt) (bvsub (se64 nextInt) (se64 startInt))))

; Negation: 32-bit wrapped result differs from exact mathematical next value
; OR wraps to the wrong side of currentInt
(assert
  (or
    (not (= (se64 nextInt_p_4) exact_next_64))
    (and (bvslt startInt finishInt) (bvsle nextInt_p_4 currentInt))
    (and (bvsgt startInt finishInt) (bvsge nextInt_p_4 currentInt))))

(echo "CHECK:no_32bit_overflow")
(check-sat)
(pop)
