; Formal SMT-LIB2 model of Relude_Extensions_BoundedEnum.fromThenToAsList
; Source: src/extensions/Relude_Extensions_BoundedEnum.res:12-44 (sync commit 801f513)
; Compiled JS: src/extensions/Relude_Extensions_BoundedEnum.res.mjs:26-77
;
; Run with: z3 -smt2 verification/bounded-enum-from-then-to/bounded_enum.smt2
;
; Logic: QF_LIA over Int constrained to 32-bit signed integers [-2147483648, 2147483647].
; ReScript's `Float.fromInt`, `stepFloat`, and `nextFloat` use IEEE 754 binary64,
; which is exact for all 32-bit signed integers and their sums/differences (53-bit
; significand > 34-bit range of current + (next - start)). `Int.fromFloat` (`| 0`
; in JS) is modeled via exact 32-bit two's-complement wraparound over that range.
;
; Each check asserts the NEGATION of the desired safety/termination property:
;   unsat => property PROVED for all 32-bit signed domains [lo, hi] and inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Helpers: 32-bit signed bounds & exact mathematical distance
; ============================================================================

(define-fun INT32_MIN () Int (- 2147483648))
(define-fun INT32_MAX () Int 2147483647)
(define-fun TWO_POW_32 () Int 4294967296)

(define-fun is_int32 ((x Int)) Bool
  (and (<= INT32_MIN x) (<= x INT32_MAX)))

(define-fun in_bounds ((x Int) (lo Int) (hi Int)) Bool
  (and (<= lo x) (<= x hi)))

(define-fun abs_int ((x Int)) Int
  (ite (< x 0) (- x) x))

(define-fun dist ((a Int) (b Int)) Int
  (abs_int (- a b)))

; ============================================================================
; Modeled implementation of fromThenToAsList
; (src/extensions/Relude_Extensions_BoundedEnum.res:17-44):
;   switch (E.compare(start, finish), E.compare(next, start)) {
;   | (#equal_to, _) => list{start}
;   | (#less_than, #greater_than) => run(nextFloat => nextFloat <= finishFloat)
;   | (#greater_than, #less_than) => run(nextFloat => nextFloat >= finishFloat)
;   | (#less_than, #less_than | #equal_to)
;   | (#greater_than, #greater_than | #equal_to) => list{}
;   }
;   Under the assumption that E.compare agrees with integer ordering on E.fromEnum:
;     let stepFloat = Float.fromInt(nextInt) -. Float.fromInt(startInt)
;     let finishFloat = Float.fromInt(finishInt)
;     let nextFloat = currentFloat +. stepFloat
;     let withinBounds = isForward ? nextFloat <= finishFloat : nextFloat >= finishFloat
;     Loop continues ONLY when:
;       1. startInt != finishInt
;       2. validDirection ((startInt < finishInt && nextInt > startInt) || (startInt > finishInt && nextInt < startInt))
;       3. withinBounds
;       4. E.toEnum(Int.fromFloat(nextFloat)) == Some(...)
; ============================================================================

(define-fun is_forward ((startInt Int) (finishInt Int)) Bool
  (< startInt finishInt))

(define-fun valid_direction ((startInt Int) (nextInt Int) (finishInt Int)) Bool
  (ite (is_forward startInt finishInt)
    (> nextInt startInt)
    (< nextInt startInt)))

(define-fun step_float ((startInt Int) (nextInt Int)) Int
  (- nextInt startInt))

(define-fun next_float ((currentInt Int) (stepFloat Int)) Int
  (+ currentInt stepFloat))

; Exact JS `| 0` (Int.fromFloat) for any x in [-3*2^31 + 1, 3*2^31 - 2]
(define-fun int_from_float ((x Int)) Int
  (ite (> x INT32_MAX) (- x TWO_POW_32)
    (ite (< x INT32_MIN) (+ x TWO_POW_32) x)))

(define-fun within_bounds ((startInt Int) (finishInt Int) (nextFloat Int)) Bool
  (ite (is_forward startInt finishInt)
    (<= nextFloat finishInt)
    (>= nextFloat finishInt)))

(define-fun next_step ((currentInt Int) (startInt Int) (nextInt Int)) Int
  (int_from_float (next_float currentInt (step_float startInt nextInt))))

(define-fun loop_continues
  ((lo Int) (hi Int)
   (startInt Int) (nextInt Int) (finishInt Int)
   (currentInt Int))
  Bool
  (let ((stepFloat (step_float startInt nextInt)))
    (let ((nextFloat (next_float currentInt stepFloat)))
      (and
        (not (= startInt finishInt))
        (valid_direction startInt nextInt finishInt)
        (within_bounds startInt finishInt nextFloat)
        (in_bounds (int_from_float nextFloat) lo hi)))))

; ============================================================================
; Check 1: termination_ranking
; Property: Whenever the loop does NOT stop at `current`, the exact distance
;   |finishInt - currentInt| must strictly decrease:
;   |finishInt - nextInt'| < |finishInt - currentInt|.
; ============================================================================
(push)
(declare-const lo Int)
(declare-const hi Int)
(declare-const startInt Int)
(declare-const nextInt Int)
(declare-const finishInt Int)
(declare-const currentInt Int)

(assert (is_int32 lo))
(assert (is_int32 hi))
(assert (<= lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_1 () Int
  (next_step currentInt startInt nextInt))

; Negation of strict decrease in distance to finishInt:
(assert (not (< (dist finishInt nextInt_p_1) (dist finishInt currentInt))))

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
(declare-const lo Int)
(declare-const hi Int)
(declare-const startInt Int)
(declare-const nextInt Int)
(declare-const finishInt Int)
(declare-const currentInt Int)

(assert (is_int32 lo))
(assert (is_int32 hi))
(assert (<= lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_2 () Int
  (next_step currentInt startInt nextInt))

; Negation of no-overshoot property:
(assert
  (or
    (and (< startInt finishInt) (< currentInt finishInt) (> nextInt_p_2 finishInt))
    (and (> startInt finishInt) (> currentInt finishInt) (< nextInt_p_2 finishInt))))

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
(declare-const lo Int)
(declare-const hi Int)
(declare-const startInt Int)
(declare-const nextInt Int)
(declare-const finishInt Int)

(assert (is_int32 lo))
(assert (is_int32 hi))
(assert (<= lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))

(assert
  (or
    (and (< startInt finishInt) (<= nextInt startInt))
    (and (> startInt finishInt) (>= nextInt startInt))))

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
;   continues to nextInt', the computed nextInt' must NOT overflow/wrap away
;   from exact mathematical current + (next - start) or to the wrong side
;   of current/finish.
; ============================================================================
(push)
(declare-const lo Int)
(declare-const hi Int)
(declare-const startInt Int)
(declare-const nextInt Int)
(declare-const finishInt Int)
(declare-const currentInt Int)

(assert (is_int32 lo))
(assert (is_int32 hi))
(assert (<= lo hi))
(assert (in_bounds startInt lo hi))
(assert (in_bounds nextInt lo hi))
(assert (in_bounds finishInt lo hi))
(assert (in_bounds currentInt lo hi))

(assert
  (or
    (and (< startInt nextInt) (<= nextInt finishInt)
         (<= startInt currentInt) (< currentInt finishInt))
    (and (> startInt nextInt) (>= nextInt finishInt)
         (>= startInt currentInt) (> currentInt finishInt))))

(assert (loop_continues lo hi startInt nextInt finishInt currentInt))

(define-fun nextInt_p_4 () Int
  (next_step currentInt startInt nextInt))

(define-fun exact_next () Int
  (+ currentInt (- nextInt startInt)))

; Negation: 32-bit result differs from exact mathematical next value
; OR wraps to the wrong side of currentInt
(assert
  (or
    (not (= nextInt_p_4 exact_next))
    (and (< startInt finishInt) (<= nextInt_p_4 currentInt))
    (and (> startInt finishInt) (>= nextInt_p_4 currentInt))))

(echo "CHECK:no_32bit_overflow")
(check-sat)
(pop)
