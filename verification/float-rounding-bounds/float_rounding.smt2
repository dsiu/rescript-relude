; Formal SMT-LIB2 model of Relude_Float bounds, fractionalPart, and round
; Source: src/Relude_Float.res:90-96,197-225 (sync commit 615a32d)
; Compiled JS: src/Relude_Float.res.mjs:47-49,124-151
;
; Run with: z3 -smt2 verification/float-rounding-bounds/float_rounding.smt2
;
; Logic: QF_FP over IEEE-754 binary64 (Float64 = (_ FloatingPoint 11 53)).
; Uses `(check-sat-using qffp)` inside `(push)`/`(pop)` scopes so Z3 invokes
; its dedicated bit-blasting QF_FP solver instead of the slower incremental solver.
; Each check asserts the NEGATION of the desired property:
;   unsat => property PROVED for all IEEE-754 Float64 values in scope
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_FP)

; ============================================================================
; IEEE-754 Float64 constants & helpers
; ============================================================================

(define-fun FP_ZERO () Float64 (_ +zero 11 53))
(define-fun FP_NEG_ZERO () Float64 (_ -zero 11 53))
(define-fun FP_HALF () Float64 (fp #b0 #b01111111110 #x0000000000000)) ; 0.5
(define-fun FP_ONE  () Float64 (fp #b0 #b01111111111 #x0000000000000)) ; 1.0

; Number.MAX_VALUE = (2 - 2^-52) * 2^1023 ~= 1.7976931348623157e+308
(define-fun NUMBER_MAX_VALUE () Float64 (fp #b0 #b11111111110 #xfffffffffffff))

(define-fun is_finite ((x Float64)) Bool
  (and (not (fp.isNaN x)) (not (fp.isInfinite x))))

(define-fun is_integral ((x Float64)) Bool
  (and (is_finite x) (fp.eq x (fp.roundToIntegral RTZ x))))

; ============================================================================
; Modeled implementation from src/Relude_Float.res:90-96,197-225
;   let top: float = Float.Constants.maxValue         ; Number.MAX_VALUE
;   let bottom: float = -.Float.Constants.maxValue    ; -Number.MAX_VALUE
;   let fractionalPart = v => {
;     let absV = abs(v)
;     absV -. Math.floor(absV)
;   }
;   let floor = Math.floor                            ; fp.roundToIntegral RTN
;   let ceil = Math.ceil                              ; fp.roundToIntegral RTP
;   let round = Math.round                            ; nearest integer, ties -> +Infinity
; ============================================================================

(define-fun relude_top () Float64 NUMBER_MAX_VALUE)
(define-fun relude_bottom () Float64 (fp.neg NUMBER_MAX_VALUE))

(define-fun relude_fractional_part ((v Float64)) Float64
  (let ((abs_v (fp.abs v)))
    (fp.sub RNE abs_v (fp.roundToIntegral RTN abs_v))))

(define-fun relude_floor ((v Float64)) Float64
  (fp.roundToIntegral RTN v))

(define-fun relude_ceil ((v Float64)) Float64
  (fp.roundToIntegral RTP v))

; Exact ECMAScript Math.round(v) over IEEE-754 binary64 (ties toward +Infinity):
; - For v >= 0 (and non-finite / +-0), IEEE-754 RNA (round to nearest, ties away
;   from zero) already breaks half ties toward +Infinity.
; - For v < 0, RNA differs from Math.round only on exact negative half-integers
;   where v - RNA(v) == 0.5 (exact by Sterbenz's lemma), in which case Math.round
;   returns ceil(v) (or -0.0 when v == -0.5).
(define-fun relude_round ((v Float64)) Float64
  (let ((rna (fp.roundToIntegral RNA v)))
    (ite (and (fp.lt v FP_ZERO) (fp.eq (fp.sub RNE v rna) FP_HALF))
      (let ((ce (relude_ceil v)))
        (ite (fp.eq ce FP_ZERO) FP_NEG_ZERO ce))
      rna)))

; ============================================================================
; Check 1: bottom_is_minimum_finite
; Property: For all finite Float64 x, relude_bottom <= x.
; ============================================================================
(push)
(declare-const x Float64)
(assert (is_finite x))
; Negation: exists finite x such that !(relude_bottom <= x)
(assert (not (fp.leq relude_bottom x)))
(echo "CHECK:bottom_is_minimum_finite")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 2: top_is_maximum_finite
; Property: For all finite Float64 x, x <= relude_top.
; ============================================================================
(push)
(declare-const x Float64)
(assert (is_finite x))
; Negation: exists finite x such that !(x <= relude_top)
(assert (not (fp.leq x relude_top)))
(echo "CHECK:top_is_maximum_finite")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 3: fractional_part_in_unit_interval
; Property: For all finite Float64 v, 0.0 <= fractionalPart(v) < 1.0.
; ============================================================================
(push)
(declare-const v Float64)
(assert (is_finite v))
(define-fun fp_v () Float64 (relude_fractional_part v))
; Negation: fp_v is non-finite, < 0.0, or >= 1.0
(assert (not (and (is_finite fp_v) (fp.geq fp_v FP_ZERO) (fp.lt fp_v FP_ONE))))
(echo "CHECK:fractional_part_in_unit_interval")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 4: round_nearest_integer
; Property: For all finite Float64 v,
;   round(v) is a finite integer float and |round(v) - v| <= 0.5.
; ============================================================================
(push)
(declare-const v Float64)
(assert (is_finite v))
(define-fun r_v () Float64 (relude_round v))
; Negation: r_v is not an integral float OR |r_v - v| > 0.5
(assert
  (not
    (and
      (is_integral r_v)
      (fp.leq (fp.abs (fp.sub RNE r_v v)) FP_HALF))))
(echo "CHECK:round_nearest_integer")
(check-sat-using qffp)
(pop)
