; Formal SMT-LIB2 model of Relude_Float.toPrecision (pre-fix baseline)
; Source: src/Relude_Float.res:241-245 (baseline commit 1a42d09)
; Compiled JS: src/Relude_Float.res.mjs:153-157
;
; Run with: z3 -smt2 verification/float-to-precision-overflow/model.smt2
;
; Logic: QF_FP over IEEE-754 binary64 (Float64 = (_ FloatingPoint 11 53)).
; Uses `(check-sat-using qffp)` inside `(push)`/`(pop)` scopes for fast,
; version-portable bit-blasting (compatible with Z3 4.8.12 and Z3 5.5.0).
; Each check asserts the NEGATION of the desired property:
;   unsat => property PROVED for all IEEE-754 Float64 values in scope
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_FP)

; ============================================================================
; IEEE-754 Float64 constants & helpers
; ============================================================================

(define-fun FP_ZERO () Float64 (_ +zero 11 53))
(define-fun FP_NEG_ZERO () Float64 (_ -zero 11 53))
(define-fun FP_POS_INF () Float64 (_ +oo 11 53))
(define-fun FP_NEG_INF () Float64 (_ -oo 11 53))
(define-fun FP_NAN () Float64 (_ NaN 11 53))

(define-fun FP_100 () Float64 (fp #b0 #b10000000101 #x9000000000000))      ; 100.0 = 10^2
(define-fun FP_1E_M6 () Float64 (fp #b0 #b01111101011 #x0c6f7a0b5ed8d))    ; 1e-6  = 10^-6

(define-fun is_finite ((x Float64)) Bool
  (and (not (fp.isNaN x)) (not (fp.isInfinite x))))

; ============================================================================
; Baseline implementation from src/Relude_Float.res:241-245
;   let toPrecision = (~decimals, num) => {
;     let pow = Math.pow(10.0, ~exp=fromInt(decimals))
;     let multiplied = num >= 0.0 ? floor(pow *. num) : ceil(pow *. num)
;     multiplied /. pow
;   }
; ============================================================================

(define-fun relude_to_precision_with_pow ((pow Float64) (num Float64)) Float64
  (let ((prod (fp.mul RNE pow num)))
    (let ((multiplied
            (ite (fp.geq num FP_ZERO)
              (fp.roundToIntegral RTN prod)
              (fp.roundToIntegral RTP prod))))
      (fp.div RNE multiplied pow))))

; Instantiations for key decimal scales:
;   decimals = 309  => Math.pow(10.0, 309)  = +Infinity
;   decimals = -324 => Math.pow(10.0, -324) = +0.0
;   decimals = 2    => Math.pow(10.0, 2)    = 100.0
;   decimals = -6   => Math.pow(10.0, -6)   = 1e-6
(define-fun to_prec_d309  ((num Float64)) Float64 (relude_to_precision_with_pow FP_POS_INF num))
(define-fun to_prec_dm324 ((num Float64)) Float64 (relude_to_precision_with_pow FP_ZERO num))
(define-fun to_prec_d2    ((num Float64)) Float64 (relude_to_precision_with_pow FP_100 num))
(define-fun to_prec_dm6   ((num Float64)) Float64 (relude_to_precision_with_pow FP_1E_M6 num))

; ============================================================================
; Check 1: pow_overflow_returns_finite
; Property: For all finite Float64 num, toPrecision(~decimals=309, num) is finite.
; ============================================================================
(push)
(declare-const num Float64)
(assert (is_finite num))
(assert (not (is_finite (to_prec_d309 num))))
(echo "CHECK:pow_overflow_returns_finite")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 2: pow_underflow_returns_zero
; Property: For all finite Float64 num, toPrecision(~decimals=-324, num) is
;           finite and equals 0.0 (either +0.0 or -0.0).
; ============================================================================
(push)
(declare-const num Float64)
(assert (is_finite num))
(define-fun r () Float64 (to_prec_dm324 num))
(assert (not (and (is_finite r) (fp.eq r FP_ZERO))))
(echo "CHECK:pow_underflow_returns_zero")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 3: product_overflow_returns_finite
; Property: For all finite Float64 num, toPrecision(~decimals=2, num) is finite.
; ============================================================================
(push)
(declare-const num Float64)
(assert (is_finite num))
(assert (not (is_finite (to_prec_d2 num))))
(echo "CHECK:product_overflow_returns_finite")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 4: negative_decimals_finite
; Property: For all finite Float64 num, toPrecision(~decimals=-6, num) is finite.
; ============================================================================
(push)
(declare-const num Float64)
(assert (is_finite num))
(assert (not (is_finite (to_prec_dm6 num))))
(echo "CHECK:negative_decimals_finite")
(check-sat-using qffp)
(pop)

; ============================================================================
; Check 5: nonfinite_and_zero_preserved
; Property: NaN -> NaN, +Infinity -> +Infinity, -Infinity -> -Infinity,
;           +0.0 -> +0.0, -0.0 -> -0.0 at both decimals=309 and decimals=-324.
; ============================================================================
(push)
(assert
  (not
    (and
      (fp.isNaN (to_prec_d309 FP_NAN))
      (fp.isNaN (to_prec_dm324 FP_NAN))
      (and (fp.isInfinite (to_prec_d309 FP_POS_INF)) (fp.isPositive (to_prec_d309 FP_POS_INF)))
      (and (fp.isInfinite (to_prec_dm324 FP_POS_INF)) (fp.isPositive (to_prec_dm324 FP_POS_INF)))
      (and (fp.isInfinite (to_prec_d309 FP_NEG_INF)) (fp.isNegative (to_prec_d309 FP_NEG_INF)))
      (and (fp.isInfinite (to_prec_dm324 FP_NEG_INF)) (fp.isNegative (to_prec_dm324 FP_NEG_INF)))
      (and (fp.isZero (to_prec_d309 FP_ZERO)) (fp.isPositive (to_prec_d309 FP_ZERO)))
      (and (fp.isZero (to_prec_dm324 FP_ZERO)) (fp.isPositive (to_prec_dm324 FP_ZERO)))
      (and (fp.isZero (to_prec_d309 FP_NEG_ZERO)) (fp.isNegative (to_prec_d309 FP_NEG_ZERO)))
      (and (fp.isZero (to_prec_dm324 FP_NEG_ZERO)) (fp.isNegative (to_prec_dm324 FP_NEG_ZERO))))))
(echo "CHECK:nonfinite_and_zero_preserved")
(check-sat-using qffp)
(pop)
