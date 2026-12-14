; Formal SMT-LIB2 model of Relude_Float.toPrecision (post-fix)
; Source: src/Relude_Float.res:241-287 (sync commit f8dc99c)
; Compiled JS: src/Relude_Float.res.mjs:153-196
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
(define-fun FP_1E6 () Float64 (fp #b0 #b10000010010 #xe848000000000))      ; 1e6   = 10^6
(define-fun FP_1E162 () Float64 (fp #b0 #b11000011001 #x1c835bd3f7d78))    ; 1e162 = 10^162
(define-fun FP_1E147 () Float64 (fp #b0 #b10111100111 #x405552d60dbd6))    ; 1e147 = 10^147
(define-fun FP_2_52 () Float64 (fp #b0 #b10000110011 #x0000000000000))     ; 4503599627370496.0 = 2^52

(define-fun is_finite ((x Float64)) Bool
  (and (not (fp.isNaN x)) (not (fp.isInfinite x))))

; ============================================================================
; Modeled implementation from src/Relude_Float.res:241-287 (commit f8dc99c)
;   - Non-finite or == 0.0: returns num unchanged
;   - d == 0: Math.trunc(num) = fp.roundToIntegral RTZ num
;   - 1 <= d <= 308: factor = 10^d; if !isFinite(num*factor) || |num*factor| >= 2^52 then num else trunc(num*factor)/factor
;   - 309 <= d <= 324: two-step factor1=10^162, factor2=10^(d-162); same guard, else trunc(scaled)/factor2/factor1
;   - d > 324: returns num
;   - d <= -309: num >= 0.0 ? +0.0 : -0.0
;   - -308 <= d <= -1: scale = 10^(-d); scaled = num/scale; if |scaled| >= 2^52 then num else trunc(scaled)*scale
; ============================================================================

; decimals = 309 (309 <= d <= 324 two-step scaling: 10^162 * 10^147)
(define-fun to_prec_d309 ((num Float64)) Float64
  (ite (or (not (is_finite num)) (fp.eq num FP_ZERO))
    num
    (let ((scaled (fp.mul RNE (fp.mul RNE num FP_1E162) FP_1E147)))
      (ite (or (not (is_finite scaled)) (fp.geq (fp.abs scaled) FP_2_52))
        num
        (fp.div RNE (fp.div RNE (fp.roundToIntegral RTZ scaled) FP_1E147) FP_1E162)))))

; decimals = -324 (d <= -309)
(define-fun to_prec_dm324 ((num Float64)) Float64
  (ite (or (not (is_finite num)) (fp.eq num FP_ZERO))
    num
    (ite (fp.geq num FP_ZERO) FP_ZERO FP_NEG_ZERO)))

; decimals = 2 (1 <= d <= 308, factor = 100.0)
(define-fun to_prec_d2 ((num Float64)) Float64
  (ite (or (not (is_finite num)) (fp.eq num FP_ZERO))
    num
    (let ((scaled (fp.mul RNE num FP_100)))
      (ite (or (not (is_finite scaled)) (fp.geq (fp.abs scaled) FP_2_52))
        num
        (fp.div RNE (fp.roundToIntegral RTZ scaled) FP_100)))))

; decimals = -6 (-308 <= d <= -1, scale = 1e6)
(define-fun to_prec_dm6 ((num Float64)) Float64
  (ite (or (not (is_finite num)) (fp.eq num FP_ZERO))
    num
    (let ((scaled (fp.div RNE num FP_1E6)))
      (ite (fp.geq (fp.abs scaled) FP_2_52)
        num
        (fp.mul RNE (fp.roundToIntegral RTZ scaled) FP_1E6)))))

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
