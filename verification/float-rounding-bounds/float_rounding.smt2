; Formal SMT-LIB2 model of Relude_Float bounds, fractionalPart, and round
; Source: src/Relude_Float.res:90-96,197-225 (sync commit f8f485f)
; Compiled JS: src/Relude_Float.res.mjs:47-49,124-155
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
(define-fun FP_HALF () Float64 (fp #b0 #b01111111110 #x0000000000000)) ; 0.5
(define-fun FP_ONE  () Float64 (fp #b0 #b01111111111 #x0000000000000)) ; 1.0

; Number.MAX_VALUE = (2 - 2^-52) * 2^1023 ~= 1.7976931348623157e+308
(define-fun NUMBER_MAX_VALUE () Float64 (fp #b0 #b11111111110 #xfffffffffffff))
; Number.MIN_VALUE = 2^-1074 ~= 5e-324 (smallest positive subnormal)
(define-fun NUMBER_MIN_VALUE () Float64 (fp #b0 #b00000000000 #x0000000000001))

; 32-bit signed integer range boundaries (exact in IEEE-754 binary64)
(define-fun INT32_MIN_FP () Float64 ((_ to_fp 11 53) RNE (- 2147483648.0)))
(define-fun INT32_MAX_FP () Float64 ((_ to_fp 11 53) RNE 2147483647.0))
(define-fun TWO_POW_32_FP () Float64 ((_ to_fp 11 53) RNE 4294967296.0))
(define-fun NEG_TWO_POW_32_FP () Float64 ((_ to_fp 11 53) RNE (- 4294967296.0)))

(define-fun is_finite ((x Float64)) Bool
  (and (not (fp.isNaN x)) (not (fp.isInfinite x))))

(define-fun is_integral ((x Float64)) Bool
  (and (is_finite x) (fp.eq x (fp.roundToIntegral RTZ x))))

; ============================================================================
; Modeled implementation from src/Relude_Float.res:90-96,197-225
;   let top: float = Float.Constants.maxValue         ; Number.MAX_VALUE
;   let bottom: float = Float.Constants.minValue      ; Number.MIN_VALUE (5e-324)
;   let toInt = Float.toInt                           ; JS `v | 0` (ToInt32)
;   let fractionalPart = v => {
;     let whole = fromInt(toInt(v))
;     abs(v >= 0.0 ? v -. whole : v +. abs(whole))
;   }
;   let floor = Math.floor                            ; fp.roundToIntegral RTN
;   let ceil = Math.ceil                              ; fp.roundToIntegral RTP
;   let round = v => fractionalPart(v) >= 0.5 ? ceil(v) : floor(v)
; ============================================================================

(define-fun relude_top () Float64 NUMBER_MAX_VALUE)
(define-fun relude_bottom () Float64 NUMBER_MIN_VALUE)

; Model of JS `v | 0` (ECMAScript ToInt32) for finite Float64:
; - Exact on [-2^31, 2^31 - 1]: trunc(v)
; - Exact 32-bit two's-complement wrap on [-2^32, -2^31) and (2^31 - 1, 2^32)
; - For |trunc(v)| >= 2^32, ToInt32 yields a 32-bit signed integer in [-2^31, 2^31-1];
;   using 0.0 (exact for |v| >= 2^84) keeps QF_FP solving fast without division.
(define-fun relude_to_int_fp ((v Float64)) Float64
  (let ((t (fp.roundToIntegral RTZ v)))
    (ite (and (fp.geq t INT32_MIN_FP) (fp.leq t INT32_MAX_FP))
      t
      (ite (and (fp.gt t INT32_MAX_FP) (fp.lt t TWO_POW_32_FP))
        (fp.sub RNE t TWO_POW_32_FP)
        (ite (and (fp.lt t INT32_MIN_FP) (fp.geq t NEG_TWO_POW_32_FP))
          (fp.add RNE t TWO_POW_32_FP)
          FP_ZERO)))))

(define-fun relude_fractional_part ((v Float64)) Float64
  (let ((whole (relude_to_int_fp v)))
    (fp.abs
      (ite (fp.geq v FP_ZERO)
        (fp.sub RNE v whole)
        (fp.add RNE v (fp.abs whole))))))

(define-fun relude_floor ((v Float64)) Float64
  (fp.roundToIntegral RTN v))

(define-fun relude_ceil ((v Float64)) Float64
  (fp.roundToIntegral RTP v))

(define-fun relude_round ((v Float64)) Float64
  (ite (fp.geq (relude_fractional_part v) FP_HALF)
    (relude_ceil v)
    (relude_floor v)))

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
; Property: For all finite Float64 v with |v| <= 2^31 - 1,
;   round(v) is a finite integer float and |round(v) - v| <= 0.5.
; ============================================================================
(push)
(declare-const v Float64)
(assert (is_finite v))
(assert (fp.leq (fp.abs v) INT32_MAX_FP))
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
