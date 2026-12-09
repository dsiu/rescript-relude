; Formal SMT-LIB2 model of Relude_Decimal.show
; Source:
;   - src/Relude_Decimal.res:65-91 (sync commit 398a977)
;     Compiled JS: src/Relude_Decimal.res.mjs:23-55
;
; Run with: z3 -smt2 verification/decimal-show-negative-exponent/model.smt2
;
; Logic: QF_SLIA (quantifier-free theory of strings and linear integer arithmetic)
;
; Semantics modeled:
;   - A Decimal(mantissa, exponent) has:
;       * `is_neg: Bool` (= mantissa < 0)
;       * `digits: String` (= canonical decimal digits of |mantissa|, i.e.
;         matching `0 | [1-9][0-9]*`, with `is_neg => digits != "0"`)
;       * `raw = (ite is_neg (str.++ "-" digits) digits)` (= Int.toString(mantissa))
;     This abstraction is sound for ALL 32-bit signed ints including
;     `Int.bottom = -2147483648` (`is_neg = true, digits = "2147483648"`),
;     and proves properties over arbitrary-length decimal mantissas and
;     arbitrary `scale = -exponent >= 1`.
;   - For exponent < 0 (scale = -exponent >= 1):
;     * Pre-fix (`impl_handles_negative_and_padding = false`):
;       Calls `Relude_String.splitAt(exponent, Int.toString(mantissa))` and
;       concatenates `whole ++ "." ++ fractional`.
;     * Fixed (`impl_handles_negative_and_padding = true`):
;       Extracts `(sign, digits)` from `raw = Int.toString(mantissa)` without
;       `Int.abs` (safe for `Int.bottom`), then:
;         - if `len(digits) <= scale`: `sign ++ "0." ++ repeat(scale - len(digits), "0") ++ digits`
;         - else: `sign ++ digits[0..len-scale) ++ "." ++ digits[len-scale..len)`
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_Decimal.res:65-91)
; ============================================================================
; Fixed implementation (commit 398a977):
;   Extracts `(sign, digits)` from `Int.toString(mantissa)` via `mantissa < 0`
;   and `String.sliceToEnd(raw, ~start=1)` (safe for `Int.bottom`), then
;   zero-pads with `"0."` + `Relude_String.repeat(scale - digitCount, "0")`
;   when `digitCount <= scale` or splits `digits` at `digitCount - scale` (`true`).

(define-fun impl_handles_negative_and_padding () Bool
  true)

; ============================================================================
; Helpers
; ============================================================================

(define-fun re_digit () (RegLan)
  (re.range "0" "9"))

(define-fun re_digits_plus () (RegLan)
  (re.+ re_digit))

(define-fun re_canonical_digits () (RegLan)
  (re.union
    (str.to_re "0")
    (re.++ (re.range "1" "9") (re.* re_digit))))

(define-fun valid_mantissa ((is_neg Bool) (digits String)) Bool
  (and
    (str.in_re digits re_canonical_digits)
    (=> is_neg (not (= digits "0")))))

(define-fun re_unsigned_decimal () (RegLan)
  (re.++ re_digits_plus (str.to_re ".") re_digits_plus))

(define-fun re_signed_neg_decimal () (RegLan)
  (re.++ (str.to_re "-") re_unsigned_decimal))

(define-fun raw_int_str ((is_neg Bool) (digits String)) String
  (ite is_neg (str.++ "-" digits) digits))

(define-fun is_pad_zeros ((digits String) (scale Int) (pad_zeros String)) Bool
  (and
    (str.in_re pad_zeros (re.* (str.to_re "0")))
    (= (str.len pad_zeros)
       (ite (<= (str.len digits) scale)
         (- scale (str.len digits))
         0))))

; Split axioms: for any string `s` and `scale >= 1`:
;   - if len(s) <= scale: whole = "", frac = s
;   - if len(s) > scale:  s = whole ++ frac, len(frac) = scale, len(whole) = len(s) - scale
(define-fun is_split_at_neg ((s String) (scale Int) (w String) (f String)) Bool
  (ite (<= (str.len s) scale)
    (and (= w "") (= f s))
    (and (= s (str.++ w f)) (= (str.len f) scale) (= (str.len w) (- (str.len s) scale)))))

(define-fun impl_neg_whole ((is_neg Bool) (digits String) (scale Int) (d_w String) (r_w String)) String
  (ite impl_handles_negative_and_padding
    (let ((sign (ite is_neg "-" "")))
      (ite (<= (str.len digits) scale)
        (str.++ sign "0")
        (str.++ sign d_w)))
    r_w))

(define-fun impl_neg_frac ((is_neg Bool) (digits String) (scale Int) (pad_zeros String) (d_f String) (r_f String)) String
  (ite impl_handles_negative_and_padding
    (ite (<= (str.len digits) scale)
      (str.++ pad_zeros digits)
      d_f)
    r_f))

(define-fun impl_show_neg ((is_neg Bool) (digits String) (scale Int) (pad_zeros String) (d_w String) (d_f String) (r_w String) (r_f String)) String
  (str.++
    (impl_neg_whole is_neg digits scale d_w r_w)
    "."
    (impl_neg_frac is_neg digits scale pad_zeros d_f r_f)))

(define-fun impl_show_nonneg ((is_neg Bool) (digits String) (exp Int) (trail_zeros String)) String
  (ite (= exp 0)
    (raw_int_str is_neg digits)
    (ite (and (not is_neg) (= digits "0"))
      "0"
      (str.++ (raw_int_str is_neg digits) trail_zeros))))

; ============================================================================
; Check 1: sign_placement_and_syntax
; For all canonical mantissas `(is_neg, digits)` and all `scale >= 1`:
;   - If `is_neg`: output matches `-[0-9]+\.[0-9]+`
;   - If not `is_neg`: output matches `[0-9]+\.[0-9]+`
; ============================================================================
(push)
(declare-const is_neg Bool)
(declare-const digits String)
(declare-const scale Int)
(declare-const pad String)
(declare-const d_w String)
(declare-const d_f String)
(declare-const r_w String)
(declare-const r_f String)

(assert (valid_mantissa is_neg digits))
(assert (>= scale 1))
(assert (is_pad_zeros digits scale pad))
(assert (is_split_at_neg digits scale d_w d_f))
(assert (is_split_at_neg (raw_int_str is_neg digits) scale r_w r_f))

(define-fun out1 () String (impl_show_neg is_neg digits scale pad d_w d_f r_w r_f))

(assert
  (not
    (ite is_neg
      (str.in_re out1 re_signed_neg_decimal)
      (str.in_re out1 re_unsigned_decimal))))

(echo "CHECK:sign_placement_and_syntax")
(check-sat)
(pop)

; ============================================================================
; Check 2: fractional_length_and_padding
; For all canonical mantissas `(is_neg, digits)` and all `scale >= 1`:
;   - Sign is "-" iff `is_neg`, placed strictly before the whole digits
;   - Fractional part has length EXACTLY `scale` and consists solely of digits
;   - When `len(digits) <= scale`: unsigned whole is "0", frac is `pad ++ digits`
;   - When `len(digits) > scale`: unsigned whole has length `len(digits) - scale`
; ============================================================================
(push)
(declare-const is_neg Bool)
(declare-const digits String)
(declare-const scale Int)
(declare-const pad String)
(declare-const d_w String)
(declare-const d_f String)
(declare-const r_w String)
(declare-const r_f String)

(assert (valid_mantissa is_neg digits))
(assert (>= scale 1))
(assert (is_pad_zeros digits scale pad))
(assert (is_split_at_neg digits scale d_w d_f))
(assert (is_split_at_neg (raw_int_str is_neg digits) scale r_w r_f))

(define-fun w2 () String (impl_neg_whole is_neg digits scale d_w r_w))
(define-fun f2 () String (impl_neg_frac is_neg digits scale pad d_f r_f))
(define-fun expected_uw2 () String
  (ite (<= (str.len digits) scale) "0" d_w))

(assert
  (not
    (and
      (= w2 (ite is_neg (str.++ "-" expected_uw2) expected_uw2))
      (= (str.len f2) scale)
      (str.in_re f2 re_digits_plus)
      (ite (<= (str.len digits) scale)
        (and (= expected_uw2 "0") (= f2 (str.++ pad digits)))
        (= (str.len expected_uw2) (- (str.len digits) scale))))))

(echo "CHECK:fractional_length_and_padding")
(check-sat)
(pop)

; ============================================================================
; Check 3: exact_decimal_value_preservation
; For all canonical mantissas `(is_neg, digits)` and all `scale >= 1`:
;   The printed string equals `sign ++ uw ++ "." ++ f` where:
;     - `str.len(f) == scale`
;     - `uw ++ f == expected_zero_prefix ++ digits`
;     - `expected_zero_prefix` is pure "0"s (`"0" ++ pad` if `len(digits) <= scale`,
;       else `""`)
;   Since prepending "0" digits preserves base-10 integer value,
;   `sign * int(uw ++ f) / 10^scale == sign * int(digits) / 10^scale == mantissa * 10^(-scale)`.
; ============================================================================
(push)
(declare-const is_neg Bool)
(declare-const digits String)
(declare-const scale Int)
(declare-const pad String)
(declare-const d_w String)
(declare-const d_f String)
(declare-const r_w String)
(declare-const r_f String)

(assert (valid_mantissa is_neg digits))
(assert (>= scale 1))
(assert (is_pad_zeros digits scale pad))
(assert (is_split_at_neg digits scale d_w d_f))
(assert (is_split_at_neg (raw_int_str is_neg digits) scale r_w r_f))

(define-fun out3 () String (impl_show_neg is_neg digits scale pad d_w d_f r_w r_f))
(define-fun f3 () String (impl_neg_frac is_neg digits scale pad d_f r_f))
(define-fun uw3 () String (ite (<= (str.len digits) scale) "0" d_w))
(define-fun sign3 () String (ite is_neg "-" ""))
(define-fun expected_prefix3 () String
  (ite (<= (str.len digits) scale)
    (str.++ "0" pad)
    ""))

(assert
  (not
    (and
      (= out3 (str.++ sign3 uw3 "." f3))
      (= (str.len f3) scale)
      (str.in_re expected_prefix3 (re.* (str.to_re "0")))
      (= (str.++ uw3 f3) (str.++ expected_prefix3 digits)))))

(echo "CHECK:exact_decimal_value_preservation")
(check-sat)
(pop)

; ============================================================================
; Check 4: int_bottom_and_counterexamples
; Concrete proofs including Int.bottom (-2147483648), Int.top (2147483647),
; and all documented counterexamples.
; ============================================================================
(push)
(assert
  (not
    (and
      (= (impl_show_neg false "5" 2 "0" "" "5" "" "5") "0.05")
      (= (impl_show_neg false "5" 3 "00" "" "5" "" "5") "0.005")
      (= (impl_show_neg true "5" 2 "0" "" "5" "" "-5") "-0.05")
      (= (impl_show_neg true "12" 2 "" "" "12" "-" "12") "-0.12")
      (= (impl_show_neg true "12" 3 "0" "" "12" "" "-12") "-0.012")
      (= (impl_show_neg false "0" 2 "0" "" "0" "" "0") "0.00")
      (= (impl_show_neg false "12345" 2 "" "123" "45" "123" "45") "123.45")
      (= (impl_show_neg true "12345" 2 "" "123" "45" "-123" "45") "-123.45")
      (= (impl_show_neg true "2147483648" 2 "" "21474836" "48" "-21474836" "48") "-21474836.48")
      (= (impl_show_neg true "2147483648" 10 "" "" "2147483648" "-" "2147483648") "-0.2147483648")
      (= (impl_show_neg true "2147483648" 12 "00" "" "2147483648" "" "-2147483648") "-0.002147483648")
      (= (impl_show_neg false "2147483647" 2 "" "21474836" "47" "21474836" "47") "21474836.47"))))

(echo "CHECK:int_bottom_and_counterexamples")
(check-sat)
(pop)

; ============================================================================
; Check 5: non_negative_exponent_preserved
; For all canonical mantissas `(is_neg, digits)` and all `exp >= 0`:
;   - exp == 0 => output equals `raw_int_str(is_neg, digits)`
;   - exp > 0 and mantissa == 0 => output equals "0"
;   - exp > 0 and mantissa != 0 => output equals `raw_int_str ++ "0"^exp`
; ============================================================================
(push)
(declare-const is_neg Bool)
(declare-const digits String)
(declare-const exp Int)
(declare-const trail String)

(assert (valid_mantissa is_neg digits))
(assert (>= exp 0))
(assert (str.in_re trail (re.* (str.to_re "0"))))
(assert (= (str.len trail) exp))

(define-fun out5 () String (impl_show_nonneg is_neg digits exp trail))

(assert
  (not
    (ite (= exp 0)
      (= out5 (raw_int_str is_neg digits))
      (ite (and (not is_neg) (= digits "0"))
        (= out5 "0")
        (and
          (= out5 (str.++ (raw_int_str is_neg digits) trail))
          (= (str.len out5) (+ (str.len (raw_int_str is_neg digits)) exp)))))))

(echo "CHECK:non_negative_exponent_preserved")
(check-sat)
(pop)
