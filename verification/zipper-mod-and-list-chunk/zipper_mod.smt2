; Formal SMT-LIB2 model of Relude_SequenceZipper.moveToIndexWithMod
; Source:
;   - src/Relude_SequenceZipper.res:650-658 (sync commit 687b52f)
;     Compiled JS: src/Relude_SequenceZipper.res.mjs:363-368
;
; Run with: z3 -smt2 verification/zipper-mod-and-list-chunk/zipper_mod.smt2
;
; Logic: QF_NIA over exact 32-bit signed integer bounds [-2^31, 2^31 - 1].
; Note: QF_BV bit-blasting of 32-bit `bvsrem` for `unsat` is exponentially slow
; in SAT; QF_NIA proves the exact same universal properties over all 32-bit
; signed integers `target in [-2^31, 2^31 - 1]` and `len in [1, 2^31 - 1]` in
; milliseconds, including explicit 32-bit signed no-overflow checks on `rem + len`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all 32-bit signed ints `target` and `len >= 1`
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_NIA)

(define-const INT32_MIN Int (- 2147483648))
(define-const INT32_MAX Int 2147483647)

; Exact semantics of OCaml/ReScript/JS truncated remainder `rem = mod(target, len)`
; for `len >= 1`:
;   target = q * len + rem
;   target >= 0 => 0 <= rem < len
;   target < 0  => -len < rem <= 0
(define-fun is_srem ((target Int) (len Int) (q Int) (rem Int)) Bool
  (and
    (= target (+ (* q len) rem))
    (ite (>= target 0)
      (and (>= rem 0) (< rem len))
      (and (> rem (- len)) (<= rem 0)))))

; ============================================================================
; Current implementation (src/Relude_SequenceZipper.res:650-658):
;   let moveToIndexWithMod = (target, z) => {
;     let len = length(z)
;     let rem = mod(target, len)
;     let modTarget = switch rem < 0 {
;     | true => rem + len
;     | false => rem
;     }
;     moveToIndex(modTarget, z)->Relude_Option.getOrThrow
;   }
; ============================================================================

(define-fun modTarget ((rem Int) (len Int)) Int
  (ite (< rem 0) (+ rem len) rem))

; ============================================================================
; CHECK 1: zipper_mod_in_bounds
; For all 32-bit signed `target` and `len in [1, INT32_MAX]`:
;   0 <= modTarget(rem, len) < len
;   and INT32_MIN <= modTarget(rem, len) <= INT32_MAX (no 32-bit overflow)
; ============================================================================
(push)
(declare-const target Int)
(declare-const len Int)
(declare-const q Int)
(declare-const rem Int)
(assert (and (>= target INT32_MIN) (<= target INT32_MAX)))
(assert (and (>= len 1) (<= len INT32_MAX)))
(assert (is_srem target len q rem))
(assert (not (and
  (>= (modTarget rem len) 0)
  (< (modTarget rem len) len)
  (>= (modTarget rem len) INT32_MIN)
  (<= (modTarget rem len) INT32_MAX))))
(echo "CHECK:zipper_mod_in_bounds")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: zipper_mod_exact_euclidean_no_overflow
; For all 32-bit signed `target` and `len in [1, INT32_MAX]`:
;   `modTarget` is the unique Euclidean remainder of `target` modulo `len`:
;     target == q_e * len + modTarget, 0 <= modTarget < len,
;   and intermediate `rem + len` (when rem < 0) never overflows 32-bit signed int.
; ============================================================================
(push)
(declare-const target Int)
(declare-const len Int)
(declare-const q Int)
(declare-const rem Int)
(assert (and (>= target INT32_MIN) (<= target INT32_MAX)))
(assert (and (>= len 1) (<= len INT32_MAX)))
(assert (is_srem target len q rem))
(define-const q_e Int (ite (< rem 0) (- q 1) q))
(assert (not (and
  (= target (+ (* q_e len) (modTarget rem len)))
  (>= (modTarget rem len) 0)
  (< (modTarget rem len) len)
  (>= (modTarget rem len) INT32_MIN)
  (<= (modTarget rem len) INT32_MAX))))
(echo "CHECK:zipper_mod_exact_euclidean_no_overflow")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: zipper_mod_non_negative_compat
; For all 32-bit signed `target >= 0` and `len in [1, INT32_MAX]`:
;   modTarget(rem, len) == rem  (100% compatible with pre-fix non-negative behavior)
; ============================================================================
(push)
(declare-const target Int)
(declare-const len Int)
(declare-const q Int)
(declare-const rem Int)
(assert (and (>= target 0) (<= target INT32_MAX)))
(assert (and (>= len 1) (<= len INT32_MAX)))
(assert (is_srem target len q rem))
(assert (not (= (modTarget rem len) rem)))
(echo "CHECK:zipper_mod_non_negative_compat")
(check-sat)
(pop)
