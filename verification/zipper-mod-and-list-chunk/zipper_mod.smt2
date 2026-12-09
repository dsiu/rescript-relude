; Formal SMT-LIB2 model of Relude_SequenceZipper.moveToIndexWithMod
; Source:
;   - src/Relude_SequenceZipper.res:644-647 (sync commit 2db883c)
;     Compiled JS: src/Relude_SequenceZipper.res.mjs:357-360
;
; Run with: z3 -smt2 verification/zipper-mod-and-list-chunk/zipper_mod.smt2
;
; Logic: QF_BV over 32-bit signed bitvectors (ReScript int) with 64-bit
; sign-extended Euclidean modulo oracle (overflow-free mathematical reference).
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all 32-bit signed ints `target` and `len > 0`
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_BV)

; ============================================================================
; Current pre-fix implementation (src/Relude_SequenceZipper.res:644-647):
;   let moveToIndexWithMod = (target, z) => {
;     let modTarget = mod(target, length(z))
;     moveToIndex(modTarget, z)->Relude_Option.getOrThrow
;   }
;
; In ReScript/OCaml/JS, `mod(target, len)` is truncated remainder (`bvsrem`),
; which has the sign of `target` (negative when `target < 0` and `len` does
; not divide `target`).
; ============================================================================

(define-fun modTarget ((target (_ BitVec 32)) (len (_ BitVec 32))) (_ BitVec 32)
  (bvsrem target len))

; Overflow-free mathematical Euclidean modulo oracle on 64-bit signed bitvectors:
; For any 32-bit signed `target` and `len > 0`, sign-extending to 64 bits avoids
; any intermediate overflow when computing `r + len`.
(define-fun euclid64 ((t64 (_ BitVec 64)) (l64 (_ BitVec 64))) (_ BitVec 64)
  (let ((r (bvsrem t64 l64)))
    (ite (bvslt r #x0000000000000000)
      (bvadd r l64)
      r)))

; ============================================================================
; CHECK 1: zipper_mod_in_bounds
; For all 32-bit signed `target` and `len > 0`:
;   0 <= modTarget(target, len) < len
; (Required so `moveToIndex(modTarget, z)` returns `Some(...)` and
;  `Relude_Option.getOrThrow` never throws.)
; ============================================================================
(push)
(declare-const target (_ BitVec 32))
(declare-const len (_ BitVec 32))
(assert (bvsgt len #x00000000))
(assert (not (and
  (bvsge (modTarget target len) #x00000000)
  (bvslt (modTarget target len) len))))
(echo "CHECK:zipper_mod_in_bounds")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: zipper_mod_exact_euclidean_no_overflow
; For all 32-bit signed `target` and `len > 0`:
;   sign_extend_64(modTarget(target, len)) == euclid64(sign_extend_64(target), sign_extend_64(len))
; ============================================================================
(push)
(declare-const target (_ BitVec 32))
(declare-const len (_ BitVec 32))
(assert (bvsgt len #x00000000))
(assert (not (=
  ((_ sign_extend 32) (modTarget target len))
  (euclid64 ((_ sign_extend 32) target) ((_ sign_extend 32) len)))))
(echo "CHECK:zipper_mod_exact_euclidean_no_overflow")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: zipper_mod_non_negative_compat
; For all 32-bit signed `target >= 0` and `len > 0`:
;   modTarget(target, len) == bvsrem(target, len)
; ============================================================================
(push)
(declare-const target (_ BitVec 32))
(declare-const len (_ BitVec 32))
(assert (bvsge target #x00000000))
(assert (bvsgt len #x00000000))
(assert (not (= (modTarget target len) (bvsrem target len))))
(echo "CHECK:zipper_mod_non_negative_compat")
(check-sat)
(pop)
