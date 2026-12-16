; Formal SMT-LIB2 model of Relude_Free_Applicative.WithFunctor.WithApplicative.WithNT.foldFree
; Source:
;   - src/Relude_Free_Applicative.res:106-111 (sync commit ca3c0e4)
;     Compiled JS: src/Relude_Free_Applicative.res.mjs:65-71, 82-102
;
; Run with: z3 -smt2 verification/free-applicative-foldfree-order/model.smt2
;
; Logic: QF_SLIA (quantifier-free theory of strings and linear integer arithmetic)
;        Uses only binary str.++ and no regexes so both Z3 4.8.x (Ubuntu CI)
;        and Z3 5.x solve all checks in milliseconds.
;
; Semantics modeled:
;   - A FreeAp value `t<'a>` is a right-nested chain
;       Apply(e1, Apply(e2, ... Apply(en, Pure(k))...))
;     whose left-to-right sequence of F effects is modeled as a symbolic String
;     `s = e1 ++ e2 ++ ... ++ en` (with `""` for `Pure`).
;   - `FreeAp.pure(a)` has effect sequence `""`.
;   - `FreeAp.liftF(e)` (with `str.len(e) == 1`) is `Apply(e, Pure(id))` with
;     effect sequence `e`.
;   - `FreeAp.map(g, u)` preserves the effect sequence of `u`.
;   - `FreeAp.apply(u, v)` concatenates effect sequences left-to-right:
;       apply_eff(u, v) = u ++ v
;   - A target Applicative `A` (e.g., Validation/NonEmptyList, Writer/Monoid,
;     Const/Monoid) combines effects left-to-right in `A.apply(lhs, rhs)`:
;       a_apply_eff(lhs, rhs) = lhs ++ rhs
;   - `foldFree` interprets each `Apply(fx, freeXToA)` step:
;     * Pre-fix (`impl_left_to_right = false`):
;         A.apply(foldFree(freeXToA), NT.f(fx))
;       places `foldFree(freeXToA)` on the LEFT and `NT.f(fx)` on the RIGHT:
;         fold_step(fx, rest_eff) = rest_eff ++ fx
;       which reverses the entire effect sequence: fold_eff(s) = rev(s).
;     * Fixed (`impl_left_to_right = true`):
;         A.apply(A.map(x => xToA => xToA(x), NT.f(fx)), foldFree(freeXToA))
;       places `NT.f(fx)` on the LEFT and `foldFree(freeXToA)` on the RIGHT:
;         fold_step(fx, rest_eff) = fx ++ rest_eff
;       which preserves left-to-right order: fold_eff(s) = s.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_Free_Applicative.res:106-111)
; ============================================================================
; Fixed implementation (commit ca3c0e4):
;   | Apply(fx, freeXToA) =>
;     A.apply(A.map(x => xToA => xToA(x), NT.f(fx)), foldFree(freeXToA))
;   Evaluates NT.f(fx) on the left and foldFree(freeXToA) on the right (`true`).

(define-fun impl_left_to_right () Bool
  true)

; Uninterpreted reversal function; exact algebraic axioms for `rev` are
; instantiated on the symbolic sequences in each check.
(declare-fun rev (String) String)

; ============================================================================
; Helpers (binary str.++ only for Z3 4.8.12 & 5.x compatibility)
; ============================================================================

(define-fun apply_eff ((u String) (v String)) String
  (str.++ u v))

(define-fun a_apply_eff ((lhs String) (rhs String)) String
  (str.++ lhs rhs))

(define-fun fold_step ((fx String) (rest_eff String)) String
  (ite impl_left_to_right
    (a_apply_eff fx rest_eff)
    (a_apply_eff rest_eff fx)))

(define-fun fold_eff ((s String)) String
  (ite impl_left_to_right s (rev s)))

; ============================================================================
; Check 1: applicative_homomorphism
; Free Applicative Homomorphism law:
;   For all non-empty symbolic FreeAp programs u and v:
;     foldFree(apply(u, v)) == A.apply(foldFree(u), foldFree(v))
; ============================================================================
(push)
(declare-const u String)
(declare-const v String)
(assert (>= (str.len u) 1))
(assert (>= (str.len v) 1))
; Exact reversal axioms for u, v, and u ++ v:
(assert (= (rev (str.++ u v)) (str.++ (rev v) (rev u))))
(assert (= (str.len (rev u)) (str.len u)))
(assert (= (str.len (rev v)) (str.len v)))
(assert (=> (= (str.len u) 1) (= (rev u) u)))
(assert (=> (= (str.len v) 1) (= (rev v) v)))

(assert
  (not
    (= (fold_eff (apply_eff u v))
       (a_apply_eff (fold_eff u) (fold_eff v)))))

(echo "CHECK:applicative_homomorphism")
(check-sat)
(pop)

; ============================================================================
; Check 2: apply_step_left_to_right
; Single recursive Apply(fx, freeXToA) step:
;   For any single effect `fx` (len 1) and non-empty continuation `rest`:
;     fold_step(fx, fold_eff(rest)) == fx ++ rest
; ============================================================================
(push)
(declare-const fx String)
(declare-const rest String)
(assert (= (str.len fx) 1))
(assert (>= (str.len rest) 1))
(assert (= (str.len (rev rest)) (str.len rest)))
(assert (=> (= (str.len rest) 1) (= (rev rest) rest)))

(assert
  (not
    (= (fold_step fx (fold_eff rest))
       (str.++ fx rest))))

(echo "CHECK:apply_step_left_to_right")
(check-sat)
(pop)

; ============================================================================
; Check 3: multi_field_left_to_right_order
; 3-effect chain `make <$> liftF(e1) <*> liftF(e2) <*> liftF(e3)` (e.g., User.schema):
;   Unfolding foldFree 3 times yields:
;     fold_step(e1, fold_step(e2, fold_step(e3, ""))) == e1 ++ e2 ++ e3
; ============================================================================
(push)
(declare-const e1 String)
(declare-const e2 String)
(declare-const e3 String)
(assert (= (str.len e1) 1))
(assert (= (str.len e2) 1))
(assert (= (str.len e3) 1))

(define-fun folded3 () String
  (fold_step e1 (fold_step e2 (fold_step e3 ""))))

(assert
  (not
    (= folded3 (str.++ e1 (str.++ e2 e3)))))

(echo "CHECK:multi_field_left_to_right_order")
(check-sat)
(pop)

; ============================================================================
; Check 4: associativity_reassociation_invariance
; For any 3 symbolic programs u, v, w:
;   foldFree(apply(apply(u, v), w)) == A.apply(A.apply(foldFree(u), foldFree(v)), foldFree(w))
;   and foldFree(apply(u, apply(v, w))) == A.apply(foldFree(u), A.apply(foldFree(v), foldFree(w)))
;   and both preserve left-to-right order u ++ v ++ w.
; ============================================================================
(push)
(declare-const u String)
(declare-const v String)
(declare-const w String)
(assert (>= (str.len u) 1))
(assert (>= (str.len v) 1))
(assert (>= (str.len w) 1))
; Exact reversal axioms for 3-way concatenation:
(assert (= (rev (str.++ (str.++ u v) w))
           (str.++ (rev w) (str.++ (rev v) (rev u)))))
(assert (= (rev (str.++ u (str.++ v w)))
           (str.++ (rev w) (str.++ (rev v) (rev u)))))
(assert (= (str.len (rev u)) (str.len u)))
(assert (= (str.len (rev v)) (str.len v)))
(assert (= (str.len (rev w)) (str.len w)))
(assert (=> (= (str.len u) 1) (= (rev u) u)))
(assert (=> (= (str.len v) 1) (= (rev v) v)))
(assert (=> (= (str.len w) 1) (= (rev w) w)))

(define-fun expected_order () String
  (str.++ u (str.++ v w)))

(assert
  (not
    (and
      (= (fold_eff (apply_eff (apply_eff u v) w))
         (a_apply_eff (a_apply_eff (fold_eff u) (fold_eff v)) (fold_eff w)))
      (= (fold_eff (apply_eff u (apply_eff v w)))
         (a_apply_eff (fold_eff u) (a_apply_eff (fold_eff v) (fold_eff w))))
      (= (fold_eff (apply_eff (apply_eff u v) w)) expected_order)
      (= (fold_eff (apply_eff u (apply_eff v w))) expected_order))))

(echo "CHECK:associativity_reassociation_invariance")
(check-sat)
(pop)

; ============================================================================
; Check 5: pure_and_singleton_liftf_identity
; Pure(a) and singleton liftF(e) = Apply(e, Pure(id)):
;   - fold_eff("") == ""
;   - fold_step(e, "") == e  (for any single effect e of length 1)
; Holds for both pre-fix and fixed implementations (explaining why 0- and 1-step
; programs did not expose the reversal bug).
; ============================================================================
(push)
(declare-const e String)
(assert (= (str.len e) 1))
(assert (= (rev "") ""))
(assert (= (rev e) e))

(assert
  (not
    (and
      (= (fold_eff "") "")
      (= (fold_step e "") e))))

(echo "CHECK:pure_and_singleton_liftf_identity")
(check-sat)
(pop)
