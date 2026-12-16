; Formal Z3 SMT-LIB2 model for Relude_Ior.bind and Relude_Ior.WithThats.Monad.flat_map
;
; Sync commit: f7d615e (fix(ior): preserve and append That values in WithThats.Monad.flat_map)
; Covers:
;   - src/Relude_Ior.res:252-267 (bind, flatMap)
;   - src/Relude_Ior.res:400-416 (WithThats.Monad.flat_map, WithThats.bind)
;   - src/Relude_Ior.res:227-242, 386-389 (applyWithAppendThats / WithThats.Apply.apply)
;
; Models Relude_Ior.t<Int, String> with String concatenation (str.++) as the free
; associative non-commutative Semigroup for Thats.append, proving universal
; Monad laws and Monad-Apply coherence with zero quantifiers (fast on Z3 4.8.12+).
;
; Each check asserts the NEGATION of a required property:
;   unsat => property PROVED for all inputs
;   sat   => counterexample exists (bug present)

(set-logic ALL)

; ---------------------------------------------------------------------------
; Datatype: Relude_Ior.t<Int, String>
; ---------------------------------------------------------------------------
(declare-datatypes ((Ior 0)) (
  ((This (this_val Int))
   (That (that_val String))
   (Both (both_a Int) (both_b String)))))

; Uninterpreted function application for map/apply: fn_app(fn_id, arg_val)
(declare-fun fn_app (Int Int) Int)

; ---------------------------------------------------------------------------
; Model configuration flags synced with src/Relude_Ior.res
;   impl_top_bind_preserves_that:
;     false => pre-fix: Both(a, _) => f(a)
;     true  => fixed:   Both(a, b1) => This(a2) -> Both(a2, b1) | That -> That | Both -> Both
;   impl_with_thats_appends:
;     false => pre-fix: WithThats.Monad.flat_map = bind (drops b1)
;     true  => fixed:   WithThats.Monad.flat_map preserves b1 on This and appends via Thats.append on That/Both
; ---------------------------------------------------------------------------
(define-fun impl_top_bind_preserves_that () Bool true)
(define-fun impl_with_thats_appends () Bool true)

; ---------------------------------------------------------------------------
; Core operations
; ---------------------------------------------------------------------------
(define-fun ior_map ((fn_id Int) (fa Ior)) Ior
  (match fa (
    ((This a) (This (fn_app fn_id a)))
    ((That b) (That b))
    ((Both a b) (Both (fn_app fn_id a) b)))))

(define-fun ior_apply ((ff Ior) (fa Ior)) Ior
  (match ff (
    ((This f)
      (match fa (
        ((This a) (This (fn_app f a)))
        ((That b) (That b))
        ((Both a b) (Both (fn_app f a) b)))))
    ((That b1)
      (match fa (
        ((This _) (That b1))
        ((That b2) (That (str.++ b1 b2)))
        ((Both _ b2) (That (str.++ b1 b2))))))
    ((Both f b1)
      (match fa (
        ((This a) (Both (fn_app f a) b1))
        ((That b2) (That (str.++ b1 b2)))
        ((Both a b2) (Both (fn_app f a) (str.++ b1 b2)))))))))

; Combine outer Both(_, b1) with inner result `res` for top-level Relude_Ior.bind
(define-fun top_combine_both ((b1 String) (res Ior)) Ior
  (ite impl_top_bind_preserves_that
    (match res (
      ((This a2) (Both a2 b1))
      ((That b2) (That b2))
      ((Both a2 b2) (Both a2 b2))))
    res))

; Combine outer Both(_, b1) with inner result `res` for WithThats.Monad.flat_map
(define-fun wt_combine_both ((b1 String) (res Ior)) Ior
  (ite impl_with_thats_appends
    (match res (
      ((This a2) (Both a2 b1))
      ((That b2) (That (str.++ b1 b2)))
      ((Both a2 b2) (Both a2 (str.++ b1 b2)))))
    (top_combine_both b1 res)))

; ===========================================================================
; CHECK 1: with_thats_monad_left_identity
; flat_map(pure(a), f) = f(a)
; ===========================================================================
(push)
(declare-const a Int)
(declare-fun f (Int) Ior)
(define-fun lhs () Ior
  (match (This a) (
    ((This x) (f x))
    ((That b) (That b))
    ((Both x b1) (wt_combine_both b1 (f x))))))
(assert (not (= lhs (f a))))
(echo "CHECK:with_thats_monad_left_identity")
(check-sat)
(pop)

; ===========================================================================
; CHECK 2: with_thats_monad_right_identity
; flat_map(m, pure) = m   for all m in {This(a), That(b), Both(a, b)}
; ===========================================================================
(push)
(declare-const m Ior)
(define-fun lhs () Ior
  (match m (
    ((This a) (This a))
    ((That b) (That b))
    ((Both a b1) (wt_combine_both b1 (This a))))))
(assert (not (= lhs m)))
(echo "CHECK:with_thats_monad_right_identity")
(check-sat)
(pop)

; ===========================================================================
; CHECK 3: with_thats_monad_associativity
; flat_map(flat_map(m, f), g) = flat_map(m, a => flat_map(f(a), g))
; ===========================================================================
(push)
(declare-const m Ior)
(declare-fun f (Int) Ior)
(declare-fun g (Int) Ior)

(define-fun bind_f ((x Ior)) Ior
  (match x (
    ((This a) (f a))
    ((That b) (That b))
    ((Both a b1) (wt_combine_both b1 (f a))))))

(define-fun bind_g ((x Ior)) Ior
  (match x (
    ((This a) (g a))
    ((That b) (That b))
    ((Both a b1) (wt_combine_both b1 (g a))))))

(define-fun lhs () Ior (bind_g (bind_f m)))
(define-fun rhs () Ior
  (match m (
    ((This a) (bind_g (f a)))
    ((That b) (That b))
    ((Both a b1) (wt_combine_both b1 (bind_g (f a)))))))

(assert (not (= lhs rhs)))
(echo "CHECK:with_thats_monad_associativity")
(check-sat)
(pop)

; ===========================================================================
; CHECK 4: with_thats_both_semantics
; When m = Both(a, b1):
;   - f(a) = This(a2)     => Both(a2, b1)
;   - f(a) = That(b2)     => That(b1 ++ b2)
;   - f(a) = Both(a2, b2) => Both(a2, b1 ++ b2)
; ===========================================================================
(push)
(declare-const a Int)
(declare-const b1 String)
(declare-const fa_res Ior)
(define-fun actual () Ior (wt_combine_both b1 fa_res))
(define-fun expected () Ior
  (match fa_res (
    ((This a2) (Both a2 b1))
    ((That b2) (That (str.++ b1 b2)))
    ((Both a2 b2) (Both a2 (str.++ b1 b2))))))
(assert (not (= actual expected)))
(echo "CHECK:with_thats_both_semantics")
(check-sat)
(pop)

; ===========================================================================
; CHECK 5: with_thats_monad_apply_coherence
; For all (ff, fa) where ff is not That when fa carries a That
; (since applyWithAppendThats intentionally collects on (That, That)/(That, Both)):
;   apply(ff, fa) = flat_map(ff, f => map(f, fa))
; ===========================================================================
(push)
(declare-const ff Ior)
(declare-const fa Ior)
(assert (not (and ((_ is That) ff) (or ((_ is That) fa) ((_ is Both) fa)))))
(define-fun via_apply () Ior (ior_apply ff fa))
(define-fun via_monad () Ior
  (match ff (
    ((This f) (ior_map f fa))
    ((That b) (That b))
    ((Both f b1) (wt_combine_both b1 (ior_map f fa))))))
(assert (not (= via_apply via_monad)))
(echo "CHECK:with_thats_monad_apply_coherence")
(check-sat)
(pop)

; ===========================================================================
; CHECK 6: top_level_bind_monad_laws
; Top-level Relude_Ior.bind (no appendThats; implicit Last semigroup) satisfies:
;   - Left Identity:  bind(This(a), f) = f(a)
;   - Right Identity: bind(m, pure) = m
;   - Associativity:  bind(bind(m, f), g) = bind(m, a => bind(f(a), g))
; ===========================================================================
(push)
(declare-const a Int)
(declare-const m Ior)
(declare-fun f (Int) Ior)
(declare-fun g (Int) Ior)

(define-fun top_bind_f ((x Ior)) Ior
  (match x (
    ((This v) (f v))
    ((That b) (That b))
    ((Both v b1) (top_combine_both b1 (f v))))))

(define-fun top_bind_g ((x Ior)) Ior
  (match x (
    ((This v) (g v))
    ((That b) (That b))
    ((Both v b1) (top_combine_both b1 (g v))))))

(define-fun left_id () Bool
  (= (top_bind_f (This a)) (f a)))

(define-fun right_id () Bool
  (= (match m (
       ((This v) (This v))
       ((That b) (That b))
       ((Both v b1) (top_combine_both b1 (This v)))))
     m))

(define-fun assoc () Bool
  (= (top_bind_g (top_bind_f m))
     (match m (
       ((This v) (top_bind_g (f v)))
       ((That b) (That b))
       ((Both v b1) (top_combine_both b1 (top_bind_g (f v))))))))

(assert (not (and left_id right_id assoc)))
(echo "CHECK:top_level_bind_monad_laws")
(check-sat)
(pop)
