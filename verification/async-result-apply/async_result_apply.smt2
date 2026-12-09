; Formal Z3 SMT-LIB2 model for Relude_AsyncResult.apply (6x6 state matrix)
;
; Sync commit: 240f0a1 (fix(async-result): return Loading for (Loading, Complete/Reloading Ok) in apply)
; Covers:
;   - src/Relude_AsyncResult.res:407-448 (apply)
;   - src/Relude_AsyncData.res:417-438 (apply, reference homomorphism)
;
; Models all 6 states of Relude_AsyncResult.t<'a, 'e>:
;   Init, Loading, Reloading(Ok(v)), Reloading(Error(e)), Complete(Ok(v)), Complete(Error(e))
; and proves universal properties over all 36 pairs and 216 triples (with symbolic Int payloads).
;
; Each check asserts the NEGATION of a required property:
;   unsat => property PROVED for all inputs
;   sat   => counterexample exists (bug present)

(set-logic ALL)

; ---------------------------------------------------------------------------
; Datatypes
; ---------------------------------------------------------------------------
(declare-datatypes ((AR 0)) (
  ((AR_Init)
   (AR_Loading)
   (AR_ReloadingOk (ro_val Int))
   (AR_ReloadingErr (re_err Int))
   (AR_CompleteOk (co_val Int))
   (AR_CompleteErr (ce_err Int)))))

(declare-datatypes ((AD 0)) (
  ((AD_Init)
   (AD_Loading)
   (AD_Reloading (ad_r_val Int))
   (AD_Complete (ad_c_val Int)))))

; Uninterpreted function application: app(fn_id, arg_val) = result_val
(declare-fun app (Int Int) Int)

; ---------------------------------------------------------------------------
; Model configuration flag synced with src/Relude_AsyncResult.res:418, 420
;   false => pre-fix code: (Loading, Reloading(Ok(_))) => Init, (Loading, Complete(Ok(_))) => Init
;   true  => fixed code:   (Loading, Reloading(Ok(_))) => Loading, (Loading, Complete(Ok(_))) => Loading
; ---------------------------------------------------------------------------
(define-fun impl_loading_ok_returns_loading () Bool true)

; ---------------------------------------------------------------------------
; Exact 36-case model of Relude_AsyncResult.apply (src/Relude_AsyncResult.res:407-448)
; ---------------------------------------------------------------------------
(define-fun ar_apply ((ff AR) (fa AR)) AR
  (match ff (
    ; Row 1: Init (lines 409-414)
    (AR_Init
      (match fa (
        (AR_Init AR_Init)
        (AR_Loading AR_Loading)
        ((AR_ReloadingOk _) AR_Init)
        ((AR_ReloadingErr e) (AR_ReloadingErr e))
        ((AR_CompleteOk _) AR_Init)
        ((AR_CompleteErr e) (AR_CompleteErr e)))))

    ; Row 2: Loading (lines 416-421)
    (AR_Loading
      (match fa (
        (AR_Init AR_Loading)
        (AR_Loading AR_Loading)
        ((AR_ReloadingOk _) (ite impl_loading_ok_returns_loading AR_Loading AR_Init))
        ((AR_ReloadingErr e) (AR_ReloadingErr e))
        ((AR_CompleteOk _) (ite impl_loading_ok_returns_loading AR_Loading AR_Init))
        ((AR_CompleteErr e) (AR_CompleteErr e)))))

    ; Row 3: Reloading(Ok(f)) (lines 423, 425, 427-428, 431-432)
    ((AR_ReloadingOk f)
      (match fa (
        (AR_Init AR_Init)
        (AR_Loading AR_Loading)
        ((AR_ReloadingOk a) (AR_ReloadingOk (app f a)))
        ((AR_ReloadingErr e) (AR_ReloadingErr e))
        ((AR_CompleteOk a) (AR_ReloadingOk (app f a)))
        ((AR_CompleteErr e) (AR_CompleteErr e)))))

    ; Row 4: Reloading(Error(e)) (lines 424, 426, 429-430, 433-434)
    ((AR_ReloadingErr e) (AR_ReloadingErr e))

    ; Row 5: Complete(Ok(f)) (lines 436, 438, 440-441, 444-445)
    ((AR_CompleteOk f)
      (match fa (
        (AR_Init AR_Init)
        (AR_Loading AR_Loading)
        ((AR_ReloadingOk a) (AR_ReloadingOk (app f a)))
        ((AR_ReloadingErr e) (AR_ReloadingErr e))
        ((AR_CompleteOk a) (AR_CompleteOk (app f a)))
        ((AR_CompleteErr e) (AR_CompleteErr e)))))

    ; Row 6: Complete(Error(e)) (lines 437, 439, 442-443, 446-447)
    ((AR_CompleteErr e) (AR_CompleteErr e)))))

; ---------------------------------------------------------------------------
; Exact 16-case reference model of Relude_AsyncData.apply (src/Relude_AsyncData.res:417-438)
; ---------------------------------------------------------------------------
(define-fun ad_apply ((ff AD) (fa AD)) AD
  (match ff (
    (AD_Init
      (match fa (
        (AD_Init AD_Init)
        (AD_Loading AD_Loading)
        ((AD_Reloading _) AD_Init)
        ((AD_Complete _) AD_Init))))
    (AD_Loading
      (match fa (
        (AD_Init AD_Loading)
        (AD_Loading AD_Loading)
        ((AD_Reloading _) AD_Loading)
        ((AD_Complete _) AD_Loading))))
    ((AD_Reloading f)
      (match fa (
        (AD_Init AD_Init)
        (AD_Loading AD_Loading)
        ((AD_Reloading a) (AD_Reloading (app f a)))
        ((AD_Complete a) (AD_Reloading (app f a))))))
    ((AD_Complete f)
      (match fa (
        (AD_Init AD_Init)
        (AD_Loading AD_Loading)
        ((AD_Reloading a) (AD_Reloading (app f a)))
        ((AD_Complete a) (AD_Complete (app f a)))))))))

; ---------------------------------------------------------------------------
; Helper predicates and projections
; ---------------------------------------------------------------------------
(define-fun is_error ((x AR)) Bool
  (or ((_ is AR_ReloadingErr) x) ((_ is AR_CompleteErr) x)))

(define-fun forget_ok ((x AR)) AD
  (match x (
    (AR_Init AD_Init)
    (AR_Loading AD_Loading)
    ((AR_ReloadingOk v) (AD_Reloading v))
    ((AR_ReloadingErr _) AD_Init)
    ((AR_CompleteOk v) (AD_Complete v))
    ((AR_CompleteErr _) AD_Init))))

; Total-order lattice rank on error-free states:
;   Loading (0) < Init (1) < Reloading(Ok) (2) < Complete(Ok) (3)
(define-fun ok_rank ((x AR)) Int
  (match x (
    (AR_Loading 0)
    (AR_Init 1)
    ((AR_ReloadingOk _) 2)
    ((AR_CompleteOk _) 3)
    ((AR_ReloadingErr _) (- 1))
    ((AR_CompleteErr _) (- 1)))))

(define-fun ar_tag ((x AR)) Int
  (match x (
    (AR_Init 0)
    (AR_Loading 1)
    ((AR_ReloadingOk _) 2)
    ((AR_ReloadingErr _) 3)
    ((AR_CompleteOk _) 4)
    ((AR_CompleteErr _) 5))))

(define-fun min_int ((a Int) (b Int)) Int
  (ite (<= a b) a b))

; ===========================================================================
; CHECK 1: error_precedence
; Over all 36 pairs (ff, fa):
;   - If ff is an Error, ar_apply(ff, fa) = ff (left error wins, tag + payload preserved)
;   - Else if fa is an Error, ar_apply(ff, fa) = fa (right error propagates, tag + payload preserved)
;   - Else ar_apply(ff, fa) is not an Error
; ===========================================================================
(push)
(declare-const ff AR)
(declare-const fa AR)
(assert
  (not
    (ite (is_error ff)
      (= (ar_apply ff fa) ff)
      (ite (is_error fa)
        (= (ar_apply ff fa) fa)
        (not (is_error (ar_apply ff fa)))))))
(echo "CHECK:error_precedence")
(check-sat)
(pop)

; ===========================================================================
; CHECK 2: async_data_homomorphism
; Over all 16 error-free pairs (ff, fa):
;   forget_ok(ar_apply(ff, fa)) = ad_apply(forget_ok(ff), forget_ok(fa))
; ===========================================================================
(push)
(declare-const ff AR)
(declare-const fa AR)
(assert (not (is_error ff)))
(assert (not (is_error fa)))
(assert
  (not
    (= (forget_ok (ar_apply ff fa))
       (ad_apply (forget_ok ff) (forget_ok fa)))))
(echo "CHECK:async_data_homomorphism")
(check-sat)
(pop)

; ===========================================================================
; CHECK 3: state_lattice_and_symmetry
; Over all 16 error-free pairs (ff, fa):
;   1. ok_rank(ar_apply(ff, fa)) = min(ok_rank(ff), ok_rank(fa))
;      (meet semilattice: Loading < Init < Reloading(Ok) < Complete(Ok))
;   2. ar_tag(ar_apply(ff, fa)) = ar_tag(ar_apply(fa, ff))
;      (symmetry of result constructor tag)
; ===========================================================================
(push)
(declare-const ff AR)
(declare-const fa AR)
(assert (not (is_error ff)))
(assert (not (is_error fa)))
(assert
  (not
    (and
      (= (ok_rank (ar_apply ff fa)) (min_int (ok_rank ff) (ok_rank fa)))
      (= (ar_tag (ar_apply ff fa)) (ar_tag (ar_apply fa ff))))))
(echo "CHECK:state_lattice_and_symmetry")
(check-sat)
(pop)

; ===========================================================================
; CHECK 4: applicative_identity
; Over all 6 states v:
;   ar_apply(pure(id), v) = v
; ===========================================================================
(push)
(declare-const id_fn Int)
(declare-const v AR)
(assert (forall ((x Int)) (= (app id_fn x) x)))
(assert (not (= (ar_apply (AR_CompleteOk id_fn) v) v)))
(echo "CHECK:applicative_identity")
(check-sat)
(pop)

; ===========================================================================
; CHECK 5: applicative_interchange
; Over all 6 states u and symbolic y:
;   ar_apply(u, pure(y)) = ar_apply(pure(f => f(y)), u)
; ===========================================================================
(push)
(declare-const apply_y Int)
(declare-const y Int)
(declare-const u AR)
(assert (forall ((f Int)) (= (app apply_y f) (app f y))))
(assert
  (not
    (= (ar_apply u (AR_CompleteOk y))
       (ar_apply (AR_CompleteOk apply_y) u))))
(echo "CHECK:applicative_interchange")
(check-sat)
(pop)

; ===========================================================================
; CHECK 6: applicative_composition
; Over all 216 triples (u, v, w):
;   ar_apply(ar_apply(ar_apply(pure(compose), u), v), w) = ar_apply(u, ar_apply(v, w))
; ===========================================================================
(push)
(declare-const comp_fn Int)
(declare-const u AR)
(declare-const v AR)
(declare-const w AR)
(assert
  (forall ((f Int) (g Int) (x Int))
    (= (app (app (app comp_fn f) g) x)
       (app f (app g x)))))
(assert
  (not
    (= (ar_apply (ar_apply (ar_apply (AR_CompleteOk comp_fn) u) v) w)
       (ar_apply u (ar_apply v w)))))
(echo "CHECK:applicative_composition")
(check-sat)
(pop)
