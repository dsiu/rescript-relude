; Formal verification model for Relude_Js_Promise.toIO and toIOLazy single-shot onDone contract.
;
; Sync commit: 9bf4619 (fix(js-promise): guarantee single-shot onDone in toIO and toIOLazy)
; Covers: src/js/Relude_Js_Promise.res:12-32 (toIO, toIOLazy)
;
; Post-fix model (toIO with settled ref guard; toIOLazy delegates to Relude_IO.suspendIO(() => runPromise()->toIO)):
;   let settled = ref(false)
;   let finish = result =>
;     switch settled.contents {
;     | true => Promise.resolve()
;     | false =>
;       settled := true
;       Promise.resolve(onDone(result))
;     }
;   promise
;   ->Promise.then(v => finish(Ok(v)))
;   ->Promise.catch(e => finish(Error(e)))
;   ->ignore
;
; Logic: QF_LIA (finite-state transition relation over the 2-stage .then -> .catch chain)

(set-logic QF_LIA)

; Symbolic inputs:
;   outcome = 0 => promise resolves with Ok(v)
;   outcome = 1 => promise rejects with Error(e)
(declare-const outcome Int)
(declare-const ok_throws Bool)
(declare-const err_throws Bool)

; State after stage 0 (initial), stage 1 (.then), stage 2 (.catch)
(declare-const settled0 Bool)
(declare-const ok_calls0 Int)
(declare-const err_calls0 Int)
(declare-const rejected0 Bool)

(declare-const settled1 Bool)
(declare-const ok_calls1 Int)
(declare-const err_calls1 Int)
(declare-const rejected1 Bool)

(declare-const settled2 Bool)
(declare-const ok_calls2 Int)
(declare-const err_calls2 Int)
(declare-const rejected2 Bool)

; Input domain
(assert (or (= outcome 0) (= outcome 1)))

; Initial state
(assert (= settled0 false))
(assert (= ok_calls0 0))
(assert (= err_calls0 0))
(assert (= rejected0 (= outcome 1)))

; Stage 1: .then(v => finish(Ok(v))) with settled guard
(assert
  (ite (not rejected0)
    (ite (not settled0)
      (and
        (= settled1 true)
        (= ok_calls1 (+ ok_calls0 1))
        (= err_calls1 err_calls0)
        (= rejected1 ok_throws))
      (and
        (= settled1 settled0)
        (= ok_calls1 ok_calls0)
        (= err_calls1 err_calls0)
        (= rejected1 false)))
    (and
      (= settled1 settled0)
      (= ok_calls1 ok_calls0)
      (= err_calls1 err_calls0)
      (= rejected1 true))))

; Stage 2: .catch(e => finish(Error(e))) with settled guard
(assert
  (ite rejected1
    (ite (not settled1)
      (and
        (= settled2 true)
        (= ok_calls2 ok_calls1)
        (= err_calls2 (+ err_calls1 1))
        (= rejected2 err_throws))
      (and
        (= settled2 settled1)
        (= ok_calls2 ok_calls1)
        (= err_calls2 err_calls1)
        (= rejected2 false)))
    (and
      (= settled2 settled1)
      (= ok_calls2 ok_calls1)
      (= err_calls2 err_calls1)
      (= rejected2 false))))

; Check 1: Single-shot bound (onDone called at most once: ok_calls2 + err_calls2 <= 1)
(echo "CHECK:single_shot_at_most_once")
(push)
(assert (> (+ ok_calls2 err_calls2) 1))
(check-sat)
(pop)

; Check 2: Mutual exclusion (never both Ok and Error)
(echo "CHECK:mutually_exclusive_ok_error")
(push)
(assert (and (> ok_calls2 0) (> err_calls2 0)))
(check-sat)
(pop)

; Check 3: Exact outcome delivery across all throwing/non-throwing onDone callbacks
(echo "CHECK:exact_outcome_delivery")
(push)
(assert
  (not
    (and
      (=> (= outcome 0) (and (= ok_calls2 1) (= err_calls2 0)))
      (=> (= outcome 1) (and (= ok_calls2 0) (= err_calls2 1))))))
(check-sat)
(pop)

; Check 4: Non-throwing onDone exact-once delivery
(echo "CHECK:non_throwing_exact_once")
(push)
(assert (not ok_throws))
(assert (not err_throws))
(assert
  (not
    (and
      (=> (= outcome 0) (and (= ok_calls2 1) (= err_calls2 0)))
      (=> (= outcome 1) (and (= ok_calls2 0) (= err_calls2 1))))))
(check-sat)
(pop)

; Check 5: No unhandled rejection from .catch when promise resolves and onDone(Ok(v)) throws
(echo "CHECK:no_unhandled_rejection_on_ok_throw")
(push)
(assert (= outcome 0))
(assert ok_throws)
(assert rejected2)
(check-sat)
(pop)
