; Formal SMT-LIB2 model of Relude_Timer.repeatTimes interval state machine
; Source:
;   - src/Relude_Timer.res:28-40 (sync commit b64757c — pre-fix baseline)
;     Compiled JS: src/Relude_Timer.res.mjs:20-41
;
; Run with: z3 -smt2 verification/timer-repeat-times/repeat_times.smt2
;
; Logic: QF_LIA bounded model checking over the discrete interval state machine.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all action sequences and symbolic `times`
;   sat   => counterexample trace exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Relude_Timer.repeatTimes State Machine (PRE-FIX BASELINE: src/Relude_Timer.res:28-40)
; ============================================================================
; Parameter:
;   times : Int (symbolic — negative, zero, or positive)
;
; State: (ht: Bool, at: Int, cc: Int, inv: Int, rc: Int)
;   ht  = Option.isSome(timerId.contents)
;   at  = number of live intervals currently scheduled in the JS runtime (0 or 1)
;   cc  = callCount.contents
;   inv = total invocations of f() (including throwing calls)
;   rc  = redundant clearInterval calls (clearInterval invoked when at == 0)
;
; Actions (encoded as Int):
;   0 = tick_normal         : interval callback fires (if at > 0), f() returns normally
;   1 = tick_throw          : interval callback fires (if at > 0), f() throws an exception
;   2 = tick_reenter_cancel : interval callback fires (if at > 0), f() re-entrantly calls cancel()
;   3 = cancel              : caller calls cancel()
;
; Exact pre-fix implementation (src/Relude_Timer.res:28-40):
;   let timerId = ref(None)
;   let cancel = () => timerId.contents->(Relude_Option.forEach(x => clearInterval(x), _))
;   let callCount = ref(0)
;   timerId := Some(setInterval(() => {
;     f()
;     callCount := callCount.contents + 1
;     if callCount.contents == times {
;       cancel()
;     }
;   }, delayMS))
;   cancel
;
; Modeled pre-fix behavior:
;   - Init unconditionally schedules setInterval even when times <= 0:
;       ht0 = true, at0 = 1, cc0 = 0, inv0 = 0, rc0 = 0
;   - cancel() calls clearInterval whenever ht is true, but NEVER resets timerId := None
;     (so ht stays true, and subsequent cancel() calls increment rc).
;   - Callback invokes f() BEFORE incrementing callCount and checking `callCount == times`:
;       * On tick_throw, callCount is NOT incremented and cancel() is NOT called.
;       * On tick_reenter_cancel, f() calls cancel() (clearing interval, ht stays true),
;         then callCount increments, and if callCount == times, cancel() runs again (rc + 1).

(define-fun rt_init
  ((times Int) (ht Bool) (at Int) (cc Int) (inv Int) (rc Int))
  Bool
  (and
    (= ht true)
    (= at 1)
    (= cc 0)
    (= inv 0)
    (= rc 0)))

(define-fun rt_step
  ((times Int) (act Int)
   (ht Bool) (at Int) (cc Int) (inv Int) (rc Int)
   (ht2 Bool) (at2 Int) (cc2 Int) (inv2 Int) (rc2 Int))
  Bool
  (let ((at_cancel (ite (and ht (> at 0)) (- at 1) at))
        (rc_cancel (ite (and ht (= at 0)) (+ rc 1) rc)))
    (and
      ; Action 0: tick_normal
      ; If at > 0: f() runs (inv + 1), cc := cc + 1, if cc + 1 == times then cancel().
      ; Note: cancel() leaves ht unchanged (true).
      (=> (= act 0)
        (ite (> at 0)
          (let ((cc_next (+ cc 1)))
            (and
              (= inv2 (+ inv 1))
              (= cc2 cc_next)
              (= ht2 ht)
              (ite (= cc_next times)
                (and (= at2 at_cancel) (= rc2 rc_cancel))
                (and (= at2 at) (= rc2 rc)))))
          (and (= ht2 ht) (= at2 at) (= cc2 cc) (= inv2 inv) (= rc2 rc))))

      ; Action 1: tick_throw
      ; If at > 0: f() runs (inv + 1) and throws; callCount increment and cancel() are skipped!
      (=> (= act 1)
        (ite (> at 0)
          (and (= ht2 ht) (= at2 at) (= cc2 cc) (= inv2 (+ inv 1)) (= rc2 rc))
          (and (= ht2 ht) (= at2 at) (= cc2 cc) (= inv2 inv) (= rc2 rc))))

      ; Action 2: tick_reenter_cancel
      ; If at > 0: f() runs (inv + 1) and calls cancel() -> (at_mid, rc_mid), ht stays true;
      ; then cc := cc + 1; if cc + 1 == times, cancel() runs AGAIN on (ht, at_mid).
      (=> (= act 2)
        (ite (> at 0)
          (let ((cc_next (+ cc 1))
                (at_mid at_cancel)
                (rc_mid rc_cancel))
            (and
              (= inv2 (+ inv 1))
              (= cc2 cc_next)
              (= ht2 ht)
              (ite (= cc_next times)
                (and
                  (= at2 (ite (and ht (> at_mid 0)) (- at_mid 1) at_mid))
                  (= rc2 (ite (and ht (= at_mid 0)) (+ rc_mid 1) rc_mid)))
                (and (= at2 at_mid) (= rc2 rc_mid)))))
          (and (= ht2 ht) (= at2 at) (= cc2 cc) (= inv2 inv) (= rc2 rc))))

      ; Action 3: cancel
      ; Calls clearInterval if ht is true, never resets ht to false.
      (=> (= act 3)
        (and
          (= ht2 ht)
          (= at2 at_cancel)
          (= cc2 cc)
          (= inv2 inv)
          (= rc2 rc_cancel))))))

; ----------------------------------------------------------------------------
; Check 1: non_positive_times_no_interval
; For all times <= 0, over all 2-step traces of {0, 1, 2, 3}:
; Property: at == 0, ht == false, inv == 0, rc == 0 at steps 0, 1, and 2.
; ----------------------------------------------------------------------------
(push)
(declare-const times Int)
(declare-const ht0 Bool) (declare-const at0 Int) (declare-const cc0 Int) (declare-const inv0 Int) (declare-const rc0 Int)
(declare-const ht1 Bool) (declare-const at1 Int) (declare-const cc1 Int) (declare-const inv1 Int) (declare-const rc1 Int)
(declare-const ht2 Bool) (declare-const at2 Int) (declare-const cc2 Int) (declare-const inv2 Int) (declare-const rc2 Int)
(declare-const a1 Int) (declare-const a2 Int)

(assert (<= times 0))
(assert (rt_init times ht0 at0 cc0 inv0 rc0))
(assert (and (>= a1 0) (<= a1 3)))
(assert (and (>= a2 0) (<= a2 3)))
(assert (rt_step times a1 ht0 at0 cc0 inv0 rc0 ht1 at1 cc1 inv1 rc1))
(assert (rt_step times a2 ht1 at1 cc1 inv1 rc1 ht2 at2 cc2 inv2 rc2))

(assert
  (or
    (not (and (= at0 0) (= ht0 false) (= inv0 0) (= rc0 0)))
    (not (and (= at1 0) (= ht1 false) (= inv1 0) (= rc1 0)))
    (not (and (= at2 0) (= ht2 false) (= inv2 0) (= rc2 0)))))

(echo "CHECK:non_positive_times_no_interval")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 2: positive_times_invocation_bound_and_termination
; For all symbolic times >= 1, over all 4-step traces of {0, 1, 2, 3}:
; Property: at every step, inv <= times, 0 <= at <= 1, and (inv == times) => (at == 0).
; ----------------------------------------------------------------------------
(push)
(declare-const times Int)
(declare-const ht0 Bool) (declare-const at0 Int) (declare-const cc0 Int) (declare-const inv0 Int) (declare-const rc0 Int)
(declare-const ht1 Bool) (declare-const at1 Int) (declare-const cc1 Int) (declare-const inv1 Int) (declare-const rc1 Int)
(declare-const ht2 Bool) (declare-const at2 Int) (declare-const cc2 Int) (declare-const inv2 Int) (declare-const rc2 Int)
(declare-const ht3 Bool) (declare-const at3 Int) (declare-const cc3 Int) (declare-const inv3 Int) (declare-const rc3 Int)
(declare-const ht4 Bool) (declare-const at4 Int) (declare-const cc4 Int) (declare-const inv4 Int) (declare-const rc4 Int)
(declare-const a1 Int) (declare-const a2 Int) (declare-const a3 Int) (declare-const a4 Int)

(assert (>= times 1))
(assert (rt_init times ht0 at0 cc0 inv0 rc0))
(assert (and (>= a1 0) (<= a1 3)))
(assert (and (>= a2 0) (<= a2 3)))
(assert (and (>= a3 0) (<= a3 3)))
(assert (and (>= a4 0) (<= a4 3)))
(assert (rt_step times a1 ht0 at0 cc0 inv0 rc0 ht1 at1 cc1 inv1 rc1))
(assert (rt_step times a2 ht1 at1 cc1 inv1 rc1 ht2 at2 cc2 inv2 rc2))
(assert (rt_step times a3 ht2 at2 cc2 inv2 rc2 ht3 at3 cc3 inv3 rc3))
(assert (rt_step times a4 ht3 at3 cc3 inv3 rc3 ht4 at4 cc4 inv4 rc4))

(define-fun bound_ok ((t Int) (a Int) (i Int)) Bool
  (and
    (<= i t)
    (>= a 0)
    (<= a 1)
    (=> (= i t) (= a 0))))

(assert
  (or
    (not (bound_ok times at1 inv1))
    (not (bound_ok times at2 inv2))
    (not (bound_ok times at3 inv3))
    (not (bound_ok times at4 inv4))))

(echo "CHECK:positive_times_invocation_bound_and_termination")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 3: cancel_coherence_and_idempotency
; For all symbolic times (any Int), over all 4-step traces of {0, 1, 2, 3}:
; Property: at every step, ht == (at == 1), 0 <= at <= 1, and rc == 0
;           (no stale timerId ref and no redundant clearInterval calls).
; ----------------------------------------------------------------------------
(push)
(declare-const times Int)
(declare-const ht0 Bool) (declare-const at0 Int) (declare-const cc0 Int) (declare-const inv0 Int) (declare-const rc0 Int)
(declare-const ht1 Bool) (declare-const at1 Int) (declare-const cc1 Int) (declare-const inv1 Int) (declare-const rc1 Int)
(declare-const ht2 Bool) (declare-const at2 Int) (declare-const cc2 Int) (declare-const inv2 Int) (declare-const rc2 Int)
(declare-const ht3 Bool) (declare-const at3 Int) (declare-const cc3 Int) (declare-const inv3 Int) (declare-const rc3 Int)
(declare-const ht4 Bool) (declare-const at4 Int) (declare-const cc4 Int) (declare-const inv4 Int) (declare-const rc4 Int)
(declare-const a1 Int) (declare-const a2 Int) (declare-const a3 Int) (declare-const a4 Int)

(assert (rt_init times ht0 at0 cc0 inv0 rc0))
(assert (and (>= a1 0) (<= a1 3)))
(assert (and (>= a2 0) (<= a2 3)))
(assert (and (>= a3 0) (<= a3 3)))
(assert (and (>= a4 0) (<= a4 3)))
(assert (rt_step times a1 ht0 at0 cc0 inv0 rc0 ht1 at1 cc1 inv1 rc1))
(assert (rt_step times a2 ht1 at1 cc1 inv1 rc1 ht2 at2 cc2 inv2 rc2))
(assert (rt_step times a3 ht2 at2 cc2 inv2 rc2 ht3 at3 cc3 inv3 rc3))
(assert (rt_step times a4 ht3 at3 cc3 inv3 rc3 ht4 at4 cc4 inv4 rc4))

(define-fun coh_ok ((h Bool) (a Int) (r Int)) Bool
  (and
    (= h (= a 1))
    (>= a 0)
    (<= a 1)
    (= r 0)))

(assert
  (or
    (not (coh_ok ht0 at0 rc0))
    (not (coh_ok ht1 at1 rc1))
    (not (coh_ok ht2 at2 rc2))
    (not (coh_ok ht3 at3 rc3))
    (not (coh_ok ht4 at4 rc4))))

(echo "CHECK:cancel_coherence_and_idempotency")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 4: normal_positive_exact_count
; For all times in [1, 4], after 4 normal ticks (no cancel, no throw):
; Property: inv == times and at == 0.
; ----------------------------------------------------------------------------
(push)
(declare-const times Int)
(declare-const ht0 Bool) (declare-const at0 Int) (declare-const cc0 Int) (declare-const inv0 Int) (declare-const rc0 Int)
(declare-const ht1 Bool) (declare-const at1 Int) (declare-const cc1 Int) (declare-const inv1 Int) (declare-const rc1 Int)
(declare-const ht2 Bool) (declare-const at2 Int) (declare-const cc2 Int) (declare-const inv2 Int) (declare-const rc2 Int)
(declare-const ht3 Bool) (declare-const at3 Int) (declare-const cc3 Int) (declare-const inv3 Int) (declare-const rc3 Int)
(declare-const ht4 Bool) (declare-const at4 Int) (declare-const cc4 Int) (declare-const inv4 Int) (declare-const rc4 Int)

(assert (and (>= times 1) (<= times 4)))
(assert (rt_init times ht0 at0 cc0 inv0 rc0))
(assert (rt_step times 0 ht0 at0 cc0 inv0 rc0 ht1 at1 cc1 inv1 rc1))
(assert (rt_step times 0 ht1 at1 cc1 inv1 rc1 ht2 at2 cc2 inv2 rc2))
(assert (rt_step times 0 ht2 at2 cc2 inv2 rc2 ht3 at3 cc3 inv3 rc3))
(assert (rt_step times 0 ht3 at3 cc3 inv3 rc3 ht4 at4 cc4 inv4 rc4))

(assert (not (and (= inv4 times) (= at4 0))))

(echo "CHECK:normal_positive_exact_count")
(check-sat)
(pop)
