; Formal SMT-LIB2 model of Relude_Throttle and Relude_Debounce timer state machines
; Source:
;   - src/Relude_Throttle.res:22-57 (sync commit ffeb25d)
;     Compiled JS: src/Relude_Throttle.res.mjs:6-52
;   - src/Relude_Debounce.res:43-77 (sync commit ffeb25d)
;     Compiled JS: src/Relude_Debounce.res.mjs:6-47
;
; Run with: z3 -smt2 verification/throttle-debounce-state/timer_state.smt2
;
; Logic: QF_LIA bounded model checking over discrete timer state machines.
;
; Each check asserts the NEGATION of the desired state-coherence invariant:
;   unsat => property PROVED for all action sequences up to the stated bound
;   sat   => counterexample trace exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; 1. Throttle State Machine (src/Relude_Throttle.res:23-42)
; ============================================================================
; State: (th: Bool, ht: Bool, at: Int)
;   th = isThrottled.contents
;   ht = Option.isSome(timerId.contents)
;   at = number of live timers currently scheduled in the JS runtime
;
; Actions (encoded as Int):
;   0 = call_normal         : attempt() with normal f()
;   1 = call_throw          : attempt() where f() throws an exception
;   2 = call_reenter_cancel : attempt() where f() re-entrantly calls cancel()
;   3 = cancel              : cancel()
;   4 = timer_fire          : setTimeout callback fires (if at > 0)
;
; Exact current implementation (src/Relude_Throttle.res:26-42):
;   cancel():
;     clears timerId if Some (at := ht ? at - 1 : at), sets timerId := None.
;     BUG: does NOT reset isThrottled := false.
;   attempt():
;     if isThrottled { () }
;     else {
;       cancel()
;       isThrottled := true
;       f()
;       timerId := Some(setTimeout(() => { isThrottled := false; timerId := None }, delayMS))
;     }

(define-fun th_inv ((th Bool) (ht Bool) (at Int)) Bool
  (and
    (= th (= at 1))
    (<= at 1)
    (>= at 0)))

(define-fun th_step
  ((act Int)
   (th Bool) (ht Bool) (at Int)
   (th2 Bool) (ht2 Bool) (at2 Int))
  Bool
  (let ((at_cancel (ite ht (- at 1) at)))
    (and
      ; Action 0: call_normal
      (=> (= act 0)
        (ite th
          (and (= th2 th) (= ht2 ht) (= at2 at))
          (and (= th2 true) (= ht2 true) (= at2 (+ at_cancel 1)))))

      ; Action 1: call_throw (f() throws before setTimeout is armed)
      (=> (= act 1)
        (ite th
          (and (= th2 th) (= ht2 ht) (= at2 at))
          (and (= th2 true) (= ht2 false) (= at2 at_cancel))))

      ; Action 2: call_reenter_cancel (f() calls cancel() before setTimeout is armed)
      ; Note: cancel() clears timerId (already None after attempt's initial cancel()),
      ; does not clear isThrottled in current code, and then attempt() STILL arms setTimeout.
      (=> (= act 2)
        (ite th
          (and (= th2 th) (= ht2 ht) (= at2 at))
          (and (= th2 true) (= ht2 true) (= at2 (+ at_cancel 1)))))

      ; Action 3: cancel (clears timerId, does NOT clear isThrottled)
      (=> (= act 3)
        (and (= th2 th) (= ht2 false) (= at2 at_cancel)))

      ; Action 4: timer_fire (if at > 0, callback sets isThrottled := false, timerId := None)
      (=> (= act 4)
        (ite (> at 0)
          (and (= th2 false) (= ht2 false) (= at2 (- at 1)))
          (and (= th2 th) (= ht2 ht) (= at2 at)))))))

; ----------------------------------------------------------------------------
; Check 1: throttle_coherence_after_cancel
; 2-step traces over {call_normal (0), cancel (3), timer_fire (4)}.
; Property: at every step, isThrottled == (activeTimers == 1) and activeTimers <= 1.
; ----------------------------------------------------------------------------
(push)
(declare-const th0 Bool) (declare-const ht0 Bool) (declare-const at0 Int)
(declare-const th1 Bool) (declare-const ht1 Bool) (declare-const at1 Int)
(declare-const th2 Bool) (declare-const ht2 Bool) (declare-const at2 Int)
(declare-const a1 Int) (declare-const a2 Int)

(assert (= th0 false)) (assert (= ht0 false)) (assert (= at0 0))
(assert (or (= a1 0) (= a1 3) (= a1 4)))
(assert (or (= a2 0) (= a2 3) (= a2 4)))
(assert (th_step a1 th0 ht0 at0 th1 ht1 at1))
(assert (th_step a2 th1 ht1 at1 th2 ht2 at2))

; Negate invariant at step 1 or step 2
(assert (or (not (th_inv th1 ht1 at1)) (not (th_inv th2 ht2 at2))))

(echo "CHECK:throttle_coherence_after_cancel")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 2: throttle_exception_and_reenter_safety
; 2-step traces over {call_normal (0), call_throw (1), call_reenter_cancel (2),
;                     cancel (3), timer_fire (4)}.
; Property: at every step, isThrottled == (activeTimers == 1) and activeTimers <= 1,
;           and if an unthrottled call triggers re-entrant cancel() inside f(),
;           no timer remains armed after cancel() returns.
; ----------------------------------------------------------------------------
(push)
(declare-const th0 Bool) (declare-const ht0 Bool) (declare-const at0 Int)
(declare-const th1 Bool) (declare-const ht1 Bool) (declare-const at1 Int)
(declare-const th2 Bool) (declare-const ht2 Bool) (declare-const at2 Int)
(declare-const a1 Int) (declare-const a2 Int)

(assert (= th0 false)) (assert (= ht0 false)) (assert (= at0 0))
(assert (and (>= a1 0) (<= a1 4)))
(assert (and (>= a2 0) (<= a2 4)))
(assert (th_step a1 th0 ht0 at0 th1 ht1 at1))
(assert (th_step a2 th1 ht1 at1 th2 ht2 at2))

; Negate invariant at step 1 or step 2, OR re-entrant cancel leaving a live timer
(assert
  (or
    (not (th_inv th1 ht1 at1))
    (not (th_inv th2 ht2 at2))
    (and (= a1 2) (not th0) (or th1 (> at1 0)))
    (and (= a2 2) (not th1) (or th2 (> at2 0)))))

(echo "CHECK:throttle_exception_and_reenter_safety")
(check-sat)
(pop)

; ============================================================================
; 2. Debounce State Machine (src/Relude_Debounce.res:44-64)
; ============================================================================
; State: (hr: Bool, at: Int)
;   hr = Option.isSome(timerId.contents)  (i.e. isScheduled())
;   at = number of live timers currently scheduled in the JS runtime
;
; Actions (encoded as Int):
;   0 = call                    : schedule()
;   1 = cancel                  : cancel()
;   2 = flush                   : flush() (cancel() then normal f())
;   3 = timer_fire_normal       : setTimeout callback fires, normal f()
;   4 = timer_fire_reenter_call : setTimeout callback fires, f() calls debounced.f()
;   5 = timer_fire_throw        : setTimeout callback fires, f() throws
;
; Exact current implementation (src/Relude_Debounce.res:46-64):
;   cancel():
;     clears timerId if Some (at := hr ? at - 1 : at), sets timerId := None.
;   schedule():
;     cancel()
;     timerId := Some(setTimeout(() => { f(); timerId := None }, delayMS))
;   flush():
;     cancel(); f()
;
; BUG in timer callback: f() runs BEFORE `timerId := None`.
;   - If f() calls debounced.f(), schedule() arms a new timer (timerId := Some(newId)),
;     and then the outer callback overwrites timerId := None -> leaked uncancellable timer!
;   - If f() throws, `timerId := None` never runs -> stale timerId (isScheduled()=true, at=0)!

(define-fun db_inv ((hr Bool) (at Int)) Bool
  (and
    (= hr (= at 1))
    (<= at 1)
    (>= at 0)))

(define-fun db_step
  ((act Int)
   (hr Bool) (at Int)
   (hr2 Bool) (at2 Int))
  Bool
  (let ((at_cancel (ite hr (- at 1) at)))
    (and
      ; Action 0: call (schedule)
      (=> (= act 0)
        (and (= hr2 true) (= at2 (+ at_cancel 1))))

      ; Action 1: cancel
      (=> (= act 1)
        (and (= hr2 false) (= at2 at_cancel)))

      ; Action 2: flush (cancel + normal f())
      (=> (= act 2)
        (and (= hr2 false) (= at2 at_cancel)))

      ; Action 3: timer_fire_normal
      (=> (= act 3)
        (ite (> at 0)
          (and (= hr2 false) (= at2 (- at 1)))
          (and (= hr2 hr) (= at2 at))))

      ; Action 4: timer_fire_reenter_call
      ; Firing timer is consumed (at - 1), f() calls schedule() which calls clearTimeout
      ; on the already-fired id (no-op on active timers) and arms a new timer (+1 => at),
      ; then outer callback executes `timerId := None` -> hr2 = false, at2 = at!
      (=> (= act 4)
        (ite (> at 0)
          (and (= hr2 false) (= at2 at))
          (and (= hr2 hr) (= at2 at))))

      ; Action 5: timer_fire_throw
      ; Firing timer is consumed (at - 1), f() throws before `timerId := None` -> hr2 = hr!
      (=> (= act 5)
        (ite (> at 0)
          (and (= hr2 hr) (= at2 (- at 1)))
          (and (= hr2 hr) (= at2 at)))))))

; ----------------------------------------------------------------------------
; Check 3: debounce_normal_coherence
; 3-step traces over {call (0), cancel (1), flush (2), timer_fire_normal (3)}.
; Property: at every step, hasTimerRef == (activeTimers == 1) and activeTimers <= 1.
; ----------------------------------------------------------------------------
(push)
(declare-const hr0 Bool) (declare-const at0 Int)
(declare-const hr1 Bool) (declare-const at1 Int)
(declare-const hr2 Bool) (declare-const at2 Int)
(declare-const hr3 Bool) (declare-const at3 Int)
(declare-const a1 Int) (declare-const a2 Int) (declare-const a3 Int)

(assert (= hr0 false)) (assert (= at0 0))
(assert (and (>= a1 0) (<= a1 3)))
(assert (and (>= a2 0) (<= a2 3)))
(assert (and (>= a3 0) (<= a3 3)))
(assert (db_step a1 hr0 at0 hr1 at1))
(assert (db_step a2 hr1 at1 hr2 at2))
(assert (db_step a3 hr2 at2 hr3 at3))

(assert
  (or
    (not (db_inv hr1 at1))
    (not (db_inv hr2 at2))
    (not (db_inv hr3 at3))))

(echo "CHECK:debounce_normal_coherence")
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; Check 4: debounce_reenter_and_throw_safety
; 3-step traces over {call (0), cancel (1), flush (2), timer_fire_normal (3),
;                     timer_fire_reenter_call (4), timer_fire_throw (5)}.
; Property: at every step, hasTimerRef == (activeTimers == 1) and activeTimers <= 1.
; ----------------------------------------------------------------------------
(push)
(declare-const hr0 Bool) (declare-const at0 Int)
(declare-const hr1 Bool) (declare-const at1 Int)
(declare-const hr2 Bool) (declare-const at2 Int)
(declare-const hr3 Bool) (declare-const at3 Int)
(declare-const a1 Int) (declare-const a2 Int) (declare-const a3 Int)

(assert (= hr0 false)) (assert (= at0 0))
(assert (and (>= a1 0) (<= a1 5)))
(assert (and (>= a2 0) (<= a2 5)))
(assert (and (>= a3 0) (<= a3 5)))
(assert (db_step a1 hr0 at0 hr1 at1))
(assert (db_step a2 hr1 at1 hr2 at2))
(assert (db_step a3 hr2 at2 hr3 at3))

(assert
  (or
    (not (db_inv hr1 at1))
    (not (db_inv hr2 at2))
    (not (db_inv hr3 at3))))

(echo "CHECK:debounce_reenter_and_throw_safety")
(check-sat)
(pop)
