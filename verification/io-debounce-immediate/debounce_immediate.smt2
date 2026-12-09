; Formal SMT-LIB2 model of Relude_IO.debounce(~immediate=true) cooldown timer
; Source:
;   - src/Relude_IO.res:1330-1369 (pre-fix baseline at d069c12)
;     Compiled JS: src/Relude_IO.res.mjs:1905-1962
;
; Run with: z3 -smt2 verification/io-debounce-immediate/debounce_immediate.smt2
;
; Logic: QF_LIA bounded model check of the `Relude_IO.debounce` state machine
; over `{call, tick_timer}` traces.
;
; Semantics modeled:
;   - Handle state is `(cur_has: Bool, cur_tok: Int)` representing
;     `currentlyDebouncedIO.contents` (`None` vs `Some(cur_tok)`).
;   - On `call(immediate, tok)` from state `(cur_has, cur_tok)`:
;       * Leading edge iff `immediate && (not cur_has)`:
;         - Fires immediately (`fired_imm = true`).
;         - Updates `currentlyDebouncedIO := Some(tok)`.
;         - Cooldown timer for `tok` is actually scheduled/run iff
;           `impl_runs_leading_cooldown` is `true`.
;           In pre-fix code (upstream `relude/src/Relude_IO.re:1530-1548`),
;           `immediatelyRanIO->getOrElse(debouncedIO, _)` discards `debouncedIO`
;           without running it, so `active_timer = false`!
;       * Non-leading (`(true, Some(_))` or `(false, _)`):
;         - Does not fire immediately (`fired_imm = false`).
;         - Updates `currentlyDebouncedIO := Some(tok)`.
;         - Caller executes returned `debouncedIO`, so `active_timer = true`.
;   - On `tick_timer(tok, active)` from state `(cur_has, cur_tok)`:
;       * Only active timers can fire (`active = true`).
;       * `should_run = active && cur_has && (cur_tok == tok)`.
;       * If `should_run`, resets `currentlyDebouncedIO := None` (`cur_has' = false`);
;         otherwise state is unchanged.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_IO.res:1330-1369)
; ============================================================================
; Pre-fix baseline (d069c12):
;   Leading call builds `debouncedIO = startDebouncedIO()->flatMap(...)` and
;   then discards it via `immediatelyRanIO->getOrElse(debouncedIO, _)`, so the
;   cooldown timer is NEVER run (`false`).

(define-fun impl_runs_leading_cooldown () Bool
  false)

; ============================================================================
; State Transition Helpers
; ============================================================================

(define-fun is_leading ((immediate Bool) (cur_has Bool)) Bool
  (and immediate (not cur_has)))

(define-fun timer_is_active ((immediate Bool) (cur_has Bool)) Bool
  (ite (is_leading immediate cur_has)
    impl_runs_leading_cooldown
    true))

(define-fun tick_matches ((active Bool) (cur_has Bool) (cur_tok Int) (tok Int)) Bool
  (and active cur_has (= cur_tok tok)))

(define-fun cur_has_after_tick ((active Bool) (cur_has Bool) (cur_tok Int) (tok Int)) Bool
  (ite (tick_matches active cur_has cur_tok tok)
    false
    cur_has))

; ============================================================================
; Check 1: solo_leading_cooldown_liveness
; With immediate=true from None:
;   1. Call 1 (t1) fires immediately and sets Some(t1).
;   2. After intervalMs (timer 1 drains if active), currentlyDebouncedIO MUST
;      return to None.
;   3. Call 2 (t2) arriving after cooldown MUST fire immediately.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(assert (distinct t1 t2))

; Initial state: None
(define-fun imm1 () Bool (is_leading true false))
(define-fun act1 () Bool (timer_is_active true false))
; After call 1: Some(t1)
; Timer 1 drains:
(define-fun has_after_t1 () Bool (cur_has_after_tick act1 true t1 t1))
; Call 2 arrives after cooldown:
(define-fun imm2 () Bool (is_leading true has_after_t1))

(assert (not (and imm1 (not has_after_t1) imm2)))
(echo "CHECK:solo_leading_cooldown_liveness")
(check-sat)
(pop)

; ============================================================================
; Check 2: leading_burst_trailing_and_post_burst_leading
; With immediate=true from None and distinct tokens t1, t2, t3, t4:
;   1. Call 1 (t1) fires immediately -> Some(t1).
;   2. Call 2 (t2) within intervalMs -> trailing (not immediate) -> Some(t2).
;   3. Call 3 (t3) within intervalMs -> trailing (not immediate) -> Some(t3).
;   4. Timer 1 drains -> no-op (superseded by t3).
;   5. Timer 2 drains -> trailing_run_2 = false (superseded by t3).
;   6. Timer 3 drains -> trailing_run_3 = true, resets to None.
;   7. Call 4 (t4) after burst -> fires immediately -> Some(t4).
;   8. Timer 4 drains -> resets to None.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(declare-const t3 Int)
(declare-const t4 Int)
(assert (distinct t1 t2 t3 t4))

; Call 1 from None
(define-fun imm1 () Bool (is_leading true false))
(define-fun act1 () Bool (timer_is_active true false))
; State: (true, t1)

; Call 2 from (true, t1)
(define-fun imm2 () Bool (is_leading true true))
(define-fun act2 () Bool (timer_is_active true true))
; State: (true, t2)

; Call 3 from (true, t2)
(define-fun imm3 () Bool (is_leading true true))
(define-fun act3 () Bool (timer_is_active true true))
; State: (true, t3)

; Timer 1 drains against (true, t3)
(define-fun match1 () Bool (tick_matches act1 true t3 t1))
(define-fun has_after_1 () Bool (cur_has_after_tick act1 true t3 t1))
; Timer 2 drains against (has_after_1, t3)
(define-fun match2 () Bool (tick_matches act2 has_after_1 t3 t2))
(define-fun has_after_2 () Bool (cur_has_after_tick act2 has_after_1 t3 t2))
; Timer 3 drains against (has_after_2, t3)
(define-fun match3 () Bool (tick_matches act3 has_after_2 t3 t3))
(define-fun has_after_3 () Bool (cur_has_after_tick act3 has_after_2 t3 t3))

; Call 4 from (has_after_3, t3)
(define-fun imm4 () Bool (is_leading true has_after_3))
(define-fun act4 () Bool (timer_is_active true has_after_3))
; State after Call 4: (true, t4)
; Timer 4 drains against (true, t4)
(define-fun has_after_4 () Bool (cur_has_after_tick act4 true t4 t4))

(assert (not (and
  imm1
  (not imm2)
  (not imm3)
  (not match1)
  (not match2)
  match3
  (not has_after_3)
  imm4
  (not has_after_4))))
(echo "CHECK:leading_burst_trailing_and_post_burst_leading")
(check-sat)
(pop)

; ============================================================================
; Check 3: leading_cooldown_no_premature_clear
; With immediate=true from None:
;   1. Call 1 (t1) fires immediately -> Some(t1).
;   2. Call 2 (t2) arrives within intervalMs -> Some(t2).
;   3. Timer 1 (Call 1's cooldown) expires before Timer 2:
;      must NOT clear currentlyDebouncedIO (still Some(t2)).
;   4. Timer 2 expires: must run Call 2 and reset to None.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(assert (distinct t1 t2))

(define-fun imm1 () Bool (is_leading true false))
(define-fun act1 () Bool (timer_is_active true false))
(define-fun imm2 () Bool (is_leading true true))
(define-fun act2 () Bool (timer_is_active true true))

; Timer 1 expires against (true, t2)
(define-fun match1 () Bool (tick_matches act1 true t2 t1))
(define-fun has_after_1 () Bool (cur_has_after_tick act1 true t2 t1))

; Timer 2 expires against (has_after_1, t2)
(define-fun match2 () Bool (tick_matches act2 has_after_1 t2 t2))
(define-fun has_after_2 () Bool (cur_has_after_tick act2 has_after_1 t2 t2))

(assert (not (and imm1 (not imm2) (not match1) has_after_1 match2 (not has_after_2))))
(echo "CHECK:leading_cooldown_no_premature_clear")
(check-sat)
(pop)

; ============================================================================
; Check 4: bounded_trace_drain_recovers_to_none
; Bounded symbolic model check over arbitrary 3-step call/noop traces with
; immediate=true (distinct tokens t1, t2, t3):
;   For ANY subset of calls {c1, c2, c3} arriving before timers drain,
;   once all scheduled timers expire in FIFO order, currentlyDebouncedIO
;   MUST always return to None (no permanent lock-up).
; ============================================================================
(push)
(declare-const c1 Bool)
(declare-const c2 Bool)
(declare-const c3 Bool)
(declare-const t1 Int)
(declare-const t2 Int)
(declare-const t3 Int)
(assert (distinct t1 t2 t3))

; Step 1: optional call 1 from (false, 0)
(define-fun act1 () Bool (and c1 (timer_is_active true false)))
(define-fun has1 () Bool c1)
(define-fun tok1 () Int (ite c1 t1 0))

; Step 2: optional call 2 from (has1, tok1)
(define-fun act2 () Bool (and c2 (timer_is_active true has1)))
(define-fun has2 () Bool (or has1 c2))
(define-fun tok2 () Int (ite c2 t2 tok1))

; Step 3: optional call 3 from (has2, tok2)
(define-fun act3 () Bool (and c3 (timer_is_active true has2)))
(define-fun has3 () Bool (or has2 c3))
(define-fun tok3 () Int (ite c3 t3 tok2))

; Drain timers 1, 2, 3 in FIFO order:
(define-fun d1 () Bool (cur_has_after_tick act1 has3 tok3 t1))
(define-fun d2 () Bool (cur_has_after_tick act2 d1 tok3 t2))
(define-fun d3 () Bool (cur_has_after_tick act3 d2 tok3 t3))

; Invariant: after all timers drain, currentlyDebouncedIO MUST be None (not d3).
(assert d3)
(echo "CHECK:bounded_trace_drain_recovers_to_none")
(check-sat)
(pop)

; ============================================================================
; Check 5: non_immediate_regression_safety
; With immediate=false, distinct tokens t1, t2:
;   Neither call fires immediately; timer 1 is superseded; timer 2 runs and
;   resets currentlyDebouncedIO to None.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(assert (distinct t1 t2))

(define-fun imm1 () Bool (is_leading false false))
(define-fun act1 () Bool (timer_is_active false false))
(define-fun imm2 () Bool (is_leading false true))
(define-fun act2 () Bool (timer_is_active false true))

(define-fun match1 () Bool (tick_matches act1 true t2 t1))
(define-fun has_after_1 () Bool (cur_has_after_tick act1 true t2 t1))
(define-fun match2 () Bool (tick_matches act2 has_after_1 t2 t2))
(define-fun has_after_2 () Bool (cur_has_after_tick act2 has_after_1 t2 t2))

(assert (not (and (not imm1) (not imm2) (not match1) has_after_1 match2 (not has_after_2))))
(echo "CHECK:non_immediate_regression_safety")
(check-sat)
(pop)
