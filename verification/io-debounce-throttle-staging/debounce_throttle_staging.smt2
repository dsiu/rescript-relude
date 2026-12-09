; Formal SMT-LIB2 model of Relude_IO.debounce and Relude_IO.throttle staging
; Source:
;   - src/Relude_IO.res:1330-1409 (sync commit af57a77, pre-fix baseline)
;     Compiled JS: src/Relude_IO.res.mjs:1905-1986
;
; Run with: z3 -smt2 verification/io-debounce-throttle-staging/debounce_throttle_staging.smt2
;
; Logic: QF_LIA modeling per-call fresh `ref` allocation (pre-fix flat uncurried
; signature `(..., io, a)`) vs per-handle persistent `ref` allocation (post-fix
; staged closure signature `(..., io) => a => ...`).
;
; Semantics modeled:
;   1. `debounce` (non-immediate):
;      - Each call `k` allocates a distinct delay token ID `t_k` and writes
;        `Some(t_k)` to its `currentlyDebouncedIO` ref.
;      - Under per-handle staging (`impl_persists_ref_per_handle = true`), all
;        calls on the same handle `h` share the same ref slot; calls on distinct
;        handles (`h1 != h2`) have independent ref slots.
;      - Under flat per-call allocation (`impl_persists_ref_per_handle = false`),
;        every call allocates a fresh ref slot, so prior calls are never
;        overwritten and never cancelled.
;      - When token `t_k` fires, `shouldRun_k` is true iff the ref slot visible
;        to call `k` still holds `Some(t_k)`; if true, that slot resets to `None`.
;   2. `throttle`:
;      - Under per-handle staging (`impl_persists_ref_per_handle = true`), a
;        handle `h` holds `(is_throttled, expires_at)` across calls. A call at
;        time `tau` first applies timer expiry (`tau >= expires_at => not throttled`).
;        If throttled, it is suppressed (`ran = false`) and state is unchanged;
;        otherwise it runs (`ran = true`) and arms `(true, tau + interval_ms)`.
;      - Under flat per-call allocation (`impl_persists_ref_per_handle = false`),
;        every call starts with a fresh `currentlyThrottled = false`, so it
;        always runs regardless of prior calls within `interval_ms`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_IO.res:1330-1409)
; ============================================================================
; Pre-fix baseline (commit af57a77):
;   debounce: (~immediate=?, ~intervalMs=?, 'r => t<'a, 'e>, 'r) => t<option<'a>, 'e>
;   throttle: (~intervalMs=?, 'r => t<'a, 'e>, 'r) => t<option<'a>, 'e>
; Flat uncurried functions allocate a fresh ref on every call (`false`).
; Post-fix staged functions return `'r => t<option<'a>, 'e>` and persist the
; ref per handle (`true`).

(define-fun impl_persists_ref_per_handle () Bool
  false)

; ============================================================================
; Debounce State Model (non-immediate)
; ============================================================================
; A handle's `currentlyDebouncedIO` is modeled as `(has_ref: Bool, token: Int)`.
;
; When call `k` with token `tok` invokes handle `h`, what does the ref visible
; to an earlier call `i` (with token `tok_i` on handle `h_i`) hold?
;   - If `impl_persists_ref_per_handle` and `h == h_i`, the later call overwrites
;     the shared ref with `Some(tok)`.
;   - Otherwise (flat per-call ref, or distinct handle `h != h_i`), call `i`'s
;     ref is untouched.

(define-fun debounce_ref_after_call
  ((same_handle Bool) (prev_tok Int) (new_tok Int)) Int
  (ite (and impl_persists_ref_per_handle same_handle)
    new_tok
    prev_tok))

(define-fun debounce_should_run ((observed_has Bool) (observed_tok Int) (my_tok Int)) Bool
  (and observed_has (= observed_tok my_tok)))

; ============================================================================
; Throttle State Model
; ============================================================================
; Given handle state before a call `(was_throttled, expires_at)` on the same
; handle, compute whether the call sees itself as throttled at time `tau`:
;   - Under per-handle staging: throttled iff `was_throttled` and `tau < expires_at`.
;   - Under flat per-call ref: always `false` (fresh `ref(false)` every call).

(define-fun throttle_sees_throttled
  ((same_handle Bool) (was_throttled Bool) (expires_at Int) (tau Int)) Bool
  (ite (and impl_persists_ref_per_handle same_handle)
    (and was_throttled (< tau expires_at))
    false))

(define-fun throttle_call_runs
  ((same_handle Bool) (was_throttled Bool) (expires_at Int) (tau Int)) Bool
  (not (throttle_sees_throttled same_handle was_throttled expires_at tau)))

(define-fun throttle_next_throttled
  ((same_handle Bool) (was_throttled Bool) (expires_at Int) (tau Int)) Bool
  (ite (throttle_call_runs same_handle was_throttled expires_at tau)
    true
    (throttle_sees_throttled same_handle was_throttled expires_at tau)))

(define-fun throttle_next_expires
  ((same_handle Bool) (was_throttled Bool) (expires_at Int) (tau Int) (interval_ms Int)) Int
  (ite (throttle_call_runs same_handle was_throttled expires_at tau)
    (+ tau interval_ms)
    expires_at))

; ============================================================================
; Check 1: debounce_cancels_superseded_calls
; In a rapid burst of 3 calls (distinct tokens t1, t2, t3) on the same handle
; before any timer expires, calls 1 and 2 must be cancelled (shouldRun = false)
; and only call 3 must run (shouldRun = true), resetting handle state to None.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(declare-const t3 Int)
(assert (distinct t1 t2 t3))

; Ref token observed by call 1 after calls 2 and 3 arrive on the same handle:
(define-fun obs1 () Int
  (debounce_ref_after_call true (debounce_ref_after_call true t1 t2) t3))
; Ref token observed by call 2 after call 3 arrives on the same handle:
(define-fun obs2 () Int
  (debounce_ref_after_call true t2 t3))
; Ref token observed by call 3 (latest call):
(define-fun obs3 () Int t3)

(define-fun run1 () Bool (debounce_should_run true obs1 t1))
(define-fun run2 () Bool (debounce_should_run true obs2 t2))
(define-fun run3 () Bool (debounce_should_run true obs3 t3))
; After call 3 runs, handle resets to None (has_ref = false):
(define-fun after_has_ref () Bool (not run3))

(assert (not (and (not run1) (not run2) run3 (not after_has_ref))))
(echo "CHECK:debounce_cancels_superseded_calls")
(check-sat)
(pop)

; ============================================================================
; Check 2: debounce_runs_after_expiry
; After a debounced burst finishes (handle ref reset to None), a subsequent
; call t4 on the same handle sets Some(t4) and runs when its timer expires.
; ============================================================================
(push)
(declare-const t3 Int)
(declare-const t4 Int)
(assert (distinct t3 t4))

; Call 4 arrives after handle ref was cleared to None; no newer call supersedes t4.
(define-fun run4 () Bool (debounce_should_run true t4 t4))
(assert (not run4))
(echo "CHECK:debounce_runs_after_expiry")
(check-sat)
(pop)

; ============================================================================
; Check 3: debounce_handle_isolation
; Calls on two independent handles (h1 != h2) must not cancel each other:
; calling h2 with t2 while h1 has pending t1 leaves h1's ref at t1, so both
; h1 and h2 run when their timers expire.
; ============================================================================
(push)
(declare-const t1 Int)
(declare-const t2 Int)
(assert (distinct t1 t2))

; same_handle = false because h1 != h2:
(define-fun obs_h1 () Int (debounce_ref_after_call false t1 t2))
(define-fun obs_h2 () Int t2)
(define-fun run_h1 () Bool (debounce_should_run true obs_h1 t1))
(define-fun run_h2 () Bool (debounce_should_run true obs_h2 t2))

(assert (not (and run_h1 run_h2)))
(echo "CHECK:debounce_handle_isolation")
(check-sat)
(pop)

; ============================================================================
; Check 4: throttle_suppresses_within_interval
; For any interval_ms > 0 and calls at tau1 <= tau2 <= tau3 < tau1 + interval_ms
; on the same handle, call 1 runs and calls 2 & 3 are suppressed.
; ============================================================================
(push)
(declare-const interval_ms Int)
(declare-const tau1 Int)
(declare-const tau2 Int)
(declare-const tau3 Int)
(assert (> interval_ms 0))
(assert (<= tau1 tau2))
(assert (<= tau2 tau3))
(assert (< tau3 (+ tau1 interval_ms)))

; Initial state: not throttled
(define-fun r1 () Bool (throttle_call_runs true false 0 tau1))
(define-fun th1 () Bool (throttle_next_throttled true false 0 tau1))
(define-fun ex1 () Int (throttle_next_expires true false 0 tau1 interval_ms))

; Call 2 at tau2
(define-fun r2 () Bool (throttle_call_runs true th1 ex1 tau2))
(define-fun th2 () Bool (throttle_next_throttled true th1 ex1 tau2))
(define-fun ex2 () Int (throttle_next_expires true th1 ex1 tau2 interval_ms))

; Call 3 at tau3
(define-fun r3 () Bool (throttle_call_runs true th2 ex2 tau3))

(assert (not (and r1 (not r2) (not r3))))
(echo "CHECK:throttle_suppresses_within_interval")
(check-sat)
(pop)

; ============================================================================
; Check 5: throttle_allows_after_interval
; For any interval_ms > 0 and calls at tau1 <= tau2 < tau1 + interval_ms <= tau4
; on the same handle, call 1 runs, call 2 is suppressed, and call 4 after
; timer expiry runs and re-arms throttle until tau4 + interval_ms.
; ============================================================================
(push)
(declare-const interval_ms Int)
(declare-const tau1 Int)
(declare-const tau2 Int)
(declare-const tau4 Int)
(assert (> interval_ms 0))
(assert (<= tau1 tau2))
(assert (< tau2 (+ tau1 interval_ms)))
(assert (>= tau4 (+ tau1 interval_ms)))

(define-fun r1 () Bool (throttle_call_runs true false 0 tau1))
(define-fun th1 () Bool (throttle_next_throttled true false 0 tau1))
(define-fun ex1 () Int (throttle_next_expires true false 0 tau1 interval_ms))

(define-fun r2 () Bool (throttle_call_runs true th1 ex1 tau2))
(define-fun th2 () Bool (throttle_next_throttled true th1 ex1 tau2))
(define-fun ex2 () Int (throttle_next_expires true th1 ex1 tau2 interval_ms))

(define-fun r4 () Bool (throttle_call_runs true th2 ex2 tau4))
(define-fun th4 () Bool (throttle_next_throttled true th2 ex2 tau4))
(define-fun ex4 () Int (throttle_next_expires true th2 ex2 tau4 interval_ms))

(assert (not (and r1 (not r2) r4 th4 (= ex4 (+ tau4 interval_ms)))))
(echo "CHECK:throttle_allows_after_interval")
(check-sat)
(pop)

; ============================================================================
; Check 6: throttle_handle_isolation
; For any interval_ms > 0 and tau1 <= tau2 < tau1 + interval_ms on two distinct
; handles (h1 != h2), throttling h1 at tau1 must not suppress h2 at tau2.
; ============================================================================
(push)
(declare-const interval_ms Int)
(declare-const tau1 Int)
(declare-const tau2 Int)
(assert (> interval_ms 0))
(assert (<= tau1 tau2))
(assert (< tau2 (+ tau1 interval_ms)))

(define-fun r_h1 () Bool (throttle_call_runs true false 0 tau1))
(define-fun th_h1 () Bool (throttle_next_throttled true false 0 tau1))
(define-fun ex_h1 () Int (throttle_next_expires true false 0 tau1 interval_ms))

; Distinct handle h2 (same_handle = false) is not affected by h1's throttle:
(define-fun r_h2 () Bool (throttle_call_runs false th_h1 ex_h1 tau2))

(assert (not (and r_h1 r_h2)))
(echo "CHECK:throttle_handle_isolation")
(check-sat)
(pop)
