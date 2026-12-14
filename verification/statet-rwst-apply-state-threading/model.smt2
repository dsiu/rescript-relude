; Formal SMT-LIB2 model of Relude_StateT.apply and Relude_RWST.applyWithAppendLog
; Source:
;   - src/Relude_StateT.res:78-96 (baseline commit 1a42d09)
;     Compiled JS: src/Relude_StateT.res.mjs:80-94
;   - src/Relude_RWST.res:69-84 (baseline commit 1a42d09)
;     Compiled JS: src/Relude_RWST.res.mjs:58-74
;
; Run with: z3 -smt2 verification/statet-rwst-apply-state-threading/model.smt2
;
; Logic: QF_UFLIA (quantifier-free uninterpreted functions + linear integer arithmetic)
;        Fast and identical across Z3 4.8.12 (Ubuntu CI) and Z3 5.x.
;
; Semantics modeled:
;   - Arbitrary StateT computations ff, fa, u, v, w are modeled via uninterpreted
;     functions mapping input state `s: Int` to `(value: Int, next_state: Int)`.
;   - Arbitrary RWST computations additionally take reader environment `r: Int`
;     and produce a writer log `w: Int` combined via uninterpreted `append_log`.
;   - Function application is modeled via uninterpreted `call(fn, arg)`.
;   - Pre-fix (`impl_*_threads_state = false`):
;     * Runs both `ff` and `fa` on the initial state `s`, discards `s1` from `ff`,
;       and eagerly invokes `fa` even when `ff` fails in the inner monad `M`.
;   - Fixed (`impl_*_threads_state = true`):
;     * Runs `ff` on `s` via `M.flat_map`, threading `s1` into `fa` via `M.map`,
;       so `fa` sees `s1`, final state is `s2 = fa_state(s1)`, and `fa` is never
;       invoked if `ff` fails in `M`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs and arbitrary functions
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_UFLIA)

; ============================================================================
; Current Implementation Under Verification (baseline commit 1a42d09)
; ============================================================================
; Pre-fix baseline:
;   - Relude_StateT.apply evaluates sToMAToBS(s) and sToMAS(s) both on initial s,
;     discarding _s1 (`false`).
;   - Relude_RWST.applyWithAppendLog evaluates runAToB(r, s) and runA(r, s) both
;     on initial s, discarding _s1 (`false`).

(define-fun impl_statet_threads_state () Bool
  false)

(define-fun impl_rwst_threads_state () Bool
  false)

; ============================================================================
; Uninterpreted Functions (arbitrary stateful / RWS computations & application)
; ============================================================================

(declare-fun call (Int Int) Int)
(declare-fun compose_fn (Int Int) Int)

; StateT computations: state -> value / next_state
(declare-fun u_val (Int) Int)
(declare-fun u_state (Int) Int)
(declare-fun v_val (Int) Int)
(declare-fun v_state (Int) Int)
(declare-fun w_val (Int) Int)
(declare-fun w_state (Int) Int)

; RWST computations: (env, state) -> value / next_state / log
(declare-fun ru_val (Int Int) Int)
(declare-fun ru_state (Int Int) Int)
(declare-fun ru_log (Int Int) Int)
(declare-fun rv_val (Int Int) Int)
(declare-fun rv_state (Int Int) Int)
(declare-fun rv_log (Int Int) Int)
(declare-fun rw_val (Int Int) Int)
(declare-fun rw_state (Int Int) Int)
(declare-fun rw_log (Int Int) Int)

; Writer log Monoid
(declare-const EMPTY_LOG Int)
(declare-fun append_log (Int Int) Int)

; ============================================================================
; Check 1: statet_monad_apply_coherence
; For all initial states `s` and arbitrary StateT computations `u` (ff), `v` (fa):
;   apply(u, v) at s == bind(u, f => map(f, v)) at s
;   - value: call(u_val(s), v_val(u_state(s)))
;   - state: v_state(u_state(s))
; ============================================================================
(push)
(declare-const s Int)

(define-fun s1 () Int (u_state s))
(define-fun v_in_state () Int (ite impl_statet_threads_state s1 s))
(define-fun apply_val () Int (call (u_val s) (v_val v_in_state)))
(define-fun apply_state () Int (v_state v_in_state))

(define-fun bind_val () Int (call (u_val s) (v_val s1)))
(define-fun bind_state () Int (v_state s1))

(assert
  (not
    (and
      (= apply_val bind_val)
      (= apply_state bind_state))))

(echo "CHECK:statet_monad_apply_coherence")
(check-sat)
(pop)

; ============================================================================
; Check 2: statet_applicative_interchange
; For all initial states `s`, arbitrary stateful `u`, and pure value `y`:
;   apply(u, pure(y)) at s == apply(pure(f => f(y)), u) at s
;   - LHS: u runs on s -> (u_val(s), s1); pure(y) runs on (s1 if threaded else s)
;   - RHS: pure(f => f(y)) runs on s -> (_, s); u runs on s -> (u_val(s), s1)
; ============================================================================
(push)
(declare-const s Int)
(declare-const y Int)

(define-fun s1 () Int (u_state s))
; LHS: apply(u, pure(y))
(define-fun lhs_val () Int (call (u_val s) y))
(define-fun lhs_state () Int (ite impl_statet_threads_state s1 s))

; RHS: apply(pure(f => f(y)), u)
; pure does not mutate state (s -> s), so both threaded and non-threaded run u on s
(define-fun rhs_val () Int (call (u_val s) y))
(define-fun rhs_state () Int s1)

(assert
  (not
    (and
      (= lhs_val rhs_val)
      (= lhs_state rhs_state))))

(echo "CHECK:statet_applicative_interchange")
(check-sat)
(pop)

; ============================================================================
; Check 3: statet_applicative_composition_and_sequencing
; For all initial states `s` and arbitrary 3-step computations `u`, `v`, `w`:
;   1. Composition: apply(apply(apply(pure(compose), u), v), w) == apply(u, apply(v, w))
;      and both thread s -> u_state(s) -> v_state(u_state(s)) -> w_state(v_state(u_state(s)))
;   2. Sequencing (`u *> v *> w`): final state is w_state(v_state(u_state(s)))
;      and value is w_val(v_state(u_state(s)))
; ============================================================================
(push)
(declare-const s Int)

(define-fun s1 () Int (u_state s))
(define-fun s2 () Int (v_state s1))
(define-fun s3 () Int (w_state s2))

; Left-nested apply: ((pure(compose) <*> u) <*> v) <*> w
; Step 1: pure(compose) <*> u -> state s1 (pure doesn't change s)
; Step 2: (...) <*> v -> v sees s1 if threaded else s -> state v_s_lhs
(define-fun lhs_v_in () Int (ite impl_statet_threads_state s1 s))
(define-fun lhs_v_out () Int (v_state lhs_v_in))
; Step 3: (...) <*> w -> w sees lhs_v_out if threaded else s -> state w_s_lhs
(define-fun lhs_w_in () Int (ite impl_statet_threads_state lhs_v_out s))
(define-fun lhs_w_out () Int (w_state lhs_w_in))
(define-fun lhs_val () Int (call (u_val s) (call (v_val lhs_v_in) (w_val lhs_w_in))))

; Right-nested apply: u <*> (v <*> w)
; Inner (v <*> w) run at input state `rhs_vw_in`:
(define-fun rhs_vw_in () Int (ite impl_statet_threads_state s1 s))
(define-fun rhs_v_out () Int (v_state rhs_vw_in))
(define-fun rhs_w_in () Int (ite impl_statet_threads_state rhs_v_out rhs_vw_in))
(define-fun rhs_w_out () Int (w_state rhs_w_in))
(define-fun rhs_val () Int (call (u_val s) (call (v_val rhs_vw_in) (w_val rhs_w_in))))

; Expected sequential composition / sequencing
(define-fun expected_val () Int (call (u_val s) (call (v_val s1) (w_val s2))))
(define-fun seq_val () Int (w_val lhs_w_in))
(define-fun seq_state () Int lhs_w_out)

(assert
  (not
    (and
      (= lhs_val rhs_val)
      (= lhs_w_out rhs_w_out)
      (= lhs_val expected_val)
      (= lhs_w_out s3)
      (= seq_val (w_val s2))
      (= seq_state s3))))

(echo "CHECK:statet_applicative_composition_and_sequencing")
(check-sat)
(pop)

; ============================================================================
; Check 4: rwst_monad_apply_coherence
; For all envs `r`, initial states `s`, and arbitrary RWST computations `ru`, `rv`:
;   applyWithAppendLog(append, ru, rv) at (r, s)
;     == bindWithAppendLog(append, ru, f => map(f, rv)) at (r, s)
;   - value: call(ru_val(r, s), rv_val(r, s1))
;   - state: rv_state(r, s1)
;   - log:   append_log(ru_log(r, s), rv_log(r, s1))
; ============================================================================
(push)
(declare-const r Int)
(declare-const s Int)

(define-fun s1 () Int (ru_state r s))
(define-fun rv_in_state () Int (ite impl_rwst_threads_state s1 s))

(define-fun apply_val () Int (call (ru_val r s) (rv_val r rv_in_state)))
(define-fun apply_state () Int (rv_state r rv_in_state))
(define-fun apply_log () Int (append_log (ru_log r s) (rv_log r rv_in_state)))

(define-fun bind_val () Int (call (ru_val r s) (rv_val r s1)))
(define-fun bind_state () Int (rv_state r s1))
(define-fun bind_log () Int (append_log (ru_log r s) (rv_log r s1)))

(assert
  (not
    (and
      (= apply_val bind_val)
      (= apply_state bind_state)
      (= apply_log bind_log))))

(echo "CHECK:rwst_monad_apply_coherence")
(check-sat)
(pop)

; ============================================================================
; Check 5: rwst_applicative_interchange_and_composition
; For all envs `r`, initial states `s`, arbitrary RWST `ru`, `rv`, `rw`, and `y`
; (with Monoid identity & associativity on the ground log terms):
;   1. Interchange: apply(ru, pure(y)) == apply(pure(f => f(y)), ru)
;   2. Composition: ((pure(compose) <*> ru) <*> rv) <*> rw == ru <*> (rv <*> rw)
;      and both yield sequential state s3 and log append(w1, append(w2, w3)).
; ============================================================================
(push)
(declare-const r Int)
(declare-const s Int)
(declare-const y Int)

(define-fun s1 () Int (ru_state r s))
(define-fun s2 () Int (rv_state r s1))
(define-fun s3 () Int (rw_state r s2))

(define-fun w1 () Int (ru_log r s))
(define-fun w2 () Int (rv_log r s1))
(define-fun w3 () Int (rw_log r s2))

; Monoid unit & associativity axioms on the ground terms
(assert (= (append_log EMPTY_LOG w1) w1))
(assert (= (append_log w1 EMPTY_LOG) w1))
(assert (= (append_log (append_log w1 w2) w3) (append_log w1 (append_log w2 w3))))

; Interchange
(define-fun ic_lhs_val () Int (call (ru_val r s) y))
(define-fun ic_lhs_state () Int (ite impl_rwst_threads_state s1 s))
(define-fun ic_lhs_log () Int (append_log w1 EMPTY_LOG))

(define-fun ic_rhs_val () Int (call (ru_val r s) y))
(define-fun ic_rhs_state () Int s1)
(define-fun ic_rhs_log () Int (append_log EMPTY_LOG w1))

; Composition LHS: ((pure(compose) <*> ru) <*> rv) <*> rw
(define-fun c_lhs_v_in () Int (ite impl_rwst_threads_state s1 s))
(define-fun c_lhs_v_out () Int (rv_state r c_lhs_v_in))
(define-fun c_lhs_w_in () Int (ite impl_rwst_threads_state c_lhs_v_out s))
(define-fun c_lhs_w_out () Int (rw_state r c_lhs_w_in))
(define-fun c_lhs_val () Int (call (ru_val r s) (call (rv_val r c_lhs_v_in) (rw_val r c_lhs_w_in))))
(define-fun c_lhs_log () Int
  (append_log (append_log (append_log EMPTY_LOG w1) (rv_log r c_lhs_v_in)) (rw_log r c_lhs_w_in)))

; Composition RHS: ru <*> (rv <*> rw)
(define-fun c_rhs_vw_in () Int (ite impl_rwst_threads_state s1 s))
(define-fun c_rhs_v_out () Int (rv_state r c_rhs_vw_in))
(define-fun c_rhs_w_in () Int (ite impl_rwst_threads_state c_rhs_v_out c_rhs_vw_in))
(define-fun c_rhs_w_out () Int (rw_state r c_rhs_w_in))
(define-fun c_rhs_val () Int (call (ru_val r s) (call (rv_val r c_rhs_vw_in) (rw_val r c_rhs_w_in))))
(define-fun c_rhs_log () Int
  (append_log w1 (append_log (rv_log r c_rhs_vw_in) (rw_log r c_rhs_w_in))))

(assert
  (not
    (and
      (= ic_lhs_val ic_rhs_val)
      (= ic_lhs_state ic_rhs_state)
      (= ic_lhs_log ic_rhs_log)
      (= c_lhs_val c_rhs_val)
      (= c_lhs_w_out c_rhs_w_out)
      (= c_lhs_log c_rhs_log)
      (= c_lhs_w_out s3)
      (= c_lhs_log (append_log w1 (append_log w2 w3))))))

(echo "CHECK:rwst_applicative_interchange_and_composition")
(check-sat)
(pop)

; ============================================================================
; Check 6: inner_monad_short_circuit_coherence
; For both StateT and RWST over a failing inner monad M (e.g. Option/Result):
;   When `ff` fails (`m_ok = false`), `fa` must NOT be invoked (`fa_invoked == m_ok`),
;   matching `bind(ff, f => map(f, fa))`.
; ============================================================================
(push)
(declare-const m_ok Bool)

(define-fun statet_fa_invoked () Bool (ite impl_statet_threads_state m_ok true))
(define-fun rwst_fa_invoked () Bool (ite impl_rwst_threads_state m_ok true))

(assert
  (not
    (and
      (= statet_fa_invoked m_ok)
      (= rwst_fa_invoked m_ok))))

(echo "CHECK:inner_monad_short_circuit_coherence")
(check-sat)
(pop)
