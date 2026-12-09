; Formal SMT-LIB2 model of Relude_IO.debounce token equality check
; Source:
;   - src/Relude_IO.res:1330-1372 (sync commit ac7570f, pre-fix baseline)
;     Compiled JS: src/Relude_IO.res.mjs:1906-1958
;
; Run with: z3 -smt2 verification/io-debounce-equality/debounce_equality.smt2
;
; Logic: QF_LIA modeling functional Async IO tokens (produced by `delay(intervalMs)`)
; compared via structural equality (`==` / `Primitive_object.equal`) vs physical
; identity (`===`).
;
; Semantics of ReScript runtime `Primitive_object.equal(a, b)` on `Async(fn)` values:
;   - Each `delay(intervalMs)` allocates a fresh `{ TAG: "Async", _0: onDone => ... }`
;     record containing a JavaScript function closure, uniquely identified by `id: Int`.
;   - If `id1 == id2` (same object reference): `a === b` short-circuits to `true` (no throw).
;   - If `id1 != id2` (distinct closures): structural recursion compares `_0` (a function),
;     which throws `Invalid_argument("equal: functional value")`.
;
; Semantics of physical identity (`===`):
;   - Total (never throws for any `id1`, `id2`), returns `true` iff `id1 == id2`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic token IDs and states
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Equality Models for Functional `Async` Tokens
; ============================================================================

; Structural equality (`==` / `Primitive_object.equal`) on Async(fn) records:
(define-fun structural_eq_throws ((id1 Int) (id2 Int)) Bool
  (not (= id1 id2)))

(define-fun structural_eq_result ((id1 Int) (id2 Int)) Bool
  (= id1 id2))

; Physical identity (`===`) on Async(fn) records:
(define-fun physical_eq_throws ((id1 Int) (id2 Int)) Bool
  false)

(define-fun physical_eq_result ((id1 Int) (id2 Int)) Bool
  (= id1 id2))

; ============================================================================
; Current Implementation Under Verification (src/Relude_IO.res:1342)
; ============================================================================
; Pre-fix baseline (commit ac7570f):
;   currentlyDebouncedIO.contents->Relude_Option_Base.fold(false, "=="(debouncedIO, ...), _)
; Compiles to:
;   Relude_Option_Base.fold(false, extra => Primitive_object.equal(debouncedIO, extra), __x)

(define-fun impl_eq_throws ((id1 Int) (id2 Int)) Bool
  (structural_eq_throws id1 id2))

(define-fun impl_eq_result ((id1 Int) (id2 Int)) Bool
  (structural_eq_result id1 id2))

; Models:
;   currentlyDebouncedIO.contents->Relude_Option_Base.fold(false, eq(debouncedIO, _))
; where `has_current` represents `Option.isSome(currentlyDebouncedIO.contents)`,
; `current_id` is the token ID inside `Some(current)`, and `debounced_id` is the
; token ID captured by the completing `startDebouncedIO` callback.
(define-fun debounce_check_throws ((has_current Bool) (current_id Int) (debounced_id Int)) Bool
  (ite has_current
    (impl_eq_throws debounced_id current_id)
    false))

(define-fun debounce_check_should_run ((has_current Bool) (current_id Int) (debounced_id Int)) Bool
  (ite has_current
    (and (not (impl_eq_throws debounced_id current_id))
         (impl_eq_result debounced_id current_id))
    false))

; ============================================================================
; Check 1: totality_no_throw
; For all states and token IDs, the debounce identity check must NEVER throw.
; ============================================================================
(push)
(declare-const has_current Bool)
(declare-const current_id Int)
(declare-const debounced_id Int)
(assert (debounce_check_throws has_current current_id debounced_id))
(echo "CHECK:totality_no_throw")
(check-sat)
(pop)

; ============================================================================
; Check 2: exact_token_identity_match
; When `currentlyDebouncedIO == Some(debouncedIO)` (same token ID), the check
; must not throw and must return `shouldRunIO = true`.
; ============================================================================
(push)
(declare-const current_id Int)
(declare-const debounced_id Int)
(assert (= current_id debounced_id))
(assert (not (and (not (debounce_check_throws true current_id debounced_id))
                  (debounce_check_should_run true current_id debounced_id))))
(echo "CHECK:exact_token_identity_match")
(check-sat)
(pop)

; ============================================================================
; Check 3: superseding_token_rejection
; When `currentlyDebouncedIO == Some(otherIO)` with `otherIO != debouncedIO`
; (a newer call superseded this token), the check must not throw and must
; return `shouldRunIO = false`.
; ============================================================================
(push)
(declare-const current_id Int)
(declare-const debounced_id Int)
(assert (not (= current_id debounced_id)))
(assert (not (and (not (debounce_check_throws true current_id debounced_id))
                  (not (debounce_check_should_run true current_id debounced_id)))))
(echo "CHECK:superseding_token_rejection")
(check-sat)
(pop)

; ============================================================================
; Check 4: none_state_rejection
; When `currentlyDebouncedIO == None`, the check must not throw and must
; return `shouldRunIO = false`.
; ============================================================================
(push)
(declare-const current_id Int)
(declare-const debounced_id Int)
(assert (not (and (not (debounce_check_throws false current_id debounced_id))
                  (not (debounce_check_should_run false current_id debounced_id)))))
(echo "CHECK:none_state_rejection")
(check-sat)
(pop)

; ============================================================================
; Check 5: structural_vs_physical_divergence
; Prove that for any two distinct functional Async tokens (`id1 != id2`),
; structural equality throws while physical identity does not throw and
; returns `false`.
; ============================================================================
(push)
(declare-const id1 Int)
(declare-const id2 Int)
(assert (not (= id1 id2)))
(assert (not (and (structural_eq_throws id1 id2)
                  (not (physical_eq_throws id1 id2))
                  (not (physical_eq_result id1 id2)))))
(echo "CHECK:structural_vs_physical_divergence")
(check-sat)
(pop)
