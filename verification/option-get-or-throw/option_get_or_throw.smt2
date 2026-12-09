; Formal SMT-LIB2 model of Relude_Option_Base.getOrThrow unwrap contract
; Source:
;   - src/option/Relude_Option_Base.res:116-121 (sync commit 15cf4c8)
;     Compiled JS: src/option/Relude_Option_Base.res.mjs:51-53
;
; Run with: z3 -smt2 verification/option-get-or-throw/option_get_or_throw.smt2
;
; Logic: QF_LIA modeling ReScript v12 option<'a> runtime representation and
; comparing pre-fix `Option.getUnsafe(o)` (`%identity`) against ReScript v12
; stdlib `Option.getOrThrow(o)` (`Stdlib_Option.getOrThrow`).
;
; Semantics of ReScript option<'a> runtime representation:
;   - `None` is represented as JS `undefined` (`is_some = false`).
;   - `Some(v)` where `v` cannot be `undefined` is represented directly as `v`
;     (`is_some = true, is_nested_boxed = false`).
;   - `Some(v)` for nested options such as `Some(None)` is boxed via
;     `Primitive_option.some(v)` (`{ BS_PRIVATE_NESTED_SOME_NONE: 0 }` etc.),
;     requiring `Primitive_option.valFromOption` to unbox (`is_some = true,
;     is_nested_boxed = true`).
;
; Semantics of `Option.getUnsafe(o)` (`%identity`, compiles to `return o;`):
;   - Never throws (`throws = false`), even on `None`.
;   - On `None`, silently returns `undefined` (`returns_undefined = true`),
;     violating type soundness for `'a`.
;   - On nested boxed `Some(v)`, does not call `Primitive_option.valFromOption`,
;     returning the internal boxed wrapper instead of `v` (`unboxes = false`).
;
; Semantics of `Option.getOrThrow(o)` (`Stdlib_Option.getOrThrow`):
;   - On `None` (`x === undefined`), calls `Stdlib_JsError.panic(...)`
;     (`throws = true`, `returns_undefined = false`).
;   - On `Some(v)` (`x !== undefined`), returns `Primitive_option.valFromOption(x)`
;     (`throws = false`, `returns_undefined = false`, `unboxes = true`,
;     exact inner value `val`).
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic option states and payloads
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Unwrap Models: Option.getUnsafe vs Option.getOrThrow
; ============================================================================

; Sentinel value distinct from `val` representing an unboxed/corrupted wrapper
; returned when `Primitive_option.valFromOption` is skipped on boxed `Some(v)`.
(define-fun boxed_corrupt_value ((val Int)) Int
  (+ val 1))

; --- Pre-fix: Option.getUnsafe(o) (`%identity`, `return o;`) ---
(define-fun get_unsafe_throws ((is_some Bool)) Bool
  false)

(define-fun get_unsafe_returns_undefined ((is_some Bool)) Bool
  (not is_some))

(define-fun get_unsafe_unboxes_correctly ((is_some Bool) (is_nested_boxed Bool)) Bool
  (and is_some (not is_nested_boxed)))

(define-fun get_unsafe_result ((is_some Bool) (val Int) (is_nested_boxed Bool)) Int
  (ite is_nested_boxed
    (boxed_corrupt_value val)
    val))

; --- Fixed: Option.getOrThrow(o) (`Stdlib_Option.getOrThrow`) ---
(define-fun get_or_throw_throws ((is_some Bool)) Bool
  (not is_some))

(define-fun get_or_throw_returns_undefined ((is_some Bool)) Bool
  false)

(define-fun get_or_throw_unboxes_correctly ((is_some Bool) (is_nested_boxed Bool)) Bool
  is_some)

(define-fun get_or_throw_result ((is_some Bool) (val Int) (is_nested_boxed Bool)) Int
  val)

; ============================================================================
; Current Implementation Under Verification (src/option/Relude_Option_Base.res:121)
; ============================================================================
; Fixed implementation (commit 15cf4c8):
;   let getOrThrow: 'a. option<'a> => 'a = o => Option.getOrThrow(o)
; Compiles to:
;   function getOrThrow(o) { return Stdlib_Option.getOrThrow(o, undefined); }

(define-fun impl_throws ((is_some Bool)) Bool
  (get_or_throw_throws is_some))

(define-fun impl_returns_undefined ((is_some Bool)) Bool
  (get_or_throw_returns_undefined is_some))

(define-fun impl_unboxes_correctly ((is_some Bool) (is_nested_boxed Bool)) Bool
  (get_or_throw_unboxes_correctly is_some is_nested_boxed))

(define-fun impl_result ((is_some Bool) (val Int) (is_nested_boxed Bool)) Int
  (get_or_throw_result is_some val is_nested_boxed))

; ============================================================================
; Check 1: none_must_throw
; Calling getOrThrow(None) must throw an exception and never return undefined.
; ============================================================================
(push)
(assert (not (and (impl_throws false)
                  (not (impl_returns_undefined false)))))
(echo "CHECK:none_must_throw")
(check-sat)
(pop)

; ============================================================================
; Check 2: some_unboxed_returns_value
; For all unboxed Some(v), getOrThrow must not throw, must not return
; undefined, and must return v exactly.
; ============================================================================
(push)
(declare-const val Int)
(assert (not (and (not (impl_throws true))
                  (not (impl_returns_undefined true))
                  (impl_unboxes_correctly true false)
                  (= (impl_result true val false) val))))
(echo "CHECK:some_unboxed_returns_value")
(check-sat)
(pop)

; ============================================================================
; Check 3: some_nested_boxed_unboxes_value
; For all nested boxed Some(v) (e.g., Some(None)), getOrThrow must not throw,
; must unbox via Primitive_option.valFromOption, and must return v exactly.
; ============================================================================
(push)
(declare-const val Int)
(assert (not (and (not (impl_throws true))
                  (not (impl_returns_undefined true))
                  (impl_unboxes_correctly true true)
                  (= (impl_result true val true) val))))
(echo "CHECK:some_nested_boxed_unboxes_value")
(check-sat)
(pop)

; ============================================================================
; Check 4: no_silent_undefined_leak
; Type soundness: for all option states, getOrThrow must NEVER silently return
; an uninitialized `undefined` value as `'a`.
; ============================================================================
(push)
(declare-const is_some Bool)
(assert (impl_returns_undefined is_some))
(echo "CHECK:no_silent_undefined_leak")
(check-sat)
(pop)

; ============================================================================
; Check 5: get_unsafe_vs_get_or_throw_divergence
; Prove that Option.getUnsafe diverges from Option.getOrThrow on both None
; (fails to throw / leaks undefined) and nested boxed Some(v) (fails to unbox).
; ============================================================================
(push)
(declare-const val Int)
(assert (not (and
               ; On None: getUnsafe does not throw and leaks undefined; getOrThrow throws and does not leak
               (not (get_unsafe_throws false))
               (get_unsafe_returns_undefined false)
               (get_or_throw_throws false)
               (not (get_or_throw_returns_undefined false))
               ; On nested boxed Some(val): getUnsafe corrupts value; getOrThrow returns exact val
               (not (get_unsafe_unboxes_correctly true true))
               (not (= (get_unsafe_result true val true) val))
               (get_or_throw_unboxes_correctly true true)
               (= (get_or_throw_result true val true) val))))
(echo "CHECK:get_unsafe_vs_get_or_throw_divergence")
(check-sat)
(pop)
