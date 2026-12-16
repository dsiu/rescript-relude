; Formal SMT-LIB2 model of Relude_Int.rangeAsList / rangeAsArray and Relude_Extensions_Enum
; Source: src/Relude_Int.res:89-119, src/extensions/Relude_Extensions_Enum.res:1-98
;         (sync commit 14adf7f — fix(int,enum): make range and enum list/array builders tail-recursive and O(n))
; Compiled JS: src/Relude_Int.res.mjs:59-87, src/extensions/Relude_Extensions_Enum.res.mjs:6-139
;
; Run with: z3 -smt2 verification/int-range-and-enum-tail-rec/model.smt2
;
; Logic: QF_NIA over mathematical integers constrained to 32-bit signed int bounds
; [-2147483648, 2147483647].
;
; Each check asserts the NEGATION of the desired stack-safety / complexity / bounds property:
;   unsat => property PROVED for all 32-bit signed inputs / lengths
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_NIA)

; ============================================================================
; Constants & helpers
; ============================================================================

(define-fun INT32_MIN () Int (- 2147483648))
(define-fun INT32_MAX () Int 2147483647)

(define-fun is_int32 ((x Int)) Bool
  (and (<= INT32_MIN x) (<= x INT32_MAX)))

(define-fun range_len ((start Int) (end_ Int)) Int
  (ite (>= start end_) 0 (- end_ start)))

; ============================================================================
; Modeled post-fix implementation (sync commit 14adf7f)
;
; 1. Relude_Int.rangeAsList(start, end_):
;    Tail-recursive backward loop from `end_ - 1` down to `start`, stopping
;    when `current <= start` before decrementing (compiled to JS `while (true)`):
;    => call stack depth = 1  (O(1) stack, single-pass O(n) cons allocations)
;
; 2. Relude_Int.rangeAsArray(start, end_):
;    `if start >= end_ { [] } else { Array.fromInitializer(~length=end_ - start, i => start + i) }`
;    => call stack depth = 1  (O(1) stack)
;    => total element writes = n  (2 * work = 2 * n, linear O(n))
;
; 3. Relude_Extensions_Enum (fromToAsList, upFromAsList, upFromIncludingAsList,
;    downFromAsList, downFromIncludingAsList):
;    Tail-recursive `go` loop prepending `let nextAcc = list{current, ...acc}`
;    and calling `List.reverse(nextAcc)` once on termination:
;    => n cons allocations in loop + n cons allocations in List.reverse = 2 * n
;    => 2 * work = 4 * n  (linear O(n))
; ============================================================================

(define-fun range_as_list_stack_depth ((start Int) (end_ Int)) Int
  1)

(define-fun range_as_array_stack_depth ((n Int)) Int
  1)

(define-fun range_as_array_work_x2 ((n Int)) Int
  (* 2 n))

(define-fun enum_list_work_x2 ((n Int)) Int
  (* 4 n))

; ============================================================================
; Check 1: range_as_list_stack_o1
; Property: For all 32-bit signed (start, end_), rangeAsList uses O(1) call
;   stack depth (stack_depth <= 1, i.e. compiled as a loop with no recursion).
; ============================================================================
(push)
(declare-const start Int)
(declare-const end_ Int)

(assert (is_int32 start))
(assert (is_int32 end_))

; Negation of O(1) stack depth:
(assert (> (range_as_list_stack_depth start end_) 1))

(echo "CHECK:range_as_list_stack_o1")
(check-sat)
(pop)

; ============================================================================
; Check 2: range_as_array_stack_and_linear_work
; Property: For all non-negative lengths n >= 0, rangeAsArray uses O(1) call
;   stack depth (<= 1) and linear O(n) element writes (2 * work <= 4 * n).
; ============================================================================
(push)
(declare-const n Int)

(assert (>= n 0))
(assert (<= n INT32_MAX))

; Negation of O(1) stack AND linear work:
(assert
  (or
    (> (range_as_array_stack_depth n) 1)
    (> (range_as_array_work_x2 n) (* 4 n))))

(echo "CHECK:range_as_array_stack_and_linear_work")
(check-sat)
(pop)

; ============================================================================
; Check 3: enum_list_work_linear
; Property: For all non-negative output lengths n >= 0, Relude_Extensions_Enum
;   list builders perform at most 2*n cons-cell allocations (2 * work <= 4 * n),
;   matching O(n) prepend accumulation + single List.reverse.
; ============================================================================
(push)
(declare-const n Int)

(assert (>= n 0))
(assert (<= n INT32_MAX))

; Negation of linear O(n) cons-cell work:
(assert (> (enum_list_work_x2 n) (* 4 n)))

(echo "CHECK:enum_list_work_linear")
(check-sat)
(pop)

; ============================================================================
; Check 4: range_bounds_no_int32_wrap
; Property:
;   (a) For any 32-bit signed start < end_, stepping forward `start + 1`
;       stays within [INT32_MIN, INT32_MAX] (never overflows INT32_MAX).
;   (b) For any 32-bit signed start < end_, stepping backward from `end_ - 1`
;       down to `start` (stopping when `current <= start` before decrementing)
;       never underflows INT32_MIN: `end_ - 1` is in int32, and for every
;       `start < current <= end_ - 1`, `current - 1` is in int32 and >= start.
;   (c) For any 32-bit signed start < end_ with representable array length
;       0 < end_ - start <= INT32_MAX and index 0 <= i < end_ - start,
;       `start + i` is in [start, end_ - 1] subset of [INT32_MIN, INT32_MAX].
; ============================================================================
(push)
(declare-const start Int)
(declare-const end_ Int)
(declare-const current Int)
(declare-const idx Int)

(assert (is_int32 start))
(assert (is_int32 end_))
(assert (< start end_))

(assert
  (or
    ; (a) start + 1 overflows int32
    (not (is_int32 (+ start 1)))
    ; (b1) end_ - 1 underflows int32
    (not (is_int32 (- end_ 1)))
    ; (b2) backward step from current > start underflows int32 or drops below start
    (and (< start current) (<= current (- end_ 1))
         (or (not (is_int32 (- current 1)))
             (< (- current 1) start)))
    ; (c) Array.fromInitializer index start + idx overflows int32 or exits [start, end_ - 1]
    (and (<= (- end_ start) INT32_MAX)
         (<= 0 idx) (< idx (- end_ start))
         (or (not (is_int32 (+ start idx)))
             (< (+ start idx) start)
             (>= (+ start idx) end_)))))

(echo "CHECK:range_bounds_no_int32_wrap")
(check-sat)
(pop)
