; Formal SMT-LIB2 model of Relude_Int.rangeAsList / rangeAsArray and Relude_Extensions_Enum
; Source: src/Relude_Int.res:89-111, src/extensions/Relude_Extensions_Enum.res:1-88
;         (sync commit 1a42d09 — pre-fix baseline)
; Compiled JS: src/Relude_Int.res.mjs:59-76, src/extensions/Relude_Extensions_Enum.res.mjs:6-119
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
; Modeled pre-fix implementation (sync commit 1a42d09)
;
; 1. Relude_Int.rangeAsList(start, end_):
;    Non-tail-recursive: `list{start, ...rangeAsList(start + 1, end_)}`
;    => call stack depth = range_len(start, end_) + 1
;
; 2. Relude_Int.rangeAsArray(start, end_):
;    Non-tail-recursive + repeated concat:
;    `Relude_Array_Instances.concat([start], rangeAsArray(start + 1, end_))`
;    => call stack depth = n + 1
;    => total element copies = n * (n + 1) / 2  (2 * work = n * (n + 1))
;
; 3. Relude_Extensions_Enum (fromToAsList, upFromAsList, upFromIncludingAsList,
;    downFromAsList, downFromIncludingAsList):
;    Tail-recursive `go` loop calling `listAppend(current, acc)` =
;    `List.concat(acc, list{current})` on each of n elements:
;    => step k copies k existing cons cells + allocates 1 new cell
;    => total cons-cell allocations = n * (n + 1) / 2  (2 * work = n * (n + 1))
; ============================================================================

(define-fun range_as_list_stack_depth ((start Int) (end_ Int)) Int
  (+ (range_len start end_) 1))

(define-fun range_as_array_stack_depth ((n Int)) Int
  (+ n 1))

(define-fun range_as_array_work_x2 ((n Int)) Int
  (* n (+ n 1)))

(define-fun enum_list_work_x2 ((n Int)) Int
  (* n (+ n 1)))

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
