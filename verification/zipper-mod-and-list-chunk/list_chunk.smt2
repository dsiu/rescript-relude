; Formal SMT-LIB2 model of Relude_List_Base.chunk recursion and termination
; Source:
;   - src/list/Relude_List_Base.res:558-562 (sync commit 2db883c)
;     Compiled JS: src/list/Relude_List_Base.res.mjs:505-517
;
; Run with: z3 -smt2 verification/zipper-mod-and-list-chunk/list_chunk.smt2
;
; Logic: QF_LIA over list length `n >= 0` and chunk `size: Int`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic `n >= 0` and `size`
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Current pre-fix implementation (src/list/Relude_List_Base.res:558-562):
;   let rec chunk = (size, xs) => {
;     xs->Relude_List_Instances.length <= size
;       ? list{xs}
;       : list{xs->take(size, _), ...xs->(drop(size, _))->chunk(size, _)}
;   }
;
; Note: Missing `size < 1` guard (present in Relude_Array_Base.chunk).
; For `size <= 0`:
;   - `take(size, xs)` returns `list{}` (length 0)
;   - `drop(size, xs)` returns `xs` unchanged (length n)
; When `n > 0` and `size <= 0`, `n <= size` is false, so `chunk(size, xs)`
; recurses infinitely on `drop(size, xs) == xs` until stack overflow.
; ============================================================================

(define-fun base_case ((size Int) (n Int)) Bool
  (<= n size))

(define-fun take_len ((size Int) (n Int)) Int
  (ite (<= size 0) 0 (ite (>= size n) n size)))

(define-fun drop_len ((size Int) (n Int)) Int
  (ite (<= size 0) n (ite (>= size n) 0 (- n size))))

; ============================================================================
; CHECK 1: chunk_termination_measure
; For all `n >= 0` and all `size: Int`:
;   if not base_case(size, n), then 0 <= drop_len(size, n) < n
; (Strictly decreasing non-negative variant guaranteeing termination.)
; ============================================================================
(push)
(declare-const size Int)
(declare-const n Int)
(assert (>= n 0))
(assert (not (base_case size n)))
(assert (not (and
  (>= (drop_len size n) 0)
  (< (drop_len size n) n))))
(echo "CHECK:chunk_termination_measure")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: chunk_non_positive_single_chunk
; For all `n >= 0` and `size <= 0`:
;   base_case(size, n) holds (matching Relude_Array_Base.chunk -> list{xs})
; ============================================================================
(push)
(declare-const size Int)
(declare-const n Int)
(assert (>= n 0))
(assert (<= size 0))
(assert (not (base_case size n)))
(echo "CHECK:chunk_non_positive_single_chunk")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: chunk_positive_step_invariants
; For all `n >= 0`, `size >= 1`, and not base_case(size, n):
;   take_len(size, n) == size
;   drop_len(size, n) == n - size
;   take_len(size, n) + drop_len(size, n) == n
;   drop_len(size, n) >= 1
; ============================================================================
(push)
(declare-const size Int)
(declare-const n Int)
(assert (>= n 0))
(assert (>= size 1))
(assert (not (base_case size n)))
(assert (not (and
  (= (take_len size n) size)
  (= (drop_len size n) (- n size))
  (= (+ (take_len size n) (drop_len size n)) n)
  (>= (drop_len size n) 1))))
(echo "CHECK:chunk_positive_step_invariants")
(check-sat)
(pop)
