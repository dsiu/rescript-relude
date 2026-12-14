; Formal SMT-LIB2 model of Relude_Tree.foldLeft (pre-fix baseline)
; Source (sync commit 1a42d09):
;   - src/Relude_Tree.res:241-252 (compiled to src/Relude_Tree.res.mjs:232-240)
;   - src/Relude_Tree.res:254-274 (Foldable, Fold_Map, Fold_Map_Any, Fold_Map_Plus)
;
; Run with: z3 -smt2 verification/tree-fold-left-preorder/model.smt2
;
; Logic: QF_SLIA over symbolic element sequences (modeled as String where each
; character represents a distinct symbolic element) with exact algebraic axioms
; for sequence reversal (rev).
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; Uninterpreted reversal function; exact algebraic laws are instantiated
; on the symbolic sequences in each check.
(declare-fun rev (String) String)

; ============================================================================
; Current (pre-fix) implementation at commit 1a42d09:
;
;   foldLeft (post-order):
;     let acc = children->Relude_List.foldLeft((acc, child) => foldLeft(f, acc, child), init, _)
;     f(acc, value)
;   Visits children left-to-right first, then root value last:
;     children_order ++ value
;
;   foldRight (pre-order):
;     let acc = children->Relude_List.foldRight((child, acc) => foldRight(f, acc, child), init, _)
;     f(value, acc)
;   Consing via foldRight produces pre-order:
;     value ++ children_order
;   Visitation order of foldRight (right-to-left) is exact reverse of pre-order:
;     rev(children_order) ++ value
;
;   toNonEmptyList / toList / Traversable.traverse (all pre-order):
;     value ++ children_order
; ============================================================================

; Visitation order of foldLeft on Node(v, [c1, c2]) where subtrees produce s1, s2:
(define-fun fold_left_order ((v String) (s1 String) (s2 String)) String
  (str.++ s1 s2 v))

; Pre-order sequence produced by toList (via foldRight cons), toNonEmptyList,
; and Traversable.traverse:
(define-fun to_list_order ((v String) (s1 String) (s2 String)) String
  (str.++ v s1 s2))

(define-fun traverse_order ((v String) (s1 String) (s2 String)) String
  (str.++ v s1 s2))

; Foldable.Fold_Map delegates to foldLeft:
(define-fun fold_map_order ((v String) (s1 String) (s2 String)) String
  (fold_left_order v s1 s2))

; FoldableExtensions.toArray delegates to foldLeft:
(define-fun to_array_order ((v String) (s1 String) (s2 String)) String
  (fold_left_order v s1 s2))

; Right-to-left application order of foldRight on Node(v, [c1, c2]):
(define-fun fold_right_visit_order ((v String) (s1 String) (s2 String)) String
  (str.++ (rev s2) (rev s1) v))

; Nested 2-level rose tree: Node(r, [Node(a, [a1, a2]), Node(b, [b1])])
(define-fun fold_left_nested ((r String) (a String) (a1 String) (a2 String) (b String) (b1 String)) String
  (fold_left_order r (fold_left_order a a1 a2) (fold_left_order b b1 "")))

(define-fun to_nel_nested ((r String) (a String) (a1 String) (a2 String) (b String) (b1 String)) String
  (to_list_order r (to_list_order a a1 a2) (to_list_order b b1 "")))

; ============================================================================
; CHECK 1: fold_left_matches_to_list
; Foldable toArray / toList consistency:
;   For any Node(v, [c1, c2]) with len(v) = 1 and len(s1) >= 1:
;     to_array_order(v, s1, s2) == to_list_order(v, s1, s2)
; ============================================================================
(push)
(declare-const v String)
(declare-const s1 String)
(declare-const s2 String)
(assert (= (str.len v) 1))
(assert (>= (str.len s1) 1))
(assert (not (= (to_array_order v s1 s2) (to_list_order v s1 s2))))
(echo "CHECK:fold_left_matches_to_list")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: fold_left_matches_to_non_empty_list
; Nested 2-level rose tree consistency with toNonEmptyList:
;   For any Node(r, [Node(a, [a1, a2]), Node(b, [b1])]) with length-1 elements:
;     fold_left_nested(r, a, a1, a2, b, b1) == to_nel_nested(r, a, a1, a2, b, b1)
; ============================================================================
(push)
(declare-const r String)
(declare-const a String)
(declare-const a1 String)
(declare-const a2 String)
(declare-const b String)
(declare-const b1 String)
(assert (= (str.len r) 1))
(assert (= (str.len a) 1))
(assert (= (str.len a1) 1))
(assert (= (str.len a2) 1))
(assert (= (str.len b) 1))
(assert (= (str.len b1) 1))
(assert (not (= (fold_left_nested r a a1 a2 b b1) (to_nel_nested r a a1 a2 b b1))))
(echo "CHECK:fold_left_matches_to_non_empty_list")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: fold_left_fold_right_duality
; Foldable foldLeft / foldRight duality law:
;   The reverse of foldLeft's left-to-right visitation order must equal
;   foldRight's right-to-left visitation order:
;     rev(fold_left_order(v, s1, s2)) == fold_right_visit_order(v, s1, s2)
; ============================================================================
(push)
(declare-const v String)
(declare-const s1 String)
(declare-const s2 String)
(assert (= (str.len v) 1))
(assert (>= (str.len s1) 1))
; Exact reversal axioms for 1-char v and concatenations:
(assert (= (rev v) v))
(assert (= (rev (str.++ v s1 s2)) (str.++ (rev s2) (rev s1) v)))
(assert (= (rev (str.++ s1 s2 v)) (str.++ v (rev s2) (rev s1))))
(assert (not (= (rev (fold_left_order v s1 s2)) (fold_right_visit_order v s1 s2))))
(echo "CHECK:fold_left_fold_right_duality")
(check-sat)
(pop)

; ============================================================================
; CHECK 4: fold_map_matches_traverse
; Traversable-Foldable consistency law:
;   Foldable.Fold_Map visitation order must equal Traversable.traverse order:
;     fold_map_order(v, s1, s2) == traverse_order(v, s1, s2)
; ============================================================================
(push)
(declare-const v String)
(declare-const s1 String)
(declare-const s2 String)
(assert (= (str.len v) 1))
(assert (>= (str.len s1) 1))
(assert (not (= (fold_map_order v s1 s2) (traverse_order v s1 s2))))
(echo "CHECK:fold_map_matches_traverse")
(check-sat)
(pop)

; ============================================================================
; CHECK 5: fold_left_root_first_monoid_plus
; Root-first ordering for Fold_Map_Plus (e.g. Option.Plus) and Foldable.find:
;   For any Node(v, [c1, c2]), the first element visited by foldLeft must be v:
;     str.at(fold_left_order(v, s1, s2), 0) == v
; ============================================================================
(push)
(declare-const v String)
(declare-const s1 String)
(declare-const s2 String)
(assert (= (str.len v) 1))
(assert (>= (str.len s1) 1))
(assert (not (= (str.at (fold_left_order v s1 s2) 0) v)))
(echo "CHECK:fold_left_root_first_monoid_plus")
(check-sat)
(pop)

; ============================================================================
; CHECK 6: fold_left_singleton_agrees
; Singleton leaf tree Node(v, []):
;   When children are empty (s1 = "", s2 = ""), foldLeft agrees with toList
;   (explaining why singleton trees did not expose the post-order bug).
; ============================================================================
(push)
(declare-const v String)
(assert (= (str.len v) 1))
(assert (not (= (fold_left_order v "" "") (to_list_order v "" ""))))
(echo "CHECK:fold_left_singleton_agrees")
(check-sat)
(pop)
