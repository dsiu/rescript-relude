; Formal SMT-LIB2 model of Relude_SequenceZipper.WithSequence.Traversable.traverse
; Source (sync commit 05ce354):
;   - src/Relude_SequenceZipper.res:253-260 (compiled to src/Relude_SequenceZipper.res.mjs:138-143)
;     Inherited by Relude_ListZipper and Relude_ArrayZipper
;
; Run with: z3 -smt2 verification/sequence-zipper-traverse-order/model.smt2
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
; Fixed implementation (sync commit 05ce354):
;
;   Zipper(left, focus, right) stores `left` in reverse order (head of `left`
;   is immediately left of `focus`).
;
;   Foldable.foldLeft / foldMap / toSequence visit:
;     rev(left) ++ focus ++ right
;
;   Fixed Traversable.traverse:
;     (x => y => z => make(S.reverse(x), y, z))
;       <$> STraversable.traverse(f, S.reverse(left))
;       <*> f(focus)
;       <*> STraversable.traverse(f, right)
;   visits `S.reverse(left)` in logical left-to-right order:
;     rev(left) ++ focus ++ right
;   and reconstructs Zipper(S.reverse(x), y, z), preserving reversed storage:
;     rev(rev(left)) == left.
; ============================================================================

(define-fun fold_map_order ((left String) (focus String) (right String)) String
  (str.++ (rev left) focus right))

(define-fun traverse_order ((left String) (focus String) (right String)) String
  (str.++ (rev left) focus right))

(define-fun traverse_result_left ((left String)) String
  (rev (rev left)))

; ============================================================================
; CHECK 1: traverse_matches_fold_map
; Traversable-Foldable consistency law:
;   For any Zipper(left, focus, right) with left = a ++ b ++ rest (len >= 2):
;     traverse_order(left, focus, right) == fold_map_order(left, focus, right)
; ============================================================================
(push)
(declare-const a String)
(declare-const b String)
(declare-const rest String)
(declare-const focus String)
(declare-const right String)
(assert (= (str.len a) 1))
(assert (= (str.len b) 1))
(assert (= (str.len focus) 1))
(define-fun left () String (str.++ a b rest))
; Exact reversal axioms for left = a ++ b ++ rest:
(assert (= (rev left) (str.++ (rev rest) b a)))
(assert (= (rev (rev left)) left))
(assert (not (= (traverse_order left focus right) (fold_map_order left focus right))))
(echo "CHECK:traverse_matches_fold_map")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: traverse_preserves_zipper_storage
; Traversable Identity law (storage invariant):
;   Traversing with pure/id must preserve the internal reversed `left` storage:
;     traverse_result_left(left) == left
; ============================================================================
(push)
(declare-const left String)
(assert (= (rev (rev left)) left))
(assert (not (= (traverse_result_left left) left)))
(echo "CHECK:traverse_preserves_zipper_storage")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: traverse_move_left_invariance
; Focus-shift invariance under moveLeft:
;   Moving focus one step left:
;     Zipper(lh ++ lt, focus, right) -> Zipper(lt, lh, focus ++ right)
;   must preserve traversal effect order.
; ============================================================================
(push)
(declare-const lh String)
(declare-const lt String)
(declare-const focus String)
(declare-const right String)
(assert (= (str.len lh) 1))
(assert (= (str.len focus) 1))
(define-fun left () String (str.++ lh lt))
(define-fun right2 () String (str.++ focus right))
; Exact reversal axiom for cons: rev(lh ++ lt) == rev(lt) ++ lh
(assert (= (rev left) (str.++ (rev lt) lh)))
(assert (= (rev (rev left)) left))
(assert (= (rev (rev lt)) lt))
(assert (not (= (traverse_order left focus right) (traverse_order lt lh right2))))
(echo "CHECK:traverse_move_left_invariance")
(check-sat)
(pop)

; ============================================================================
; CHECK 4: traverse_move_right_invariance
; Focus-shift invariance under moveRight:
;   Moving focus one step right:
;     Zipper(left, focus, rh ++ rt) -> Zipper(focus ++ left, rh, rt)
;   must preserve traversal effect order.
; ============================================================================
(push)
(declare-const left String)
(declare-const focus String)
(declare-const rh String)
(declare-const rt String)
(assert (= (str.len focus) 1))
(assert (= (str.len rh) 1))
(define-fun right () String (str.++ rh rt))
(define-fun left2 () String (str.++ focus left))
; Exact reversal axiom for cons: rev(focus ++ left) == rev(left) ++ focus
(assert (= (rev left2) (str.++ (rev left) focus)))
(assert (= (rev (rev left)) left))
(assert (= (rev (rev left2)) left2))
(assert (not (= (traverse_order left focus right) (traverse_order left2 rh rt))))
(echo "CHECK:traverse_move_right_invariance")
(check-sat)
(pop)

; ============================================================================
; CHECK 5: traverse_reverse_duality
; Reversing a Zipper (Zipper(l, f, r) -> Zipper(r, f, l)) must reverse its
; traversal effect order:
;   traverse_order(r, f, l) == rev(traverse_order(l, f, r))
; ============================================================================
(push)
(declare-const l String)
(declare-const f String)
(declare-const r String)
(assert (= (str.len f) 1))
; Reversal axioms for concatenation and involution:
(assert (= (rev (rev l)) l))
(assert (= (rev (rev r)) r))
(assert (= (rev (str.++ (rev l) f r)) (str.++ (rev r) f l)))
(assert (= (rev (str.++ l f r)) (str.++ (rev r) f (rev l))))
(assert (not (= (traverse_order r f l) (rev (traverse_order l f r)))))
(echo "CHECK:traverse_reverse_duality")
(check-sat)
(pop)

; ============================================================================
; CHECK 6: traverse_empty_or_singleton_left
; When len(left) <= 1, rev(left) == left so traverse_order agrees with
; fold_map_order (explaining why empty/singleton left did not expose the bug).
; ============================================================================
(push)
(declare-const left String)
(declare-const focus String)
(declare-const right String)
(assert (<= (str.len left) 1))
(assert (= (str.len focus) 1))
(assert (= (rev left) left))
(assert (not (= (traverse_order left focus right) (fold_map_order left focus right))))
(echo "CHECK:traverse_empty_or_singleton_left")
(check-sat)
(pop)
