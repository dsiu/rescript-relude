; Formal verification model for Relude_TreeZipper.findUp, findDown, and find
; single-visit / no-reentry traversal invariants.
;
; Sync commit: ac98a3d (pre-fix baseline on rescript-v12)
; Covers:
;   - src/Relude_TreeZipper.res:682-712 (findUp, findDown, find)
;   - compiled src/Relude_TreeZipper.res.mjs:462-495
;
; Logic: QF_LIA (linear integer arithmetic over symbolic subtree sizes).
; Convention: each check asserts the NEGATION of a safety/invariant property.
;   - unsat => property PROVED for all valid subtree sizes
;   - sat   => counterexample exists (bug in modeled implementation)

(set-logic QF_LIA)

; ============================================================================
; Symbolic tree decomposition around a focus zipper z at depth 3:
;   root p3 (depth 0) -> p2 (depth 1) -> p1 (depth 2) -> z (depth 3)
;
; Subtree sizes (all >= 0, with sz_focus >= 1):
;   sz_desc  : number of strict descendants of z
;   sz_focus : 1 + sz_desc (size of subtree rooted at z)
;   sz_sib0  : total nodes in z's left + right sibling subtrees (depth 3)
;   sz_sib1  : total nodes in p1's left + right sibling subtrees (depth 2)
;   sz_sib2  : total nodes in p2's left + right sibling subtrees (depth 1)
;   sz_sib3  : total nodes in p3's left + right sibling subtrees (depth 0, 0 for root)
;
; For findDown decomposition of z's descendants:
;   sz_c1      : size of z's first child subtree (>= 1 when z has children)
;   sz_c_rest  : total size of z's remaining child subtrees (>= 0)
;   sz_gc1     : size of first child's first child subtree (>= 0)
;   sz_gc_rest : total size of first child's remaining child subtrees (>= 0)
; ============================================================================

; Subtree size at each ancestor level
(define-fun s1 ((sz_focus Int) (sz_sib0 Int)) Int
  (+ 1 sz_focus sz_sib0))

(define-fun s2 ((sz_focus Int) (sz_sib0 Int) (sz_sib1 Int)) Int
  (+ 1 (s1 sz_focus sz_sib0) sz_sib1))

(define-fun s3 ((sz_focus Int) (sz_sib0 Int) (sz_sib1 Int) (sz_sib2 Int)) Int
  (+ 1 (s2 sz_focus sz_sib0 sz_sib1) sz_sib2))

(define-fun total_nodes ((sz_focus Int) (sz_sib0 Int) (sz_sib1 Int) (sz_sib2 Int) (sz_sib3 Int)) Int
  (+ (s3 sz_focus sz_sib0 sz_sib1 sz_sib2) sz_sib3))

; ============================================================================
; Modeled PRE-FIX implementation (src/Relude_TreeZipper.res:682-712 at ac98a3d)
;
;   findLeftOrRight(~checkFocus=true, pred, node) visits node's entire subtree
;     plus all of node's left and right sibling subtrees.
;   findUp(pred, z):
;     moveUp -> p1: findLeftOrRight(p1) -> visits S1 + sz_sib1
;     moveUp -> p2: findLeftOrRight(p2) -> visits S2 + sz_sib2
;     moveUp -> p3: findLeftOrRight(p3) -> visits S3 + sz_sib3
;   findDown(pred, z):
;     moveDown -> c1: findRight(c1) -> visits sz_c1 + sz_c_rest
;                     fallback findDown(c1) -> re-visits sz_gc1 + sz_gc_rest
;   find(pred, z):
;     findLeftOrRight(z) -> visits sz_focus + sz_sib0
;     fallback findUp(z)
;     fallback findDown(z)
; ============================================================================

(define-fun visits_find_left_or_right ((sz_focus Int) (sz_sib0 Int)) Int
  (+ sz_focus sz_sib0))

; Visits to z's subtree and z's same-level siblings during findUp(z)
(define-fun find_up_focus_visits ((sz_focus Int)) Int
  (* 3 sz_focus))

(define-fun find_up_sib0_visits ((sz_sib0 Int)) Int
  (* 3 sz_sib0))

; Total predicate evaluations performed by pre-fix findUp(z) on a miss
(define-fun visits_find_up ((sz_focus Int) (sz_sib0 Int) (sz_sib1 Int) (sz_sib2 Int) (sz_sib3 Int)) Int
  (+ (+ (s1 sz_focus sz_sib0) sz_sib1)
     (+ (s2 sz_focus sz_sib0 sz_sib1) sz_sib2)
     (+ (s3 sz_focus sz_sib0 sz_sib1 sz_sib2) sz_sib3)))

; Total predicate evaluations performed by pre-fix findDown(z) on a miss
; (modeling 2 levels of descent: children and grandchildren under first child)
(define-fun visits_find_down ((sz_c1 Int) (sz_c_rest Int) (sz_gc1 Int) (sz_gc_rest Int)) Int
  (ite (> sz_c1 0)
    (+ sz_c1 sz_c_rest (ite (> sz_gc1 0) (+ sz_gc1 sz_gc_rest) 0))
    0))

; Total predicate evaluations performed by pre-fix find(z) on a miss
(define-fun visits_find
  ((sz_focus Int) (sz_sib0 Int) (sz_sib1 Int) (sz_sib2 Int) (sz_sib3 Int)
   (sz_c1 Int) (sz_c_rest Int) (sz_gc1 Int) (sz_gc_rest Int)) Int
  (+ (visits_find_left_or_right sz_focus sz_sib0)
     (visits_find_up sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3)
     (visits_find_down sz_c1 sz_c_rest sz_gc1 sz_gc_rest)))

; Root-level (depth 0, no ancestors) findUp visits
(define-fun visits_find_up_at_root () Int 0)

; ============================================================================
; Check 1: find_up_no_reentry_focus_level
; Property: findUp(z) never visits z, z's descendants, or z's siblings.
; ============================================================================
(push)
(declare-const sz_focus Int)
(declare-const sz_sib0 Int)
(assert (>= sz_focus 1))
(assert (>= sz_sib0 0))
(assert (not (and (= (find_up_focus_visits sz_focus) 0)
                  (= (find_up_sib0_visits sz_sib0) 0))))
(echo "CHECK:find_up_no_reentry_focus_level")
(check-sat)
(pop)

; ============================================================================
; Check 2: find_up_single_visit_ancestors
; Property: findUp(z) visits each ancestor and each ancestor-level sibling
;           subtree at most once: total = (1 + sz_sib1) + (1 + sz_sib2) + (1 + sz_sib3).
; ============================================================================
(push)
(declare-const sz_focus Int)
(declare-const sz_sib0 Int)
(declare-const sz_sib1 Int)
(declare-const sz_sib2 Int)
(declare-const sz_sib3 Int)
(assert (>= sz_focus 1))
(assert (>= sz_sib0 0))
(assert (>= sz_sib1 0))
(assert (>= sz_sib2 0))
(assert (>= sz_sib3 0))
(assert (not (= (visits_find_up sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3)
                (+ (+ 1 sz_sib1) (+ 1 sz_sib2) (+ 1 sz_sib3)))))
(echo "CHECK:find_up_single_visit_ancestors")
(check-sat)
(pop)

; ============================================================================
; Check 3: find_up_complements_find_left_or_right
; Property: findLeftOrRight(z) and findUp(z) partition the entire tree with
;           zero overlap: visits(findLeftOrRight) + visits(findUp) == total_nodes.
; ============================================================================
(push)
(declare-const sz_focus Int)
(declare-const sz_sib0 Int)
(declare-const sz_sib1 Int)
(declare-const sz_sib2 Int)
(declare-const sz_sib3 Int)
(assert (>= sz_focus 1))
(assert (>= sz_sib0 0))
(assert (>= sz_sib1 0))
(assert (>= sz_sib2 0))
(assert (>= sz_sib3 0))
(assert (not (= (+ (visits_find_left_or_right sz_focus sz_sib0)
                   (visits_find_up sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3))
                (total_nodes sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3))))
(echo "CHECK:find_up_complements_find_left_or_right")
(check-sat)
(pop)

; ============================================================================
; Check 4: find_down_single_visit_descendants
; Property: findDown(z) visits every strict descendant of z exactly once
;           (total = sz_c1 + sz_c_rest, no leftmost-spine re-traversal).
; ============================================================================
(push)
(declare-const sz_c1 Int)
(declare-const sz_c_rest Int)
(declare-const sz_gc1 Int)
(declare-const sz_gc_rest Int)
(assert (>= sz_c1 0))
(assert (>= sz_c_rest 0))
(assert (>= sz_gc1 0))
(assert (>= sz_gc_rest 0))
(assert (=> (= sz_c1 0) (and (= sz_c_rest 0) (= sz_gc1 0) (= sz_gc_rest 0))))
(assert (=> (> sz_c1 0) (= sz_c1 (+ 1 sz_gc1 sz_gc_rest))))
(assert (not (= (visits_find_down sz_c1 sz_c_rest sz_gc1 sz_gc_rest)
                (+ sz_c1 sz_c_rest))))
(echo "CHECK:find_down_single_visit_descendants")
(check-sat)
(pop)

; ============================================================================
; Check 5: find_exact_tree_size_on_miss
; Property: find(z) on a miss visits every node in the tree exactly once.
; ============================================================================
(push)
(declare-const sz_c1 Int)
(declare-const sz_c_rest Int)
(declare-const sz_gc1 Int)
(declare-const sz_gc_rest Int)
(declare-const sz_sib0 Int)
(declare-const sz_sib1 Int)
(declare-const sz_sib2 Int)
(declare-const sz_sib3 Int)
(assert (>= sz_c1 0))
(assert (>= sz_c_rest 0))
(assert (>= sz_gc1 0))
(assert (>= sz_gc_rest 0))
(assert (=> (= sz_c1 0) (and (= sz_c_rest 0) (= sz_gc1 0) (= sz_gc_rest 0))))
(assert (=> (> sz_c1 0) (= sz_c1 (+ 1 sz_gc1 sz_gc_rest))))
(assert (>= sz_sib0 0))
(assert (>= sz_sib1 0))
(assert (>= sz_sib2 0))
(assert (>= sz_sib3 0))
(define-fun sz_focus () Int (+ 1 sz_c1 sz_c_rest))
(assert (not (= (visits_find sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3 sz_c1 sz_c_rest sz_gc1 sz_gc_rest)
                (total_nodes sz_focus sz_sib0 sz_sib1 sz_sib2 sz_sib3))))
(echo "CHECK:find_exact_tree_size_on_miss")
(check-sat)
(pop)

; ============================================================================
; Check 6: find_up_root_zero_visits
; Property: at the root (no ancestors), findUp performs 0 visits.
; ============================================================================
(push)
(assert (not (= visits_find_up_at_root 0)))
(echo "CHECK:find_up_root_zero_visits")
(check-sat)
(pop)
