; Formal verification model for Relude_Set.subset
;
; Sync commit: eb74bfc (docs(set): fix subset docstring argument order and add unit tests)
; Covers:
;   - src/Relude_Set.res:137-150 (docstring + `let subset = (a, b) => Belt.Set.subset(a, b)`)
;   - src/Relude_Set.res.mjs:64 (`let subset = Belt_Set.subset;`)
;
; Representation:
;   Sets are modeled as 64-bit bitvectors (_ BitVec 64) over a 64-element universe,
;   where bit i = 1 iff element i is in the set.
;   - empty       = #x0000000000000000
;   - union(a, b) = (bvor a b)
;   - inter(a, b) = (bvand a b)
;   - diff(a, b)  = (bvand a (bvnot b))
;   - impl_subset(s1, s2) : Belt.Set.subset(s1, s2), i.e. s1 <= s2 (every element of s1 is in s2)
;   - doc_subset(s1, s2)  : fixed docstring at src/Relude_Set.res:138 documents s1 <= s2
;
; Every check asserts the NEGATION of the desired property:
;   unsat => property PROVED for all 2^64 sets
;   sat   => counterexample exists

(set-logic QF_BV)

(define-const empty_set (_ BitVec 64) #x0000000000000000)

(define-fun set_union ((a (_ BitVec 64)) (b (_ BitVec 64))) (_ BitVec 64)
  (bvor a b))

(define-fun set_intersect ((a (_ BitVec 64)) (b (_ BitVec 64))) (_ BitVec 64)
  (bvand a b))

(define-fun set_diff ((a (_ BitVec 64)) (b (_ BitVec 64))) (_ BitVec 64)
  (bvand a (bvnot b)))

; Implementation: Belt.Set.subset(s1, s2) checks s1 is a subset of s2 (s1 <= s2)
(define-fun impl_subset ((s1 (_ BitVec 64)) (s2 (_ BitVec 64))) Bool
  (= (set_diff s1 s2) empty_set))

; Inverted relation: s2 is a subset of s1 (s2 <= s1)
(define-fun inverted_subset ((s1 (_ BitVec 64)) (s2 (_ BitVec 64))) Bool
  (= (set_diff s2 s1) empty_set))

; Fixed docstring at src/Relude_Set.res:138:
;   "[subset(s1, s2)] will return [true] if [s1] is a subset of [s2]."
(define-fun doc_subset ((s1 (_ BitVec 64)) (s2 (_ BitVec 64))) Bool
  (= (set_diff s1 s2) empty_set))

; ----------------------------------------------------------------------------
; 1. reflexivity: forall a. impl_subset(a, a)
; ----------------------------------------------------------------------------
(echo "CHECK:reflexivity")
(push)
(declare-const a (_ BitVec 64))
(assert (not (impl_subset a a)))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 2. antisymmetry: forall a, b. (impl_subset(a, b) /\ impl_subset(b, a)) <=> (a = b)
; ----------------------------------------------------------------------------
(echo "CHECK:antisymmetry")
(push)
(declare-const a (_ BitVec 64))
(declare-const b (_ BitVec 64))
(assert (not (= (and (impl_subset a b) (impl_subset b a)) (= a b))))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 3. transitivity: forall a, b, c. (impl_subset(a, b) /\ impl_subset(b, c)) => impl_subset(a, c)
; ----------------------------------------------------------------------------
(echo "CHECK:transitivity")
(push)
(declare-const a (_ BitVec 64))
(declare-const b (_ BitVec 64))
(declare-const c (_ BitVec 64))
(assert (impl_subset a b))
(assert (impl_subset b c))
(assert (not (impl_subset a c)))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 4. empty_set_bottom: forall a. impl_subset(empty, a) /\ (impl_subset(a, empty) <=> a = empty)
; ----------------------------------------------------------------------------
(echo "CHECK:empty_set_bottom")
(push)
(declare-const a (_ BitVec 64))
(assert (not (and
  (impl_subset empty_set a)
  (= (impl_subset a empty_set) (= a empty_set)))))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 5. algebraic_characterizations:
;    forall a, b.
;      impl_subset(a, b) <=> (diff(a, b) = empty)
;                        <=> (intersect(a, b) = a)
;                        <=> (union(a, b) = b)
; ----------------------------------------------------------------------------
(echo "CHECK:algebraic_characterizations")
(push)
(declare-const a (_ BitVec 64))
(declare-const b (_ BitVec 64))
(assert (not (and
  (= (impl_subset a b) (= (set_diff a b) empty_set))
  (= (impl_subset a b) (= (set_intersect a b) a))
  (= (impl_subset a b) (= (set_union a b) b)))))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 6. argument_order_non_commutative:
;    For every strict subset pair (impl_subset(a, b) /\ a != b),
;    impl_subset(b, a) must be false and impl_subset(a, b) != inverted_subset(a, b).
; ----------------------------------------------------------------------------
(echo "CHECK:argument_order_non_commutative")
(push)
(declare-const a (_ BitVec 64))
(declare-const b (_ BitVec 64))
(assert (impl_subset a b))
(assert (distinct a b))
(assert (not (and
  (not (impl_subset b a))
  (distinct (impl_subset a b) (inverted_subset a b)))))
(check-sat)
(pop)

; ----------------------------------------------------------------------------
; 7. doc_contract_matches_impl:
;    forall s1, s2. doc_subset(s1, s2) <=> impl_subset(s1, s2)
; ----------------------------------------------------------------------------
(echo "CHECK:doc_contract_matches_impl")
(push)
(declare-const s1 (_ BitVec 64))
(declare-const s2 (_ BitVec 64))
(assert (not (= (doc_subset s1 s2) (impl_subset s1 s2))))
(check-sat)
(pop)
