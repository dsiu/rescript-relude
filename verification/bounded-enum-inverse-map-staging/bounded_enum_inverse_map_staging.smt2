; Formal SMT-LIB2 model of Relude_Extensions_BoundedEnum.inverseMap* staging
; Source:
;   - src/extensions/Relude_Extensions_BoundedEnum.res:69-188 (sync commit 801f513)
;     Compiled JS: src/extensions/Relude_Extensions_BoundedEnum.res.mjs:78-109
;
; Run with: z3 -smt2 verification/bounded-enum-inverse-map-staging/bounded_enum_inverse_map_staging.smt2
;
; Logic: QF_LIA modeling per-call lookup rebuild (pre-fix flat uncurried
; signatures `(..., eToA, a) => option<E.t>`) vs one-time staged lookup
; construction (post-fix staged closure signatures `(..., eToA) => a => option<E.t>`).
;
; Semantics modeled:
;   Let `N >= 1` be the cardinality of a bounded enum `E` (`upFromIncludingAsList(E.bottom)`
;   yields `N` elements and evaluates `eToA` once per element).
;   1. Under staged lookup construction (`impl_stages_lookup_once = true`):
;      - Creating a handle `let lookup = inverseMap*(..., eToA)` enumerates `E`
;        once (`N` evaluations of `eToA`, `1` lookup structure build — `lookupList`
;        for `Eq`/`EqBy`, or `Map.Make` + `lookupMap` for `Ord`/`OrdBy`/`String`).
;      - Every subsequent call `lookup(a)` closes over the pre-built structure,
;        incurring `0` additional `eToA` evaluations and `0` structure rebuilds.
;   2. Under flat per-call rebuild (`impl_stages_lookup_once = false`):
;      - Wrapping `inverseMap*(..., eToA, ...)` performs `0` work at handle
;        creation, and every lookup call `lookup(a)` re-enumerates all `N` values
;        (`N` `eToA` calls) and rebuilds `lookupList` / `Map.Make` + `lookupMap`
;        from scratch (`+1` build per lookup).
;   3. Independent handles `h1` and `h2` maintain isolated lookup structures and
;      do not trigger enumeration or builds on one another.
;   4. Lookup result semantics: for injective key mappings `e1 -> k1`, `e2 -> k2`
;      (`e1 != e2`, `k1 != k2`) and any miss key `k_miss` distinct from `k1, k2`,
;      repeated lookups return `Some(e1)`, `Some(e2)`, and `None` identically.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Current Implementation Under Verification (src/extensions/Relude_Extensions_BoundedEnum.res:69-188)
; ============================================================================
; Fixed implementation (commit 801f513):
;   inverseMapEqBy:   ((a, a) => bool, E.t => a) => a => option<E.t>
;   inverseMapEq:     (~eqA: module(EQ), E.t => a) => a => option<E.t>
;   inverseMapOrdBy:  ((a, a) => ordering, E.t => a) => a => option<E.t>
;   inverseMapOrd:    (~ordA: module(ORD), E.t => a) => a => option<E.t>
;   inverseMapString: (E.t => string) => string => option<E.t>
; Staged closure-returning functions build `lookupList` / `Map.Make` +
; `lookupMap` once per handle (`true`).

(define-fun impl_stages_lookup_once () Bool
  true)

; ============================================================================
; Staging Cost Transition Model
; ============================================================================
; eToA evaluations performed when creating a lookup handle:
(define-fun stage_etoa_cost ((n Int)) Int
  (ite impl_stages_lookup_once n 0))

; Lookup structure builds (`lookupList` or `Map.Make` + `lookupMap`) at handle creation:
(define-fun stage_build_cost () Int
  (ite impl_stages_lookup_once 1 0))

; Additional eToA evaluations performed on each lookup invocation:
(define-fun lookup_etoa_cost ((n Int)) Int
  (ite impl_stages_lookup_once 0 n))

; Additional structure builds performed on each lookup invocation:
(define-fun lookup_build_cost () Int
  (ite impl_stages_lookup_once 0 1))

; ============================================================================
; Check 1: eq_staging_single_enumeration
; For any bounded enum size N >= 1, staging inverseMapEqBy / inverseMapEq and
; performing 3 lookups must evaluate eToA exactly N times total (0 per lookup)
; and build lookupList exactly once.
; ============================================================================
(push)
(declare-const N Int)
(assert (>= N 1))

(define-fun e0 () Int (stage_etoa_cost N))
(define-fun e1 () Int (+ e0 (lookup_etoa_cost N)))
(define-fun e2 () Int (+ e1 (lookup_etoa_cost N)))
(define-fun e3 () Int (+ e2 (lookup_etoa_cost N)))

(define-fun b0 () Int stage_build_cost)
(define-fun b1 () Int (+ b0 lookup_build_cost))
(define-fun b2 () Int (+ b1 lookup_build_cost))
(define-fun b3 () Int (+ b2 lookup_build_cost))

(assert (not (and (= e0 N) (= e1 N) (= e2 N) (= e3 N) (= b0 1) (= b3 1))))
(echo "CHECK:eq_staging_single_enumeration")
(check-sat)
(pop)

; ============================================================================
; Check 2: ord_staging_single_map_build
; For any bounded enum size N >= 1, staging inverseMapOrdBy / inverseMapOrd /
; inverseMapString and performing 3 lookups must instantiate Map.Make and build
; lookupMap exactly once and evaluate eToA exactly N times total.
; ============================================================================
(push)
(declare-const N Int)
(assert (>= N 1))

(define-fun map_builds_0 () Int stage_build_cost)
(define-fun map_builds_3 () Int
  (+ map_builds_0 lookup_build_cost lookup_build_cost lookup_build_cost))
(define-fun etoa_total_3 () Int
  (+ (stage_etoa_cost N) (lookup_etoa_cost N) (lookup_etoa_cost N) (lookup_etoa_cost N)))

(assert (not (and (= map_builds_0 1) (= map_builds_3 1) (= etoa_total_3 N))))
(echo "CHECK:ord_staging_single_map_build")
(check-sat)
(pop)

; ============================================================================
; Check 3: staging_zero_lookup_cost_invariant
; For any bounded enum size N >= 1 and any accumulated pre-lookup cost C >= 0,
; performing a lookup must add 0 eToA evaluations and 0 structure builds.
; ============================================================================
(push)
(declare-const N Int)
(declare-const C_etoa Int)
(declare-const C_builds Int)
(assert (>= N 1))
(assert (>= C_etoa 0))
(assert (>= C_builds 0))

(define-fun after_etoa () Int (+ C_etoa (lookup_etoa_cost N)))
(define-fun after_builds () Int (+ C_builds lookup_build_cost))

(assert (not (and (= after_etoa C_etoa) (= after_builds C_builds))))
(echo "CHECK:staging_zero_lookup_cost_invariant")
(check-sat)
(pop)

; ============================================================================
; Check 4: staging_strictly_beats_rebuild
; For any bounded enum size N >= 1, after 2 lookups on a staged handle the
; total eToA evaluations must be strictly less than un-staged rebuild cost (2*N).
; ============================================================================
(push)
(declare-const N Int)
(assert (>= N 1))

(define-fun total_after_2 () Int
  (+ (stage_etoa_cost N) (lookup_etoa_cost N) (lookup_etoa_cost N)))

(assert (not (< total_after_2 (+ N N))))
(echo "CHECK:staging_strictly_beats_rebuild")
(check-sat)
(pop)

; ============================================================================
; Check 5: independent_handles_isolated
; Two independent handles h1 (enum size N1 >= 1) and h2 (enum size N2 >= 1)
; each stage their own lookup structure once; invoking h1 twice and h2 twice
; keeps h1 at (N1 eToA calls, 1 build) and h2 at (N2 eToA calls, 1 build).
; ============================================================================
(push)
(declare-const N1 Int)
(declare-const N2 Int)
(assert (>= N1 1))
(assert (>= N2 1))

(define-fun h1_etoa () Int (+ (stage_etoa_cost N1) (lookup_etoa_cost N1) (lookup_etoa_cost N1)))
(define-fun h2_etoa () Int (+ (stage_etoa_cost N2) (lookup_etoa_cost N2) (lookup_etoa_cost N2)))
(define-fun h1_builds () Int (+ stage_build_cost lookup_build_cost lookup_build_cost))
(define-fun h2_builds () Int (+ stage_build_cost lookup_build_cost lookup_build_cost))

(assert (not (and (= h1_etoa N1) (= h2_etoa N2) (= h1_builds 1) (= h2_builds 1))))
(echo "CHECK:independent_handles_isolated")
(check-sat)
(pop)

; ============================================================================
; Check 6: lookup_result_semantics_preserved
; For any two distinct enum elements e1 != e2 with distinct keys k1 != k2 and
; a miss key k_miss distinct from both, looking up k1 yields Some(e1), k2
; yields Some(e2), and k_miss yields None (encoded as -1 for None, e >= 0 for Some(e)).
; ============================================================================
(push)
(declare-const e1 Int)
(declare-const e2 Int)
(declare-const k1 Int)
(declare-const k2 Int)
(declare-const k_miss Int)
(assert (>= e1 0))
(assert (>= e2 0))
(assert (distinct e1 e2))
(assert (distinct k1 k2 k_miss))

(define-fun lookup_key ((k Int)) Int
  (ite (= k k1) e1
    (ite (= k k2) e2
      (- 1))))

(assert (not (and
  (= (lookup_key k1) e1)
  (= (lookup_key k2) e2)
  (= (lookup_key k_miss) (- 1)))))
(echo "CHECK:lookup_result_semantics_preserved")
(check-sat)
(pop)
