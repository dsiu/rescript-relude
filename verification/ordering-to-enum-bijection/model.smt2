; Formal SMT-LIB2 model for Relude_Ordering.BoundedEnum.toEnum / fromEnum partial bijection.
;
; Sync commit: 6bbbde6 (fix(ordering): return None for out-of-range ints in BoundedEnum.toEnum)
; Covers: src/Relude_Ordering.res:114-126
;         (compiled to src/Relude_Ordering.res.mjs:116-139)
;
; Post-fix: BoundedEnum.toEnum matches exhaustively on {-1, 0, 1} and returns None otherwise:
;   - -1 => Some(#less_than)
;   -  0 => Some(#equal_to)
;   -  1 => Some(#greater_than)
;   -  _ => None
;   Satisfies BOUNDED_ENUM partial-bijection invariant:
;       toEnum(i) == Some(x) <=> fromEnum(x) == i
;       |{i | toEnum(i) != None}| == cardinality (3)

(set-logic QF_LIA)

; 32-bit signed integer bounds (ReScript int)
(define-fun INT32_MIN () Int (- 2147483648))
(define-fun INT32_MAX () Int 2147483647)

(define-fun in_int32 ((i Int)) Bool
  (and (<= INT32_MIN i) (<= i INT32_MAX)))

; Ordering constructors encoded as integers:
;   0 = #less_than
;   1 = #equal_to
;   2 = #greater_than
(define-fun ORD_LT () Int 0)
(define-fun ORD_EQ () Int 1)
(define-fun ORD_GT () Int 2)

(define-fun is_ord ((x Int)) Bool
  (or (= x ORD_LT) (= x ORD_EQ) (= x ORD_GT)))

; BoundedEnum.cardinality = 3
(define-fun cardinality () Int 3)

; Ordering.toInt / BoundedEnum.fromEnum:
;   #less_than    => -1
;   #equal_to     =>  0
;   #greater_than =>  1
(define-fun from_enum ((x Int)) Int
  (ite (= x ORD_LT) (- 1)
  (ite (= x ORD_EQ) 0
       1)))

; Ordering.fromInt:
;   i < 0  => #less_than
;   i == 0 => #equal_to
;   _      => #greater_than
(define-fun from_int ((i Int)) Int
  (ite (< i 0) ORD_LT
  (ite (= i 0) ORD_EQ
       ORD_GT)))

; Post-fix BoundedEnum.toEnum:
;   -1 => Some(#less_than)
;    0 => Some(#equal_to)
;    1 => Some(#greater_than)
;    _ => None
(define-fun to_enum_is_some ((i Int)) Bool
  (or (= i (- 1)) (= i 0) (= i 1)))

(define-fun to_enum_val ((i Int)) Int
  (ite (= i (- 1)) ORD_LT
  (ite (= i 0) ORD_EQ
       ORD_GT)))

; ---------------------------------------------------------------------------
; CHECK 1: roundtrip_from_to
; For all x in Ordering.t: toEnum(fromEnum(x)) == Some(x)
; ---------------------------------------------------------------------------
(push)
(declare-const x Int)
(assert (is_ord x))
(assert (not (and (to_enum_is_some (from_enum x))
                  (= (to_enum_val (from_enum x)) x))))
(echo "CHECK:roundtrip_from_to")
(check-sat)
(pop)

; ---------------------------------------------------------------------------
; CHECK 2: roundtrip_to_from
; For all 32-bit signed i: toEnum(i) == Some(x) => is_ord(x) && fromEnum(x) == i
; ---------------------------------------------------------------------------
(push)
(declare-const i Int)
(assert (in_int32 i))
(assert (to_enum_is_some i))
(assert (not (and (is_ord (to_enum_val i))
                  (= (from_enum (to_enum_val i)) i))))
(echo "CHECK:roundtrip_to_from")
(check-sat)
(pop)

; ---------------------------------------------------------------------------
; CHECK 3: exact_domain_bounds
; For all 32-bit signed i: toEnum(i) != None <=> i in {-1, 0, 1}
; ---------------------------------------------------------------------------
(push)
(declare-const i Int)
(assert (in_int32 i))
(assert (not (= (to_enum_is_some i)
                (or (= i (- 1)) (= i 0) (= i 1)))))
(echo "CHECK:exact_domain_bounds")
(check-sat)
(pop)

; ---------------------------------------------------------------------------
; CHECK 4: injectivity_and_cardinality
; (a) For all 32-bit signed i, j: toEnum(i) == Some(x) && toEnum(j) == Some(x) => i == j
; (b) The number of defined inputs in {-1, 0, 1} equals cardinality (3) and
;     every defined input lies in {-1, 0, 1}.
; ---------------------------------------------------------------------------
(push)
(declare-const i Int)
(declare-const j Int)
(assert (in_int32 i))
(assert (in_int32 j))
(define-fun defined_in_range_count () Int
  (+ (ite (to_enum_is_some (- 1)) 1 0)
     (ite (to_enum_is_some 0) 1 0)
     (ite (to_enum_is_some 1) 1 0)))
(assert (or
  (and (to_enum_is_some i)
       (to_enum_is_some j)
       (= (to_enum_val i) (to_enum_val j))
       (not (= i j)))
  (not (= defined_in_range_count cardinality))
  (and (to_enum_is_some i)
       (not (or (= i (- 1)) (= i 0) (= i 1))))))
(echo "CHECK:injectivity_and_cardinality")
(check-sat)
(pop)

; ---------------------------------------------------------------------------
; CHECK 5: order_preservation
; For all 32-bit signed i, j where toEnum(i) and toEnum(j) are Some:
;   i < j <=> toEnum_val(i) < toEnum_val(j)
; ---------------------------------------------------------------------------
(push)
(declare-const i Int)
(declare-const j Int)
(assert (in_int32 i))
(assert (in_int32 j))
(assert (to_enum_is_some i))
(assert (to_enum_is_some j))
(assert (not (= (< i j) (< (to_enum_val i) (to_enum_val j)))))
(echo "CHECK:order_preservation")
(check-sat)
(pop)
