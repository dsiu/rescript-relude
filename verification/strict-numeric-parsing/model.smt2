; Formal SMT-LIB2 model of strict full-string numeric parsing in Relude
; Source (pre-fix baseline ac98a3d):
;   - src/Relude_Int.res:249    (Int.fromString)
;   - src/Relude_Float.res:324  (Float.fromString)
;   - src/Relude_String.res:761 (String.toInt)
;   - src/Relude_String.res:788 (String.toFloat)
;
; Run with: z3 -smt2 verification/strict-numeric-parsing/model.smt2
;
; Logic: QF_SLIA (quantifier-free theory of strings, regular expressions, and LIA)
;
; Semantics modeled:
;   - `impl_int_strict`:
;       * false (pre-fix v12 regression): delegates to `Stdlib_Int.fromString`
;         (`parseInt`), which skips leading whitespace and accepts any trailing
;         junk after a valid decimal/hex prefix (e.g., "3z", "57.3", "0o17" -> 0).
;       * true  (fixed): validates full-string grammar for decimal, hex (`0x`/`0X`),
;         octal (`0o`/`0O`), and binary (`0b`/`0B`) integers before radix parsing.
;   - `impl_float_strict`:
;       * false (pre-fix v12 regression): delegates to `Stdlib_Float.fromString`
;         (`parseFloat`), which skips leading whitespace and accepts any trailing
;         junk after a valid float/Infinity prefix (e.g., "3.14a", "3.4.5", "1e",
;         "Infinitya").
;       * true  (fixed): validates full-string decimal float / signed Infinity
;         grammar before `Float.fromString`.
;   - `impl_string_delegates`:
;       * false (pre-fix): `Relude_String.toInt` / `toFloat` call stdlib directly.
;       * true  (fixed): `Relude_String.toInt` / `toFloat` delegate directly to
;         `Relude_Int.fromString` / `Relude_Float.fromString`.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic strings
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; ============================================================================
; Current Implementation Under Verification (pre-fix baseline ac98a3d)
; ============================================================================

(define-fun impl_int_strict () Bool
  false)

(define-fun impl_float_strict () Bool
  false)

(define-fun impl_string_delegates () Bool
  false)

; ============================================================================
; Regular-Expression Grammars
; ============================================================================

(define-fun re_sign () RegLan
  (re.opt (re.union (str.to_re "+") (str.to_re "-"))))

(define-fun re_ws () RegLan
  (re.* (re.union (str.to_re " ") (str.to_re "\t") (str.to_re "\n"))))

(define-fun re_any () RegLan
  (re.* re.allchar))

(define-fun re_digit () RegLan
  (re.range "0" "9"))

(define-fun re_digits () RegLan
  (re.+ re_digit))

(define-fun re_hex_digit () RegLan
  (re.union (re.range "0" "9") (re.range "a" "f") (re.range "A" "F")))

(define-fun re_oct_digit () RegLan
  (re.range "0" "7"))

(define-fun re_bin_digit () RegLan
  (re.union (str.to_re "0") (str.to_re "1")))

; Strict integer grammars
(define-fun re_strict_dec_int () RegLan
  (re.++ re_sign re_digits))

(define-fun re_strict_hex_int () RegLan
  (re.++ re_sign (str.to_re "0") (re.union (str.to_re "x") (str.to_re "X")) (re.+ re_hex_digit)))

(define-fun re_strict_oct_int () RegLan
  (re.++ re_sign (str.to_re "0") (re.union (str.to_re "o") (str.to_re "O")) (re.+ re_oct_digit)))

(define-fun re_strict_bin_int () RegLan
  (re.++ re_sign (str.to_re "0") (re.union (str.to_re "b") (str.to_re "B")) (re.+ re_bin_digit)))

(define-fun re_strict_int () RegLan
  (re.union re_strict_dec_int re_strict_hex_int re_strict_oct_int re_strict_bin_int))

; Permissive JS parseInt prefix grammar (pre-fix baseline)
(define-fun re_permissive_parseInt () RegLan
  (re.++ re_ws (re.union re_strict_dec_int re_strict_hex_int) re_any))

; Strict float grammar:
;   ^[+-]?(?:(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?|Infinity)$
(define-fun re_float_mantissa () RegLan
  (re.union
    (re.++ re_digits (re.opt (re.++ (str.to_re ".") (re.* re_digit))))
    (re.++ (str.to_re ".") re_digits)))

(define-fun re_float_exp () RegLan
  (re.++ (re.union (str.to_re "e") (str.to_re "E")) re_sign re_digits))

(define-fun re_strict_float () RegLan
  (re.++ re_sign
    (re.union
      (re.++ re_float_mantissa (re.opt re_float_exp))
      (str.to_re "Infinity"))))

; Permissive JS parseFloat prefix grammar (pre-fix baseline)
(define-fun re_permissive_parseFloat () RegLan
  (re.++ re_ws re_strict_float re_any))

; ============================================================================
; Modeled Acceptance Predicates
; ============================================================================

(define-fun impl_int_accepts ((s String)) Bool
  (ite impl_int_strict
    (str.in_re s re_strict_int)
    (str.in_re s re_permissive_parseInt)))

(define-fun impl_float_accepts ((s String)) Bool
  (ite impl_float_strict
    (str.in_re s re_strict_float)
    (str.in_re s re_permissive_parseFloat)))

(define-fun impl_string_toInt_accepts ((s String)) Bool
  (ite impl_string_delegates
    (impl_int_accepts s)
    (str.in_re s re_permissive_parseInt)))

(define-fun impl_string_toFloat_accepts ((s String)) Bool
  (ite impl_string_delegates
    (impl_float_accepts s)
    (str.in_re s re_permissive_parseFloat)))

; ============================================================================
; Check 1: int_rejects_trailing_junk
; For all decimal integer prefixes `num` and non-empty suffixes `junk` starting
; with a non-digit (e.g. ".", "z", "a", " ", "_", "e"), `Int.fromString` must
; reject `num ++ junk`.
; ============================================================================
(push)
(declare-const num String)
(declare-const first String)
(declare-const rest String)

(assert (str.in_re num re_strict_dec_int))
(assert (or (= first ".") (= first "z") (= first "a") (= first " ") (= first "_") (= first "e")))

(define-fun s () String (str.++ num (str.++ first rest)))
(assert (impl_int_accepts s))

(echo "CHECK:int_rejects_trailing_junk")
(check-sat)
(pop)

; ============================================================================
; Check 2: int_accepts_only_strict_grammar
; For all strings `s`, `Int.fromString` accepts `s` iff `s` belongs to the
; strict full-string integer grammar (decimal, hex, octal, binary; no leading/
; trailing whitespace or junk).
; ============================================================================
(push)
(declare-const s String)

(assert (not (= (impl_int_accepts s) (str.in_re s re_strict_int))))

(echo "CHECK:int_accepts_only_strict_grammar")
(check-sat)
(pop)

; ============================================================================
; Check 3: float_rejects_trailing_junk
; For all decimal float strings `f` and trailing junk `junk` starting with an
; invalid continuation character ("a", "z", " ", "_") or a second dot after a
; fractional float (e.g. "3.4.5"), `Float.fromString` must reject `f ++ junk`.
; ============================================================================
(push)
(declare-const f String)
(declare-const first String)
(declare-const rest String)

(assert (str.in_re f (re.++ re_sign re_digits (str.to_re ".") re_digits)))
(assert (or (= first ".") (= first "a") (= first "z") (= first " ") (= first "_")))

(define-fun s () String (str.++ f (str.++ first rest)))
(assert (impl_float_accepts s))

(echo "CHECK:float_rejects_trailing_junk")
(check-sat)
(pop)

; ============================================================================
; Check 4: float_accepts_only_strict_grammar
; For all strings `s`, `Float.fromString` accepts `s` iff `s` belongs to the
; strict full-string float grammar (decimal float with optional exponent, or
; signed `Infinity`; no whitespace, no trailing junk, no incomplete exponent).
; ============================================================================
(push)
(declare-const s String)

(assert (not (= (impl_float_accepts s) (str.in_re s re_strict_float))))

(echo "CHECK:float_accepts_only_strict_grammar")
(check-sat)
(pop)

; ============================================================================
; Check 5: string_delegation_equivalence
; For all strings `s`, `String.toInt` and `String.toFloat` must match
; `Int.fromString` / `Float.fromString` and enforce the exact strict grammars.
; ============================================================================
(push)
(declare-const s String)

(assert
  (or
    (not (= (impl_string_toInt_accepts s) (str.in_re s re_strict_int)))
    (not (= (impl_string_toFloat_accepts s) (str.in_re s re_strict_float)))))

(echo "CHECK:string_delegation_equivalence")
(check-sat)
(pop)
