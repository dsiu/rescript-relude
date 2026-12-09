; Formal SMT-LIB2 model of Relude_NonEmpty.WithSequence.mkString and showBy
; Source:
;   - src/Relude_NonEmpty.res:223-230, 277-295 (sync commit ed2268a)
;     Compiled JS: src/Relude_NonEmpty.res.mjs:135-143, 491-499, 983-991
;
; Run with: z3 -smt2 verification/nonempty-mkstring/nonempty_mkstring.smt2
;
; Logic: QF_SLIA (quantifier-free theory of strings and linear integer arithmetic)
;
; Semantics modeled:
;   - A NonEmpty(head, tail) has head string `head` and a TailSequence `tail`
;     characterized by `tail_empty: Bool` (= TailSequence.isEmpty(tail)) and
;     `tail_str: String` (= TailSequence.mkString(delim, tail)).
;   - Note the crucial distinction:
;       * Singleton `one(h)`:        tail_empty = true,  tail_str = ""
;       * 2-element `make(h, [""])`: tail_empty = false, tail_str = ""
;     Checking `tail_str == ""` would wrongly omit the delimiter for `make(h, [""])`,
;     whereas checking `TailSequence.isEmpty(ys)` handles both accurately.
;   - `impl_checks_tail_is_empty`:
;       * false (pre-fix upstream bug): always returns `head ++ delim ++ tail_str`
;       * true  (fixed): returns `head` when `tail_empty`, else `head ++ delim ++ tail_str`
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic strings
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_NonEmpty.res:223-230)
; ============================================================================
; Fixed implementation (commit ed2268a):
;   Dispatches via `switch TailSequence.isEmpty(ys)` so empty tails return `y`
;   without a trailing delimiter, while non-empty tails return
;   `y ++ delim ++ TailSequence.mkString(delim, ys)` (`true`).

(define-fun impl_checks_tail_is_empty () Bool
  true)

; ============================================================================
; Modeled Functions
; ============================================================================

(define-fun impl_mkstring ((delim String) (head String) (tail_empty Bool) (tail_str String)) String
  (ite (and impl_checks_tail_is_empty tail_empty)
    head
    (str.++ head (str.++ delim tail_str))))

(define-fun impl_show_by ((head_str String) (tail_empty Bool) (tail_str String)) String
  (str.++ "[!" (str.++ (impl_mkstring ", " head_str tail_empty tail_str) "!]")))

; ============================================================================
; Check 1: singleton_no_trailing_delimiter
; For all strings `h` and `delim`, `mkString(delim, one(h)) == h`.
; ============================================================================
(push)
(declare-const h String)
(declare-const delim String)

(assert (not (= (impl_mkstring delim h true "") h)))

(echo "CHECK:singleton_no_trailing_delimiter")
(check-sat)
(pop)

; ============================================================================
; Check 2: two_element_and_empty_tail_element
; For all strings `h`, `t1`, and `delim`:
;   - `mkString(delim, make(h, [t1])) == h ++ delim ++ t1`
;   - Specifically when `t1 = ""` (non-empty tail whose mkString is ""),
;     `mkString(delim, make(h, [""])) == h ++ delim` (delimiter preserved!).
; ============================================================================
(push)
(declare-const h String)
(declare-const t1 String)
(declare-const delim String)

(assert
  (not
    (and
      (= (impl_mkstring delim h false t1) (str.++ h (str.++ delim t1)))
      (= (impl_mkstring delim h false "") (str.++ h delim)))))

(echo "CHECK:two_element_and_empty_tail_element")
(check-sat)
(pop)

; ============================================================================
; Check 3: multi_element_equivalence
; For all strings `h`, `t1`, `t2`, `t3`, `tail_str`, and `delim`:
;   - 3-element NonEmpty joins as `h ++ delim ++ t1 ++ delim ++ t2`
;   - 4-element NonEmpty joins as `h ++ delim ++ t1 ++ delim ++ t2 ++ delim ++ t3`
;   - General non-empty tail joins as `h ++ delim ++ tail_str`
; ============================================================================
(push)
(declare-const h String)
(declare-const t1 String)
(declare-const t2 String)
(declare-const t3 String)
(declare-const tail_str String)
(declare-const delim String)

(define-fun tail2 () String (str.++ t1 (str.++ delim t2)))
(define-fun tail3 () String (str.++ t1 (str.++ delim (str.++ t2 (str.++ delim t3)))))

(assert
  (not
    (and
      (= (impl_mkstring delim h false tail2)
         (str.++ h (str.++ delim (str.++ t1 (str.++ delim t2)))))
      (= (impl_mkstring delim h false tail3)
         (str.++ h (str.++ delim (str.++ t1 (str.++ delim (str.++ t2 (str.++ delim t3)))))))
      (= (impl_mkstring delim h false tail_str)
         (str.++ h (str.++ delim tail_str))))))

(echo "CHECK:multi_element_equivalence")
(check-sat)
(pop)

; ============================================================================
; Check 4: empty_strings_and_empty_delimiter_edges
; Edge cases for all strings `h`, `t1`, `delim`:
;   - `mkString(delim, one("")) == ""`
;   - `mkString(delim, make("", [""])) == delim`
;   - `mkString("", one(h)) == h`
;   - `mkString("", make(h, [t1])) == h ++ t1`
;   - `str.len(mkString(delim, one(h))) == str.len(h)`
; ============================================================================
(push)
(declare-const h String)
(declare-const t1 String)
(declare-const delim String)

(assert
  (not
    (and
      (= (impl_mkstring delim "" true "") "")
      (= (impl_mkstring delim "" false "") delim)
      (= (impl_mkstring "" h true "") h)
      (= (impl_mkstring "" h false t1) (str.++ h t1))
      (= (str.len (impl_mkstring delim h true "")) (str.len h)))))

(echo "CHECK:empty_strings_and_empty_delimiter_edges")
(check-sat)
(pop)

; ============================================================================
; Check 5: show_by_formatting
; For all shown element strings `s1`, `s2`, `s3`:
;   - Singleton: `showBy(one(x)) == "[!" ++ s1 ++ "!]"` (no trailing ", ")
;   - 2-element: `showBy(make(x, [y])) == "[!" ++ s1 ++ ", " ++ s2 ++ "!]"`
;   - 3-element: `showBy(make(x, [y, z])) == "[!" ++ s1 ++ ", " ++ s2 ++ ", " ++ s3 ++ "!]"`
; ============================================================================
(push)
(declare-const s1 String)
(declare-const s2 String)
(declare-const s3 String)

(assert
  (not
    (and
      (= (impl_show_by s1 true "")
         (str.++ "[!" (str.++ s1 "!]")))
      (= (impl_show_by s1 false s2)
         (str.++ "[!" (str.++ s1 (str.++ ", " (str.++ s2 "!]")))))
      (= (impl_show_by s1 false (str.++ s2 (str.++ ", " s3)))
         (str.++ "[!" (str.++ s1 (str.++ ", " (str.++ s2 (str.++ ", " (str.++ s3 "!]"))))))))))

(echo "CHECK:show_by_formatting")
(check-sat)
(pop)
