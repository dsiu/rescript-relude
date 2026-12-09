; Formal SMT-LIB2 model of Relude_String.replaceFirst
; Source:
;   - src/Relude_String.res:683-688 (sync commit 3f0f991)
;     Compiled JS: src/Relude_String.res.mjs:304-311
;
; Run with: z3 -smt2 verification/string-replace-first-literal/model.smt2
;
; Logic: QF_SLIA (quantifier-free theory of strings and linear integer arithmetic)
;
; Semantics modeled:
;   - `replaceFirst(~search, ~replaceWith, input)` replaces the first occurrence
;     of `search` in `input` with the literal string `replaceWith`.
;   - `impl_is_literal`:
;       * false (pre-fix upstream bug): delegates to JS `String.prototype.replace`,
;         which expands `$` replacement patterns (`$$`, `$&`, `` $` ``, `$'`) in
;         `replaceWith` whenever `search` matches.
;       * true  (fixed): uses `indexOf(~search, input)` + `slice` + `sliceToEnd`
;         to perform literal first-occurrence substitution.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic strings
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_SLIA)

; ============================================================================
; Current Implementation Under Verification (src/Relude_String.res:683-688)
; ============================================================================
; Fixed implementation (commit 3f0f991):
;   Dispatches via `switch indexOf(~search, input)` and concatenates
;   `slice(0, index, input) ++ replaceWith ++ sliceToEnd(index + length(search), input)`
;   for literal first-occurrence substitution (`true`).

(define-fun impl_is_literal () Bool
  true)

; ============================================================================
; Modeled Functions
; ============================================================================

; Models JS String.prototype.replace `$` pattern expansion on `rep`:
;   $$ -> $, $& -> matched, $` -> pre, $' -> post
(define-fun js_expand_replacement ((rep String) (pre String) (matched String) (post String)) String
  (ite (str.contains rep "$$") (str.replace rep "$$" "$")
  (ite (str.contains rep "$&") (str.replace rep "$&" matched)
  (ite (str.contains rep "$`") (str.replace rep "$`" pre)
  (ite (str.contains rep "$'") (str.replace rep "$'" post)
    rep)))))

(define-fun impl_replace_first ((search String) (replaceWith String) (input String)) String
  (let ((idx (str.indexof input search 0)))
    (ite (< idx 0)
      input
      (let ((pre  (str.substr input 0 idx))
            (post (str.substr input (+ idx (str.len search)) (- (str.len input) (+ idx (str.len search))))))
        (str.++
          pre
          (str.++
            (ite impl_is_literal
              replaceWith
              (js_expand_replacement replaceWith pre search post))
            post))))))

; ============================================================================
; Check 1: literal_first_occurrence_substitution
; For all strings `pre`, `search`, `post`, `replaceWith`:
;   when `input = pre ++ search ++ post` and the first occurrence of `search`
;   in `input` is at `len(pre)`, `replaceFirst` returns `pre ++ replaceWith ++ post`.
; ============================================================================
(push)
(declare-const pre String)
(declare-const search String)
(declare-const post String)
(declare-const replaceWith String)

(define-fun input () String (str.++ pre (str.++ search post)))

(assert (= (str.indexof input search 0) (str.len pre)))
(assert (not (= (impl_replace_first search replaceWith input)
                (str.++ pre (str.++ replaceWith post)))))

(echo "CHECK:literal_first_occurrence_substitution")
(check-sat)
(pop)

; ============================================================================
; Check 2: no_dollar_pattern_expansion
; For all strings `pre`, `search`, `post`, `r1`, `r2` and any JS `$` pattern
; `pat` in {"$$", "$&", "$`", "$'"}:
;   `replaceWith = r1 ++ pat ++ r2` must be preserved literally.
; ============================================================================
(push)
(declare-const pre String)
(declare-const search String)
(declare-const post String)
(declare-const r1 String)
(declare-const r2 String)
(declare-const pat String)

(define-fun input () String (str.++ pre (str.++ search post)))
(define-fun rep () String (str.++ r1 (str.++ pat r2)))

(assert (or (= pat "$$") (= pat "$&") (= pat "$`") (= pat "$'")))
(assert (= (str.indexof input search 0) (str.len pre)))
(assert (not (= (impl_replace_first search rep input)
                (str.++ pre (str.++ rep post)))))

(echo "CHECK:no_dollar_pattern_expansion")
(check-sat)
(pop)

; ============================================================================
; Check 3: empty_search_prepends_literally
; For all strings `replaceWith`, `input`:
;   when `search == ""`, `indexOf("", input) == Some(0)` so `replaceFirst`
;   returns `replaceWith ++ input` literally (no `$` expansion).
; ============================================================================
(push)
(declare-const replaceWith String)
(declare-const input String)

(assert (not (= (impl_replace_first "" replaceWith input)
                (str.++ replaceWith input))))

(echo "CHECK:empty_search_prepends_literally")
(check-sat)
(pop)

; ============================================================================
; Check 4: no_match_returns_input_unchanged
; For all strings `search`, `replaceWith`, `input`:
;   when `indexOf(search, input) < 0` (`None`), `replaceFirst` returns `input`.
; ============================================================================
(push)
(declare-const search String)
(declare-const replaceWith String)
(declare-const input String)

(assert (< (str.indexof input search 0) 0))
(assert (not (= (impl_replace_first search replaceWith input) input)))

(echo "CHECK:no_match_returns_input_unchanged")
(check-sat)
(pop)

; ============================================================================
; Check 5: agreement_with_replace_each_single_match
; For all strings `pre`, `search`, `post`, `replaceWith`:
;   On single-match inputs (`search != ""`, `input = pre ++ search ++ post`,
;   first match at `len(pre)`, and `indexOf(search, post) < 0`), `replaceEach`
;   splits into `[pre, post]` and joins with `replaceWith` -> `pre ++ replaceWith ++ post`.
;   `replaceFirst` must agree with `replaceEach`.
; ============================================================================
(push)
(declare-const pre String)
(declare-const search String)
(declare-const post String)
(declare-const replaceWith String)

(define-fun single_match_input () String (str.++ pre (str.++ search post)))
(define-fun replace_each_single () String (str.++ pre (str.++ replaceWith post)))

(assert (not (= search "")))
(assert (= (str.indexof single_match_input search 0) (str.len pre)))
(assert (< (str.indexof post search 0) 0))
(assert (not (= (impl_replace_first search replaceWith single_match_input)
                replace_each_single)))

(echo "CHECK:agreement_with_replace_each_single_match")
(check-sat)
(pop)

; ============================================================================
; Check 6: only_first_occurrence_replaced_and_length_preservation
; For all strings `pre`, `mid`, `post`, `search`, `replaceWith`:
;   When `input = pre ++ search ++ mid ++ search ++ post` and the first
;   occurrence of `search` is at `len(pre)`:
;     - Only the first occurrence is replaced (`pre ++ replaceWith ++ mid ++ search ++ post`)
;     - Output length is `len(input) - len(search) + len(replaceWith)`.
; ============================================================================
(push)
(declare-const pre String)
(declare-const mid String)
(declare-const post String)
(declare-const search String)
(declare-const replaceWith String)

(define-fun input () String (str.++ pre (str.++ search (str.++ mid (str.++ search post)))))
(define-fun expected () String (str.++ pre (str.++ replaceWith (str.++ mid (str.++ search post)))))

(assert (= (str.indexof input search 0) (str.len pre)))
(assert
  (not
    (and
      (= (impl_replace_first search replaceWith input) expected)
      (= (str.len (impl_replace_first search replaceWith input))
         (+ (- (str.len input) (str.len search)) (str.len replaceWith))))))

(echo "CHECK:only_first_occurrence_replaced_and_length_preservation")
(check-sat)
(pop)
