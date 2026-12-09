; Formal SMT-LIB2 model of Relude_SequenceZipper and Relude_TreeZipper move*TimesWithClamp
; Source (sync commit 687b52f):
;   - src/Relude_SequenceZipper.res:616-630 (compiled to src/Relude_SequenceZipper.res.mjs:336-349)
;     * moveLeftTimesWithClamp
;     * moveRightTimesWithClamp
;   - src/Relude_TreeZipper.res:314-321, 372-379, 437-444, 494-501
;     (compiled to src/Relude_TreeZipper.res.mjs:189-195, 238-244, 296-302, 349-355)
;     * moveLeftTimesWithClamp
;     * moveRightTimesWithClamp
;     * moveUpTimesWithClamp
;     * moveDownTimesWithClamp
;
; Run with: z3 -smt2 verification/zipper-move-times-clamp/zipper_clamp.smt2
;
; Logic: QF_LIA over integer focus positions, distances, and step counts.
;
; Each check asserts the NEGATION of the desired invariant:
;   unsat => property PROVED for all symbolic inputs
;   sat   => counterexample exists (property VIOLATED)

(set-logic QF_LIA)

; ============================================================================
; Fixed implementation (sync commit 687b52f):
;
; SequenceZipper (len >= 1, 0 <= pos < len):
;   moveLeftTimesWithClamp(times, z):
;     switch times <= 0 {
;     | true => z
;     | false => moveLeftTimes(times, z)->getOrElseLazy(() => moveStart(z))
;     }
;   moveRightTimesWithClamp(times, z):
;     switch times <= 0 {
;     | true => z
;     | false => moveRightTimes(times, z)->getOrElseLazy(() => moveEnd(z))
;     }
;
; TreeZipper (dist >= 0 available steps to boundary in each direction):
;   move{Left,Right,Up,Down}TimesWithClamp(times, zipper):
;     switch times <= 0 {
;     | true => zipper
;     | false => move*Times(times, zipper)->getOrElseLazy(() => move*To*(zipper))
;     }
; ============================================================================

(define-fun seq_left_times_some ((times Int) (pos Int)) Bool
  (and (>= times 0) (<= times pos)))

(define-fun seq_left_clamp_pos ((times Int) (pos Int)) Int
  (ite (<= times 0) pos (ite (seq_left_times_some times pos) (- pos times) 0)))

(define-fun seq_right_times_some ((times Int) (pos Int) (len Int)) Bool
  (and (>= times 0) (<= times (- (- len 1) pos))))

(define-fun seq_right_clamp_pos ((times Int) (pos Int) (len Int)) Int
  (ite (<= times 0) pos (ite (seq_right_times_some times pos len) (+ pos times) (- len 1))))

(define-fun tree_times_some ((times Int) (dist Int)) Bool
  (and (>= times 0) (<= times dist)))

; Steps moved toward boundary for each of the 4 TreeZipper directions:
(define-fun tree_left_clamp_steps ((times Int) (dist Int)) Int
  (ite (<= times 0) 0 (ite (tree_times_some times dist) times dist)))

(define-fun tree_right_clamp_steps ((times Int) (dist Int)) Int
  (ite (<= times 0) 0 (ite (tree_times_some times dist) times dist)))

(define-fun tree_up_clamp_steps ((times Int) (dist Int)) Int
  (ite (<= times 0) 0 (ite (tree_times_some times dist) times dist)))

(define-fun tree_down_clamp_steps ((times Int) (dist Int)) Int
  (ite (<= times 0) 0 (ite (tree_times_some times dist) times dist)))

; ============================================================================
; CHECK 1: seq_left_clamp_non_positive
; For all len >= 1, 0 <= pos < len, times <= 0:
;   moveLeftTimesWithClamp(times, z) leaves focus at pos (0 moves).
; ============================================================================
(push)
(declare-const len Int)
(declare-const pos Int)
(declare-const times Int)
(assert (>= len 1))
(assert (>= pos 0))
(assert (< pos len))
(assert (<= times 0))
(assert (not (= (seq_left_clamp_pos times pos) pos)))
(echo "CHECK:seq_left_clamp_non_positive")
(check-sat)
(pop)

; ============================================================================
; CHECK 2: seq_left_clamp_in_bounds_and_overshoot
; For all len >= 1, 0 <= pos < len, times >= 0:
;   0 <= res <= pos,
;   times <= pos => res == pos - times,
;   times > pos  => res == 0.
; ============================================================================
(push)
(declare-const len Int)
(declare-const pos Int)
(declare-const times Int)
(assert (>= len 1))
(assert (>= pos 0))
(assert (< pos len))
(assert (>= times 0))
(assert (not (and
  (>= (seq_left_clamp_pos times pos) 0)
  (<= (seq_left_clamp_pos times pos) pos)
  (=> (<= times pos) (= (seq_left_clamp_pos times pos) (- pos times)))
  (=> (> times pos) (= (seq_left_clamp_pos times pos) 0)))))
(echo "CHECK:seq_left_clamp_in_bounds_and_overshoot")
(check-sat)
(pop)

; ============================================================================
; CHECK 3: seq_right_clamp_non_positive
; For all len >= 1, 0 <= pos < len, times <= 0:
;   moveRightTimesWithClamp(times, z) leaves focus at pos (0 moves).
; ============================================================================
(push)
(declare-const len Int)
(declare-const pos Int)
(declare-const times Int)
(assert (>= len 1))
(assert (>= pos 0))
(assert (< pos len))
(assert (<= times 0))
(assert (not (= (seq_right_clamp_pos times pos len) pos)))
(echo "CHECK:seq_right_clamp_non_positive")
(check-sat)
(pop)

; ============================================================================
; CHECK 4: seq_right_clamp_in_bounds_and_overshoot
; For all len >= 1, 0 <= pos < len, times >= 0:
;   pos <= res <= len - 1,
;   times <= (len - 1) - pos => res == pos + times,
;   times >  (len - 1) - pos => res == len - 1.
; ============================================================================
(push)
(declare-const len Int)
(declare-const pos Int)
(declare-const times Int)
(assert (>= len 1))
(assert (>= pos 0))
(assert (< pos len))
(assert (>= times 0))
(assert (not (and
  (>= (seq_right_clamp_pos times pos len) pos)
  (<= (seq_right_clamp_pos times pos len) (- len 1))
  (=> (<= times (- (- len 1) pos)) (= (seq_right_clamp_pos times pos len) (+ pos times)))
  (=> (> times (- (- len 1) pos)) (= (seq_right_clamp_pos times pos len) (- len 1))))))
(echo "CHECK:seq_right_clamp_in_bounds_and_overshoot")
(check-sat)
(pop)

; ============================================================================
; CHECK 5: tree_clamp_non_positive
; For all dist >= 0 and times <= 0, all four TreeZipper move*TimesWithClamp
; functions perform 0 moves (leaving the zipper unchanged).
; ============================================================================
(push)
(declare-const dist Int)
(declare-const times Int)
(assert (>= dist 0))
(assert (<= times 0))
(assert (not (and
  (= (tree_left_clamp_steps times dist) 0)
  (= (tree_right_clamp_steps times dist) 0)
  (= (tree_up_clamp_steps times dist) 0)
  (= (tree_down_clamp_steps times dist) 0))))
(echo "CHECK:tree_clamp_non_positive")
(check-sat)
(pop)

; ============================================================================
; CHECK 6: tree_clamp_in_bounds_and_overshoot
; For all dist >= 0 and times >= 0, all four TreeZipper move*TimesWithClamp
; functions move min(times, dist) steps toward their respective boundary.
; ============================================================================
(push)
(declare-const dist Int)
(declare-const times Int)
(assert (>= dist 0))
(assert (>= times 0))
(assert (not (and
  (>= (tree_left_clamp_steps times dist) 0)
  (<= (tree_left_clamp_steps times dist) dist)
  (=> (<= times dist) (= (tree_left_clamp_steps times dist) times))
  (=> (> times dist) (= (tree_left_clamp_steps times dist) dist))
  (>= (tree_right_clamp_steps times dist) 0)
  (<= (tree_right_clamp_steps times dist) dist)
  (=> (<= times dist) (= (tree_right_clamp_steps times dist) times))
  (=> (> times dist) (= (tree_right_clamp_steps times dist) dist))
  (>= (tree_up_clamp_steps times dist) 0)
  (<= (tree_up_clamp_steps times dist) dist)
  (=> (<= times dist) (= (tree_up_clamp_steps times dist) times))
  (=> (> times dist) (= (tree_up_clamp_steps times dist) dist))
  (>= (tree_down_clamp_steps times dist) 0)
  (<= (tree_down_clamp_steps times dist) dist)
  (=> (<= times dist) (= (tree_down_clamp_steps times dist) times))
  (=> (> times dist) (= (tree_down_clamp_steps times dist) dist)))))
(echo "CHECK:tree_clamp_in_bounds_and_overshoot")
(check-sat)
(pop)
