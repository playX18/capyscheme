;;; SRFI 141 tests: the old port's smoke tests in SRFI 64 form.
(import (scheme base) (srfi 64) (srfi 141))

(test-begin "srfi 141")

(define (check-div name proc n d q r)
  (let-values (((qq rr) (proc n d)))
    (test-equal name (list q r) (list qq rr))))

(test-group "division operators"
  (check-div "floor" floor/ 13 4 3 1)
  (check-div "floor-neg" floor/ -13 4 -4 3)
  (check-div "ceiling" ceiling/ 13 4 4 -3)
  (check-div "ceiling-neg" ceiling/ -13 4 -3 -1)
  (check-div "truncate" truncate/ -13 4 -3 -1)
  (check-div "round" round/ 13 4 3 1)
  (check-div "round-half-even" round/ 7 4 2 -1)
  (check-div "euclidean" euclidean/ -13 4 -4 3)
  (check-div "balanced" balanced/ 13 4 3 1)
  (check-div "balanced-tie" balanced/ 6 4 2 -2)
  (check-div "balanced-neg" balanced/ -13 4 -3 -1))

(test-group "single operators"
  (test-equal -4 (floor-quotient -13 4))
  (test-equal 3 (floor-remainder -13 4))
  (test-equal 4 (ceiling-quotient 13 4))
  (test-equal -3 (truncate-quotient -13 4))
  (test-equal 2 (round-quotient 7 4))
  (test-equal 3 (euclidean-remainder -13 4))
  (test-equal 1 (balanced-remainder 13 4)))

(test-end "srfi 141")
