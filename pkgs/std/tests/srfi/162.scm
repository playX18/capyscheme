;;; Adapted from the old SRFI 162 smoke test, plus cases from the SRFI document.
(import (except (rnrs) string-hash string-ci-hash symbol-hash) (srfi 64) (srfi 162))

(test-begin "srfi 162")

(test-group "min and max"
  (test-equal 5 (comparator-max real-comparator 3 1 4 1 5))
  (test-equal 1 (comparator-min real-comparator 3 1 4 1 5))
  (test-equal "c" (comparator-max-in-list string-comparator '("b" "a" "c")))
  (test-equal "a" (comparator-min-in-list string-comparator '("b" "a" "c")))
  (test-equal 7 (comparator-max real-comparator 7))
  (test-equal "b" (comparator-max string-comparator "b")))

(test-group "predicates"
  (test-equal #t (=? boolean-comparator #f #f))
  (test-equal #t (<? boolean-comparator #f #t))
  (test-equal #f (<? boolean-comparator #t #f))
  (test-equal #t (<? real-comparator 1 2))
  (test-equal #t (<=? real-comparator 2 2 3))
  (test-equal #t (>? real-comparator 3 2 1))
  (test-equal #t (<? char-comparator #\a #\b))
  (test-equal #t (=? char-ci-comparator #\A #\a))
  (test-equal #t (<? string-comparator "a" "b"))
  (test-equal #f (=? string-comparator "a" "A"))
  (test-equal #t (=? string-ci-comparator "ABC" "abc"))
  (test-equal #t (=? pair-comparator '(1 . 2) '(1 . 2)))
  (test-equal #t (<? pair-comparator '(1 . 2) '(1 . 3)))
  (test-equal #t (=? list-comparator '(1 2) '(1 2)))
  (test-equal #t (<? list-comparator '(1 2) '(1 2 3)))
  (test-equal #t (=? vector-comparator '#(1) '#(1)))
  (test-equal #t (=? eq-comparator 'a 'a))
  (test-equal #t (=? eqv-comparator 100000000000000000000 100000000000000000000))
  (test-equal #t (=? equal-comparator '(1 #(2)) '(1 #(2))))
  (test-equal #t (=? default-comparator 1 1))
  (test-equal #t (<? default-comparator "a" "b")))

(test-group "comparator types"
  (test-assert (comparator? default-comparator))
  (test-assert (comparator-ordered? string-comparator))
  (test-assert (comparator-hashable? string-comparator))
  (test-assert (comparator-test-type real-comparator 1.5))
  (test-assert (not (comparator-test-type real-comparator "x"))))

(test-group "hashing"
  (test-equal (comparator-hash string-comparator "abc")
              (comparator-hash string-comparator (string #\a #\b #\c)))
  (test-equal (comparator-hash equal-comparator '(1 2))
              (comparator-hash equal-comparator (list 1 2))))

(test-end "srfi 162")
