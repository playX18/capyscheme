;;; Tests for SRFI 171 (transducers), with the examples from the SRFI document.
(import (scheme base) (scheme char) (scheme case-lambda) (srfi 64) (srfi 171))

(test-begin "srfi 171")

(test-group "drivers and reducers"
  (test-equal '(1 3 5) (list-transduce (tfilter odd?) rcons '(1 2 3 4 5)))
  (test-equal 2 (list-transduce (tfilter odd?) rcount '(1 2 3 4)))
  (test-equal '(2 4 6) (vector-transduce (tmap (lambda (x) (* 2 x))) rcons '#(1 2 3)))
  (test-equal '(#\A #\B #\C) (string-transduce (tmap char-upcase) rcons "abc"))
  (test-equal "ABC" (string-transduce (tmap char-upcase) (case-lambda (() "") ((r) r) ((r c) (string-append r (string c)))) "abc"))
  (test-equal '(1 2) (bytevector-u8-transduce (ttake 2) rcons #u8(1 2 3 4)))
  (test-equal 3 (list-transduce (tmap values) rcount '(a b c)))
  (test-equal '(5 4 3) (list-transduce (tmap values) reverse-rcons '(3 4 5)))
  (test-equal 30 (list-transduce (tmap values) + 0 '(10 20))))

(test-group "reducing predicates"
  (test-equal #t (list-transduce (tmap values) (rany even?) '(1 2 3)))
  (test-equal #f (list-transduce (tmap values) (rany even?) '(1 3 5)))
  (test-equal #t (list-transduce (tmap values) (revery odd?) '(1 3 5)))
  (test-equal #f (list-transduce (tmap values) (revery odd?) '(1 2 3))))

(test-group "stateless and filtering transducers"
  (test-equal '(2 4) (list-transduce (tfilter even?) rcons '(1 2 3 4)))
  (test-equal '(1 3) (list-transduce (tremove even?) rcons '(1 2 3 4)))
  (test-equal '(2 4 6) (list-transduce (tmap (lambda (x) (* x 2))) rcons '(1 2 3)))
  (test-equal '(a b) (list-transduce (treplace '((1 . a) (2 . b))) rcons '(1 2)))
  (test-equal '(1 b) (list-transduce (treplace '((2 . b))) rcons '(1 2)))
  (test-equal '(2 4) (list-transduce (tfilter-map (lambda (x) (and (even? x) x))) rcons '(1 2 3 4)))
  (test-equal '(1 2 3 4) (list-transduce (tappend-map values) rcons '((1 2) (3 4))))
  (test-equal '(1 2 3 4) (list-transduce (tappend-map values) rcons '((1 2) () (3 4)))))

(test-group "dropping and taking"
  (test-equal '(3 4) (list-transduce (tdrop 2) rcons '(1 2 3 4)))
  (test-equal '(1 2 3 4) (list-transduce (tdrop 0) rcons '(1 2 3 4)))
  (test-equal '() (list-transduce (tdrop 10) rcons '(1 2)))
  (test-equal '(3 4) (list-transduce (tdrop-while (lambda (x) (< x 3))) rcons '(1 2 3 4)))
  (test-equal '(1 2) (list-transduce (ttake 2) rcons '(1 2 3 4)))
  (test-equal '() (list-transduce (ttake 0) rcons '(1 2 3)))
  (test-equal '(1 2) (list-transduce (ttake-while (lambda (x) (< x 3))) rcons '(1 2 3 4)))
  (test-equal '(1 2 3) (list-transduce (ttake-while (lambda (x) (< x 3)) (lambda (r x) (cons x r))) rcons '(1 2 3 4))))

(test-group "duplicates and neighbors"
  (test-equal '(1 2 1 3) (list-transduce (tdelete-neighbor-duplicates) rcons '(1 1 2 1 1 3)))
  (test-equal '(1 2 3) (list-transduce (tdelete-duplicates) rcons '(1 2 1 3 2)))
  (test-equal '("a" "b") (list-transduce (tdelete-duplicates string=?) rcons '("a" "b" "a"))))

(test-group "flatten, segment, partition"
  (test-equal '(1 2 3 4 5 6 7 8) (list-transduce tflatten rcons '(1 2 (3 4 (5 6) 7 8))))
  (test-equal '((1 2) (3 4) (5)) (list-transduce (tsegment 2) rcons '(1 2 3 4 5)))
  (test-equal '((1 1) (2) (3 3)) (list-transduce (tpartition values) rcons '(1 1 2 3 3)))
  (test-equal '() (list-transduce (tpartition values) rcons '())))

(test-group "between and enumerate"
  (test-equal '(1 0 2 0 3) (list-transduce (tadd-between 0) rcons '(1 2 3)))
  (test-equal '(0 . a) (car (list-transduce (tenumerate) rcons '(a))))
  (test-equal '((1 . a) (2 . b)) (list-transduce (tenumerate 1) rcons '(a b))))

(test-group "composition and early exit"
  (test-equal '(2 4)
    (list-transduce (lambda (rf) ((tfilter even?) ((tmap values) rf)))
                    rcons '(1 2 3 4 5)))
  (test-equal 15 (generator-transduce (tmap values) + 0 (let ((n 0)) (lambda () (set! n (+ n 1)) (if (> n 5) (eof-object) n)))))
  (test-equal 4 (list-transduce (tfilter values) rcount '(1 2 3 4))))

(test-end "srfi 171")
