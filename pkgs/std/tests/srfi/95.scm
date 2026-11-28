;;; Ported from the SRFI 95 smoke test, with cases from the SRFI document.
(import (scheme base) (srfi 64) (srfi 95))

(test-begin "srfi 95")

(test-group "sorted?"
  (test-assert (sorted? '() <))
  (test-assert (sorted? '(1 2 3) <))
  (test-assert (not (sorted? '(1 3 2) <)))
  (test-assert (sorted? '#(1 2 3) <))
  (test-assert (not (sorted? '#(2 1) <)))
  (test-assert (sorted? "abc" char<?))
  (test-assert (not (sorted? "acb" char<?)))
  (test-assert (sorted? '((1 . a) (2 . b)) < car)))

(test-group "merge and merge!"
  (test-equal '(1 2 3 4) (merge '(1 3) '(2 4) <))
  (test-equal '(1 2) (merge '() '(1 2) <))
  (test-equal '((1 . a) (2 . b)) (merge '((1 . a)) '((2 . b)) < car))
  (test-equal '(1 2 3 4) (merge! (list 1 3) (list 2 4) <)))

(test-group "sort and sort!"
  (test-equal '(1 2 3 4) (sort '(3 1 4 2) <))
  (test-equal '#(1 2 3) (sort '#(3 1 2) <))
  (test-equal "abc" (sort "cba" char<?))
  (test-equal '((1 . a) (2 . b) (3 . c)) (sort '((3 . c) (1 . a) (2 . b)) < car))
  (test-equal '((1 . a) (1 . b) (2 . c)) (sort '((1 . a) (2 . c) (1 . b)) < car))
  (test-equal '(1 2 3) (sort! (list 3 1 2) <))
  (test-equal '#(1 2) (let ((v (vector 2 1))) (sort! v <) v))
  (test-equal "ab" (let ((s (string #\b #\a))) (sort! s char<?) s))
  (test-assert (let ((v (vector 2 1))) (eq? v (sort! v <)))))

(test-group "arguments"
  (test-error "sorted? on a number" #t (sorted? 42 <))
  (test-error "merge with a number" #t (merge '(1) 42 <))
  (test-error "sort of a number" #t (sort 42 <)))

(test-end "srfi 95")
