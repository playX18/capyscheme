;;; SRFI 161 tests: unifiable boxes.
(import (rnrs) (srfi 64) (srfi 161))

(test-begin "srfi 161")

(test-group "basic boxes"
  (let ((a (ubox 1)) (b (ubox 2)))
    (test-equal #t (ubox? a))
    (test-equal #f (ubox? 1))
    (test-equal 1 (ubox-ref a))
    (test-equal #f (ubox=? a b))
    (ubox-set! a 10)
    (test-equal 10 (ubox-ref a))
    (test-equal 2 (ubox-ref b))))

(test-group "unify"
  (let ((a (ubox 10)) (b (ubox 2)))
    (ubox-unify! + a b)
    (test-equal #t (ubox=? a b))
    (test-equal 12 (ubox-ref b))
    (ubox-set! b 100)
    (test-equal 100 (ubox-ref a))))

(test-group "union keeps the first value"
  (let ((a (ubox 'x)) (b (ubox 'y)))
    (ubox-union! a b)
    (test-equal #t (ubox=? a b))
    (test-equal 'x (ubox-ref a))
    (test-equal 'x (ubox-ref b))))

(test-group "link keeps the second value"
  (let ((a (ubox 'x)) (b (ubox 'y)))
    (ubox-link! a b)
    (test-equal #t (ubox=? a b))
    (test-equal 'y (ubox-ref a))))

(test-group "transitive classes"
  (let ((a (ubox 1)) (b (ubox 2)) (c (ubox 3)))
    (ubox-unify! + a b)
    (ubox-unify! * b c)
    (test-equal #t (ubox=? a c))
    (test-equal 9 (ubox-ref c))))

(test-end "srfi 161")
