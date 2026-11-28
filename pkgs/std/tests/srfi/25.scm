;;; Adapted from the SRFI 25 smoke test (old Capy port), with extra cases.
(import (rnrs)
  (srfi 64)
  (srfi 25))

(test-begin "srfi 25")

(define a (make-array (shape 0 2 0 3) 0))

(test-group "shape and bounds"
  (test-equal 2 (array-rank a))
  (test-equal 0 (array-start a 1))
  (test-equal 3 (array-end a 1))
  (test-equal '#(0 2 0 3) (array-shape a))
  (test-assert (array-in-bounds? a 1 2))
  (test-assert (not (array-in-bounds? a 2 0)))
  (test-error (shape 1 0))
  (test-error (array-start a 2)))

(test-group "ref and set"
  (array-set! a 7 1 2)
  (test-equal 7 (array-ref a 1 2))
  (test-equal 0 (array-ref a 0 0))
  (test-error (array-ref a 2 0))
  (test-error (array-ref a 0)))

(test-group "non-zero lower bounds and rank 0"
  (define b (make-array (shape 1 3 -1 1) 'x))
  (test-equal -1 (array-start b 1))
  (test-equal 3 (array-end b 0))
  (array-set! b 'y 2 0)
  (test-equal 'y (array-ref b 2 0))
  (define s (make-array (shape) 42))
  (test-equal 0 (array-rank s))
  (test-equal 42 (array-ref s))
  (array-set! s 43)
  (test-equal 43 (array-ref s)))

(test-group "make-initialized-array"
  (define m (make-initialized-array (shape 0 2 0 3) (lambda (i j) (+ (* 10 i) j))))
  (test-equal 0 (array-ref m 0 0))
  (test-equal 12 (array-ref m 1 2))
  (test-equal 2 (array-ref m 0 2)))

(test-group "shared views"
  (array-set! a 0 0 0)
  (define row (share-array a (shape 0 3) (lambda (idx) (list 1 (car idx)))))
  (test-equal 7 (array-ref row 2))
  (test-equal 1 (array-rank row))
  (array-set! row 9 0)
  (test-equal 9 (array-ref a 1 0))
  (define t (share-array a (shape 0 3 0 2) (lambda (idx) (list (cadr idx) (car idx)))))
  (test-equal (array-ref a 1 2) (array-ref t 2 1)))

(test-group "copy, map, for-each, fill"
  (define src (make-initialized-array (shape 0 2 0 2) (lambda (i j) (+ i j))))
  (define cp (array-copy src))
  (array-set! cp 100 0 0)
  (test-equal 0 (array-ref src 0 0))
  (test-equal 100 (array-ref cp 0 0))
  (define doubled (array-map (lambda (x) (* 2 x)) src))
  (test-equal 4 (array-ref doubled 1 1))
  (define sums (array-map + src src))
  (test-equal 2 (array-ref sums 1 0))
  (define total 0)
  (array-for-each (lambda (x) (set! total (+ total x))) src)
  (test-equal 4 total)
  (array-fill! src 5)
  (test-equal 5 (array-ref src 1 1)))

(test-end "srfi 25")
