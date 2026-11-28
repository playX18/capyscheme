;;; Tests for the SRFI 47 names. The array behaviour itself is tested in tests/srfi/63.scm.
(import (rnrs) (srfi 64) (srfi 47))

(test-begin "srfi 47")

(test-group "arrays"
  (define a (make-array (au8) 3 3))
  (test-equal 2 (array-rank a))
  (test-equal '(3 3) (array-dimensions a))
  (test-equal 0 (array-ref a 1 1))
  (array-set! a 7 1 2)
  (test-equal 7 (array-ref a 1 2))
  (test-equal #t (array-in-bounds? a 2 2))
  (test-equal #f (array-in-bounds? a 3 0))
  (test-equal #t (array? a))
  (test-equal #f (array? 42))
  (test-equal 0.0 (array-ref (make-array (ar64) 2) 1))
  (test-equal 0.0+0.0i (array-ref (make-array (ac64) 2) 0))
  (test-equal #f (array-ref (make-array (at1) 2) 0))
  (test-equal 0 (array-ref (make-array (as64) 2) 0))
  (test-equal 0 (array-ref (make-array (as8) 2) 0))
  (test-equal 0 (array-ref (make-array (au16) 2) 0))
  (test-equal 0.0 (array-ref (make-array (ar32) 2) 0)))

(test-group "shared arrays"
  (define fred (make-array (at1) 8 8))
  (define diag (make-shared-array fred (lambda (i) (list i i)) 8))
  (array-set! diag 'foo 3)
  (test-equal 'foo (array-ref fred 3 3))
  (test-equal 1 (array-rank diag)))

(test-end "srfi 47")
