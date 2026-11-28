;;; Adapted from the SRFI 17 smoke test (old Capy port), with cases from the SRFI document.
(import (except (rnrs) set!)
  (srfi 64)
  (srfi 17))

(test-begin "srfi 17")

(test-group "plain assignment"
  (define x 1)
  (set! x 2)
  (test-equal 2 x))

(define my-vector-ref (lambda (v i) (vector-ref v i)))
(define my-vector-set! (lambda (v i x) (vector-set! v i x)))
(define acc (getter-with-setter my-vector-ref my-vector-set!))

(define vv (vector 1 2 3))

(test-group "generalized set!"
  (test-equal 1 (acc vv 0))
  (set! (acc vv 0) 99)
  (test-equal '(99 2 3) (vector->list vv))
  (test-equal 99 (acc vv 0))
  (test-assert (procedure? (setter acc)))
  (test-equal '(7 2 3)
    (begin (set! (acc vv 0) 7) (vector->list vv))))

(test-group "setters"
  (define (other-ref v i) (vector-ref v i))
  (test-error (setter other-ref))
  (test-error (getter-with-setter 'not-a-proc my-vector-set!))
  (test-error (getter-with-setter my-vector-ref 'not-a-proc))
  (define cell (make-vector 1 0))
  (define c-acc (getter-with-setter (lambda (k) (vector-ref cell k))
                                   (lambda (k v) (vector-set! cell k (* v 10)))))
  (set! (c-acc 0) 4)
  (test-equal 40 (c-acc 0))
  (test-equal 40 (vector-ref cell 0)))

(test-end "srfi 17")
