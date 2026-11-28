;;; Adapted from the old smoke test for SRFI 244, with the SRFI text's cases.
(import (rnrs) (srfi 64) (srfi 244))

(test-begin "srfi 244")

(define-values (a b) (values 1 2))
(test-equal '(1 2) (list a b))

(define-values (x) 42)
(test-equal 42 x)

; A single identifier receives the list of all values, as for a lambda rest argument.
(define-values y (values 7))
(test-equal '(7) y)

(define effect 0)
(define-values () (begin (set! effect 42) (values)))
(test-equal 42 effect)

(define-values (m n o) (values (+ 1 1) (* 2 3) (- 10)))
(test-equal '(2 6 -10) (list m n o))

(define-values (p . rest) (values 'u 'v 'w))
(test-equal '(u (v w)) (list p rest))

(test-group "local definitions"
  (define-values (p q) (values 'u 'v))
  (test-equal '(v u) (list q p)))

(test-end "srfi 244")
