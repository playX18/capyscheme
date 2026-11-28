;;; Cases for SRFI 251: definition groups may follow expressions in a body.
(import (rnrs) (srfi 64) (srfi 251))

(test-begin "srfi 251")

(test-equal 42
  (let ((x 0))
    (display "")
    (define (foo) x)
    (define x 42)
    (foo)))

(test-equal '(10 20 (1 2 3))
  (let ((out '()))
    (set! out (cons 1 out))
    (define a 10)
    (set! out (cons 2 out))
    (define b 20)
    (set! out (cons 3 out))
    (list a b (reverse out))))

(test-end "srfi 251")
