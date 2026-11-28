;;; SRFI 156 tests: infix `is` and `isnt`.
(import (rnrs) (srfi 64) (srfi 156))

(test-begin "srfi 156")

(define (taller-than? a b) (> a b))
(define John 180)
(define Tom 170)

(test-group "binary and unary forms"
  (test-equal #t (is John taller-than? Tom))
  (test-equal #f (is 5 even?))
  (test-equal #t (is 4 even?))
  (test-equal #f (isnt John taller-than? Tom))
  (test-equal #t (isnt 5 even?)))

(test-group "underscore sections"
  (test-equal #t ((is _ taller-than? John) 190))
  (test-equal #t ((is John taller-than? _) 160))
  (test-equal #t ((is _ < _) 1 2))
  (test-equal #f ((is _ < _) 2 1))
  (test-equal #t ((isnt _ even?) 5))
  (test-equal '(2 3 4) (map (is _ + 1) '(1 2 3))))

(test-group "chains"
  (test-equal #t (is 1 < 2 <= 2 < 3))
  (test-equal #f (is 1 < 2 <= 1))
  (test-equal #t (is 1 < 2 even?))
  (test-equal #t (is 1 < 2 < 3 < 4)))

(test-group "operands are evaluated once"
  (let ((n 0))
    (define (next!) (set! n (+ n 1)) (+ n 1))
    (test-equal #t (is 1 < (next!) < 3))
    (test-equal 1 n)))

(test-end "srfi 156")
