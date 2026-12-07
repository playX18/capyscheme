(import (srfi 64)
        (capy)
        (capy mop))

(test-begin "mop apply next-method")

(define-class an-a () ())
(define-class an-b (an-a) ())
(define-class an-c (an-b) ())

(define-generic an-rest)
(define-method (an-rest (o an-a) . more) (list 'a more))
(define-method (an-rest (o an-b) . more) (list 'b (apply next-method o more)))

(test-equal "empty rest" '(b (a ())) (an-rest (make an-b)))
(test-equal "non-empty rest" '(b (a (1 2))) (an-rest (make an-b) 1 2))

(define-generic an-lead)
(define-method (an-lead (o an-a) x y z) (list 'a x y z))
(define-method (an-lead (o an-b) . more) (list 'b (apply next-method o 1 '(2 3))))
(test-equal "fixed args then list" '(b (a 1 2 3)) (an-lead (make an-b) 1 2 3))

(define-generic an-whole)
(define-method (an-whole (o an-a) . more) (list 'a more))
(define-method (an-whole (o an-b) . more) (list 'b (apply next-method (cons o more))))
(test-equal "whole list" '(b (a (7))) (an-whole (make an-b) 7))

(define-generic an-three)
(define-method (an-three (o an-a) . more) (list 'a more))
(define-method (an-three (o an-b) . more) (list 'b (apply next-method o more)))
(define-method (an-three (o an-c) . more) (list 'c (apply next-method o more)))
(test-equal "three levels" '(c (b (a (1)))) (an-three (make an-c) 1))

(define-generic an-bare)
(define-method (an-bare (o an-a) . more) (list 'a more))
(define-method (an-bare (o an-b) . more) (list 'b (next-method)))
(test-equal "bare next-method with rest" '(b (a (4 5))) (an-bare (make an-b) 4 5))

(define-generic an-local-apply)
(define-method (an-local-apply (o an-a) . more) (list 'a more))
(define-method (an-local-apply (o an-b) . more)
  (let ([apply (lambda (f . args) (list 'shadowed (length args)))])
    (apply next-method o more)))
(test-equal "shadowed apply" '(shadowed 2) (an-local-apply (make an-b)))

(define-generic an-local-next)
(define-method (an-local-next (o an-a) . more) (list 'a more))
(define-method (an-local-next (o an-b) . more)
  (let ([next-method (lambda (x . rest) (list 'local rest))])
    (apply next-method o more)))
(test-equal "shadowed next-method" '(local (1)) (an-local-next (make an-b) 1))

(define-generic an-first-class)
(define-method (an-first-class (o an-a) . more) (list 'a more))
(define-method (an-first-class (o an-b) . more)
  (let ([f next-method])
    (apply f o more)))
(test-equal "first-class next-method" '(a (9)) (an-first-class (make an-b) 9))

(define-generic an-improper)
(define-method (an-improper (o an-a) . more) 'a)
(define-method (an-improper (o an-b) . more) (apply next-method o 5))
(test-error "non-list last argument" #t (an-improper (make an-b)))

(test-end "mop apply next-method")
