(import (srfi 64)
        (capy)
        (capy mop))

(test-begin "mop around chain")

(define-class ac-a () ())
(define-class ac-b (ac-a) ())
(define-class ac-c (ac-b) ())

(define trace '())
(define (note! x) (set! trace (cons x trace)))
(define (traced thunk)
  (set! trace '())
  (let ([result (thunk)])
    (list result (reverse trace))))

(define-generic ac-one)
(define-method (ac-one (o ac-a)) (note! 'primary) 'p)
(define-method (ac-one (o ac-b)) #:around (note! 'around) (list 'around (next-method)))

(define-generic ac-args)
(define-method (ac-args (o ac-a)) 'p)
(define-method (ac-args (o ac-b)) #:around (list 'around (next-method o)))

(define-generic ac-order)
(define-method (ac-order (o ac-a)) (note! 'primary) 'p)
(define-method (ac-order (o ac-a)) #:before (note! 'before))
(define-method (ac-order (o ac-a)) #:after (note! 'after))
(define-method (ac-order (o ac-b)) #:around
  (note! 'around-in)
  (let ([r (next-method)])
    (note! 'around-out)
    r))

(define-generic ac-nested)
(define-method (ac-nested (o ac-a)) (note! 'primary) 'p)
(define-method (ac-nested (o ac-b)) #:around
  (note! 'outer)
  (list 'outer (next-method)))
(define-method (ac-nested (o ac-c)) #:around
  (note! 'inner)
  (list 'inner (next-method o)))


(define-generic ac-three)
(define-method (ac-three (x ac-a) y z) (list 'p y z))
(define-method (ac-three (x ac-b) y z) #:around (list 'around (next-method x y z)))

(define-generic ac-four)
(define-method (ac-four (x ac-a) y z w) (list 'p y z w))
(define-method (ac-four (x ac-b) y z w) #:around (list 'around (next-method x y z w)))

(define-generic ac-first-class)
(define-method (ac-first-class (o ac-a)) 'p)
(define-method (ac-first-class (o ac-b)) #:around
  (let ([f next-method])
    (list 'around (f))))

(define-generic ac-skip)
(define-method (ac-skip (o ac-a)) (note! 'primary) 'p)
(define-method (ac-skip (o ac-b)) #:around 'skipped)

(define-generic ac-redefine)
(define-method (ac-redefine (o ac-a)) 'p)
(define-method (ac-redefine (o ac-b)) #:around (list 'v1 (next-method)))

(test-group "around"
  (test-equal "next-method without arguments"
    '((around p) (around primary))
    (traced (lambda () (ac-one (make ac-b)))))
  (test-equal "repeated calls" '(around p) (begin (ac-one (make ac-b)) (ac-one (make ac-b))))
  (test-equal "next-method with arguments" '(around p) (ac-args (make ac-b)))
  (test-equal "around, before, after ordering"
    '(p (around-in before primary after around-out))
    (traced (lambda () (ac-order (make ac-b)))))
  (test-equal "nested arounds"
    '((inner (outer p)) (inner outer primary))
    (traced (lambda () (ac-nested (make ac-c)))))
  (test-equal "three arguments" '(around (p 2 3)) (ac-three (make ac-b) 2 3))
  (test-equal "four arguments" '(around (p 2 3 4)) (ac-four (make ac-b) 2 3 4))
  (test-equal "next-method as a value" '(around p) (ac-first-class (make ac-b)))
  (test-equal "around that never calls next-method"
    '(skipped ())
    (traced (lambda () (ac-skip (make ac-b)))))
  (test-equal "a redefined around runs after the cache is warm"
    '(v1 p)
    (ac-redefine (make ac-b)))
  (define-method (ac-redefine (o ac-b)) #:around (list 'v2 (next-method)))
  (test-equal "redefinition" '(v2 p) (ac-redefine (make ac-b)))
  (define-method (ac-redefine (o ac-b)) #:around 'v3)
  (test-equal "redefinition without next-method" 'v3 (ac-redefine (make ac-b))))

(test-end "mop around chain")
