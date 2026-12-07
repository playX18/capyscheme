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

(define-generic ah-1)
(define-method (ah-1 (o ac-a)) 1)
(define-method (ah-1 (o ac-b)) #:around (+ 10 (next-method)))
(define-generic ah-2)
(define-method (ah-2 (o ac-a) x) x)
(define-method (ah-2 (o ac-b) x) #:around (+ 10 (next-method o x)))
(define-generic ah-3)
(define-method (ah-3 (o ac-a) x y) (+ x y))
(define-method (ah-3 (o ac-b) x y) #:around (+ 10 (next-method o x y)))
(define-generic ah-4)
(define-method (ah-4 (o ac-a) x y z) (+ x y z))
(define-method (ah-4 (o ac-b) x y z) #:around (+ 10 (next-method o x y z)))

(define (call-ah-1 o) (ah-1 o))
(define (call-ah-2 o) (ah-2 o 2))
(define (call-ah-3 o) (ah-3 o 2 3))
(define (call-ah-4 o) (ah-4 o 2 3 4))
(define (hot-call f o)
  (let loop ([i 0] [last #f]) (if (< i 20000) (loop (+ i 1) (f o)) last)))

(test-group "hot around"
  (define b (make ac-b))
  (test-equal "one argument" 11 (hot-call call-ah-1 b))
  (test-equal "two arguments" 12 (hot-call call-ah-2 b))
  (test-equal "three arguments" 15 (hot-call call-ah-3 b))
  (test-equal "four arguments" 19 (hot-call call-ah-4 b))
  (define-method (ah-1 (o ac-b)) #:around (+ 20 (next-method)))
  (define-method (ah-2 (o ac-b) x) #:around (+ 20 (next-method o x)))
  (define-method (ah-3 (o ac-b) x y) #:around (+ 20 (next-method o x y)))
  (define-method (ah-4 (o ac-b) x y z) #:around (+ 20 (next-method o x y z)))
  (test-equal "one argument, around redefined" 21 (hot-call call-ah-1 b))
  (test-equal "two arguments, around redefined" 22 (hot-call call-ah-2 b))
  (test-equal "three arguments, around redefined" 25 (hot-call call-ah-3 b))
  (test-equal "four arguments, around redefined" 29 (hot-call call-ah-4 b))
  (define-method (ah-1 (o ac-a)) 2)
  (define-method (ah-2 (o ac-a) x) (* x 2))
  (test-equal "one argument, primary redefined" 22 (hot-call call-ah-1 b))
  (test-equal "two arguments, primary redefined" 24 (hot-call call-ah-2 b))
  (define-method (ah-1 (o ac-b)) #:around 'no-next)
  (test-equal "around without next-method" 'no-next (hot-call call-ah-1 b))
  (define-method (ah-3 (o ac-a) x y) #:before (note! 'before))
  (test-equal "before added" 25 (hot-call call-ah-3 b))
  (test-equal "an instance of the primary's class skips the around" 5
    (hot-call call-ah-3 (make ac-a))))

(test-end "mop around chain")
