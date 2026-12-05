(import (rnrs)
        (srfi 64))
;; A guard with only pure code since an earlier deopt point resumes there, and
;; the interpreter runs the bytecodes in between again. The effect before that
;; point must happen once, and the result must match.
(test-begin "opt deopt to the last state")

(define calls 0)
(define (tick!) (set! calls (+ calls 1)))

(define (after-call x y)
  (tick!)
  (let* ([a (* x 2)]
         [b (+ a y)]
         [c (- b 1)])
    (+ c (* y 3))))

(define (after-store v x y)
  (vector-set! v 0 (+ (vector-ref v 0) 1))
  (let* ([p (car x)]
         [q (cdr x)])
    (+ (* p y) q)))

(define (loop-store v xs)
  (let loop ([xs xs] [acc 0])
    (if (null? xs)
        acc
        (begin
          (vector-set! v 0 (+ (vector-ref v 0) 1))
          (loop (cdr xs) (+ acc (* (car xs) 2)))))))

(define (overflow-after-store v x)
  (vector-set! v 1 x)
  (let* ([a (+ x x)]
         [b (+ a a)])
    (+ b b)))

(define (inner x y) (+ (* x y) (- x y)))
(define (outer v x y)
  (vector-set! v 0 (+ (vector-ref v 0) 1))
  (+ (inner x y) (inner y x)))

(set! after-call after-call)
(set! after-store after-store)
(set! loop-store loop-store)
(set! overflow-after-store overflow-after-store)
(set! outer outer)

(define (warm thunk)
  (do ([i 0 (+ i 1)]) ((= i 3000)) (thunk)))

(warm (lambda () (after-call 1 2)))
(set! calls 0)
(test-equal "flonum after a call" 10.0 (after-call 1.5 2.0))
(test-equal "the call ran once" 1 calls)

(warm (lambda () (after-store (vector 0) (cons 1 2) 3)))
(let ([v (vector 0)])
  (test-equal "flonum after a store" 6.5 (after-store v (cons 1.5 2) 3))
  (test-equal "the store ran once" 1 (vector-ref v 0)))
(let ([v (vector 0)])
  (test-assert "class guard after a store"
    (guard (e [#t #t]) (after-store v 5 3) #f))
  (test-equal "the store before the failed car ran once" 1 (vector-ref v 0)))

(warm (lambda () (loop-store (vector 0) '(1 2 3))))
(let ([v (vector 0)])
  (test-equal "flonum in a loop with stores" 13.0 (loop-store v '(1 2 3.5)))
  (test-equal "one store per iteration" 3 (vector-ref v 0)))

(warm (lambda () (overflow-after-store (vector 0 0) 3)))
(let* ([v (vector 0 0)]
       [big (greatest-fixnum)])
  (test-equal "overflow after a store" (* 8 big) (overflow-after-store v big))
  (test-equal "the stored value" big (vector-ref v 1)))

(warm (lambda () (outer (vector 0) 2 3)))
(let ([v (vector 0)])
  (test-equal "inlined body" (+ (* 2.5 3) (- 2.5 3) (* 3 2.5) (- 3 2.5)) (outer v 2.5 3))
  (test-equal "the store before the inlined body ran once" 1 (vector-ref v 0)))

(test-end "opt deopt to the last state")
