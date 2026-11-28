;;; Ported from the old SRFI 45 smoke test, with the spec's stream recipe.
(import (rnrs) (srfi 64) (srfi 45))

(test-begin "srfi 45")

(define s1 (delay (begin (display "hello ") 1)))
(test-equal "memo-force1" (force s1) 1)
(test-equal "memo-force2" (force s1) 1)

(let ((s (delay (begin 2))))
  (test-equal "memo-plus" (+ (force s) (force s)) 4))

;; eager wraps an already-computed value.
(test-equal "eager" (force (eager 42)) 42)
(test-equal "delay-value" (force (delay (+ 1 2))) 3)

;; lazy defers evaluation.
(define evaluated? #f)
(define lz (lazy (eager (begin (set! evaluated? #t) 99))))
(test-equal "lazy-deferred" evaluated? #f)
(test-equal "lazy-force" (force lz) 99)
(test-equal "lazy-ran" evaluated? #t)
(test-equal "lazy-memo" (force lz) 99)

;; Iterative lazy algorithm: count down a lazy stream (spec recipe).
(define (stream-from n) (delay (cons n (stream-from (+ n 1)))))
(define (stream-take s k)
  (if (zero? k) '() (cons (car (force s)) (stream-take (cdr (force s)) (- k 1)))))
(test-equal "stream-take" (stream-take (stream-from 10) 4) '(10 11 12 13))

;; R5RS subset {delay, force} without lazy agrees with R5RS.
(define r (delay (cons 1 2)))
(test-equal "r5rs-pair" (force r) '(1 . 2))

;; Forcing inside a forced thunk terminates.
(define p (delay (force (delay 7))))
(test-equal "nested-force" (force p) 7)

(test-end "srfi 45")
