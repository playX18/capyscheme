(import (srfi 64)
        (scheme case-lambda)
        (rnrs exceptions)
        (scheme time)
        (capy))
(test-begin "opt inlines the clause of a constant case-lambda")

(define cl
  (case-lambda
    [() 'zero]
    [(a) (list 'one a)]
    [(a b) (list 'two a b)]
    [(a b c) (list 'three a b c)]
    [(a . rest) (list 'many a rest)]))

(define (call0) (cl))
(define (call1 x) (cl x))
(define (call2 x) (cl x 2))
(define (call3 x) (cl x 2 3))
(define (call4 x) (cl x 2 3 4))
(define (call6 x) (cl x 2 3 4 5 6))

(define (hot f)
  (let ([deadline (+ (current-jiffy) (quotient (jiffies-per-second) 10))])
    (let warm ()
      (when (< (current-jiffy) deadline)
        (let loop ([i 0])
          (when (< i 2000) (f i) (loop (+ i 1))))
        (warm))))
  (let loop ([i 0] [last #f])
    (if (< i 20000) (loop (+ i 1) (f i)) last)))

(test-equal "no arguments" 'zero (hot (lambda (i) (call0))))
(test-equal "one argument" '(one 19999) (hot call1))
(test-equal "two arguments" '(two 19999 2) (hot call2))
(test-equal "three arguments" '(three 19999 2 3) (hot call3))
(test-equal "a rest clause with extras" '(many 19999 (2 3 4)) (hot call4))
(test-equal "a rest clause with more extras" '(many 19999 (2 3 4 5 6)) (hot call6))

(define (make-adder n)
  (let ([total n])
    (case-lambda
      [(x) (+ x total)]
      [(x y) (+ x y total)]
      [(x . more) (apply + x total more)])))

(define add (make-adder 10))
(define (add1 i) (add i))
(define (add2 i) (add i 1))
(define (add4 i) (add i 1 2 3))
(test-equal "a captured value, one argument" 20009 (hot add1))
(test-equal "a captured value, two arguments" 20010 (hot add2))
(test-equal "a captured value, rest clause" 20015 (hot add4))

(define (make-counter)
  (let ([n 0])
    (case-lambda
      [() (set! n (+ n 1)) n]
      [(x) (set! n (+ n x)) n])))
(define counter (make-counter))
(define (bump i) (counter))
(define (bump-by i) (counter 2))
(define (steps-of f step)
  (let loop ([i 0] [previous (counter 0)])
    (or (= i 5000)
        (let ([n (f i)])
          (and (= n (+ previous step)) (loop (+ i 1) n))))))
(hot bump)
(hot bump-by)
(test-assert "an assigned capture is not folded" (steps-of bump 1))
(test-assert "the other clause shares it" (steps-of bump-by 2))

(define (make-switch)
  (let ([mode 'a])
    (values
      (case-lambda
        [() mode]
        [(x) (list mode x)])
      (lambda (m) (set! mode m)))))
(define-values (read-mode set-mode!) (make-switch))
(define (read0 i) (read-mode))
(define (read1 i) (read-mode i))
(test-equal "before the assignment" 'a (hot read0))
(test-equal "before the assignment, with an argument" '(a 19999) (hot read1))
(set-mode! 'b)
(test-equal "after the assignment" 'b (hot read0))
(test-equal "after the assignment, with an argument" '(b 19999) (hot read1))

(define two-only (case-lambda [(a b) (+ a b)]))
(define (wrong-arity i) (two-only i))
(test-assert "a call no clause takes still raises"
  (guard (e [#t #t]) (hot wrong-arity) #f))

(test-end "opt inlines the clause of a constant case-lambda")
