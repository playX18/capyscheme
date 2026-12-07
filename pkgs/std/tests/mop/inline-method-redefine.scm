(import (srfi 64)
        (capy)
        (capy mop))

(test-begin "mop inlined method bodies")

(define-class im-a () ())
(define-class im-b (im-a) ())
(define-class im-c (im-b) ())

(define-generic im-sole)
(define-method (im-sole (o im-a)) 1)

(define-generic im-chain)
(define-method (im-chain (o im-a)) 1)
(define-method (im-chain (o im-b)) (+ 10 (next-method)))
(define-method (im-chain (o im-c)) (+ 100 (next-method)))

(define-generic im-args)
(define-method (im-args (o im-a)) 1)
(define-method (im-args (o im-b)) (+ 10 (next-method o)))

(define (run-sole o)
  (let loop ([i 0] [sum 0])
    (if (< i 5000) (loop (+ i 1) (+ sum (im-sole o))) sum)))

(define (run-chain o)
  (let loop ([i 0] [sum 0])
    (if (< i 5000) (loop (+ i 1) (+ sum (im-chain o))) sum)))

(define (run-args o)
  (let loop ([i 0] [sum 0])
    (if (< i 5000) (loop (+ i 1) (+ sum (im-args o))) sum)))

(define (settle run o)
  (run o)
  (run o)
  (run o))

(define a (make im-a))
(define b (make im-b))
(define c (make im-c))

(settle run-sole a)
(test-equal "sole method" 5000 (run-sole a))
(define-method (im-sole (o im-a)) 2)
(test-equal "sole method redefined after inlining" 10000 (run-sole a))
(define-method (im-sole (o im-b)) 3)
(test-equal "sole method with a more specific method added" 15000 (run-sole b))
(test-equal "sole method still applies to the general class" 10000 (run-sole a))

(settle run-chain c)
(test-equal "chain" 555000 (run-chain c))
(define-method (im-chain (o im-b)) (+ 20 (next-method)))
(test-equal "middle method redefined after inlining" 605000 (run-chain c))
(define-method (im-chain (o im-a)) 2)
(test-equal "last method redefined after inlining" 610000 (run-chain c))
(define-method (im-chain (o im-c)) 7)
(test-equal "first method no longer calls next-method" 35000 (run-chain c))
(define-method (im-chain (o im-c)) (+ 100 (next-method)))
(test-equal "next-method restored" 610000 (run-chain c))

(settle run-args b)
(test-equal "chain with explicit arguments" 55000 (run-args b))
(define-class im-d (im-c) ())
(define-method (im-args (o im-d)) (+ 1000 (next-method o)))
(define d (make im-d))
(test-equal "more specific method added to a chain" 5055000 (run-args d))
(test-equal "other classes unchanged" 55000 (run-args b))
(define-method (im-args (o im-b)) (+ 50 (next-method o)))
(test-equal "redefined after the more specific method" 5255000 (run-args d))

(test-end "mop inlined method bodies")
