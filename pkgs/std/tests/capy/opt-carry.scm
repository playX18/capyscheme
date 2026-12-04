(import (rnrs)
        (srfi 64))
;; A loop that keeps its running value in memory (a mutable record field, a
;; captured variable) reads it back through a loop parameter. Memory must
;; still hold every stored value: after the loop, at a deopt inside it, and
;; when one iteration takes an arm without the store.
(test-begin "opt loop-carried reads")

(define-record-type acc (fields (mutable total)))

(define (sum-into a n)
  (let loop ([i 0])
    (when (< i n)
      (acc-total-set! a (+ (acc-total a) i))
      (loop (+ i 1))))
  (acc-total a))

(define (count-with-closure n)
  (let* ([count 0]
         [peek (lambda () count)])
    (let loop ([i 0])
      (when (< i n)
        (set! count (+ count 1))
        (loop (+ i 1))))
    (list count (peek))))

;; The stored value turns into a flonum half way, so the fixnum add deopts
;; with the slot in memory.
(define (sum-widening a n)
  (let loop ([i 0])
    (when (< i n)
      (acc-total-set! a (+ (acc-total a) (if (< i (div n 2)) 1 1.5)))
      (loop (+ i 1))))
  (acc-total a))

(define (sum-odd a n)
  (let loop ([i 0])
    (when (< i n)
      (when (odd? i)
        (acc-total-set! a (+ (acc-total a) i)))
      (loop (+ i 1))))
  (acc-total a))

(define total 0)
(define (sum-global n)
  (set! total 0)
  (let loop ([i 0])
    (when (< i n)
      (set! total (+ total i))
      (loop (+ i 1))))
  total)

(set! sum-into sum-into)
(set! sum-global sum-global)
(set! count-with-closure count-with-closure)
(set! sum-widening sum-widening)
(set! sum-odd sum-odd)

(define (warm thunk)
  (do ([i 0 (+ i 1)]) ((= i 3000)) (thunk)))

(warm (lambda () (sum-into (make-acc 0) 100)))
(test-equal "field accumulator" 4950 (sum-into (make-acc 0) 100))
(test-equal "field accumulator from a start" 5000 (sum-into (make-acc 50) 100))

(warm (lambda () (count-with-closure 50)))
(test-equal "captured counter" '(1000 1000) (count-with-closure 1000))

(warm (lambda () (sum-widening (make-acc 0) 10)))
(test-equal "widening accumulator" 12.5 (sum-widening (make-acc 0) 10))

(warm (lambda () (sum-odd (make-acc 0) 10)))
(test-equal "store on one arm" 25 (sum-odd (make-acc 0) 10))

(warm (lambda () (sum-global 100)))
(test-equal "global accumulator" 499500 (sum-global 1000))
(test-equal "global holds the last store" 499500 total)

(test-end "opt loop-carried reads")
