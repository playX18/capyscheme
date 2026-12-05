(import (rnrs)
        (srfi 64))
;; A loop without calls writes a carried field only at its exits. Memory must
;; hold the right value after every exit and at every deopt inside the loop.
(test-begin "opt store sinking")

(define-record-type acc (fields (mutable total)))

(define (sum-into a n)
  (let loop ([i 0])
    (when (< i n)
      (acc-total-set! a (+ (acc-total a) i))
      (loop (+ i 1))))
  (acc-total a))

;; Two exits: the early one leaves after a store.
(define (sum-until a n limit)
  (let loop ([i 0])
    (cond
      [(= i n) 'done]
      [else
       (acc-total-set! a (+ (acc-total a) i))
       (if (> (acc-total a) limit)
           'early
           (loop (+ i 1)))])))

;; The fixnum add overflows to a bignum part way, and the deopt must leave the
;; total stored so far in the field.
(define (sum-big a xs)
  (let loop ([xs xs])
    (unless (null? xs)
      (acc-total-set! a (+ (acc-total a) (car xs)))
      (loop (cdr xs))))
  (acc-total a))

(define (fill-first v n)
  (let loop ([i 0])
    (when (< i n)
      (vector-set! v 0 (+ (vector-ref v 0) 2))
      (loop (+ i 1))))
  (vector-ref v 0))

(set! sum-into sum-into)
(set! sum-until sum-until)
(set! sum-big sum-big)
(set! fill-first fill-first)

;; The field leaves the fixnum range without overflowing an int64.
(define (scale a n)
  (let loop ([i 0])
    (when (< i n)
      (acc-total-set! a (* 256 (acc-total a)))
      (loop (+ i 1))))
  (acc-total a))
(set! scale scale)

(define (warm thunk)
  (do ([i 0 (+ i 1)]) ((= i 3000)) (thunk)))

(warm (lambda () (sum-into (make-acc 0) 100)))
(test-equal "field total" 4950 (sum-into (make-acc 0) 100))

(warm (lambda () (sum-until (make-acc 0) 10 1000)))
(let ([a (make-acc 0)])
  (test-equal "early exit" 'early (sum-until a 100 20))
  (test-equal "early exit stores" 21 (acc-total a)))
(let ([a (make-acc 0)])
  (test-equal "normal exit" 'done (sum-until a 10 1000))
  (test-equal "normal exit stores" 45 (acc-total a)))

(warm (lambda () (sum-big (make-acc 0) '(1 2 3))))
(let* ([big (greatest-fixnum)]
       [a (make-acc 0)])
  (test-equal "overflow in the loop" (+ big big 3) (sum-big a (list 1 big 2 big)))
  (test-equal "the field after the overflow" (+ big big 3) (acc-total a)))
(let ([a (make-acc 0)])
  (test-equal "flonum in the loop" 6.5 (sum-big a '(1 2 3.5)))
  (test-equal "the field after the flonum" 6.5 (acc-total a)))
(let ([a (make-acc 0)])
  (test-assert "error in the loop" (guard (e [#t #t]) (sum-big a '(1 2 x)) #f))
  (test-equal "the field before the error" 3 (acc-total a)))

(warm (lambda () (fill-first (vector 0) 10)))
(test-equal "vector element" 200 (fill-first (vector 0) 100))

(warm (lambda () (scale (make-acc 1) 2)))
(test-equal "past the fixnum range" (expt 256 6) (scale (make-acc 1) 6))

(test-end "opt store sinking")
