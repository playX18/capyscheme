(import (rnrs)
        (srfi 64))
;; Counted loops unrolled in groups of four: every leftover count, both
;; counting directions, inclusive bounds, and a cold call in the body.
(test-begin "opt partial unroll")

(define (sum-up v)
  (let loop ([i 0] [acc 0])
    (if (< i (vector-length v))
        (loop (+ i 1) (+ acc (vector-ref v i)))
        acc)))

(define (sum-down v)
  (let loop ([i (- (vector-length v) 1)] [acc 0])
    (if (>= i 0)
        (loop (- i 1) (+ acc (vector-ref v i)))
        acc)))

(define (count-inclusive lo hi)
  (let loop ([i lo] [n 0])
    (if (<= i hi)
        (loop (+ i 1) (+ n 1))
        n)))

;; `error` sits on a path that never runs while warming.
(define (sum-checked v)
  (let loop ([i 0] [acc 0])
    (if (< i (vector-length v))
        (let ([x (vector-ref v i)])
          (unless (fixnum? x)
            (error 'sum-checked "not a fixnum" x))
          (loop (+ i 1) (+ acc x)))
        acc)))

(set! sum-up sum-up)
(set! sum-down sum-down)
(set! count-inclusive count-inclusive)
(set! sum-checked sum-checked)

(define (iota-vector n)
  (let ([v (make-vector n 0)])
    (do ([i 0 (+ i 1)]) ((= i n) v)
      (vector-set! v i i))))

(define (triangle n) (div (* n (- n 1)) 2))

(define vectors (map iota-vector '(0 1 2 3 4 5 6 7 8 9 13 64 101)))

(do ([i 0 (+ i 1)]) ((= i 2000))
  (for-each (lambda (v)
              (sum-up v)
              (sum-down v)
              (sum-checked v))
            vectors)
  (count-inclusive 0 (mod i 11)))

(for-each
 (lambda (v)
   (let ([n (vector-length v)])
     (test-equal (list 'up n) (triangle n) (sum-up v))
     (test-equal (list 'down n) (triangle n) (sum-down v))
     (test-equal (list 'checked n) (triangle n) (sum-checked v))))
 vectors)

(test-equal "inclusive bound" 11 (count-inclusive 0 10))
(test-equal "inclusive bound, one trip" 1 (count-inclusive 5 5))
(test-equal "inclusive bound, no trip" 0 (count-inclusive 6 5))
(test-equal "negative range" 7 (count-inclusive -3 3))

(test-equal "cold call still raises" 'raised
            (guard (e [#t 'raised])
              (sum-checked (vector 1 2 3 'x 5 6 7 8 9))))

(test-end "opt partial unroll")
