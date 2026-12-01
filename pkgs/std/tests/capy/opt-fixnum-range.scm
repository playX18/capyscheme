(import (rnrs) (srfi 64))
(test-begin "opt fixnum range")

(define (warm thunk)
  (do ([k 0 (+ k 1)]) ((= k 5000)) (thunk)))

(define (dbl acc n)
  (let loop ([i 0] [acc acc])
    (if (< i n) (loop (+ i 1) (+ acc acc)) acc)))
(warm (lambda () (dbl 0 200)))
(test-equal "doubling accumulator" (expt 2 100) (dbl 1 100))

(define (triple acc n)
  (let loop ([i 0] [acc acc])
    (if (< i n) (loop (+ i 1) (* acc 3)) acc)))
(warm (lambda () (triple 0 200)))
(test-equal "multiplying accumulator" (expt 3 100) (triple 1 100))

(define (add-big x n)
  (let loop ([i 0] [acc x])
    (if (< i n) (loop (+ i 1) (+ acc acc)) acc)))
(warm (lambda () (add-big 0 200)))
(test-equal "bignum entering a loop" (expt 2 63) (add-big (expt 2 62) 1))

(define (join-double c x)
  (let ([y (if c x 1)])
    (+ y y)))
(warm (lambda () (join-double #t 3) (join-double #f 3)))
(test-equal "bignum through a join" (expt 2 63) (join-double #t (expt 2 62)))

;; One long call, so the procedure reaches Tier 2 through the loop itself.
(define (sum-doubling n)
  (let loop ([i 0] [acc 1] [total 0])
    (if (< i n)
        (loop (+ i 1) (if (< (mod i 100000) 99900) 1 (+ acc acc)) (+ total 1))
        (list acc total))))
(test-equal "long running loop" (list (expt 2 100) 2000000) (sum-doubling 2000000))

;; A fixnum? test inside the loop must still see that the value left the fixnum range.
(define (count-fixnums acc n)
  (let loop ([i 0] [acc acc] [seen 0])
    (if (< i n)
        (loop (+ i 1) (+ acc acc) (if (fixnum? acc) (+ seen 1) seen))
        seen)))
(warm (lambda () (count-fixnums 0 200)))
(test-equal "fixnum? on a grown accumulator" 31 (count-fixnums 1 100))

;; A loop that runs no iteration and is entered with a bignum. The entry guard must not
;; wrap the value, however often the compiled code is left through it.
(define (count-to i n)
  (let loop ([i i]) (if (< i n) (loop (+ i 1)) i)))
(warm (lambda () (count-to 0 10)))
(test-equal "bignum entering a loop with no trips" (list (expt 2 80) 10)
  (let ([big (expt 2 80)])
    (do ([k 0 (+ k 1)]) ((= k 20000)) (count-to big 0))
    (list (count-to big 0) (count-to 0 10))))

;; A raw parameter that passes the fixnum check keeps its value.
(define (checked-values n)
  (let loop ([i 0] [acc 3] [sum 0])
    (if (< i n)
        (loop (+ i 1)
              (+ acc 7)
              (if (fixnum? acc) (+ sum (fxand acc 255) (fx+ acc 1)) sum))
        (list acc sum))))
(define (checked-reference n)
  (do ([i 0 (+ i 1)]
       [acc 3 (+ acc 7)]
       [sum 0 (+ sum (mod acc 256) acc 1)])
      ((= i n) (list acc sum))))
(warm (lambda () (checked-values 10)))
(test-equal "values after a passed check" (checked-reference 100000) (checked-values 100000))

(test-end "opt fixnum range")
