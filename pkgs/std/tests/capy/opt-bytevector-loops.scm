(import (rnrs) (srfi 64))
(test-begin "opt bytevector loops")

(define (warm thunk)
  (do ([k 0 (+ k 1)]) ((= k 5000)) (thunk)))

(define-syntax raises
  (syntax-rules ()
    [(_ e) (guard (c [#t 'raised]) e)]))

(define (sum bv from to)
  (let loop ([i from] [acc 0])
    (if (fx<? i to)
        (loop (fx+ i 1) (fx+ acc (bytevector-u8-ref bv i)))
        acc)))
(define bytes (make-bytevector 1000 3))
(warm (lambda () (sum bytes 0 8)))
(test-equal "sum of all bytes" 3000 (sum bytes 0 1000))
(test-equal "sum of a middle range" 300 (sum bytes 100 200))
(test-equal "empty range" 0 (sum bytes 500 500))
(test-equal "reversed range" 0 (sum bytes 600 500))
(test-equal "bound past the end" 'raised (raises (sum bytes 0 1001)))
(test-equal "negative start" 'raised (raises (sum bytes -1 10)))
(test-equal "start past the end with no trips" 0 (sum bytes 2000 1000))
(test-equal "immutable bytevector" 10 (sum #vu8(1 2 3 4) 0 4))
(test-equal "not a bytevector" 'raised (raises (sum (vector 1 2 3) 0 3)))
(test-equal "not a bytevector with no trips" 0 (sum 'nothing 0 0))
(test-equal "sum after the failures" 3000 (sum bytes 0 1000))

;; The bound is past the end, but the loop stops before it gets there.
(define (find bv byte to)
  (let loop ([i 0])
    (cond [(not (fx<? i to)) #f]
          [(fx=? (bytevector-u8-ref bv i) byte) i]
          [else (loop (fx+ i 1))])))
(define haystack
  (let ([bv (make-bytevector 256 0)])
    (bytevector-u8-set! bv 40 9)
    bv))
(warm (lambda () (find haystack 9 256)))
(test-equal "early exit with a wide bound" 40
  (let loop ([k 0] [found #f])
    (if (= k 20000) found (loop (+ k 1) (find haystack 9 100000)))))
(test-equal "missing byte with a wide bound" 'raised (raises (find haystack 7 100000)))

(define (fill! bv to value)
  (do ([i 0 (+ i 1)]) ((>= i to)) (bytevector-u8-set! bv i value)))
(define target (make-bytevector 512 0))
(warm (lambda () (fill! target 16 1)))
(test-equal "fill to the end" 7
  (begin (fill! target 512 7) (bytevector-u8-ref target 511)))
(test-equal "fill past the end raises" 'raised (raises (fill! target 600 5)))
(test-equal "the elements before the failure were written" '(5 5)
  (list (bytevector-u8-ref target 0) (bytevector-u8-ref target 511)))

(define (copy! from to n)
  (do ([i 0 (+ i 1)]) ((= i n))
    (bytevector-u8-set! to i (bytevector-u8-ref from i))))
(define source (make-bytevector 300 4))
(define short (make-bytevector 200 0))
(warm (lambda () (copy! source short 16)))
(test-equal "copy into the shorter vector" 4
  (begin (copy! source short 200) (bytevector-u8-ref short 199)))
(test-equal "copy past the shorter vector" 'raised (raises (copy! source short 201)))

(define (vector-total v to)
  (let loop ([i 0] [acc 0])
    (if (< i to) (loop (+ i 1) (+ acc (vector-ref v i))) acc)))
(define cells (make-vector 100 2))
(warm (lambda () (vector-total cells 8)))
(test-equal "vector total" 200 (vector-total cells 100))
(test-equal "vector bound past the end" 'raised (raises (vector-total cells 101)))

;; The same shapes with generic comparisons, where the bound is still checked in the
;; loop header when predication first looks at the loop.
(define (find-generic bv byte to)
  (let loop ([i 0])
    (cond [(not (< i to)) #f]
          [(= (bytevector-u8-ref bv i) byte) i]
          [else (loop (+ i 1))])))
(warm (lambda () (find-generic haystack 9 256)))
(test-equal "generic early exit with a wide bound" 40
  (let loop ([k 0] [found #f])
    (if (= k 20000) found (loop (+ k 1) (find-generic haystack 9 100000)))))
(test-equal "generic missing byte with a wide bound" 'raised
  (raises (find-generic haystack 7 100000)))
(test-equal "generic bound that is not a fixnum" 40 (find-generic haystack 9 (expt 2 80)))
(test-equal "generic bound that is not an integer" 40 (find-generic haystack 9 100000.5))
(test-equal "generic bound that is not a number" 'raised
  (raises (find-generic haystack 9 'far)))

;; One long call, so the loop reaches Tier 2 while it runs.
(define (osr-sum bv rounds)
  (let outer ([r 0] [total 0])
    (if (< r rounds)
        (outer (+ r 1)
               (let loop ([i 0] [acc total])
                 (if (< i (bytevector-length bv))
                     (loop (+ i 1) (+ acc (bytevector-u8-ref bv i)))
                     acc)))
        total)))
(test-equal "loop entered while running" 6000000 (osr-sum bytes 2000))

(test-end "opt bytevector loops")
