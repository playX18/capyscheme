(import (rnrs) (srfi 64))
(test-begin "opt fx lane")

(define (warm thunk)
  (do ([k 0 (+ k 1)]) ((= k 5000)) (thunk)))

(define-syntax raises
  (syntax-rules ()
    [(_ e) (guard (c [#t 'raised]) e)]))

(define big (expt 2 40))
(define top (greatest-fixnum))
(define bottom (least-fixnum))

(define (count-up from n)
  (let loop ([i from] [k 0])
    (if (fx<? k n) (loop (fx+ i 1) (fx+ k 1)) i)))
(warm (lambda () (count-up 0 10)))
(test-equal "counting to the greatest fixnum" top (count-up (- top 100) 100))
(test-equal "adding past the greatest fixnum" 'raised (raises (count-up (- top 100) 101)))

(define (count-down from n)
  (let loop ([i from] [k 0])
    (if (fx<? k n) (loop (fx- i 1) (fx+ k 1)) i)))
(warm (lambda () (count-down 0 10)))
(test-equal "counting to the least fixnum" bottom (count-down (+ bottom 100) 100))
(test-equal "subtracting past the least fixnum" 'raised
  (raises (count-down (+ bottom 100) 101)))

(define (power x n)
  (let loop ([k 0] [acc 1])
    (if (fx<? k n) (loop (fx+ k 1) (fx* acc x)) acc)))
(warm (lambda () (power 1 10)))
(test-equal "largest power in range" (expt 2 30) (power 2 30))
(test-equal "multiplying past the greatest fixnum" 'raised (raises (power 2 31)))

(define (sum-below n)
  (let loop ([i 0] [acc 0])
    (if (fx<? i n) (loop (fx+ i 1) (fx+ acc i)) acc)))
(warm (lambda () (sum-below 100)))
(test-equal "sum in range" 2147450880 (sum-below 65536))
(test-equal "sum out of range" 'raised (raises (sum-below 70000)))
(test-equal "wide loop bound" 'raised (raises (sum-below big)))
(test-equal "flonum loop bound" 'raised (raises (sum-below 10.0)))
(test-equal "sum after the failures" 4950 (sum-below 100))

(define (add-all x n)
  (let loop ([i 0] [acc x])
    (if (fx<? i n) (loop (fx+ i 1) (fx+ acc 1)) acc)))
(warm (lambda () (add-all 0 10)))
(test-equal "wide accumulator entering" 'raised (raises (add-all big 3)))
(test-equal "flonum accumulator entering" 'raised (raises (add-all 1.0 3)))
(test-equal "accumulator after the failures" 10 (add-all 7 3))

;; A loop that runs no iteration must not check what only its body uses.
(define (skip x n)
  (let loop ([i 0] [acc x])
    (if (fx<? i n) (loop (fx+ i 1) (fx+ acc 1)) acc)))
(warm (lambda () (skip 0 10)))
(test-equal "wide value through an empty loop" big
  (begin
    (do ([k 0 (+ k 1)]) ((= k 20000)) (skip big 0))
    (skip big 0)))

(define (signs from to)
  (let loop ([i from] [neg 0] [zero 0] [pos 0])
    (cond [(fx>? i to) (list neg zero pos)]
          [(fxnegative? i) (loop (fx+ i 1) (fx+ neg 1) zero pos)]
          [(fxzero? i) (loop (fx+ i 1) neg (fx+ zero 1) pos)]
          [else (loop (fx+ i 1) neg zero (fx+ pos 1))])))
(warm (lambda () (signs -5 5)))
(test-equal "predicates on a counter" '(100 1 50) (signs -100 50))

(define (bytes! bv n)
  (let loop ([i 0] [acc 0])
    (if (fx<? i n)
        (begin
          (bytevector-u8-set! bv i (fxand i 255))
          (loop (fx+ i 1)
                (fxxor acc (fxior (fxarithmetic-shift-left (bytevector-u8-ref bv i) 8)
                                  (fxand i 7)))))
        acc)))
(define (bytes-reference n)
  (let loop ([i 0] [acc 0])
    (if (< i n)
        (loop (+ i 1)
              (bitwise-xor acc (bitwise-ior (bitwise-arithmetic-shift-left (mod i 256) 8)
                                            (mod i 8))))
        acc)))
(define buffer (make-bytevector 4096 0))
(warm (lambda () (bytes! buffer 16)))
(test-equal "bit operations on a counter" (bytes-reference 4093) (bytes! buffer 4093))
(test-equal "bytes written" 251 (bytevector-u8-ref buffer 4091))
(test-equal "store past the end" 'raised (raises (bytes! buffer 4097)))

(test-end "opt fx lane")
