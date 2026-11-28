;;; s16 fill then sum over 100k elements, 20 passes per call: SRFI 4 s16vectors against
;;; plain vectors and raw `bytevector-s16-native-ref/set!`.
;;; Run: capy -L benchmarks -L pkgs/std/src benchmarks/srfi4-s16-sum.scm
(import (rnrs) (srfi 4) (benchmarks srfi4-harness))

(define n 100000)
(define passes 20)

(define (run-srfi4 v)
  (lambda ()
    (let ([n (s16vector-length v)])
      (let pass ([k 0] [total 0])
        (if (fx=? k passes)
          total
          (begin
            (let fill ([i 0])
              (when (fx<? i n)
                (s16vector-set! v i (fx- (fxmod (fx+ i k) 2000) 1000))
                (fill (fx+ i 1))))
            (let sum ([i 0] [acc 0])
              (if (fx<? i n)
                (sum (fx+ i 1) (fx+ acc (s16vector-ref v i)))
                (pass (fx+ k 1) (fx+ total acc))))))))))

(define (run-vector v)
  (lambda ()
    (let ([n (vector-length v)])
      (let pass ([k 0] [total 0])
        (if (fx=? k passes)
          total
          (begin
            (let fill ([i 0])
              (when (fx<? i n)
                (vector-set! v i (fx- (fxmod (fx+ i k) 2000) 1000))
                (fill (fx+ i 1))))
            (let sum ([i 0] [acc 0])
              (if (fx<? i n)
                (sum (fx+ i 1) (fx+ acc (vector-ref v i)))
                (pass (fx+ k 1) (fx+ total acc))))))))))

(define (run-bytevector bv)
  (lambda ()
    (let ([n (fxarithmetic-shift-right (bytevector-length bv) 1)])
      (let pass ([k 0] [total 0])
        (if (fx=? k passes)
          total
          (begin
            (let fill ([i 0])
              (when (fx<? i n)
                (bytevector-s16-native-set! bv (fx* i 2) (fx- (fxmod (fx+ i k) 2000) 1000))
                (fill (fx+ i 1))))
            (let sum ([i 0] [acc 0])
              (if (fx<? i n)
                (sum (fx+ i 1) (fx+ acc (bytevector-s16-native-ref bv (fx* i 2))))
                (pass (fx+ k 1) (fx+ total acc))))))))))

(bench "s16-sum srfi4" (run-srfi4 (make-s16vector n 0)))
(bench "s16-sum vector" (run-vector (make-vector n 0)))
(bench "s16-sum bytevector" (run-bytevector (make-bytevector (* 2 n) 0)))
