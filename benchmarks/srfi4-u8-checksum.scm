;;; Adler-32 style checksum over 1 MB, 10 passes per call: SRFI 4 u8vectors against plain
;;; vectors and raw `bytevector-u8-ref`.
;;; Run: capy -L benchmarks -L pkgs/std/src benchmarks/srfi4-u8-checksum.scm
(import (rnrs) (srfi 4) (benchmarks srfi4-harness))

(define n (* 1024 1024))
(define passes 10)

(define u8 (make-u8vector n 0))
(define vec (make-vector n 0))
(define raw (make-bytevector n 0))
(do ([i 0 (fx+ i 1)]) ((fx=? i n))
  (let ([x (fxand (fx* i 31) 255)])
    (u8vector-set! u8 i x) (vector-set! vec i x) (bytevector-u8-set! raw i x)))

(define-syntax define-checksum
  (syntax-rules ()
    [(_ name len ref)
     (define (name v)
       (lambda ()
         (let ([n (len v)])
           (let pass ([k 0] [r 0])
             (if (fx=? k passes)
               r
               (let loop ([i 0] [a 1] [b 0])
                 (if (fx<? i n)
                   (let ([a (fxmod (fx+ a (ref v i)) 65521)])
                     (loop (fx+ i 1) a (fxmod (fx+ b a) 65521)))
                   (pass (fx+ k 1) (fx+ r (fxxor a b))))))))))]))

(define-checksum sum-srfi4 u8vector-length u8vector-ref)
(define-checksum sum-vector vector-length vector-ref)
(define-checksum sum-bytevector bytevector-length bytevector-u8-ref)

(bench "u8-checksum srfi4" (sum-srfi4 u8))
(bench "u8-checksum vector" (sum-vector vec))
(bench "u8-checksum bytevector" (sum-bytevector raw))
