;;; f64 dot product over 100k elements, 20 passes per call: SRFI 4 f64vectors against plain
;;; vectors of flonums and raw `bytevector-ieee-double-native-ref`.
;;; Run: capy -L benchmarks -L pkgs/std/src benchmarks/srfi4-f64-dot.scm
(import (rnrs) (srfi 4) (benchmarks srfi4-harness))

(define n 100000)
(define passes 20)

(define a4 (make-f64vector n 0.))
(define b4 (make-f64vector n 0.))
(define av (make-vector n 0.))
(define bv (make-vector n 0.))
(define ab (make-bytevector (* 8 n) 0))
(define bb (make-bytevector (* 8 n) 0))

(do ([i 0 (fx+ i 1)]) ((fx=? i n))
  (let ([x (fixnum->flonum (fxmod i 97))] [y (fl/ (fixnum->flonum (fxmod i 13)) 7.)])
    (f64vector-set! a4 i x) (f64vector-set! b4 i y)
    (vector-set! av i x) (vector-set! bv i y)
    (bytevector-ieee-double-native-set! ab (fx* 8 i) x)
    (bytevector-ieee-double-native-set! bb (fx* 8 i) y)))

(define (dot-srfi4 a b)
  (let ([n (f64vector-length a)])
    (let loop ([i 0] [acc 0.])
      (if (fx<? i n)
        (loop (fx+ i 1) (fl+ acc (fl* (f64vector-ref a i) (f64vector-ref b i))))
        acc))))

(define (dot-vector a b)
  (let ([n (vector-length a)])
    (let loop ([i 0] [acc 0.])
      (if (fx<? i n)
        (loop (fx+ i 1) (fl+ acc (fl* (vector-ref a i) (vector-ref b i))))
        acc))))

(define (dot-bytevector a b)
  (let ([n (fxarithmetic-shift-right (bytevector-length a) 3)])
    (let loop ([i 0] [acc 0.])
      (if (fx<? i n)
        (let ([o (fx* i 8)])
          (loop (fx+ i 1)
            (fl+ acc (fl* (bytevector-ieee-double-native-ref a o)
                          (bytevector-ieee-double-native-ref b o)))))
        acc))))

(define (repeat f a b)
  (lambda ()
    (let loop ([k 0] [r 0.])
      (if (fx=? k passes) r (loop (fx+ k 1) (f a b))))))

(bench "f64-dot srfi4" (repeat dot-srfi4 a4 b4))
(bench "f64-dot vector" (repeat dot-vector av bv))
(bench "f64-dot bytevector" (repeat dot-bytevector ab bb))
