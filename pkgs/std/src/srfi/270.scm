;;; SRFI 270: Hexadecimal floating-point constants.
;;;
;;; The reader and `string->number` live in the core number parser (boot/str2num.scm): in
;;; radix 16 a real may have a hex fraction and must then end in a binary exponent,
;;; `p` <sign> <decimal digit>+, worth mantissa * 2^exponent. `#x1.8p0` is 1.5,
;;; `#x-1p-1074` the negative least subnormal, and `(string->number "1.8p0" 16)` is 1.5.
;;; Such constants are inexact unless prefixed by `#e` (`#e#x1.8p0` is 3/2), and they form
;;; the parts of complex numbers too (`#x1p0+1p1i`).
;;;
;;; `write-hexadecimal-float` writes an inexact real or complex number in that syntax without
;;; the `#x` prefix: a hex mantissa with integer part 1 for normal numbers and 0 for subnormal
;;; numbers and zero, then `p` and a decimal exponent. The digits are those of the exact
;;; binary value, so the output reads back as the same number with `(string->number s 16)`.
;;; Infinities and NaN are written as Scheme syntax.
(library (srfi 270)
  (export write-hexadecimal-float)
  (import (rnrs) (rnrs arithmetic flonums))

  (define hexdigits "0123456789abcdef")
  (define least-normal-exponent -1022)

  ;; Writes the magnitude of finite, nonzero or zero real X.
  (define (write-magnitude x port)
    (let ([q (inexact->exact (abs x))])
      (cond
        [(zero? q) (put-string port "0p0")]
        [else
         (let* ([subnormal? (< q (expt 2 least-normal-exponent))]
                [e (if subnormal?
                       least-normal-exponent
                       (let loop ([e 0] [m q])
                         (cond [(>= m 2) (loop (+ e 1) (/ m 2))]
                               [(< m 1) (loop (- e 1) (* m 2))]
                               [else e])))]
                [m (/ q (expt 2 e))]
                [int-part (if subnormal? 0 1)])
           (put-string port (number->string int-part))
           (let ([frac (- m int-part)])
             (unless (zero? frac)
               (put-string port ".")
               (let digits ([frac frac])
                 (unless (zero? frac)
                   (let* ([scaled (* frac 16)]
                          [d (floor scaled)])
                     (put-char port (string-ref hexdigits d))
                     (digits (- scaled d)))))))
           (put-string port "p")
           (put-string port (number->string e)))])))

  ;; Writes real X, including its sign and special values.
  (define (write-real x port)
    (cond
      [(and (inexact? x) (nan? x)) (put-string port "+nan.0")]
      [(and (inexact? x) (infinite? x))
       (put-string port (if (> x 0) "+inf.0" "-inf.0"))]
      [else
       (when (or (< x 0) (eqv? x -0.0))
         (put-string port "-"))
       (write-magnitude x port)]))

  (define write-hexadecimal-float
    (case-lambda
      [(z) (write-hexadecimal-float z (current-output-port))]
      [(z port)
       (unless (number? z)
         (assertion-violation 'write-hexadecimal-float "not a number" z))
       (let ([z (inexact z)])
         (cond
           [(real? z) (write-real z port)]
           [else
            (write-real (real-part z) port)
            (let ([im (imag-part z)])
              (unless (and (inexact? im) (or (nan? im) (infinite? im)))
                (put-string port (if (or (< im 0) (eqv? im -0.0)) "" "+")))
              (write-real im port)
              (put-string port "i"))]))])))
