;;; Cases for SRFI 270: hex float literals, radix-16 string->number, and the printer.
(import (rnrs) (only (scheme base) open-output-string get-output-string) (srfi 64) (srfi 270))

(test-begin "srfi 270")

(define (render z)
  (let ([p (open-output-string)])
    (write-hexadecimal-float z p)
    (get-output-string p)))

(test-group "normal numbers"
  (test-equal "1p0" (render 1.0))
  (test-equal "1p1" (render 2.0))
  (test-equal "1p-1" (render 0.5))
  (test-equal "1.8p0" (render 1.5))
  (test-equal "1.4p3" (render 10.0))
  (test-equal "-1p0" (render -1.0))
  (test-equal "1.999999999999ap-4" (render 0.1)))

(test-group "zero and subnormal numbers"
  (test-equal "0p0" (render 0.0))
  (test-equal "-0p0" (render -0.0))
  (test-equal "0.0000000000001p-1022" (render 4.9406564584124654e-324))
  (test-equal "0.012688b70e62bp-1022" (render 1e-310)))

(test-group "special values"
  (test-equal "+inf.0" (render +inf.0))
  (test-equal "-inf.0" (render -inf.0))
  (test-equal "+nan.0" (render +nan.0)))

(test-group "complex numbers"
  (test-equal "1p0+1p1i" (render (make-rectangular 1.0 2.0)))
  (test-equal "1.8p0-1p-1i" (render (make-rectangular 1.5 -0.5))))

(test-group "reader syntax"
  (test-eqv 1.5 #x1.8p0)
  (test-eqv 1.5 #X1.8P0)
  (test-eqv 8.0 #x1p+3)
  (test-eqv 0.25 #x1p-2)
  (test-eqv 1.0 #x.8p1)
  (test-eqv 10.0 #xa.p0)
  (test-eqv 4.9406564584124654e-324 #x1p-1074)
  (test-eqv -4.9406564584124654e-324 #x-1p-1074)
  (test-eqv 1.7976931348623157e308 #x1.fffffffffffffp1023)
  (test-eqv -0.0 #x-0p0)
  (test-eqv 3/2 #e#x1.8p0)
  (test-eqv (make-rectangular 1.5 2.0) #x1.8p0+1p1i)
  (test-assert (inexact? #x1p0))
  (test-eqv 255 #xff))

(test-group "string->number"
  (test-eqv 1.5 (string->number "1.8p0" 16))
  (test-eqv 1.5 (string->number "#x1.8p0"))
  (test-eqv +inf.0 (string->number "#x1p1024"))
  (test-eqv 0.1 (string->number "1.999999999999ap-4" 16))
  (test-eqv 482 (string->number "1e2" 16))
  (test-eqv #f (string->number "#x1.8"))
  (test-eqv #f (string->number "#x1.8p"))
  (test-eqv #f (string->number "#x.p0"))
  (test-eqv #f (string->number "#xp0"))
  (test-eqv #f (string->number "#x1p1.5"))
  (test-eqv #f (string->number "1.8p0"))
  (test-eqv #f (string->number "1.8p0" 8)))

(test-group "round trip"
  (for-each
    (lambda (x) (test-eqv x (string->number (render x) 16)))
    (list 1.0 -1.5 0.1 1e-310 4.9406564584124654e-324 1.7976931348623157e308 -0.0 0.0
      3.141592653589793 (make-rectangular 1.5 -0.5))))

(test-end "srfi 270")
