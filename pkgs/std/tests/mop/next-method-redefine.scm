(import (srfi 64)
        (capy)
        (capy mop))

(test-begin "mop next-method redefinition")

(define-class nr-a () ())
(define-class nr-b (nr-a) ())
(define-class nr-c (nr-b) ())

(define-generic nr-plain)
(define-method (nr-plain (o nr-a)) 1)
(define-method (nr-plain (o nr-b)) (+ 10 (next-method o)))
(define-method (nr-plain (o nr-c)) (+ 100 (next-method o)))

(define-generic nr-cursor)
(define-method (nr-cursor (o nr-a)) (nr-plain o))
(define-method (nr-cursor (o nr-b)) (+ 1000 (next-method o)))

(define (hot f o)
  (let loop ([i 0] [last #f])
    (if (< i 3000) (loop (+ i 1) (f o)) last)))

(define c (make nr-c))
(define b (make nr-b))

(test-equal "chain before" 111 (hot nr-plain c))
(test-equal "next-method after a method with its own next-method" 1011 (hot nr-cursor b))

(define-method (nr-plain (o nr-b)) (+ 20 (next-method o)))
(test-equal "replaced middle method" 121 (hot nr-plain c))
(test-equal "replaced method seen through another generic" 1021 (hot nr-cursor b))

(define-method (nr-plain (o nr-a)) 2)
(test-equal "replaced last method" 122 (hot nr-plain c))

(define-method (nr-plain (o nr-b)) 5)
(test-equal "next-method no longer called" 105 (hot nr-plain c))

(define-method (nr-plain (o nr-b)) (+ 30 (next-method o)))
(test-equal "next-method called again" 132 (hot nr-plain c))

(test-end "mop next-method redefinition")
