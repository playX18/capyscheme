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

(define-class nt-a () ())
(define-class nt-b (nt-a) ())
(define-class nt-c (nt-b) ())

(define-generic nt-bare)
(define-method (nt-bare (o nt-a)) 1)
(define-method (nt-bare (o nt-b)) (next-method))
(define-method (nt-bare (o nt-c)) (next-method))

(define-generic nt-args)
(define-method (nt-args (o nt-a) x) (list 'a x))
(define-method (nt-args (o nt-b) x) (next-method o (+ x 1)))
(define-method (nt-args (o nt-c) x) (next-method))

(define-generic nt-apply)
(define-method (nt-apply (o nt-a) . rest) (list 'a rest))
(define-method (nt-apply (o nt-b) . rest) (apply next-method o rest))

(define-generic nt-literal)
(define-method (nt-literal (o nt-a)) 1)
(define-method (nt-literal (o nt-b)) (apply next-method o '()))
(define-method (nt-literal (o nt-c)) (+ 10 (apply next-method o '())))

(define-generic nt-values)
(define-method (nt-values (o nt-a)) (values 1 2))
(define-method (nt-values (o nt-b)) (next-method))

(define (hot-with f o x)
  (let loop ([i 0] [last #f])
    (if (< i 3000) (loop (+ i 1) (f o x)) last)))

(define (hot-values o)
  (let loop ([i 0] [last #f])
    (if (< i 3000)
        (loop (+ i 1) (call-with-values (lambda () (nt-values o)) list))
        last)))

(test-group "tail next-method hops"
  (define b (make nt-b))
  (define c (make nt-c))
  (test-equal "no arguments" 1 (hot nt-bare c))
  (test-equal "arguments" '(a 6) (hot-with nt-args b 5))
  (test-equal "implicit arguments after a hop with new ones" '(a 6) (hot-with nt-args c 5))
  (test-equal "apply" '(a (1)) (hot-with nt-apply b 1))
  (test-equal "multiple values" '(1 2) (hot-values b))
  (test-equal "apply with a literal list" 11 (hot nt-literal c))
  (define-method (nt-bare (o nt-b)) 7)
  (test-equal "a replaced hop target" 7 (hot nt-bare c))
  (define-method (nt-bare (o nt-b)) (next-method))
  (test-equal "restored" 1 (hot nt-bare c))
  (define-method (nt-bare (o nt-a)) 2)
  (test-equal "a replaced last method" 2 (hot nt-bare c))
  (define-method (nt-literal (o nt-a)) 5)
  (test-equal "a replaced target of an apply hop" 15 (hot nt-literal c))
  (define-method (nt-args (o nt-a) x) (list 'new x))
  (test-equal "a replaced target with arguments" '(new 6) (hot-with nt-args b 5))
  (define-method (nt-values (o nt-a)) (values 3 4))
  (test-equal "replaced values" '(3 4) (hot-values b)))

(test-end "mop next-method redefinition")
