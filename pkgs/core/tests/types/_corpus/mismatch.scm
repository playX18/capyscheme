;; Declared definitions whose values, results or calls do not fit their types.
;; types: check
(import (rnrs) (capy types))

(: f fixnum -> string)
(define (f x) x)                                      ;; error: type/mismatch expected string, got fixnum
(define y (f "a"))                                    ;; error: type/mismatch expected fixnum, got "a"
(define y2 (f 1))                                     ;; ok

(: pi flonum)
(define pi 3)                                         ;; error: type/mismatch expected flonum, got 3
(: name string)
(define name 'bob)                                    ;; error: type/mismatch expected string, got (singleton bob)
(: fine flonum)
(define fine 3.5)                                     ;; ok

(: g fixnum -> fixnum)
(define (g n) (string-length n))                      ;; error: type/mismatch expected string, got fixnum

(: h string -> string)
(define (h s) (string-append s 1))                    ;; error: type/mismatch expected string, got 1

(: k fixnum -> fixnum)
(define (k n) (if (fx>? n 0) n "negative"))           ;; error: type/mismatch expected fixnum, got "negative"

(: m -> fixnum)
(define (m) (let ([x "s"]) x))                        ;; error: type/mismatch expected fixnum, got "s"

(: a1 -> fixnum)
(define (a1) (ann (f 1) fixnum))                      ;; error: type/mismatch expected fixnum, got string
(: a2 -> string)
(define (a2) (ann (f 1) string))                      ;; ok

(define (local n)
  (: r string)
  (define r 5)                                        ;; error: type/mismatch expected string, got 5
  r)

(: apply-to-one (fixnum -> string) -> string)
(define (apply-to-one p) (p 1))                       ;; ok
(define c1 (apply-to-one f))                          ;; ok
(define c2 (apply-to-one 5))                          ;; error: type/mismatch expected (fixnum -> string), got 5
(define c3 (apply-to-one (lambda (n) "x")))           ;; ok

(: three-list -> (list fixnum fixnum fixnum))
(define (three-list) (list 1 2 "three"))              ;; error: type/mismatch
(: strings -> (listof string))
(define (strings) (cons "a" (cons "b" '())))          ;; ok
(: numbers -> (listof string))
(define (numbers) (cons 1 '()))                       ;; error: type/mismatch

(: flo flonum flonum -> flonum)
(define (flo a b) (+ a b))                            ;; ok
(: exact-sum fixnum fixnum -> fixnum)
(define (exact-sum a b) (+ a b))                      ;; error: type/mismatch expected fixnum, got integer
