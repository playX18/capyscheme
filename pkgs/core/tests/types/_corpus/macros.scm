;; A diagnostic about code a macro made points at the use of the macro.
;; types: check
(import (rnrs) (capy types))

(: add fixnum fixnum -> fixnum)
(define (add a b) (fx+ a b))

(define-syntax bad-length (syntax-rules () [(_) (string-length 5)]))
(: p -> fixnum)
(define (p) (bad-length))                             ;; error: type/mismatch expected string, got 5

(define-syntax twice (syntax-rules () [(_ e) (begin e e)]))
(: q -> string)
(define (q) (twice 1))                                ;; error: type/mismatch expected string, got 1

(define-syntax call-add (syntax-rules () [(_ x) (add x)]))
(define r (call-add 1))                               ;; error: type/arity `add` takes 2 arguments, but this call has 1

(define-syntax result-of (syntax-rules () [(_ e) (let ([t e]) t)]))
(: s -> fixnum)
(define (s) (result-of "str"))                        ;; error: type/mismatch expected fixnum, got "str"

(define-syntax checked (syntax-rules () [(_ e) (if #f (string-length e) e)]))
(: u fixnum -> fixnum)
(define (u n) (checked n))                            ;; ok

(define-syntax when-small (syntax-rules () [(_ n e) (if (fx<? n 10) e 0)]))
(: w fixnum -> fixnum)
(define (w n) (when-small n n))                       ;; ok
