;; Calls and definitions that do not take the number of arguments the declaration says.
;; types: check
(import (rnrs) (capy types))

(: add fixnum fixnum -> fixnum)
(define (add a b) (fx+ a b))
(define z (add 1))                                    ;; error: type/arity `add` takes 2 arguments, but this call has 1
(define w (add 1 2 3))                                ;; error: type/arity
(define v (add 1 2))                                  ;; ok

(: opt fixnum #:opt fixnum -> fixnum)
(define (opt a . b) a)
(define o0 (opt))                                     ;; error: type/arity `opt` takes 1 to 2 arguments
(define o1 (opt 1))                                   ;; ok
(define o2 (opt 1 2))                                 ;; ok
(define o3 (opt 1 2 3))                               ;; error: type/arity

(: many fixnum fixnum ... -> fixnum)
(define (many a . rest) a)
(define m0 (many))                                    ;; error: type/arity at least 1 argument
(define m1 (many 1 2 3 4))                            ;; ok

(: three fixnum fixnum fixnum -> fixnum)
(define (three a b) a)                                ;; error: type/arity `three` is declared to take 3 arguments, but the definition takes 2

(: through fixnum -> fixnum)
(define (through n) (string-length "a" "b"))          ;; error: type/arity `string-length` takes 1 argument, but this call has 2

(: local-user fixnum -> fixnum)
(define (local-user n)
  (: step fixnum -> fixnum)
  (define (step i) (fx+ i 1))
  (step n 1))                                         ;; error: type/arity `step` takes 1 argument, but this call has 2

(define (untyped-caller) (add 1 2 3))                 ;; error: type/arity
