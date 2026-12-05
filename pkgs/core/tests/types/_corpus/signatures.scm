;; Declared bodies that use the procedures of the runtime correctly: nothing is reported.
;; types: check
(import (rnrs) (capy types))

(: len string -> fixnum)
(define (len s) (string-length s))                    ;; ok
(: sum3 flonum flonum flonum -> flonum)
(define (sum3 a b c) (fl+ (fl+ a b) c))               ;; ok
(: scale flonum -> flonum)
(define (scale x) (* x 2.0))                          ;; ok
(: inc fixnum -> integer)
(define (inc n) (+ n 1))                              ;; ok
(: halve flonum -> flonum)
(define (halve x) (/ x 2.0))                          ;; ok
(: first-of (listof fixnum) -> any)
(define (first-of l) (car l))                         ;; ok
(: pair-up fixnum string -> (pair fixnum string))
(define (pair-up n s) (cons n s))                     ;; ok
(: three-list -> (list fixnum fixnum fixnum))
(define (three-list) (list 1 2 3))                    ;; ok
(: ints -> (listof fixnum))
(define (ints) (cons 1 (cons 2 '())))                 ;; ok
(: show any -> unspecified)
(define (show x) (display x))                         ;; ok
(: die string -> nothing)
(define (die msg) (error 'die msg))                   ;; ok
(: safe-add (or fixnum #f) fixnum -> fixnum)
(define (safe-add a b) (if a (fx+ a b) b))            ;; ok
(: counter -> fixnum)
(define (counter) (let ([n 0]) (set! n (+ n 1)) n))   ;; ok
(: sym string -> symbol)
(define (sym s) (string->symbol s))                   ;; ok
(: upcase-first string -> char)
(define (upcase-first s) (char-upcase (string-ref s 0)))  ;; ok
(: vec-first (vectorof fixnum) -> any)
(define (vec-first v) (vector-ref v 0))               ;; ok
(: table -> (hashtable symbol fixnum))
(define (table) (make-eq-hashtable))                  ;; ok
(: lookup (hashtable symbol fixnum) symbol -> any)
(define (lookup t k) (hashtable-ref t k 0))           ;; ok
(: pick boolean -> (or fixnum string))
(define (pick b) (if b 1 "one"))                      ;; ok
(: later -> any)
(define (later) (undeclared 1 2))                     ;; ok
(define (undeclared a b) a)                           ;; ok
(: through (fixnum -> fixnum) fixnum -> fixnum)
(define (through p n) (p (p n)))                      ;; ok
(define t1 (through (lambda (x) x) 1))                ;; ok
(define t2 (through abs 1))                           ;; ok
