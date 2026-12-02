;; Declarations the annotation forms accept: nothing is reported.
;; types: check
(import (rnrs) (capy types))

(typing strict)                                                ;; ok

(: add fixnum fixnum -> fixnum)                                ;; ok
(define (add a b) (fx+ a b))                                     ;; ok

(: pi flonum)                                                  ;; ok
(define pi 3.14159)                                            ;; ok

(: now -> flonum)                                              ;; ok
(define (now) 0.5)                                             ;; ok

(: adder fixnum -> (fixnum -> fixnum))                         ;; ok
(define (adder n) (lambda (m) (fx+ n m)))                        ;; ok

(: map1 ('a -> 'b) (listof 'a) -> (listof 'b))                 ;; ok
(define (map1 f l) (map f l))                                  ;; ok

(: sum number ... -> number)                                   ;; ok
(define (sum . xs) (apply + xs))                               ;; ok

(: fx<? fixnum fixnum fixnum ... -> boolean)                   ;; ok
(define (fx<? a b . rest) (< a b))                             ;; ok

(: log2 number #:opt number -> number)                         ;; ok
(define (log2 x . base) x)                                     ;; ok

(: greet string #:greeting string #:punct string -> string)    ;; ok
(define (greet s . options) s)                                 ;; ok

(: div+mod integer integer -> (values integer integer))        ;; ok
(define (div+mod a b) (values (div a b) (mod a b))) ;; ok

(: small? any -> boolean #:is fixnum)                          ;; ok
(define (small? x) (fixnum? x))                                ;; ok

(: positive-int? any -> boolean #:implies fixnum)              ;; ok
(define (positive-int? x) (and (fixnum? x) (> x 0)))           ;; ok

(define-type (maybe 'a) (or 'a #f))                            ;; ok
(define-type index fixnum)                                     ;; ok
(define-type tree (or null (pair fixnum (listof tree))))       ;; ok
(define-type (alist 'k 'v) (listof (pair 'k 'v)))              ;; ok

(: find-index (listof fixnum) fixnum -> (maybe index))         ;; ok
(define (find-index l n) #f)                                   ;; ok

(: later later-type)                                           ;; ok
(define later 1)                                               ;; ok
(define-type later-type (or fixnum (maybe string)))            ;; ok

(: lookup (alist symbol string) symbol -> (maybe string))      ;; ok
(define (lookup table key) (let ([p (assq key table)]) (and p (cdr p)))) ;; ok

(: depth tree -> fixnum)                                       ;; ok
(define (depth t) 0)                                           ;; ok

(: tag (singleton red) -> (or #t #f 42 "x" #\a))               ;; ok
(define (tag t) #t)                                            ;; ok

(define-record-type point (fields x y))                        ;; ok
(: point #:fields (x flonum) (y flonum))                       ;; ok
(: origin point)                                               ;; ok
(define origin (make-point 0.0 0.0))                           ;; ok

(define n (ann 1 fixnum))                                      ;; ok
(define m (cast n (maybe fixnum)))                             ;; ok

(define (local x)
  (: y fixnum)                                                 ;; ok
  (define y (fx+ x 1))                                           ;; ok
  (: x fixnum)                                                 ;; ok
  y)                                                           ;; ok

(define (with-alias x)
  (define-type pair-of-fixnums (pair fixnum fixnum))           ;; ok
  (: p pair-of-fixnums)                                        ;; ok
  (define p (cons x x))                                        ;; ok
  p)                                                           ;; ok
