;; Each way a declaration is wrong, reported where it is.
;; types: check
(import (rnrs) (capy types))

(: f foo -> fixnum)                                            ;; error: type/unknown foo
(define (f x) x)

(: g fixnum -> fixnum ->)                                      ;; error: type/malformed
(define (g x) x)

(: h (listof))                                                 ;; error: type/malformed
(define h '())

(: i (vectorof fixnum fixnum))                                 ;; error: type/malformed
(define i (vector))

(: j (not (listof fixnum)))                                    ;; error: type/malformed
(define j 1)

(: k)                                                          ;; error: type/malformed
(define k 1)

(: missing fixnum)                                             ;; error: type/orphan

(: twice fixnum)
(: twice fixnum)                                               ;; error: type/duplicate
(define twice 1)

(: bad-refinement any -> boolean #:is)                         ;; error: type/malformed
(define (bad-refinement x) #t)

(: r1 #:fields (x unknown-field-type))                         ;; error: type/unknown unknown-field-type
(define-record-type r1 (fields x))

(: r2 #:fields x)                                              ;; error: type/malformed
(define-record-type r2 (fields x))

(typing loose)                                                 ;; error: type/malformed
(typing check)                                                 ;; ok
(typing strict)                                                ;; error: type/duplicate

(define-type self (or self fixnum))                            ;; error: type/recursive
(define-type (pair-of 'a) (pair 'a 'b))                        ;; error: type/malformed
(define-type (dup 'a 'a) (pair 'a 'a))                         ;; error: type/malformed
(define-type broken (listof))                                  ;; error: type/malformed
(define-type bad-name fixnum fixnum)                           ;; error: type/malformed
(define-type (bad-param a) fixnum)                             ;; error: type/malformed

(define-type (maybe 'a) (or 'a #f))
(: arity-one (maybe fixnum fixnum))                            ;; error: type/malformed
(define arity-one 1)
(: arity-zero maybe)                                           ;; error: type/malformed
(define arity-zero 1)

(define as-value maybe)                                        ;; error: type/alias-use

(define a1 (ann 1 nope))                                       ;; error: type/unknown nope
(define a2 (cast 1))                                           ;; error: type/malformed

(define (expression-position)
  (if #t (: x fixnum) 1))                                      ;; error: type/misplaced
