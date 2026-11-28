;;; SRFI 162: Comparators sublibrary.
;;;
;;; Extends (srfi 128) with comparator-max and -min, the -in-list variants, and the
;;; comparators for the common types. Everything in (srfi 128) is re-exported unchanged,
;;; so a program that imports (srfi 162) need not import (srfi 128) as well.
;;;
;;; Deviations from the specification: none known.
(library (srfi 162)
  (export
    comparator? comparator-ordered? comparator-hashable?
    make-comparator
    make-pair-comparator
    make-list-comparator
    make-vector-comparator
    make-eq-comparator
    make-eqv-comparator
    make-equal-comparator
    boolean-hash
    char-hash
    char-ci-hash
    string-hash
    string-ci-hash
    symbol-hash
    number-hash
    make-default-comparator
    default-hash
    comparator-register-default!
    comparator-type-test-predicate
    comparator-equality-predicate
    comparator-ordering-predicate
    comparator-hash-function
    comparator-test-type
    comparator-check-type
    comparator-hash
    hash-bound
    hash-salt
    =?
    <?
    >?
    <=?
    >=?
    comparator-if<=>
    comparator-max comparator-min
    comparator-max-in-list comparator-min-in-list
    default-comparator boolean-comparator real-comparator
    char-comparator char-ci-comparator
    string-comparator string-ci-comparator
    pair-comparator list-comparator vector-comparator
    eq-comparator eqv-comparator equal-comparator)
  (import
    (except (rnrs) string-hash string-ci-hash symbol-hash)
    (srfi 128))

  (define (comparator-max-in-list comp lst)
    (let ([lt (comparator-ordering-predicate comp)])
      (let loop ([max (car lst)] [rest (cdr lst)])
        (cond [(null? rest) max]
              [(lt max (car rest)) (loop (car rest) (cdr rest))]
              [else (loop max (cdr rest))]))))

  (define (comparator-min-in-list comp lst)
    (let ([lt (comparator-ordering-predicate comp)])
      (let loop ([min (car lst)] [rest (cdr lst)])
        (cond [(null? rest) min]
              [(lt min (car rest)) (loop min (cdr rest))]
              [else (loop (car rest) (cdr rest))]))))

  (define (comparator-max comp . args)
    (comparator-max-in-list comp args))

  (define (comparator-min comp . args)
    (comparator-min-in-list comp args))

  (define default-comparator (make-default-comparator))

  (define boolean-comparator
    (make-comparator boolean? boolean=? (lambda (x y) (and (not x) y)) boolean-hash))

  (define real-comparator
    (make-comparator real? = < number-hash))

  (define char-comparator
    (make-comparator char? char=? char<? char-hash))

  (define char-ci-comparator
    (make-comparator char? char-ci=? char-ci<? char-ci-hash))

  (define string-comparator
    (make-comparator string? string=? string<? string-hash))

  (define string-ci-comparator
    (make-comparator string? string-ci=? string-ci<? string-ci-hash))

  (define pair-comparator
    (make-pair-comparator default-comparator default-comparator))

  (define list-comparator
    (make-list-comparator default-comparator list? null? car cdr))

  (define vector-comparator
    (make-vector-comparator default-comparator vector? vector-length vector-ref))

  (define eq-comparator (make-eq-comparator))
  (define eqv-comparator (make-eqv-comparator))
  (define equal-comparator (make-equal-comparator)))
