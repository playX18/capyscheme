;;; SRFI 195: Multiple-value boxes.
;;;
;;; A box holds a list of values, and `unbox` returns them with `values`. The list is kept in a
;;; sealed record. `set-box!` and `set-box-value!` never change the number of values, so the
;;; arity of a box is the arity it was created with.
;;;
;;; Deviations from the specification: none known.
(library (srfi 195)
  (export box box? unbox set-box! box-arity unbox-value set-box-value!)
  (import (rnrs))

  (define-record-type mbox
    (fields (mutable vals))
    (sealed #t)
    (nongenerative srfi-195-mbox))

  (define (check-box who b)
    (unless (mbox? b)
      (assertion-violation who "not a box" b)))

  (define (check-index who b i)
    (unless (and (fixnum? i) (fx<=? 0 i) (fx<? i (length (mbox-vals b))))
      (assertion-violation who "index out of range" i)))

  (define (box . vals) (make-mbox vals))

  (define (box? obj) (mbox? obj))

  (define (unbox b)
    (check-box 'unbox b)
    (apply values (mbox-vals b)))

  (define (set-box! b . vals)
    (check-box 'set-box! b)
    (unless (= (length vals) (length (mbox-vals b)))
      (assertion-violation 'set-box! "wrong number of values" vals))
    (mbox-vals-set! b vals))

  (define (box-arity b)
    (check-box 'box-arity b)
    (length (mbox-vals b)))

  (define (unbox-value b i)
    (check-box 'unbox-value b)
    (check-index 'unbox-value b i)
    (list-ref (mbox-vals b) i))

  (define (set-box-value! b i obj)
    (check-box 'set-box-value! b)
    (check-index 'set-box-value! b i)
    (mbox-vals-set! b
      (let loop ([vs (mbox-vals b)] [j 0])
        (cond [(null? vs) '()]
              [(fx=? j i) (cons obj (cdr vs))]
              [else (cons (car vs) (loop (cdr vs) (fx+ j 1)))])))))
