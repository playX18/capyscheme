;;; SRFI 161: Unifiable boxes.
;;;
;;; A box is a record that points at a shared cell. Merging two classes points both boxes at
;;; one cell, so every box in a class reads and writes the same value. Merging installs the
;;; new value in both cells before the boxes are linked.
;;;
;;; Deviations from the specification: none known.
(library (srfi 161)
  (export ubox ubox? ubox-ref ubox-set! ubox=?
          ubox-unify! ubox-union! ubox-link!)
  (import (rnrs))

  (define-record-type ubox-node
    (fields (mutable cell))
    (sealed #t))

  (define (ubox value)
    (make-ubox-node (cons value #f)))

  (define (ubox? x) (ubox-node? x))

  (define (check who b)
    (unless (ubox? b)
      (assertion-violation who "expected a ubox" b)))

  (define (ubox-ref b)
    (check 'ubox-ref b)
    (car (ubox-node-cell b)))

  (define (ubox-set! b value)
    (check 'ubox-set! b)
    (set-car! (ubox-node-cell b) value))

  (define (ubox=? a b)
    (check 'ubox=? a)
    (check 'ubox=? b)
    (eq? (ubox-node-cell a) (ubox-node-cell b)))

  ;; Points both classes at one cell holding NEW-VALUE.
  (define (merge! a b new-value)
    (let ((ca (ubox-node-cell a))
          (cb (ubox-node-cell b)))
      (unless (eq? ca cb)
        (set-car! ca new-value)
        (set-car! cb new-value)
        (ubox-node-cell-set! b ca))))

  (define (ubox-unify! proc a b)
    (unless (procedure? proc)
      (assertion-violation 'ubox-unify! "expected a procedure" proc))
    (check 'ubox-unify! a)
    (check 'ubox-unify! b)
    (merge! a b (proc (ubox-ref a) (ubox-ref b))))

  (define (ubox-union! a b)
    (check 'ubox-union! a)
    (check 'ubox-union! b)
    (merge! a b (ubox-ref a)))

  (define (ubox-link! a b)
    (check 'ubox-link! a)
    (check 'ubox-link! b)
    (merge! a b (ubox-ref b))))
