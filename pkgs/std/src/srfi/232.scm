;;; SRFI 232: Flexible curried procedures.
;;;
;;; `curried` builds a procedure that accepts its arguments in any number of applications.
;;; The formals are counted once, when the procedure is built. Each application appends its
;;; arguments to those collected so far, and the body runs when enough have arrived. Extra
;;; arguments go to the procedure the body returns, as the SRFI requires. With a rest
;;; argument, the body takes every argument from the point where the required ones are
;;; complete.
;;;
;;; Deviations from the specification: none known.
(library (srfi 232)
  (export curried define-curried)
  (import (rnrs))

  ;; Returns (cons required-count rest?) for a formals list.
  (define (formals-info formals)
    (let loop ([f formals] [n 0])
      (cond [(null? f) (cons n #f)]
            [(pair? f) (loop (cdr f) (+ n 1))]
            [else (cons n #t)])))

  (define (make-curried n rest? proc collected)
    (lambda args
      (let* ([all (append collected args)]
             [k (length all)])
        (cond [(< k n) (make-curried n rest? proc all)]
              [(or rest? (= k n)) (apply proc all)]
              [else (apply (apply proc (list-head all n)) (list-tail all n))]))))

  (define-syntax curried
    (syntax-rules ()
      ((_ () body ...) (let () body ...))
      ((_ formals body ...)
       (let ([info (formals-info 'formals)])
         (make-curried (car info) (cdr info) (lambda formals body ...) '())))))

  (define-syntax define-curried
    (syntax-rules ()
      ((_ (name . formals) body ...)
       (define name (curried formals body ...)))
      ((_ name expr)
       (define name expr)))))
