;;; SRFI 239: Destructuring lists.
;;;
;;; `list-case` tests its expression against each clause in turn: a pair clause `[(a . d) ...]`
;;; binds the car and cdr, a `[() ...]` clause matches the empty list, and a variable clause
;;; binds any value that is neither a pair nor the empty list. The `_` identifier may stand for
;;; any variable, and it binds nothing. A form with no matching clause raises an assertion
;;; violation.
;;;
;;; Deviations from the specification: none known.
(library (srfi 239)
  (export list-case _)
  (import (rnrs))

  ;; Binds V to EXPR around BODY, unless V is the wildcard.
  (define-syntax bind-or-skip
    (syntax-rules (_)
      ((_ _ expr body ...) (begin body ...))
      ((_ v expr body ...) (let ([v expr]) body ...))))

  (define-syntax list-case
    (syntax-rules ()
      ((_ e ((v . r) body ...) rest ...)
       (let ([tmp e])
         (if (pair? tmp)
             (bind-or-skip v (car tmp)
               (bind-or-skip r (cdr tmp) body ...))
             (list-case tmp rest ...))))
      ((_ e (() body ...) rest ...)
       (let ([tmp e])
         (if (null? tmp)
             (begin body ...)
             (list-case tmp rest ...))))
      ((_ e (v body ...) rest ...)
       (let ([tmp e])
         (bind-or-skip v tmp body ...)))
      ((_ e)
       (assertion-violation 'list-case "no matching clause" e)))))
