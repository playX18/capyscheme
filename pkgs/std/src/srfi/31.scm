;;; SRFI 31: A special form `rec' for recursive evaluation.
;;;
;;; Both forms expand to a letrec that binds the name around the expression or lambda.
;;;
;;; Deviations from the specification: none known.
(library (srfi 31)
  (export rec)
  (import (rnrs))

  (define-syntax rec
    (syntax-rules ()
      ((_ (name . formals) body1 body2 ...)
       (letrec ((name (lambda formals body1 body2 ...))) name))
      ((_ name expr)
       (letrec ((name expr)) name)))))
