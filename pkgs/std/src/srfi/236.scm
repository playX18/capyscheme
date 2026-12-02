;;; SRFI 236: Evaluating expressions in an unspecified order. `independently` evaluates its
;;; expressions as the bindings of one `let` and returns zero values.
(library (srfi 236)
  (export independently)
  (import (rnrs))

  (define-syntax independently
    (syntax-rules ()
      ((_ expr ...)
       ((lambda args (values)) expr ...)))))
