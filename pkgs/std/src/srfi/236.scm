;;; SRFI 236: Evaluating expressions in an unspecified order.
;;;
;;; `independently` evaluates its expressions as the bindings of one `let`, and the order of
;;; evaluation of a `let` is unspecified. Each value is discarded, and the form returns zero
;;; values.
;;;
;;; Deviations from the specification: none known. The SRFI leaves the result unspecified,
;;; and zero values is the result of the sample implementation.
(library (srfi 236)
  (export independently)
  (import (rnrs))

  (define-syntax independently
    (syntax-rules ()
      ((_ expr ...)
       ((lambda args (values)) expr ...)))))
