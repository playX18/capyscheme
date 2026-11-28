;;; SRFI 188: Splicing binding constructs for syntactic keywords.
;;;
;;; Each form expands into a `begin` that defines the keywords with `define-syntax` and then
;;; splices in the body forms. Because `begin` is spliced in both definition and expression
;;; contexts, the body may contain definitions (which become visible in the enclosing
;;; definition context) or expressions.
;;;
;;; Deviations from the specification:
;;; - The keywords are not confined to the body: `define-syntax` binds them in the enclosing
;;;   definition context, so they remain visible after the form and can shadow an existing
;;;   binding of the same name for the rest of that context.
(library (srfi 188)
  (export splicing-let-syntax splicing-letrec-syntax)
  (import (rnrs))

  (define-syntax splicing-let-syntax
    (syntax-rules ()
      ((_ ((keyword transformer-spec) ...) form ...)
       (begin (define-syntax keyword transformer-spec) ...
              form ...))))

  (define-syntax splicing-letrec-syntax
    (syntax-rules ()
      ((_ ((keyword transformer-spec) ...) form ...)
       (begin (define-syntax keyword transformer-spec) ...
              form ...)))))
