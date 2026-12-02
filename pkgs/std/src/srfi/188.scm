;;; SRFI 188: Splicing binding forms for keywords: each expands into a `begin` of `define-syntax`
;;; forms and the body, so the body may hold definitions or expressions.
;;; Deviations: keywords are not confined to the body; they stay visible in the enclosing
;;; definition context and can shadow a binding there.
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
