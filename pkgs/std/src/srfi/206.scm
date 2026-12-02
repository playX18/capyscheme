;;; SRFI 206: Auxiliary syntax keywords. `free-identifier=?` compares them by name across
;;; libraries (`free-id=?` in boot/psyntax.scm). Each is an SRFI 139 syntax parameter whose SRFI
;;; 213 property `auxiliary-syntax-name` is its name. `(srfi 206 all)` is handled by the expander.
;;; Deviations: `else`, `=>`, `unquote`, `unquote-splicing`, `_` and `...` of (capy) behave as such
;;; keywords but are not syntax parameters, so cannot be rebound; importing `(srfi 206 all)`
;;; without `only` binds nothing instead of being an error.
(library (srfi 206)
  (export define-auxiliary-syntax auxiliary-syntax-name)
  (import (rnrs) (only (capy) define-syntax-parameter make-auxiliary-transformer))

  (define-syntax define-auxiliary-syntax
    (lambda (stx)
      (syntax-case stx ()
        ((_ keyword symbol)
          (and (identifier? #'keyword) (identifier? #'symbol))
          #'(define-syntax-parameter keyword (make-auxiliary-transformer 'symbol)))
        ((_ keyword)
          (identifier? #'keyword)
          #'(define-auxiliary-syntax keyword keyword)))))

  (define-auxiliary-syntax auxiliary-syntax-name))
