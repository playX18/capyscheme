;;; SRFI 206: Auxiliary syntax keywords.
;;;
;;; `define-auxiliary-syntax` binds a keyword to an auxiliary-syntax transformer: a transformer
;;; that carries a name and rejects any use of the keyword as an expression. The expander
;;; compares two auxiliary keywords by that name in `free-identifier=?`, whatever library each is
;;; bound in, and never compares one with anything else but an auxiliary keyword of the same
;;; name (`free-id=?` in boot/psyntax.scm). `else`, `=>`, `unquote`, `unquote-splicing`, `_` and
;;; `...` of `(capy)` are treated as if they were defined this way.
;;;
;;; The keyword is bound as an SRFI 139 syntax parameter, so `syntax-parameterize` can rebind it
;;; without changing what it is `free-identifier=?` to. The SRFI 213 property `auxiliary-syntax-name`
;;; of every auxiliary keyword is its name; the expander answers the lookup. `auxiliary-syntax-name`
;;; is itself an auxiliary keyword. `(srfi 206 all)` is handled by the import-set code of the
;;; expander, which binds each identifier of `(only (srfi 206 all) id ...)`.
;;;
;;; Deviations from the specification:
;;; - `else`, `=>`, `unquote`, `unquote-splicing`, `_` and `...` are not syntax parameters, so
;;;   `syntax-parameterize` cannot rebind them.
;;; - `(import (srfi 206 all))` without `only` binds nothing instead of being an error.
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
