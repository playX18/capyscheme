;;; SRFI 139: Syntax parameters.
;;;
;;; `define-syntax-parameter` and `syntax-parameterize` are core expander forms, exported
;;; by `(capy)`. This library only re-exports them under the SRFI's name.
;;;
;;; Deviations from the specification: none known.

(define-library (srfi 139)
  (export define-syntax-parameter syntax-parameterize)
  (import (only (capy) define-syntax-parameter syntax-parameterize)))
