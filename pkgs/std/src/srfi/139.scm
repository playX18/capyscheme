;;; SRFI 139: Syntax parameters.
;;;
;;; The macros come from the `(r7rs-drafts macro-fascicle)` library, which implements them
;;; for Capy. This library only re-exports them under the SRFI's name.
;;;
;;; Deviations from the specification: none known.

(define-library (srfi 139)
  (export define-syntax-parameter syntax-parameterize)
  (import (r7rs-drafts macro-fascicle)))
