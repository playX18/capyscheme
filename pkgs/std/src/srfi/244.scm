;;; SRFI 244: Multiple-value definitions.
;;;
;;; Capy's `define-values` from (scheme base) has the syntax and semantics this SRFI specifies,
;;; so this library re-exports it.
;;;
;;; Deviations from the specification: none known.
(library (srfi 244)
  (export define-values)
  (import (scheme base)))
