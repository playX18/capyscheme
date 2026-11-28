;;; SRFI 149: Basic syntax-rules template extensions.
;;;
;;; The template extensions live in the expander, so this library re-exports `syntax-rules`
;;; so that programs can detect the feature with `cond-expand` and import it by name.
;;;
;;; Deviations from the specification: none known.
(library (srfi 149)
  (export syntax-rules)
  (import (rnrs)))
