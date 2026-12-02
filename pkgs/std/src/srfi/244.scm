;;; SRFI 244: Multiple-value definitions. Re-exports `define-values` of (scheme base).
(library (srfi 244)
  (export define-values)
  (import (scheme base)))
