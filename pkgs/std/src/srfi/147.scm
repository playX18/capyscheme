;;; SRFI 147: Custom macro transformers. The expander already supports them, so this re-exports the
;;; four binding forms and `syntax-rules`.
;;; Deviations: the `(begin <definition> ... <transformer spec>)` spec follows the host expander and
;;; is not checked against the SRFI's sample implementation.
(library (srfi 147)
  (export define-syntax let-syntax letrec-syntax syntax-rules)
  (import (rnrs)))
