;;; SRFI 147: Custom macro transformers.
;;;
;;; The forms are the ones the expander already provides: a transformer spec may be a macro
;;; use that expands into a transformer, so this library only re-exports the four binding
;;; forms and `syntax-rules` under the names the SRFI specifies.
;;;
;;; Deviations from the specification:
;;; - The `(begin <definition> ... <transformer spec>)` transformer spec is not checked
;;;   against the SRFI's own sample implementation; it follows the host expander.
(library (srfi 147)
  (export define-syntax let-syntax letrec-syntax syntax-rules)
  (import (rnrs)))
