;;; SRFI 46: Basic syntax-rules extensions.
;;;
;;; The two extensions are already in Capy's syntax-rules: an optional custom ellipsis
;;; identifier before the literals list, and tail patterns (P ... Pk ... Pn after the
;;; ellipsis). This library exports the R6RS syntax-rules under the SRFI 46 name.
;;;
;;; Deviations from the specification: none known.
(library (srfi 46)
  (export syntax-rules)
  (import (rnrs)))
