;;; SRFI 136: Extensible record types.
;;;
;;; The implementation is part of the core record system, `(core extensible-records)`: these
;;; types are native R6RS record types, and `(scheme base)` exports the same
;;; `define-record-type`, since SRFI 136 is a conservative extension of the R7RS form.
;;;
;;; Deviations from the specification:
;;; - A parent named in `define-record-type` must be a SRFI 136 (or R7RS) type, not one defined
;;;   with the R6RS form.
(library (srfi 136)
  (export define-record-type
    record? record-type-descriptor? record-type-descriptor record-type-predicate
    record-type-name record-type-parent record-type-fields make-record-type-descriptor
    make-record)
  (import (core extensible-records)))
