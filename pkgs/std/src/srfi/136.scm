;;; SRFI 136: Extensible records, from `(core extensible-records)`: native R6RS record types, and
;;; the same `define-record-type` that `(scheme base)` exports.
;;; Deviations: a parent must be a SRFI 136 (or R7RS) type, not one defined with the R6RS form.
(library (srfi 136)
  (export define-record-type
    record? record-type-descriptor? record-type-descriptor record-type-predicate
    record-type-name record-type-parent record-type-fields make-record-type-descriptor
    make-record)
  (import (core extensible-records)))
