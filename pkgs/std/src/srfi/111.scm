;;; SRFI 111: Boxes.
;;;
;;; Boxes are Capy's native boxes, so the four procedures are re-exported from (core primitives)
;;; unchanged and the compiler can inline them.
;;;
;;; Deviations from the specification: none known.
(library (srfi 111)
  (export box box? unbox set-box!)
  (import (core primitives)))
