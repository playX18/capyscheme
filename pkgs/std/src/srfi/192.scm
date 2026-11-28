;;; SRFI 192: Port positioning.
;;;
;;; The procedures are the R6RS port-position operations, which Capy's I/O layer implements
;;; natively for file, string and bytevector ports. This library re-exports them under the
;;; SRFI's names, so the R6RS and SRFI bindings are the same objects.
;;;
;;; Deviations from the specification: none known.
(library (srfi 192)
  (export port-has-port-position? port-position
          port-has-set-port-position!? set-port-position!
          make-i/o-invalid-position-error i/o-invalid-position-error?)
  (import (rnrs)))
