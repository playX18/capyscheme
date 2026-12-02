;;; SRFI 192: Port positioning. The R6RS port-position operations, re-exported under the SRFI's
;;; names, so the R6RS and SRFI bindings are the same objects.
(library (srfi 192)
  (export port-has-port-position? port-position
          port-has-set-port-position!? set-port-position!
          make-i/o-invalid-position-error i/o-invalid-position-error?)
  (import (rnrs)))
