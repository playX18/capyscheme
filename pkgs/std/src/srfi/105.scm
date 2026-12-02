;;; SRFI 105: Curly-infix and neoteric expressions. `curly-infix-read' reads one datum from a port,
;;; mapping {...}, f(...), f{...} and a[...] as the SRFI specifies.
;;; Deviations: the built-in reader is unchanged and no readtable is installed, so code must call
;;; `curly-infix-read' on a port.

(define-library (srfi 105)
  (export curly-infix-read)
  (import (scheme base) (srfi private reader))
  (begin
    (define (curly-infix-read . maybe)
      (let ((port (if (pair? maybe) (car maybe) (current-input-port))))
        (parameterize ((%error-prefix "srfi-105: ")
                       (%sweet-syntax #f))
          (%read-expr port))))
))
