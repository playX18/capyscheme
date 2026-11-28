;;; SRFI 22: Running Scheme scripts on Unix.
;;;
;;; The library gives a script its arguments and runs its `main' procedure.
;;; `main' gets the argument list and returns an exact integer, which becomes the
;;; exit status of the process. The #! line of a script is skipped by the reader.
;;;
;;; `script-arguments' is the rest of `command-line', without the script path.
;;; A script started with `capy -s' may begin with a #! line.
;;;
;;; Deviations from the specification:
;;; - The exit status is taken from the value `main' returns, not from the last
;;;   top-level expression of the script. The script must call `run-script'.
(define-library (srfi 22)
  (import (scheme base) (scheme process-context))
  (export script-arguments run-script)
  (begin
    (define (script-arguments) (cdr (command-line)))

    (define (run-script main)
      (unless (procedure? main)
        (error "run-script: main must be a procedure" main))
      (let ((status (main (script-arguments))))
        (unless (exact-integer? status)
          (error "run-script: main must return an exact integer status" status))
        (exit status)))))
