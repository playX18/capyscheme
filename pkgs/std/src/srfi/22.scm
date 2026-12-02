;;; SRFI 22: Running Scheme scripts on Unix. `run-script' passes the arguments to `main' and exits
;;; with the exact integer it returns. `script-arguments' is `command-line' without the script
;;; path. A script started with `capy -s' may begin with a #! line.
;;; Deviation: the exit status comes from `main', not from the last top-level expression, so the
;;; script must call `run-script'.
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
