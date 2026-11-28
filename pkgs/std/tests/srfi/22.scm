;;; Tests for SRFI 22. `run-script' exits the process, so only its argument checks run here.
(import (rnrs) (srfi 64) (srfi 22))

(test-begin "srfi 22")

(test-group "arguments"
  (test-assert (list? (script-arguments)))
  (test-equal (cdr (command-line)) (script-arguments)))

(test-group "run-script checks"
  (test-error (run-script 'not-a-procedure))
  (test-error (run-script (lambda (args) "not an integer")))
  (test-error (run-script (lambda (args) 1.5))))

(test-end "srfi 22")
