;;; Tests for SRFI 193 (command line). The runner runs this file as `capy FILE` with no
;;; arguments, so the command arguments are empty and the script is this file.
(import (rnrs)
  (srfi 64)
  (srfi 193))

(test-begin "srfi 193")

(test-group "command-line and command-args"
  (test-assert (list? (command-line)))
  (test-assert (pair? (command-line)))
  (test-assert (for-all string? (command-line)))
  (test-equal '() (command-args))
  (test-equal (cdr (command-line)) (command-args)))

(test-group "command-name"
  (test-assert (string? (command-name)))
  (test-equal "193" (command-name)))

(test-group "script-file and script-directory"
  (test-assert (string? (script-file)))
  (test-assert (char=? #\/ (string-ref (script-file) 0)))
  (test-assert (let ((n (string-length (script-file))))
                 (and (>= n 11)
                      (string=? "srfi/193.scm" (substring (script-file) (- n 12) n)))))
  (test-equal (script-directory)
    (let* ((f (script-file)) (i (let loop ((i (- (string-length f) 1)))
                                  (if (char=? (string-ref f i) #\/) i (loop (- i 1))))))
      (substring f 0 (+ i 1))))
  (test-assert (char=? #\/ (string-ref (script-directory) (- (string-length (script-directory)) 1)))))

(test-end "srfi 193")
