;;; Tests for SRFI 192 (port positioning).
(import (rnrs)
  (srfi 64)
  (srfi 192))

(test-begin "srfi 192")

(test-group "port-position"
  (test-assert (port-has-port-position? (open-string-input-port "ab")))
  (test-equal 0 (port-position (open-string-input-port "ab")))
  (let ((p (open-string-input-port "ab")))
    (get-char p)
    (test-equal 1 (port-position p)))
  (let ((p (open-string-output-port)))
    (put-char p #\x)
    (test-equal 1 (port-position p))))

(test-group "set-port-position!"
  (test-assert (port-has-set-port-position!? (open-string-input-port "ab")))
  (let ((p (open-string-input-port "abc")))
    (get-char p)
    (set-port-position! p 0)
    (test-equal #\a (get-char p)))
  (let ((p (open-bytevector-input-port (u8-list->bytevector (list 1 2 3)))))
    (get-u8 p)
    (set-port-position! p 2)
    (test-equal 3 (get-u8 p))))

(test-group "i/o-invalid-position-error"
  (test-assert (i/o-invalid-position-error? (make-i/o-invalid-position-error 3)))
  (test-assert (not (i/o-invalid-position-error? 42)))
  (test-assert (not (i/o-invalid-position-error? (make-error)))))

(test-end "srfi 192")
