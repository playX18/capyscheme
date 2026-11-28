;;; Tests for SRFI 176 (version flag), the version-alist procedure.
(import (rnrs)
  (srfi 64)
  (srfi 176))

(test-begin "srfi 176")

(test-group "version-alist"
  (test-assert (list? (version-alist)))
  (test-assert (for-all pair? (version-alist)))
  (test-assert (for-all symbol? (map car (version-alist))))
  (test-equal '(command "capy") (assq 'command (version-alist)))
  (test-equal '(scheme.id capy) (assq 'scheme.id (version-alist)))
  (test-assert (member 'r7rs (cdr (assq 'languages (version-alist)))))
  (test-assert (string? (cadr (assq 'release (version-alist)))))
  (test-assert (not (eq? (version-alist) (version-alist)))))

(test-end "srfi 176")
