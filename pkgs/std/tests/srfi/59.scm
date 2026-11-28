;;; Ported from the old SRFI 59 smoke test.
(import (rnrs) (srfi 64) (srfi 59))

(test-begin "srfi 59")

(test-group "vicinities"
  (test-assert (string? (program-vicinity)))
  (test-assert (string? (library-vicinity)))
  (test-assert (string? (implementation-vicinity)))
  (test-assert (string? (user-vicinity)))
  (test-assert (string? (home-vicinity)))
  (test-equal "/tmp/" (make-vicinity "/tmp/"))
  (test-equal "/a/b/" (pathname->vicinity "/a/b/c.scm"))
  (test-equal "" (pathname->vicinity "c.scm"))
  (test-equal #t (vicinity:suffix? #\/))
  (test-equal #t (vicinity:suffix? #\\))
  (test-equal #f (vicinity:suffix? #\a))
  (test-equal "/a/b/c.scm" (in-vicinity "/a/b/" "c.scm"))
  (test-equal "/a/b/sub/" (sub-vicinity "/a/b/" "sub"))
  (test-error (in-vicinity 42 "c.scm"))
  (test-error (make-vicinity 42)))

(test-end "srfi 59")
