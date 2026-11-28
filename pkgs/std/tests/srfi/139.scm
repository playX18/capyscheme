;;; SRFI 139 tests: the old port's smoke tests in SRFI 64 form.
(import (scheme base) (srfi 64) (srfi 139))

(test-begin "srfi 139")

(define-syntax-parameter p (syntax-rules () ((_) 0)))

(test-group "syntax parameters"
  (test-equal 0 (p))
  (test-equal 42 (syntax-parameterize ((p (syntax-rules () ((_) 42)))) (p)))
  (test-equal 0 (p)))

(test-end "srfi 139")
