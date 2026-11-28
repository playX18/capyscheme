;;; SRFI 149 tests: syntax-rules, plus the template extensions from the specification.
(import (rnrs) (srfi 64) (srfi 149))

(test-begin "srfi 149")

(define-syntax my-when
  (syntax-rules ()
    ((_ test body ...) (if test (begin body ...)))))

(test-group "syntax-rules"
  (test-equal 2 (let ((x 0)) (my-when #t (set! x 1) (set! x (+ x 1))) x))
  (test-equal 0 (let ((x 0)) (my-when #f (set! x 1)) x)))

(define-syntax flatten-once
  (syntax-rules ()
    ((_ (x ...) ...) '(x ... ...))))

(test-group "repeated ellipsis in templates"
  (test-equal '(1 2 3 4) (flatten-once (1 2) (3 4))))

(test-end "srfi 149")
