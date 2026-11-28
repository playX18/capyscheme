;;; Adapted from the SRFI 35 smoke test (old Capy port), with the SRFI document's examples.
(import (scheme base)
  (srfi 64)
  (srfi 35))

(test-begin "srfi 35")

(define-condition-type &c &condition c? (x c-x))
(define-condition-type &c1 &c c1? (a c1-a))
(define-condition-type &c2 &c c2? (b c2-b))

(test-group "condition types and making conditions"
  (define v1 (make-condition &c1 'x "V1" 'a "a1"))
  (test-assert (c? v1))
  (test-assert (c1? v1))
  (test-assert (not (c2? v1)))
  (test-equal "V1" (c-x v1))
  (test-equal "a1" (c1-a v1))
  (test-assert (condition? v1))
  (test-assert (condition-has-type? v1 &c))
  (test-equal "a1" (condition-ref v1 'a))
  (test-assert (condition-type? &c1))
  (test-assert (not (condition-type? 'c1)))
  (test-error (make-condition &c1 'x "V1"))
  (test-error (make-condition &c1 'x "V1" 'a))
  (test-error (condition-ref v1 'nope))
  (test-error (make-condition-type 'bad #f '(not-checked "x"))))

(test-group "condition macro"
  (define v2 (condition (&c2 (x "V2") (b "b2"))))
  (test-assert (c? v2))
  (test-assert (not (c1? v2)))
  (test-assert (c2? v2))
  (test-equal "V2" (c-x v2))
  (test-equal "b2" (c2-b v2))
  (define v3 (condition (&c1 (a "a3")) (&c (x "shared"))))
  (test-equal "shared" (c-x v3))
  (test-equal "a3" (c1-a v3)))

(test-group "compound conditions and extraction"
  (define v1 (make-condition &c1 'x "V1" 'a "a1"))
  (define both (make-compound-condition v1 (make-condition &message 'message "hi")))
  (test-assert (condition-has-type? both &c1))
  (test-assert (condition-has-type? both &message))
  (test-equal "V1" (condition-ref both 'x))
  (test-equal "V1" (c-x (extract-condition both &c1)))
  (test-assert (c1? (extract-condition both &c1)))
  (test-assert (not (condition-has-type? (extract-condition both &c1) &message))))

(test-group "standard conditions"
  (define e (condition (&error) (&message (message "boom"))))
  (test-assert (error? e))
  (test-assert (serious-condition? e))
  (test-assert (message-condition? e))
  (test-equal "boom" (condition-message e))
  (test-error (condition-ref e 'nope)))

(test-end "srfi 35")
