;;; Tests for SRFI 88 (keyword objects). Ported from the old smoke test.
(import (rnrs) (srfi 64) (srfi 88))

(test-begin "srfi 88")

(test-group "predicate"
  (test-assert (keyword? 'foo:))
  (test-assert (keyword? (car '(a: b:))))
  (test-equal #f (keyword? 'foo))
  (test-equal #f (keyword? ':))
  (test-equal #f (keyword? "bar"))
  (test-equal #f (keyword? 3)))

(test-group "conversion"
  (test-equal "foo" (keyword->string 'foo:))
  (test-equal "a b c" (keyword->string (string->keyword "a b c")))
  (test-equal "water" (keyword->string (string->keyword "water")))
  (test-assert (keyword? (string->keyword "x")))
  (test-error (keyword->string 'plain)))

(test-group "interning"
  (test-assert (eq? (string->keyword "foo") (string->keyword "foo")))
  (test-assert (eq? (string->keyword "foo") 'foo:))
  (test-error (string->keyword 'foo)))

(test-end "srfi 88")
