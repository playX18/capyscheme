;;; Tests for SRFI 129 (titlecase), with the cases from the SRFI document.
(import (rnrs) (srfi 64) (srfi 129))

(test-begin "srfi 129")

(test-group "characters"
  (test-assert (char-title-case? (integer->char #x1C5)))
  (test-assert (char-title-case? (integer->char #x1F88)))
  (test-assert (not (char-title-case? #\A)))
  (test-assert (not (char-title-case? #\a)))
  (test-equal #\A (char-titlecase #\a))
  (test-equal #\A (char-titlecase #\A))
  (test-equal (integer->char #x1C5) (char-titlecase (integer->char #x1C5)))
  (test-equal (integer->char #x1C5) (char-titlecase (integer->char #x1C6)))
  (test-equal (integer->char #x1F88) (char-titlecase (integer->char #x1F80))))

(test-group "strings"
  (test-equal "Hello World" (string-titlecase "hello world"))
  (test-equal "Hello" (string-titlecase "hELLO"))
  (test-equal "Don't Stop" (string-titlecase "don't stop"))
  (test-equal "Fl" (string-titlecase "fl"))
  (test-equal "" (string-titlecase ""))
  (test-equal "123 Abc" (string-titlecase "123 aBC")))

(test-end "srfi 129")
