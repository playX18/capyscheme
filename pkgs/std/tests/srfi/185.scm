;;; Tests for SRFI 185 (linear adjustable-length strings).
(import (rnrs)
  (srfi 64)
  (srfi 185))

(test-begin "srfi 185")

(test-group "string-append-linear!"
  (test-equal "foobar!baz" (string-append-linear! "foo" "bar" #\! "baz"))
  (test-equal "abc" (string-append-linear! "abc"))
  (test-equal "ab" (string-append-linear! "" #\a #\b))
  (test-equal "xy" (string-append-linear! "x" "y")))

(test-group "string-replace-linear!"
  (test-equal "abXYef" (string-replace-linear! "abcdef" 2 4 "XY"))
  (test-equal "abXYcdef" (string-replace-linear! "abcdef" 2 2 "XY"))
  (test-equal "abef" (string-replace-linear! "abcdef" 2 4 ""))
  (test-equal "aYf" (string-replace-linear! "abcdef" 1 5 "XYZ" 1 2))
  (test-equal "abcdef" (string-replace-linear! "abcdef" 0 0 "")))

(test-group "string-append! and string-replace!"
  (test-equal "hello world"
    (let ((s "hello")) (string-append! s #\space "world") s))
  (test-equal "heXXo"
    (let ((s "hello")) (string-replace! s 2 4 "XX") s))
  (test-equal "hi"
    (let ((s "")) (string-append! s #\h) (string-append! s #\i) s)))

(test-group "translation example from the specification"
  (define (translate-space-to-newline str)
    (let ((result (make-string 0)))
      (string-for-each
       (lambda (ch)
         (cond ((char=? ch #\space) (string-append! result #\newline))
               ((char=? ch #\return))
               (else (string-append! result ch))))
       str)
      result))
  (test-equal "a\nbc" (translate-space-to-newline "a b\rc")))

(test-end "srfi 185")
