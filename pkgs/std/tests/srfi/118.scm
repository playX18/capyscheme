;;; Tests for SRFI 118 (variable-size strings), with the cases of the SRFI document.
(import (except (rnrs) make-string) (srfi 64) (srfi 118))

(test-begin "srfi 118")

(test-group "make-string"
  (test-equal "aaa" (adjustable-string->string (make-string 3 #\a)))
  (test-equal "   " (adjustable-string->string (make-string 3)))
  (test-equal "" (adjustable-string->string (make-string 0)))
  (test-assert (adjustable-string? (make-string 2)))
  (test-assert (not (adjustable-string? "x"))))

(test-group "string-append!"
  (let ([s (make-string 0)])
    (string-append! s "hello")
    (test-equal "hello" (adjustable-string->string s))
    (string-append! s #\space #\! "!!")
    (test-equal "hello !!!" (adjustable-string->string s))
    (string-append! s (make-string 2 #\?))
    (test-equal "hello !!!??" (adjustable-string->string s)))
  (test-error (string-append! "not adjustable" "x")))

(test-group "string-replace!"
  (let ([s (make-string 0)])
    (string-append! s "hello !!!")
    (string-replace! s 5 6 "y")
    (test-equal "helloy!!!" (adjustable-string->string s))
    (string-replace! s 0 9 "hi")
    (test-equal "hi" (adjustable-string->string s)))
  (let ([s (make-string 0)])
    (string-append! s "abcdef")
    (string-replace! s 1 3 "XYZW")
    (test-equal "aXYZWdef" (adjustable-string->string s))
    (string-replace! s 2 2 "--" 1)
    (test-equal "aX-YZWdef" (adjustable-string->string s))
    (string-replace! s 0 0 "0123" 2 4)
    (test-equal "23aX-YZWdef" (adjustable-string->string s))
    (string-replace! s 1 9 "" 0 0)
    (test-equal "2ef" (adjustable-string->string s)))
  (let ([s (make-string 0)])
    (string-append! s "abc")
    (string-replace! s 3 3 "xyz")
    (test-equal "abcxyz" (adjustable-string->string s))
    (string-replace! s 0 6 (make-string 2 #\q))
    (test-equal "qq" (adjustable-string->string s))))

(test-end "srfi 118")
