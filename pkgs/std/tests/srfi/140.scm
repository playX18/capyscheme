;;; SRFI 140 tests: the old port's smoke tests in SRFI 64 form.
(import (scheme base) (scheme char) (srfi 64) (srfi 140))

(test-begin "srfi 140")

(test-group "constructors"
  (test-assert (istring? "a"))
  (test-assert (not (istring? 'a)))
  (test-equal "abc" (istring #\a "bc"))
  (test-equal "xy" (istring->string (string->istring "xy")))
  (test-equal "ab"
    (let* ((m (string #\a #\b)) (i (string->istring m)))
      (string-set! m 0 #\z)
      i)))

(test-group "slicing"
  (test-equal "he" (istring-take "hello" 2))
  (test-equal "llo" (istring-drop "hello" 2))
  (test-equal "lo" (istring-take-right "hello" 2))
  (test-equal "hel" (istring-drop-right "hello" 2))
  (test-equal "hi" (istring-trim "  hi  ")))

(test-group "iteration"
  (test-equal "AB" (istring-map char-upcase "ab"))
  (test-equal 3 (istring-fold (lambda (c n) (+ n 1)) 0 "abc"))
  (test-equal "eo" (istring-filter (lambda (c) (memv c '(#\a #\e #\i #\o #\u))) "hello"))
  (test-equal "cba"
    (istring-unfold (lambda (n) (= n 0)) (lambda (n) (integer->char (+ n 96))) (lambda (n) (- n 1)) 3)))

(test-group "searching"
  (test-equal 2 (istring-contains "hello" "ll"))
  (test-assert (not (istring-contains "a" "z")))
  (test-equal "a-b" (istring-join '("a" "b") "-")))

(test-end "srfi 140")
