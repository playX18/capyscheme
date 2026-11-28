;;; SRFI 135 tests: the old port's smoke tests in SRFI 64 form.
(import (scheme base) (scheme char) (srfi 64) (srfi 135))

(test-begin "srfi 135")

(test-group "predicates and comparison"
  (test-assert (text? "a"))
  (test-assert (textual? "a"))
  (test-assert (not (text? 'a)))
  (test-assert (textual=? "abc" "abc"))
  (test-assert (textual<? "abc" "abd"))
  (test-assert (textual>? "b" "a"))
  (test-assert (textual<=? "a" "a")))

(test-group "selection"
  (test-equal 5 (textual-length "hello"))
  (test-equal #\e (textual-ref "hello" 1))
  (test-equal "ell" (subtext "hello" 1 4))
  (test-equal "ell" (subtextual "hello" 1 4)))

(test-group "construction"
  (test-equal "abc" (textual-append "a" "b" "c"))
  (test-equal "abcd" (text #\a "bc" #\d))
  (test-equal "a,b" (textual-join '("a" "b") ","))
  (test-equal "ababa" (textual-replicate "ab" 0 5))
  (test-equal "ab" (textual-concatenate '("a" "b")))
  (test-equal "abc" (text-tabulate (lambda (i) (integer->char (+ i 97))) 3))
  (test-equal "cba" (text-unfold (lambda (n) (= n 0)) (lambda (n) (integer->char (+ n 96))) (lambda (n) (- n 1)) 3)))

(test-group "iteration"
  (test-equal "ABC" (textual-map char-upcase "abc"))
  (test-equal 4 (textual-fold (lambda (ch n) (+ n 1)) 0 "abcd"))
  (test-equal "he" (textual-take "hello" 2))
  (test-equal "llo" (textual-drop "hello" 2))
  (test-equal "lo" (textual-take-right "hello" 2))
  (test-equal "hel" (textual-drop-right "hello" 2)))

(test-group "searching"
  (test-equal 2 (textual-contains "hello" "ll"))
  (test-assert (not (textual-contains "hello" "z")))
  (test-equal 2 (textual-index "hello" (lambda (c) (char=? c #\l))))
  (test-equal 3 (textual-index-right "hello" (lambda (c) (char=? c #\l)))))

(test-group "conversion"
  (test-equal "x" (textual->string (string->text "x"))))

(test-end "srfi 135")
