;;; Tests for SRFI 49 (indentation-sensitive syntax), from the examples in the SRFI summary.
(import (rnrs) (srfi 64) (srfi 49))

(define (rd s) (indented-read (open-string-input-port s)))

(test-begin "srfi 49")

(test-group "indentation"
  (test-equal '((define (fac x) (if (= x 0) 1 (* x (fac (- x 1))))))
    (rd "define\n fac x\n if\n  = x 0\n  1\n  * x\n    fac\n     - x 1\n"))
  (test-equal '(a b) (rd "a\nb\n"))
  (test-equal '((f x y)) (rd "f x y\n"))
  (test-equal '((g (h 1))) (rd "g\n h 1\n")))

(test-group "group"
  (test-equal '((let ((foo (+ 1 2)) (bar (+ 3 4))) (+ foo bar)))
    (rd "let\n group\n  foo\n   + 1 2\n  bar\n   + 3 4\n + foo bar\n")))

(test-group "blank and comment lines"
  (test-equal '(x y) (rd "; comment\n\nx\n\n   ; more\ny\n")))

(test-end "srfi 49")
