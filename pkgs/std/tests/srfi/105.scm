;;; Tests for SRFI 105 (curly-infix and neoteric expressions). Ported from the old smoke test.
(import (rnrs) (srfi 64) (srfi 105))

(define (rd s)
  (curly-infix-read (open-string-input-port s)))

(test-begin "srfi 105")

(test-group "curly infix"
  (test-equal '(<= n 5) (rd "{n <= 5}"))
  (test-equal '(* 4 5 6) (rd "{4 * 5 * 6}"))
  (test-equal '() (rd "{}"))
  (test-equal 5 (rd "{5}"))
  (test-equal '(- x) (rd "{- x}"))
  (test-equal '(f x) (rd "{f x}"))
  (test-equal '($nfx$ q + r * s) (rd "{q + r * s}"))
  (test-equal '($nfx$ q + r . s) (rd "{q + r . s}"))
  (test-equal '(+ 1 2) (rd "(+ 1 2)")))

(test-group "neoteric application"
  (test-equal '(cos x) (rd "cos(x)"))
  (test-equal '(f a b) (rd "f(a b)"))
  (test-equal '(exit) (rd "exit()"))
  (test-equal '(f (- n 1)) (rd "f{n - 1}"))
  (test-equal '(f) (rd "f{}"))
  (test-equal '($bracket-apply$ a 3) (rd "a[3]"))
  (test-equal '((f x) y) (rd "f{x}(y)"))
  (test-equal 'f (rd "f (x)")))

(test-group "nesting and vectors"
  (test-equal '(a (+ b c)) (rd "(a {b + c})"))
  (test-equal '#((+ a b)) (rd "#({a + b})"))
  (test-equal '(a . b) (rd "(a . b)"))
  (test-equal '(read . options) (rd "read(. options)")))

(test-group "reading in sequence"
  (let ([p (open-string-input-port "{1 + 2} {3 * 4}")])
    (test-equal '(+ 1 2) (curly-infix-read p))
    (test-equal '(* 3 4) (curly-infix-read p))))

(test-group "errors"
  (test-error (rd "{a + b"))
  (test-error (rd "(a . )")))

(test-end "srfi 105")
