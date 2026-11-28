;;; Tests for SRFI 110. Ported from the old smoke test; each case is one test-equal.
(import (rnrs) (srfi 64) (srfi 110))

(define (check name got want)
  (test-equal name want got))

(test-begin "srfi 110")

(define (rd s)
  (sweet-read (open-string-input-port s)))

;; Smoke test for SRFI 110 (sweet-expressions).
;; Run: capy -L . -s test-110.scm
(check "fibfast"
        (rd "define fibfast(n)\n  if {n < 2}\n    n\n    fibup n 2 1 0\n")
        '(define (fibfast n) (if (< n 2) n (fibup n 2 1 0))))
(check "singleton" (rd "newline\n") 'newline)
(check "simple-call" (rd "fibup n 2 1 0\n") '(fibup n 2 1 0))
(check "neoteric" (rd "fibfast(5)\n") '(fibfast 5))
(check "infix" (rd "{n < 2}\n") '(< n 2))
(check "group"
        (rd "my-func arg\n  \\\\\n    variable1 my(value1)\n    variable2 my(value2)\n  last1\n")
        '(my-func arg ((variable1 (my value1)) (variable2 (my value2))) last1))
(check "group-1"
        (rd "my-func arg\n  \\\\\n    item1\n    item2\n  last1\n")
        '(my-func arg (item1 item2) last1))
(check "split"
        (rd "foo\n  bar \\\\ x y\n")
        '(foo bar x y))
(check "sublist"
        (rd "first $ second $ third(4)\n")
        '(first (second (third 4))))
(check "sublist-1"
        (rd "run $ grep pattern\n")
        '(run grep pattern))
(check "sublist-2"
        (rd "a $ b c\n")
        '(a b c))
(check "collect"
        (rd "f <* a b *> c\n")
        '(f (a b) c))
(check "quote-prefix" (rd "' a b\n") '(quote (a b)))
(check "quote-1" (rd "'a\n") '(quote a))
(check "directive"
        (rd "#!sweet\ndefine f(x)\n  + x 1\n")
        '(define (f x) (+ x 1)))
(check "comments"
        (rd "; leading\nfoo ; trailing\n  #| block |# bar\n")
        '(foo bar))
(check "blank-lines" (rd "\n\nsolo\n\n") 'solo)
(check "join"
        (rd "mylist (a b\n  c)\n")
        '(mylist (a b c)))
(check "string-paren" (rd "display \"a)b\"\n") '(display "a)b"))
(check "char" (rd "write #\\( \n") '(write #\())
(check "datum-comment" (rd "f #;gone a\n") '(f a))
(check "bracket" (rd "h[0]\n") '($bracket-apply$ h 0))
(check "square-list" (rd "[a b]\n") '(a b))

(let ((p (open-string-input-port "define f(x)\n  + x 1\ndisplay 99\n")))
  (check "seq-1" (sweet-read p) '(define (f x) (+ x 1)))
  (check "seq-2" (sweet-read p) '(display 99))
  (check "seq-eof" (eof-object? (sweet-read p)) #t))

(test-end "srfi 110")
