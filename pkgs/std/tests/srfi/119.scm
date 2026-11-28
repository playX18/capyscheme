;;; Tests for SRFI 119 (wisp), adapted from the smoke test of the old port, with the examples of the SRFI document.
(import (rnrs) (srfi 64) (srfi 119) (only (scheme base) open-input-string))

(test-begin "srfi 119")
(define (check name got want) (test-equal name want got))
(define (rd s) (wisp-read (open-input-string s)))
;; factorial from the spec abstract (underscore form)
(let ((p (open-input-string
          "define : factorial n\n__ if : zero? n\n____ . 1\n____ * n : factorial (- n 1)\ndisplay : factorial 5\nnewline\n")))
  (check "factorial"
          (wisp-read p)
          '(define (factorial n)
             (if (zero? n) 1 (* n (factorial (- n 1))))))
  (check "factorial-2" (wisp-read p) '(display (factorial 5)))
  (check "factorial-3" (wisp-read p) '(newline))
  (check "factorial-eof" (eof-object? (wisp-read p)) #t))

;; spec 1/4: procedure calls
(let ((p (open-input-string "display\n  + 3 4 5\nnewline\n")))
  (check "calls-1" (wisp-read p) '(display (+ 3 4 5)))
  (check "calls-2" (wisp-read p) '(newline)))

;; spec 2/4: dot continues the argument list
(check "dot"
        (rd "+ 5\n  * 4 3\n  . 2 1\n")
        '(+ 5 (* 4 3) 2 1))

;; spec 3/4: colon for double parens
(check "double"
        (rd "let\n  : x 1\n    y 2\n    z 3\n  body\n")
        '(let ((x 1) (y 2) (z 3)) (body)))

;; spec 4/4: underscores survive whitespace loss
(check "underscores"
        (rd "let\n_ : x 1\n__ y 2\n__ z 3\n_ body\n")
        '(let ((x 1) (y 2) (z 3)) (body)))

;; spec: prefixed line
(check "quote-prefix" (rd "' \"Hello World!\"\n") '(quote ("Hello World!")))

;; spec: lone colon opens a paren for the block
(check "colon-alone"
        (rd "let\n  :\n    msg \"Hello World!\"\n  display msg\n")
        '(let ((msg "Hello World!")) (display msg)))

;; spec: inline colon closed at end of line, block inside
(check "inline-colon"
        (rd "define : hello who\n  display\n    string-append \"Hello \" who \"!\"\n")
        '(define (hello who) (display (string-append "Hello " who "!"))))

;; spec: colon last on line is an empty pair of parens
(check "colon-last"
        (rd "f :\n  a\n")
        '(f () (a)))

;; spec: doublelet short form
(check "doublelet"
        (rd "doublelet\n  : foo bar\n  : bla foo\n")
        '(doublelet ((foo bar)) ((bla foo))))

;; escaped colon stays literal
(check "escaped-colon" (rd "f \\: a\n") '(f : a))

;; singleton lines still wrap in parens
(check "singleton" (rd "newline\n") '(newline))

;; comments and blank lines
(check "comments"
        (rd "; top\ndisplay 1 ; trailing\n  #| block |# + 2 3\n")
        '(display 1 (+ 2 3)))

;; nested continuations and inline s-expressions
(check "nested"
        (rd "outer a\n  middle b\n    . c d\n  tail e\n")
        '(outer a (middle b c d) (tail e)))

(test-end "srfi 119")
