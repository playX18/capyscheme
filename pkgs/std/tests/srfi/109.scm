;;; Tests for SRFI 109. Ported from the old smoke test; each case is one test-equal.
(import (rnrs) (srfi 64) (srfi 109) (rnrs eval) (scheme repl))

(define (check name got want)
  (test-equal name want got))

(test-begin "srfi 109")

;; Smoke test for SRFI 109 (extended string quasi-literals).
;; Run: capy -L . -s test-109.scm
(define (read-form s)
  (extended-string-read (open-string-input-port s)))
(define (eval-form form)
  (eval form (environment '(rnrs) '(srfi 109))))
(define (lit s) (eval-form (read-form s)))

(check "plain" (lit "&{Hello}") "Hello")
(check "multiline" (lit "&{a\nb}") "a\nb")
(check "braces" (lit "&{f {x} g}") "f {x} g")
(check "char-ref" (lit "&{&#65;&#x42;}") "AB")
(check "entity" (lit "&{&lt;&gt;&amp;}") "<>&")
(check "r7rs-entity" (lit "&{&newline;&space;}") "\n ")
(check "initial-ignored" (lit "&{\n   &|hello}") "hello")
(check "line-join" (lit "&{abc&-\n  def}") "abc  def")
(check "comment" (lit "&{a&#| dropped |#b}") "ab")
(check "enclosed" (lit "&{Hello &[\"world\"]!}") "Hello world!")
(check "enclosed-paren"
       (eval-form (read-form "&{n=&[(+ 1 2)]!}"))
       "n=3!")
(check "datum-shape"
       (read-form "&{Hi &[x]!}")
       '($string$ "Hi " $<<$ x $>>$ "!"))
(check "entity-shape"
       (read-form "&{&lt;}")
       '($string$ $entity$:lt))
(check "enclosed-vector-shape"
       (read-form "&{&[#(1 2)]}")
       '($string$ $<<$ #(1 2) $>>$))
(check "$string$-direct" ($string$ "a" 1 #\b 'sym #t) "a1bsym#t")
(check "user-entity"
       (eval '(let (($entity$:crnl "\r\n"))
                     ($string$ $entity$:crnl))
              (environment '(rnrs) '(srfi 109)))
       "\r\n")

(newline)

(test-end "srfi 109")
