;;; Cases from the SRFI 260 text and the old smoke test, in SRFI 64 form.
(import (rnrs) (srfi 64) (srfi 260))

(test-begin "srfi 260")

(test-group "fresh symbols"
  (let ([s (generate-symbol)])
    (test-equal #t (symbol=? s s)))
  (let ([s1 (generate-symbol)] [s2 (generate-symbol)])
    (test-equal #f (symbol=? s1 s2))))

(test-group "pretty names"
  (let ([s1 (generate-symbol "g1")] [s2 (generate-symbol "g1")])
    (test-equal #f (symbol=? s1 s2)))
  (let ([s1 (generate-symbol "g1")])
    (test-equal #f (symbol=? s1 'g1))
    (test-equal #f (string=? (symbol->string s1) "g1"))
    (test-equal #t (symbol=? s1 s1))))

(test-group "write/read invariance"
  (let ([s (generate-symbol)])
    (test-equal #t (symbol=? (string->symbol (symbol->string s)) s))))

(test-group "errors"
  (test-error (generate-symbol 'not-a-string)))

(test-end "srfi 260")
