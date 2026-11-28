;;; Cases from the SRFI 258 text and the old smoke test, in SRFI 64 form.
(import (rnrs) (srfi 64) (srfi 258))

(test-begin "srfi 258")

(define s1 (string->uninterned-symbol "g1"))
(define s2 (string->uninterned-symbol "g1"))

(test-group "string->uninterned-symbol"
  (test-assert (symbol? s1))
  (test-assert (symbol? s2))
  (test-equal #f (symbol=? s1 s2))
  (test-equal #t (symbol=? s1 s1))
  (test-equal #f (symbol-interned? s1))
  (test-equal #f (symbol-interned? s2))
  (test-equal #t (symbol-interned? 'g1))
  (test-equal #f (eq? s1 'g1)))

(test-group "generate-uninterned-symbol"
  (let ((g1 (generate-uninterned-symbol))
        (g2 (generate-uninterned-symbol)))
    (test-assert (symbol? g1))
    (test-equal #f (symbol=? g1 g2))
    (test-equal #f (symbol-interned? g1)))
  (let ((g (generate-uninterned-symbol "pre")))
    (test-equal #f (symbol-interned? g))
    (test-equal #f (symbol-interned? (generate-uninterned-symbol 'sym)))))

(test-group "errors"
  (test-error (symbol-interned? "not a symbol")))

(test-end "srfi 258")
