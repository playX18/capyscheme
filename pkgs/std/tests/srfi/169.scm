;;; Adapted from the old SRFI 169 smoke test, with more cases from the SRFI grammar.
(import (scheme base) (srfi 64) (srfi 169))

(define (read-from-string s)
  (parameterize ((current-input-port (open-input-string s)))
    (read-number)))

(define (read-fails? s)
  (guard (e (#t #t))
    (read-from-string s)
    #f))

(test-begin "srfi 169")

(test-group "digits and underscores"
  (test-equal 1000 (read-from-string "1_000"))
  (test-equal 1000000 (read-from-string "1_000_000"))
  (test-equal 42 (read-from-string "42"))
  (test-equal 1000.5 (read-from-string "1_000.5"))
  (test-equal 10000000000 (read-from-string "1e1_0"))
  (test-equal -10 (read-from-string "-1_0"))
  (test-equal 1/2 (read-from-string "1/2"))
  (test-equal 10 (read-from-string "#e1_0")))

(test-group "radix prefixes"
  (test-equal 65535 (read-from-string "#xff_ff"))
  (test-equal 165 (read-from-string "#b1010_0101"))
  (test-equal 8 (read-from-string "#o1_0")))

(test-group "malformed input"
  (test-assert (read-fails? ""))
  (test-assert (read-fails? "1__0"))
  (test-assert (read-fails? "_1"))
  (test-assert (read-fails? "1_"))
  (test-assert (read-fails? "1 2")))

(test-end "srfi 169")
