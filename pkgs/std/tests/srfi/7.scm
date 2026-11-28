;;; Tests for SRFI 7 (program). Adapted from the old smoke test, with cases for each clause.
(import (rnrs) (srfi 64) (srfi 7))

(test-begin "srfi 7")

(program
  (requires r7rs)
  (files "../../src/srfi/7/aux.scm")
  (code (define doubled (+ srfi7-aux-value srfi7-aux-value)))
  (feature-cond (r7rs (define which 'r7rs))
                (else (define which 'other))))

(test-group "clauses"
  (test-equal "files clause" 41 srfi7-aux-value)
  (test-equal "code clause" 82 doubled)
  (test-equal "feature-cond" 'r7rs which))

(test-group "requires with several features"
  (program
    (requires r7rs r6rs)
    (code (define both 'ok)))
  (test-equal 'ok both))

(test-group "empty program"
  (program (code))
  (test-assert #t))

(test-group "feature-cond else"
  (program
    (feature-cond (no-such-feature-xyz (define chosen 'bad))
                  (else (define chosen 'else))))
  (test-equal 'else chosen))

(test-end "srfi 7")
