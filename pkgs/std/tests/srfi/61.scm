;;; Ported from the old SRFI 61 smoke test.
(import (except (rnrs) cond) (srfi 64) (srfi 61))

(test-begin "srfi 61")

(test-group "classic clauses"
  (test-equal 'yes (cond (#f 'no) (else 'yes)))
  (test-equal 42 (cond (42) (else 'no)))
  (test-equal 43 (cond (42 => (lambda (x) (+ x 1))) (else 'no)))
  (test-equal 'big (cond ((> 3 2) 'big) (else 'small))))

(test-group "generator clauses"
  (test-equal 'found
    (cond ((values #t 'found) (lambda (p v) p)
           => (lambda (p v) (if p v 'miss)))
          (else 'none)))
  (test-equal 'none
    (cond ((values #f 'x) (lambda (p v) p)
           => (lambda (p v) 'hit))
          (else 'none)))
  (test-equal '(1 2 3)
    (cond ((values 1 2 3) (lambda (a b c) (= (+ a b c) 6))
           => (lambda (a b c) (list a b c)))
          (else 'no)))
  (test-equal 'second
    (cond ((values #f) (lambda (x) x) => (lambda (x) 'first))
          ((values #t) (lambda (x) x) => (lambda (x) 'second))
          (else 'none))))

(test-end "srfi 61")
