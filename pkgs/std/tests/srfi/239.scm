;;; Adapted from the old smoke test for SRFI 239, with the SRFI text's cases.
(import (rnrs) (srfi 64) (srfi 239))

(test-begin "srfi 239")

(define (type-of obj)
  (list-case obj
    [(_ . _) 'pair]
    [() 'null]
    [_ 'atom]))

(test-group "classification"
  (test-equal 'pair (type-of '(1 . 2)))
  (test-equal 'pair (type-of '(1 2)))
  (test-equal 'null (type-of '()))
  (test-equal 'atom (type-of 42))
  (test-equal 'atom (type-of "s")))

(define (my-car x)
  (list-case x [(h . t) h] [() 'empty] [_ 'atom]))

(test-group "clauses"
  (test-equal 1 (my-car '(1 2 3)))
  (test-equal '(2 3) (list-case '(1 2 3) [(h . t) t]))
  (test-equal 'empty (my-car '()))
  (test-equal 'atom (my-car 7))
  (test-equal 'yes (list-case '(1 . 2) [(_ . _) 'yes]))
  (test-equal '(1 2) (list-case '(1 2) [v v])))

(test-group "named variables"
  (test-equal '(1 . 2) (list-case '(1 . 2) [(a . d) (cons a d)]))
  (test-equal 'x (list-case 'x [(a . d) 'pair] [v v])))

(test-group "no matching clause"
  (test-error (list-case '(1 . 2) [() 'no])))

(test-end "srfi 239")
