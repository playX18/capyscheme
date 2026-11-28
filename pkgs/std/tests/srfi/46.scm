;;; Tests for the SRFI 46 syntax-rules extensions: custom ellipsis and tail patterns.
(import (rnrs) (srfi 64) (srfi 46))

(test-begin "srfi 46")

(define-syntax fake-begin
  (syntax-rules ()
    ((fake-begin ?body ... ?tail)
     (let* ((ignored ?body) ...) ?tail))))

(define-syntax foo
  (syntax-rules ()
    ((foo ?x ?y ... ?z)
     (list ?x (list ?y ...) ?z))))

(test-group "tail patterns"
  (test-equal 3 (fake-begin 1 2 3))
  (test-equal '(1 (2 3 4) 5) (foo 1 2 3 4 5))
  (test-equal '(1 () 2) (foo 1 2)))

(test-group "custom ellipsis"
  (test-equal '(1 2 3)
    (let-syntax ((k (syntax-rules ::: ()
                      ((k ?x :::) '(?x :::)))))
      (k 1 2 3))))

(test-end "srfi 46")
