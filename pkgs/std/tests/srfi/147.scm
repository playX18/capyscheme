;;; SRFI 147 tests: custom transformer specs that are macro uses.
(import (rnrs) (srfi 64) (srfi 147))

(test-begin "srfi 147")

(define-syntax my-syntax-rules
  (syntax-rules ()
    ((_ lits (pat . tmpls) ...) (syntax-rules lits (pat (begin . tmpls)) ...))))

(define-syntax define-two
  (my-syntax-rules ()
    ((_ a b) (begin (define a 1) (define b 2)))))

(test-group "define-syntax with macro-use transformer"
  (test-equal '(1 2)
    (let ()
      (define-two x y)
      (list x y))))

(test-group "let-syntax"
  (test-equal 'ok
    (let-syntax ((m (my-syntax-rules () ((_ a) (quote a)))))
      (m ok))))

(test-group "letrec-syntax"
  (test-equal 18
    (letrec-syntax ((fact (syntax-rules () ((_ n) (* n 3))))
                    (twice (my-syntax-rules () ((_ e) (fact (fact e))))))
      (twice 2))))

(test-end "srfi 147")
