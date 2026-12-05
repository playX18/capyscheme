;; The signature table of the checker agrees with the runtime: every name is bound to a procedure
;; that takes the numbers of arguments its signature says, since the checker reports an arity
;; error from the signature alone.
(import (rnrs) (rnrs eval) (srfi 64) (only (capy) procedure-arity-mask)
  (core types lattice) (core types syntax) (core types signatures))

(test-begin "types signatures")

(define env (environment '(rnrs) '(capy)))

(define (value-of name)
  (guard (c [#t #f]) (eval name env)))

(define (problem name)
  (let ([t (signature-lookup name)] [v (value-of name)])
    (cond
      [(not t) (list name 'does-not-parse)]
      [(not (procedure? v)) (list name 'is-not-a-procedure)]
      [(not (eqv? (procedure-arity-mask v) (signature-arity-mask t)))
        (list name 'arity (procedure-arity-mask v) (signature-arity-mask t))]
      [else #f])))

(test-equal "every signature describes its procedure" '()
  (filter values (map problem (signature-names))))

(test-assert "names are unique"
  (let loop ([names (signature-names)])
    (or (null? names) (and (not (memq (car names) (cdr names))) (loop (cdr names))))))

(test-assert "a user library is not the runtime" (not (signature-library-key? '(my lib))))
(test-assert "the runtime is" (signature-library-key? '(|#%capy|)))

(test-end "types signatures")
