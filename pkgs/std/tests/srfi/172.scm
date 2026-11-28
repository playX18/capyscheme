;;; Tests for (srfi 172) and (srfi 172 functional). The old port's exhaustive eval probe
;;; is not repeated: this host resolves base names in every environment, so absence cannot
;;; be checked at runtime. The tests check that the exported names resolve and that the
;;; syntax keywords behave.
(import (scheme base) (scheme eval) (srfi 64) (srfi 172) (srfi 172 functional))

(define safe-env (environment '(srfi 172)))
(define func-env (environment '(srfi 172 functional)))

(define (evaluates? form env)
  (guard (e (#t #f)) (eval form env) #t))

(test-begin "srfi 172")

(test-group "syntax keywords in the safe subset"
  (test-equal 7 (eval '(cond (#t 7)) safe-env))
  (test-equal 19 (eval '(cond (else 19)) safe-env))
  (test-equal #t (eval '(cond (#t => (lambda (x) x))) safe-env))
  (test-equal 2 (eval '(case 1 ((1) 2)) safe-env))
  (test-equal 18 (eval '((case-lambda (() 18))) safe-env))
  (test-equal 2 (eval '(begin 1 2) safe-env))
  (test-equal #t (eval '(and) safe-env))
  (test-equal 10 (eval '(force (delay 10)) safe-env))
  (test-equal 11 (eval '(force (delay-force (delay 11))) safe-env))
  (test-equal 5 (eval '(do () (#t 5)) safe-env))
  (test-equal 13 (eval '(cond-expand (else 13)) safe-env))
  (test-equal 6 (eval '(let*-values (((a) (values 2)) ((b) (values 3))) (* a b)) safe-env))
  (test-equal '(a 2) (eval '`(a ,(+ 1 1)) safe-env))
  (test-equal '(a 9) (eval '`(a ,@'(9)) safe-env))
  (test-equal 7 (eval '(guard (e (#t 7)) (raise 'x)) safe-env)))

(test-group "syntax keywords in the functional subset"
  (test-equal 15 (eval '(unless #f 15) func-env))
  (test-equal 14 (eval '(when #t 14) func-env))
  (test-equal '(a 2) (eval '`(a ,(+ 1 1)) func-env)))

(test-group "procedures resolve in the safe subset"
  (for-each
   (lambda (name)
     (test-assert (symbol->string name) (evaluates? name safe-env)))
   '(- * / + < <= = > >= abs acos angle append apply asin assoc assq assv atan
     boolean? boolean=? bytevector bytevector-append bytevector-copy bytevector-length
     bytevector-u8-ref car cdr char->integer char-upcase close-port call/cc
     exact-integer-sqrt floor/ get-output-string list->vector make-parameter
     open-input-string open-output-string read-line read-string read-char string-copy!
     string-fill! string-set! vector-copy! vector-fill! vector-map vector-for-each
     with-exception-handler write-string zero?)))

(test-group "procedures resolve in the functional subset"
  (for-each
   (lambda (name)
     (test-assert (symbol->string name) (evaluates? name func-env)))
   '(- + car cdr cons vector-map vector-for-each vector-append string-map string-for-each
     list-copy list-tail exact-integer-sqrt floor/ truncate/ with-exception-handler
     get-output-string open-input-string open-output-string error-object-message)))

(test-group "functional subset evaluates pure code"
  (test-equal '#(2 4) (eval '(vector-map (lambda (x) (* 2 x)) #(1 2)) func-env))
  (test-equal "abc" (eval '(string-append "a" "bc") func-env))
  (test-equal '(3 1) (eval '(call-with-values (lambda () (exact-integer-sqrt 10)) list) func-env)))

(test-end "srfi 172")
