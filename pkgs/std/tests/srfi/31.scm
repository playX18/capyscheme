;;; Adapted from the SRFI 31 smoke test (old Capy port), with cases from the SRFI document.
(import (rnrs)
  (srfi 64)
  (srfi 31))

(test-begin "srfi 31")

(test-group "rec with a name and expression"
  (test-equal #t ((rec zero? (lambda (n) (if (= n 0) #t (zero? (- n 1))))) 3))
  (test-equal #t ((rec zero? (lambda (n) (if (= n 0) #t (zero? (- n 1))))) 0))
  (define fact10 ((rec fact (lambda (n) (if (= n 0) 1 (* n (fact (- n 1)))))) 10))
  (test-equal 3628800 fact10))

(test-group "rec with a procedure header"
  (define fib ((rec (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) 20))
  (test-equal 6765 fib)
  (test-assert (procedure? (rec (double x) (+ x x))))
  (test-equal 42 ((rec (double x) (+ x x)) 21)))

(test-group "rec with several body forms"
  (test-equal 0 ((rec (count-down n) (if (= n 0) 0 (count-down (- n 1)))) 3))
  (test-equal '(done) ((rec (f x) (define y x) (list y)) 'done)))

(test-end "srfi 31")
