;;; Adapted from the SRFI 5 smoke test (old Capy port), with cases from the SRFI document.
(import (except (rnrs) let)
  (srfi 64)
  (srfi 5))

(test-begin "srfi 5")

(test-group "plain let"
  (test-equal 3 (let ((a 1) (b 2)) (+ a b)))
  (test-equal 42 (let () 42))
  (test-equal '(2 1) (let ((x 1) (y 2)) (list y x))))

(test-group "named let"
  (test-equal 120
    (let loop ((n 5) (a 1)) (if (= n 0) a (loop (- n 1) (* a n)))))
  (test-equal 55
    (let (fib (n 10) (i 0) (f0 0) (f1 1))
      (if (= i n) f0 (fib n (+ i 1) f1 (+ f0 f1))))))

(test-group "rest arguments"
  (test-equal '(p (1 2 3)) (let ((port 'p) . (x 1 2 3)) (list port x)))
  (test-equal '(p done)
    (let blast ((port 'p) . (x 1 2 3))
      (if (null? x) (list port 'done) (apply blast port (cdr x)))))
  (test-equal '(p done)
    (let (blast (port 'p) . (x 1 2))
      (if (null? x) (list port 'done) (apply blast port (cdr x)))))
  (test-equal '(() ())
    (let ((a 1) . (rest)) (list (cdr (list a)) rest))))

(test-end "srfi 5")
