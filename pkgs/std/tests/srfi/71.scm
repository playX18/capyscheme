;;; Ported from the SRFI 71 smoke test, with cases from the SRFI document.
(import (except (scheme base) let let* letrec let-values let*-values)
        (srfi 64)
        (srfi 71))

(test-begin "srfi 71")

(test-group "single-valued bindings"
  (test-equal 3 (let ((x 1) (y 2)) (+ x y)))
  (test-equal 3 (let* ((x 1) (y (+ x 1))) (+ x y)))
  (test-equal 6 (letrec ((f (lambda (n) (if (= n 0) 1 (* n (f (- n 1)))))))
                  (f 3)))
  (test-equal 14 (let loop ((i 0) (a 0)) (if (= i 4) a (loop (+ i 1) (+ a i 2))))))

(test-group "multiple values per binding"
  (test-equal '(1 2) (let (((a b) (values 1 2))) (list a b)))
  (test-equal '(1 2 3) (let ((x 1) ((b c) (values 2 3))) (list x b c)))
  (test-equal '(1 2 3) (let* ((x 1) ((b c) (values (+ x 1) (+ x 2)))) (list x b c)))
  (test-equal '(1 (2 3)) (let (((a . r) (values 1 2 3))) (list a r)))
  (test-equal '(4 (5 6)) (let* ((x 4) ((a . r) (values x 5 6))) (list a r))))

(test-group "simultaneous and sequential"
  ;; inits of let see the outer x (99), not the new one
  (test-equal '(1 99 2) (let ((x 99)) (let ((x 1) ((y z) (values x 2))) (list x y z))))
  ;; inits of let* see the earlier bindings
  (test-equal '(1 1 2) (let* ((x 1) ((y z) (values x 2))) (list x y z))))

(test-group "letrec"
  (test-equal 7 (letrec (((a b) (values 3 4))
                         (c (+ a b)))
                  c))
  (test-equal '(1 (2)) (letrec (((a . r) (values 1 2)))
                         (list a r))))

(test-group "let-values and let*-values"
  (test-equal '(1 2) (let-values (((a b) (values 1 2))) (list a b)))
  (test-equal '(1 2 3) (let-values ((all (values 1 2 3))) all))
  (test-equal '(1 (2 3)) (let-values (((a . r) (values 1 2 3))) (list a r)))
  (test-equal '(1 3) (let*-values (((a b) (values 1 2)) ((c) (+ a b))) (list a c)))
  (test-equal '(9 1 (8))
              (let*-values ((all (values 1 2 3)) ((a . r) (values 9 8)))
                (list a (car all) r))))

(test-group "values->list and values->vector"
  (test-equal '(1 2 3) (values->list (values 1 2 3)))
  (test-equal '#(1 2) (values->vector (values 1 2)))
  (test-equal '(7) (values->list 7)))

(test-group "arity"
  (test-error "single value required" #t (let ((x (values 1 2))) x))
  (test-error "too many values" #t (let (((a b) (values 1 2 3))) (list a b))))

(test-end "srfi 71")
