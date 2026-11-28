;;; Adapted from the old SRFI 165 smoke test, with extra cases for the ask, local and
;;; forked operations.
(import (scheme base) (srfi 64) (srfi 165))

(test-begin "srfi 165")

(define v1 (make-computation-environment-variable 'v1 10 #f))
(define v2 (make-computation-environment-variable 'v2 20 #f))
(define e0 (make-computation-environment))

(test-group "environment variables"
  (test-equal 10 (computation-environment-ref e0 v1))
  (define e1 (computation-environment-update e0 v1 11 v2 22))
  (test-equal 11 (computation-environment-ref e1 v1))
  (test-equal 22 (computation-environment-ref e1 v2))
  (test-equal 10 (computation-environment-ref e0 v1))
  (computation-environment-update! e0 v1 111)
  (test-equal 111 (computation-environment-ref e0 v1))
  (define e2 (computation-environment-copy e1))
  (test-equal 22 (computation-environment-ref e2 v2))
  (computation-environment-update! e2 v2 222)
  (test-equal 22 (computation-environment-ref e1 v2))
  (test-equal 222 (computation-environment-ref e2 v2)))

(test-group "pure, run, each, bind, sequence"
  (test-equal 1 (computation-run (computation-pure 1)))
  (test-equal '(1 2) (call-with-values (lambda () (computation-run (computation-pure 1 2))) list))
  (test-equal 2 (computation-run (computation-each (computation-pure 1) (computation-pure 2))))
  (test-equal 2 (computation-run (computation-each-in-list
                                  (list (computation-pure 1) (computation-pure 2)))))
  (test-equal 4 (computation-run (computation-bind (computation-pure 3)
                                                   (lambda (x) (computation-pure (+ x 1))))))
  (test-equal '(1 2) (computation-run
                      (computation-sequence (list (computation-pure 1) (computation-pure 2)))))
  (test-equal '() (computation-run (computation-sequence '()))))

(test-group "ask, local and with"
  (test-equal 42
    (computation-run
     (computation-with ((v1 42))
       (computation-bind (computation-ask)
         (lambda (env) (computation-pure (computation-environment-ref env v1)))))))
  (test-equal 2
    (computation-run
     (computation-with ((v1 1))
       (computation-local (lambda (env) (computation-environment-update env v1 2))
         (computation-bind (computation-ask)
           (lambda (env) (computation-pure (computation-environment-ref env v1))))))))
  (test-equal 1
    (computation-run
     (computation-with ((v1 1))
       (computation-bind (computation-ask)
         (lambda (env)
           (computation-local (lambda (env) (computation-environment-update env v1 5))
             (computation-pure (computation-environment-ref env v1)))))))))

(test-group "computation-fn"
  (test-equal 11
    (computation-run
     (computation-with ((v1 10))
       (computation-fn ((x v1)) (computation-pure (+ x 1))))))
  (test-equal 6
    (computation-run
     (computation-with ((v2 5))
       (computation-fn (v2) (computation-pure (+ v2 1)))))))

(test-group "with! and forked"
  (test-equal 99
    (computation-run
     (computation-bind (computation-with! (v1 99))
       (lambda (_)
         (computation-bind (computation-ask)
           (lambda (env) (computation-pure (computation-environment-ref env v1))))))))
  (test-equal 1
    (computation-run
     (computation-with ((v1 1))
       (computation-forked
        (computation-with! (v1 2))
        (computation-bind (computation-ask)
          (lambda (e) (computation-pure (computation-environment-ref e v1))))))))
  (test-equal 8
    (computation-run
     (computation-bind/forked (computation-pure 7)
                              (lambda (x) (computation-pure (+ x 1)))))))

(test-group "default computation and types"
  (test-equal 42
    (computation-run
     (computation-with ((default-computation (lambda (x) (computation-pure (* x 2)))))
       21)))
  (define-computation-type my-env my-run (count 0))
  (test-equal 5
    (my-run
     (computation-with ((count 5))
       (computation-bind (computation-ask)
         (lambda (e) (computation-pure (computation-environment-ref e count))))))))

(test-end "srfi 165")
