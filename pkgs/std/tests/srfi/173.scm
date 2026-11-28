;;; Adapted from the SRFI 173 smoke tests, with cases for each procedure.
(import (rnrs) (srfi 64) (srfi 173))

(test-begin "srfi 173")

(define log '())
(define (rec . args) (set! log (cons args log)))
(define (rec1 x) (set! log (cons (list 'one x) log)))

(test-group "construction"
  (test-assert (hook? (make-hook 1)))
  (test-assert (not (hook? 42)))
  (test-assert (not (hook? '())))
  (test-equal '() (hook->list (make-hook 0)))
  (test-equal 2 (length (hook->list (list->hook 1 (list rec1 display)))))
  (test-error (make-hook -1))
  (test-error (make-hook 1.5))
  (test-error (make-hook 'a)))

(test-group "adding and deleting"
  (let ([h (make-hook 1)])
    (hook-add! h rec1)
    (hook-add! h display)
    (test-equal (list rec1 display) (hook->list h))
    (hook-delete! h rec1)
    (test-equal (list display) (hook->list h))
    (hook-delete! h rec1)
    (test-equal (list display) (hook->list h))
    (test-error (hook-add! h 'not-a-procedure))
    (test-error (hook-add! 'not-a-hook rec1))))

(test-group "running"
  (set! log '())
  (let ([h (make-hook 2)])
    (hook-add! h rec)
    (hook-add! h rec)
    (hook-run h 'a 'b)
    (test-equal '((a b) (a b)) log)
    (test-error (hook-run h 'only-one))
    (test-error (hook-run h 'a 'b 'c))))

(test-group "list->hook and reset"
  (set! log '())
  (let ([h (list->hook 1 (list rec1))])
    (hook-run h 'b)
    (test-equal '((one b)) log)
    (list->hook! h (list rec1 rec1))
    (set! log '())
    (hook-run h 'c)
    (test-equal '((one c) (one c)) log)
    (hook-reset! h)
    (test-equal '() (hook->list h))
    (set! log '())
    (hook-run h 'd)
    (test-equal '() log)))

(test-group "zero arity"
  (set! log '())
  (let ([h (make-hook 0)])
    (hook-add! h (lambda () (set! log (cons 'called log))))
    (hook-run h)
    (test-equal '(called) log)))

(test-end "srfi 173")
