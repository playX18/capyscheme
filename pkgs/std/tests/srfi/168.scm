;;; Tests for SRFI 168 (generic tuple store), adapted from the old port's smoke tests.
(import (scheme base) (srfi 64) (srfi 167) (srfi 168) (srfi 173))

(define engine (make-default-engine))
(define db (engine-open engine #f))
(define store (nstore engine '(0) '(a b c)))
(define (var name) (nstore-var name))

(define (txn-do proc)
  (engine-in-transaction engine db proc))

;; All values of a generator, in order.
(define (collect gen)
  (let loop ((acc '()))
    (let ((v (gen)))
      (if (eof-object? v) (reverse acc) (loop (cons v acc))))))

(test-begin "srfi 168")

(txn-do (lambda (txn)
          (nstore-add! txn store '(1 2 3))
          (nstore-add! txn store '(1 4 5))
          (nstore-add! txn store '(9 2 3))))

(test-group "membership"
  (test-assert (txn-do (lambda (txn) (nstore-ask? txn store '(1 2 3)))))
  (test-assert (not (txn-do (lambda (txn) (nstore-ask? txn store '(7 7 7)))))))

(test-group "queries"
  (test-equal '(2 4)
    (txn-do (lambda (txn)
              (map (lambda (b) (hashmap-ref b 'x))
                   (collect (nstore-from txn store (list 1 (var 'x) (var 'y))))))))
  (test-equal 3
    (txn-do (lambda (txn)
              (length (collect (nstore-from txn store (list (var 'a) (var 'b) (var 'c)))))))))

(test-group "bindings"
  (test-equal '(2 3)
    (txn-do (lambda (txn)
              (let ((b (car (collect (nstore-from txn store (list 1 (var 'x) (var 'y)))))))
                (list (hashmap-ref/default b 'x #f) (hashmap-ref/default b 'y #f)))))))

(test-group "deleting"
  (txn-do (lambda (txn) (nstore-delete! txn store '(1 4 5))))
  (test-assert (not (txn-do (lambda (txn) (nstore-ask? txn store '(1 4 5)))))))

(test-group "hooks"
  (define log '())
  (hook-add! (nstore-hook-on-add store) (lambda (s items) (set! log (cons (list 'add items) log))))
  (hook-add! (nstore-hook-on-delete store) (lambda (s items) (set! log (cons (list 'del items) log))))
  (txn-do (lambda (txn) (nstore-add! txn store '(7 7 7))))
  (txn-do (lambda (txn) (nstore-delete! txn store '(7 7 7))))
  (test-equal '((del (7 7 7)) (add (7 7 7))) log))

(test-group "query macro"
  (test-equal 6 (nstore-query 1 (lambda (x) (+ x 2)) (lambda (x) (* x 2)))))

(test-end "srfi 168")
