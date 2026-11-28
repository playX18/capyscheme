;;; Tests for SRFI 127 (lazy sequences), with the examples of the SRFI document.
(import (rnrs) (srfi 64) (srfi 127))

(define (counter)
  (let ([n 0])
    (lambda ()
      (set! n (+ n 1))
      (if (> n 5) (eof-object) n))))

(test-begin "srfi 127")

(define naturals (generator->lseq (counter)))

(test-group "basics"
  (test-assert (lseq? '()))
  (test-assert (lseq? naturals))
  (test-assert (not (lseq? 5)))
  (test-equal 1 (lseq-car naturals))
  (test-equal 1 (lseq-first naturals))
  (test-equal 2 (lseq-car (lseq-cdr naturals)))
  (test-equal 2 (lseq-car (lseq-rest naturals)))
  (test-equal '(1 2 3 4 5) (lseq-realize naturals))
  (test-equal 5 (lseq-length naturals))
  (test-equal 5 (lseq-ref naturals 4))
  (test-equal '(1 2 3) (lseq->list (lseq-take naturals 3)))
  (test-equal '(3 4 5) (lseq->list (lseq-drop naturals 2))))

(test-group "generators"
  (let ([g (lseq->generator (list->lseq '(7 8)))])
    (test-equal 7 (g))
    (test-equal 8 (g))
    (test-assert (eof-object? (g))))
  (test-equal '() (lseq-realize (generator->lseq (lambda () (eof-object))))))

(test-group "transformers"
  (test-equal '(10 20) (lseq->list (lseq-take (lseq-map (lambda (x) (* x 10)) naturals) 2)))
  (test-equal '(1 3 5) (lseq->list (lseq-take (lseq-filter odd? naturals) 3)))
  (test-equal '(2 4) (lseq->list (lseq-take (lseq-remove odd? naturals) 2)))
  (test-equal '(1 2) (lseq->list (lseq-take-while (lambda (x) (< x 3)) naturals)))
  (test-equal '(3 4 5) (lseq->list (lseq-drop-while (lambda (x) (< x 3)) naturals)))
  (test-equal '(1 2 3) (lseq->list (lseq-append (list->lseq '(1)) (list->lseq '(2 3)))))
  (test-equal '((1 1) (2 2)) (lseq->list (lseq-take (lseq-zip naturals naturals) 2)))
  (test-equal '((1 1) (2 2) (3 3) (4 4) (5 5)) (lseq-realize (lseq-zip naturals naturals)))
  (test-equal '(3 4 5) (lseq-realize (lseq-member 3 naturals)))
  (test-equal '(3 4 5) (lseq-realize (lseq-memq 3 naturals)))
  (test-equal '(3 4 5) (lseq-realize (lseq-memv 3 naturals)))
  (test-equal '(3 4 5) (lseq-realize (lseq-member 3.0 naturals =)))
  (let ([acc '()])
    (lseq-for-each (lambda (x) (set! acc (cons x acc))) (list->lseq '(1 2 3)))
    (test-equal '(3 2 1) acc)))

(test-group "searching"
  (test-equal 2 (lseq-find even? naturals))
  (test-equal #f (lseq-find (lambda (x) (> x 9)) naturals))
  (test-equal '(4 5) (lseq-realize (lseq-find-tail (lambda (x) (= x 4)) naturals)))
  (test-assert (lseq-any even? naturals))
  (test-assert (not (lseq-every even? naturals)))
  (test-equal 1 (lseq-index = (list->lseq '(1 2 4)) (list->lseq '(0 2 4))))
  (test-equal #f (lseq-index (lambda (x) (> x 9)) naturals)))

(test-group "equality"
  (test-assert (lseq=? equal? (list->lseq '(1 2)) (list->lseq '(1 2))))
  (test-assert (not (lseq=? equal? (list->lseq '(1 2)) (list->lseq '(1 3)))))
  (test-assert (lseq=? equal? '() '())))

(test-end "srfi 127")
