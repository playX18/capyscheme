;;; SRFI 134 tests: the old port's smoke tests in SRFI 64 form, plus the operations the
;;; old tests left out.
(import (scheme base) (srfi 64) (srfi 134))

(test-begin "srfi 134")

(define dq (ideque 1 2 3))

(test-group "basics"
  (test-equal 3 (ideque-length dq))
  (test-equal 1 (ideque-front dq))
  (test-equal 3 (ideque-back dq))
  (test-assert (ideque-empty? (ideque)))
  (test-assert (not (ideque-empty? dq)))
  (test-assert (ideque? dq))
  (test-assert (not (ideque? '(1 2 3))))
  (test-equal 2 (ideque-ref dq 1)))

(test-group "ends"
  (test-equal '(0 1 2 3) (ideque->list (ideque-add-front dq 0)))
  (test-equal '(1 2 3 4) (ideque->list (ideque-add-back dq 4)))
  (test-equal '(2 3) (ideque->list (ideque-remove-front dq)))
  (test-equal '(1 2) (ideque->list (ideque-remove-back dq)))
  (test-equal '(1 2 3) (ideque->list dq)))

(test-group "slicing"
  (test-equal '(1 2) (ideque->list (ideque-take dq 2)))
  (test-equal '(3) (ideque->list (ideque-drop dq 2)))
  (test-equal '(2 3) (ideque->list (ideque-take-right dq 2)))
  (test-equal '(1) (ideque->list (ideque-drop-right dq 2)))
  (test-equal '(1 2 3 4) (ideque->list (ideque-append dq (ideque 4))))
  (test-equal '(3 2 1) (ideque->list (ideque-reverse dq))))

(test-group "higher order"
  (test-equal '(2 4 6) (ideque->list (ideque-map (lambda (x) (* x 2)) dq)))
  (test-equal 6 (ideque-fold + 0 dq))
  (test-equal '(3 2 1) (ideque->list (ideque-fold-right (lambda (x acc) (ideque-add-back acc x)) (ideque) dq)))
  (test-equal '(1 3) (ideque->list (ideque-filter odd? dq)))
  (test-equal '(2 2) (ideque->list (ideque-remove odd? (ideque 1 2 3 2 1 3))))
  (test-equal 2 (ideque-find even? dq))
  (test-equal 4 (ideque-count odd? (ideque 1 2 3 4 5 6 7))))

(test-group "constructors and comparison"
  (test-assert (ideque= equal? dq (list->ideque '(1 2 3))))
  (test-assert (not (ideque= equal? dq (ideque 1 2))))
  (test-equal '(0 1 4) (ideque->list (ideque-tabulate 3 (lambda (i) (* i i)))))
  (test-equal '(5 4 3) (ideque->list (ideque-unfold (lambda (n) (= n 2)) values (lambda (n) (- n 1)) 5)))
  (test-equal '(2 1 0) (ideque->list (ideque-unfold-right (lambda (n) (= n 3)) values (lambda (n) (+ n 1)) 0))))

(test-end "srfi 134")
