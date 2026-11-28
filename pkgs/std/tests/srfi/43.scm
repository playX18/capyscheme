;;; Adapted from the SRFI 43 smoke test (old Capy port). Some expectations were wrong
;;; (fold-right with cons, binary search with a boolean `<`, and unfold-right returning one value
;;; where the SRFI wants an element and a seed) and are corrected here.
(import (except (rnrs) vector-fill! vector->list list->vector vector-map vector-for-each)
  (srfi 64)
  (srfi 43))

(test-begin "srfi 43")

;; (check name got want), with the SRFI 64 argument order.
(define-syntax check
  (syntax-rules ()
    ((_ name got want) (test-equal name want got))))

;; Constructors.
(check "make-vector" (make-vector 3 0) '#(0 0 0))
(check "vector" (vector 1 2 3) '#(1 2 3))
(check "unfold" (vector-unfold (lambda (i) (* i i)) 4) '#(0 1 4 9))
(check "unfold-right" (vector-unfold-right (lambda (i x) (values (+ i x) x)) 3 0) (quote #(0 1 2)))
(check "copy" (vector-copy '#(1 2 3)) '#(1 2 3))
(check "copy-range" (vector-copy '#(1 2 3 4) 1 3) '#(2 3))
(check "reverse-copy" (vector-reverse-copy '#(1 2 3)) '#(3 2 1))
(check "append" (vector-append '#(1) '#(2 3)) '#(1 2 3))
(check "concatenate" (vector-concatenate '(#(1) #(2 3))) '#(1 2 3))

;; Predicates.
(check "vector?" (vector? '#(1)) #t)
(check "empty-true" (vector-empty? '#()) #t)
(check "empty-false" (vector-empty? '#(1)) #f)
(check "vec=-true" (vector= = '#(1 2) '#(1 2)) #t)
(check "vec=-false" (vector= = '#(1 2) '#(1 3)) #f)
(check "vec=-len" (vector= = '#(1) '#(1 2)) #f)

;; Selectors.
(check "ref" (vector-ref '#(4 5 6) 1) 5)
(check "length" (vector-length '#(4 5 6)) 3)

;; Iteration.
(check "fold" (vector-fold + 0 '#(1 2 3 4)) 10)
(check "fold2" (vector-fold + 0 '#(1 2) '#(10 20)) 33)
(check "fold-right" (vector-fold-right (lambda (acc x) (cons x acc)) '() '#(1 2 3)) '(1 2 3))
(check "map" (vector-map (lambda (x) (* x 2)) '#(1 2 3)) '#(2 4 6))
(check "map2" (vector-map + '#(1 2) '#(10 20)) '#(11 22))
(let ((v (vector 1 2 3))) (vector-map! (lambda (x) (+ x 1)) v) (check "map!" v '#(2 3 4)))
(let ((acc '())) (vector-for-each (lambda (x) (set! acc (cons x acc))) '#(1 2)) (check "for-each" (reverse acc) '(1 2)))
(check "count" (vector-count even? '#(1 2 3 4)) 2)

;; Searching.
(check "index" (vector-index even? '#(1 3 4)) 2)
(check "index-none" (vector-index even? '#(1 3)) #f)
(check "skip" (vector-skip even? '#(2 4 5)) 2)
(check "index-right" (vector-index-right even? '#(1 4 3)) 1)
(check "skip-right" (vector-skip-right even? '#(1 3 4)) 1)
(check "bsearch" (vector-binary-search '#(1 3 5 7) 5 (lambda (a b) (- a b))) 2)
(check "any" (vector-any even? '#(1 3 4)) #t)
(check "any-false" (vector-any even? '#(1 3)) #f)
(check "every" (vector-every even? '#(2 4)) #t)
(check "every-false" (vector-every even? '#(2 3)) #f)

;; Mutators.
(let ((v (vector 1 2))) (vector-set! v 0 9) (check "set!" v '#(9 2)))
(let ((v (vector 1 2 3))) (vector-swap! v 0 2) (check "swap!" v '#(3 2 1)))
(let ((v (vector 0 0 0))) (vector-fill! v 7) (check "fill!" v '#(7 7 7)))
(let ((v (vector 1 2 3))) (vector-reverse! v) (check "reverse!" v '#(3 2 1)))
(let ((t (vector 0 0 0))) (vector-copy! t 1 '#(7 8)) (check "copy!" t '#(0 7 8)))
(let ((t (vector 0 0 0))) (vector-reverse-copy! t 0 '#(7 8)) (check "reverse-copy!" t '#(8 7 0)))

;; Conversion.
(check "v->l" (vector->list '#(1 2 3)) '(1 2 3))
(check "v->l-range" (vector->list '#(1 2 3) 1) '(2 3))
(check "rev-v->l" (reverse-vector->list '#(1 2 3)) '(3 2 1))
(check "l->v" (list->vector '(1 2 3)) '#(1 2 3))
(check "rev-l->v" (reverse-list->vector '(1 2 3)) '#(3 2 1))


(test-end "srfi 43")
