;;; srfi 153 tests, ported from the old smoke test.
(import (rnrs) (srfi 64) (srfi 153) (srfi 128))

(test-begin "srfi 153")

(define-syntax check
  (syntax-rules ()
    ((_ label got want) (test-equal label want got))))

(define rc (make-comparator real? = < number-hash))
(define sc (make-comparator string? string=? string<? string-hash))

(check "oset?" (oset? (oset rc 3 1 2)) #t)
(check "sorted" (oset->list (oset rc 3 1 2 1)) '(1 2 3))
(check "ordered ok" (oset->list (oset/ordered rc 1 2 3)) '(1 2 3))
(check "ordered error"
       (guard (e (#t 'raised)) (oset/ordered rc 2 1) 'not-raised)
       'raised)
(check "contains?" (oset-contains? (oset rc 1 2 3) 2) #t)
(check "not contains?" (oset-contains? (oset rc 1 2 3) 9) #f)
(check "empty?" (oset-empty? (oset rc)) #t)
(check "disjoint?" (oset-disjoint? (oset rc 1 2) (oset rc 3 4)) #t)
(check "disjoint? false" (oset-disjoint? (oset rc 1 2) (oset rc 2 3)) #f)
(check "member" (oset-member (oset sc "a" "b") "a" 'dflt) "a")
(check "member dflt" (oset-member (oset sc "a" "b") "z" 'dflt) 'dflt)
(check "comparator" (eq? (oset-element-comparator (oset rc 1)) rc) #t)
(check "adjoin" (oset->list (oset-adjoin (oset rc 1 3) 2 3)) '(1 2 3))
(check "adjoin/replace"
       (oset->list (oset-adjoin/replace (oset sc "a") "a")) '("a"))
(check "delete" (oset->list (oset-delete (oset rc 1 2 3) 2)) '(1 3))
(check "delete-all" (oset->list (oset-delete-all (oset rc 1 2 3) '(1 3))) '(2))
(check "pop"
       (call-with-values (lambda () (oset-pop (oset rc 1 2 3)))
                         (lambda (o x) (list (oset->list o) x)))
       '((2 3) 1))
(check "pop/reverse"
       (call-with-values (lambda () (oset-pop/reverse (oset rc 1 2 3)))
                         (lambda (o x) (list (oset->list o) x)))
       '((1 2) 3))
(check "pop empty with failure"
       (oset-pop (oset rc) (lambda () 'empty)) 'empty)
(check "size" (oset-size (oset rc 1 2 3)) 3)
(check "find" (oset-find odd? (oset rc 2 4 5) (lambda () 'none)) 5)
(check "count" (oset-count odd? (oset rc 1 2 3)) 2)
(check "any?" (oset-any? odd? (oset rc 2 4)) #f)
(check "every?" (oset-every? odd? (oset rc 1 3)) #t)
(check "unfold" (oset->list (oset-unfold (lambda (s) (> s 3)) (lambda (s) s) (lambda (s) (+ s 1)) 1 rc)) '(1 2 3))
(check "map" (oset->list (oset-map (lambda (x) (* x 10)) rc (oset rc 1 2))) '(10 20))
(check "map/monotone" (oset->list (oset-map/monotone (lambda (x) (+ x 1)) rc (oset rc 1 2))) '(2 3))
(check "fold" (oset-fold + 0 (oset rc 1 2 3)) 6)
(check "fold/reverse" (oset-fold/reverse cons '() (oset rc 1 2)) '(1 2))
(check "filter" (oset->list (oset-filter odd? (oset rc 1 2 3))) '(1 3))
(check "remove" (oset->list (oset-remove odd? (oset rc 1 2 3))) '(2))
(check "partition"
       (call-with-values (lambda () (oset-partition odd? (oset rc 1 2 3)))
                         (lambda (a b) (list (oset->list a) (oset->list b))))
       '((1 3) (2)))
(check "list->oset" (oset->list (list->oset rc '(3 1 2))) '(1 2 3))
(check "oset=?" (oset=? (oset rc 1 2) (oset rc 2 1)) #t)
(check "oset=? false" (oset=? (oset rc 1 2) (oset rc 1 3)) #f)
(check "oset<?" (oset<? (oset rc 1) (oset rc 1 2)) #t)
(check "oset<=?" (oset<=? (oset rc 1 2) (oset rc 1 2)) #t)
(check "oset>?" (oset>? (oset rc 1 2) (oset rc 1)) #t)
(check "union" (oset->list (oset-union (oset rc 1 2) (oset rc 2 3))) '(1 2 3))
(check "intersection" (oset->list (oset-intersection (oset rc 1 2) (oset rc 2 3))) '(2))
(check "difference" (oset->list (oset-difference (oset rc 1 2 3) (oset rc 2))) '(1 3))
(check "xor" (oset->list (oset-xor (oset rc 1 2) (oset rc 2 3))) '(1 3))
(check "min" (oset-min-element (oset rc 3 1 2)) 1)
(check "max" (oset-max-element (oset rc 3 1 2)) 3)
(check "predecessor" (oset-element-predecessor (oset rc 1 2 3) 2 (lambda () 'none)) 1)
(check "successor" (oset-element-successor (oset rc 1 2 3) 2 (lambda () 'none)) 3)
(check "successor missing" (oset-element-successor (oset rc 1 2 3) 9 (lambda () 'none)) 'none)
(check "range<" (oset->list (oset-range< (oset rc 1 2 3 4) 3)) '(1 2))
(check "range=" (oset->list (oset-range= (oset rc 1 2 3 4) 3)) '(3))
(check "range>=" (oset->list (oset-range>= (oset rc 1 2 3 4) 3)) '(3 4))
(check "split"
       (call-with-values (lambda () (oset-split (oset rc 1 2 3 4) 3))
                         (lambda args (map oset->list args)))
       '((1 2) (1 2 3) (3) (3 4) (4)))
(check "catenate"
       (oset->list (oset-catenate rc (oset rc 1 2) 3 (oset rc 4 5)))
       '(1 2 3 4 5))
(check "catenate error"
       (guard (e (#t 'raised))
         (oset-catenate rc (oset rc 5) 3 (oset rc 4)) 'not-raised)
       'raised)
(check "accumulate"
       (call-with-values
           (lambda ()
             (oset-accumulate (lambda (t i) (if (> i 2) (t 'done) (values i (+ i 1)))) rc 0))
         (lambda (o . rest) (list (oset->list o) rest)))
       '((0 1 2) (done)))

(test-end "srfi 153")
