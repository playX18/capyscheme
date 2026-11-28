;;; Ported from the SRFI 101 smoke test, with cases from the SRFI document.
(import (except (scheme base) cons car cdr pair? null? list? list make-list
                length append reverse list-tail list-ref map for-each)
        (srfi 64)
        (srfi 101))

(test-begin "srfi 101")

(test-assert "pair" (pair? (cons 'a 'b)))
(test-assert "not-pair" (not (pair? '())))
(test-assert "base-disjoint" (not (pair? '(a . b))))
(test-assert "car" (eq? (car (cons 'a 'b)) 'a))
(test-assert "cdr-atom" (eq? (cdr (cons 'a 'b)) 'b))
(test-assert "null" (null? (list)))
(test-assert "list?" (and (list? (list 'a 'b)) (list? (list)) (not (list? (cons 'a 'b)))))
(define abc (list 'a 'b 'c 'd))
(test-assert "list-ref" (eq? (list-ref abc 2) 'c))
(test-assert "list-tail" (eq? (car (list-tail abc 2)) 'c))
(test-assert "tail0-atom" (eq? (list-tail 'zzz 0) 'zzz))
(test-assert "length" (= (length abc) 4))
(test-assert "length0" (= (length (list)) 0))
(test-assert "set" (eq? (list-ref (list-set abc 1 'x) 1) 'x))
(test-assert "set-pure" (eq? (list-ref abc 1) 'b))
(test-assert "set-last" (eq? (car (list-tail (list-set abc 3 'z) 3)) 'z))
(let-values (((old new) (list-ref/update abc 0 symbol->string)))
  (test-assert "ref/update" (and (eq? old 'a) (equal? (list-ref new 0) "a"))))
;; conversions round-trip
(test-assert "->linear" (equal? (random-access-list->linear-access-list abc) '(a b c d)))
(test-assert "->linear-empty" (equal? (random-access-list->linear-access-list (list)) '()))
(test-assert "dotted->linear"
  (equal? (random-access-list->linear-access-list (cons 'a 'b)) '(a . b)))
(define back (linear-access-list->random-access-list '(1 2 3 4 5 6 7 8)))
(test-assert "linear->" (= (length back) 8))
(test-assert "roundtrip"
  (equal? (random-access-list->linear-access-list back) '(1 2 3 4 5 6 7 8)))
(test-assert "dotted-back" (eq? (cdr (linear-access-list->random-access-list '(a . b))) 'b))
(test-assert "ref-big" (= (list-ref back 7) 8))
(test-assert "set-big" (= (list-ref (list-set back 7 99) 7) 99))
;; larger structure exercises tree linking (sizes 1,3,7...)
(define big (linear-access-list->random-access-list
             '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19)))
(test-assert "big-length" (= (length big) 20))
(test-assert "big-refs" (and (= (list-ref big 0) 0) (= (list-ref big 9) 9)
                       (= (list-ref big 19) 19)))
(test-assert "big-set" (eq? (list-ref (list-set big 15 'x) 15) 'x))
(test-assert "big-tail" (= (list-ref (list-tail big 17) 0) 17))
;; list utilities
(test-assert "append" (equal? (random-access-list->linear-access-list
                         (append (list 'a) (list 'b 'c))) '(a b c)))
(test-assert "append-dot" (equal? (random-access-list->linear-access-list
                             (append (list 'a 'b) (cons 'c 'd))) '(a b c . d)))
(test-assert "append-empty" (eq? (append (list) 'a) 'a))
(test-assert "reverse" (equal? (random-access-list->linear-access-list
                          (reverse abc)) '(d c b a)))
(test-assert "map" (equal? (random-access-list->linear-access-list
                      (map (lambda (x) (* x 2))
                           (linear-access-list->random-access-list '(1 2 3))))
                     '(2 4 6)))
(test-assert "map2" (equal? (random-access-list->linear-access-list
                       (map + (list 1 2 3) (list 4 5 6))) '(5 7 9)))
(test-assert "make-list" (= (length (make-list 5 0)) 5))
(test-assert "length<=?" (and (length<=? abc 2) (not (length<=? abc 5))
                        (length<=? 'zzz 0) (length<=? (cons 'a 'b) 1)
                        (not (length<=? (cons 'a 'b) 2))))
(test-assert "for-each" (let ((s 0))
                    (for-each (lambda (x) (set! s (+ s x)))
                              (linear-access-list->random-access-list '(1 2 3)))
                    (= s 6)))
(test-assert "car-empty" (guard (e (else #t)) (begin (car (list)) #f)))
(test-assert "ref-oob" (guard (e (else #t)) (begin (list-ref abc 9) #f)))
(test-end "srfi 101")
