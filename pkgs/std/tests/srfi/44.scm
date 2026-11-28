;;; Tests for the partial SRFI 44 (list, vector and string collections, generic folds).
(import (except (rnrs) vector-ref vector-set! string-ref string-copy list-ref)
  (srfi 64)
  (srfi 44))

(test-begin "srfi 44")

(test-group "generic collections"
  (test-equal #t (collection? '(1 2)))
  (test-equal #t (collection? #(1 2)))
  (test-equal #t (collection? "ab"))
  (test-equal #f (collection? 5))
  (test-equal 'list (collection-name '(1)))
  (test-equal 'vector (collection-name #(1)))
  (test-equal 'string (collection-name "a"))
  (test-equal 6
    (collection-fold-left '(1 2 3) (lambda (x acc) (values #t (+ x acc))) 0))
  (test-equal '(3 2 1)
    (collection-fold-left '(1 2 3) (lambda (x acc) (values #t (cons x acc))) '()))
  (test-equal '(1 2 3)
    (collection-fold-right '(1 2 3) (lambda (x acc) (values #t (cons x acc))) '())))

(test-group "fold protocol stops early"
  (test-equal 6
    (list-fold-left '(1 2 3 4 5)
      (lambda (x acc) (values (< x 3) (+ x acc)))
      0))
  (test-equal 10
    (vector-fold-left #(1 2 3 4) (lambda (x acc) (values #t (+ x acc))) 0))
  (test-equal "cba"
    (string-fold-right "abc" (lambda (c acc) (values #t (string-append acc (string c)))) "")))

(test-group "lists"
  (test-equal 3 (list-size '(a b c)))
  (test-equal #t (list-empty? '()))
  (test-equal #t (list-contains? '(1 2) 2))
  (test-equal #f (list-contains? '(1 2) 5))
  (test-equal 3 (list-count '(1 2 1 3 1) 1))
  (test-equal 'b (list-ref '(a b c) 1))
  (test-equal 'none (list-ref '(a) 5 (lambda () 'none)))
  (test-error (list-ref '(a) 5))
  (test-equal 'a (list-get-left '(a b)))
  (test-equal 'b (list-get-right '(a b)))
  (test-equal #f (list-get-left '()))
  (test-equal '(a b c) (list-add '(a b) 'c))
  (test-equal '(z a b) (list-insert-left '(a b) 'z))
  (test-equal '(a b z) (list-insert-right '(a b) 'z))
  (test-equal '(a x c) (list-set '(a b c) 1 'x))
  (test-equal '(b c) (call-with-values (lambda () (list-delete-left '(a b c))) (lambda (l v) l)))
  (test-equal 'a (call-with-values (lambda () (list-delete-left '(a b c))) (lambda (l v) v)))
  (test-equal '(a b) (call-with-values (lambda () (list-delete-right '(a b c))) (lambda (l v) l)))
  (test-equal '(1 2 3) (list-copy '(1 2 3)))
  (test-equal '(2 3) (list-copy '(1 2 3) 1))
  (test-equal '() (list-clear '(1 2)))
  (test-equal #t (list= eqv? '(1 2) '(1 2)))
  (test-equal #f (list= eqv? '(1 2) '(1 3))))

(test-group "vectors"
  (test-equal 3 (vector-size #(1 2 3)))
  (test-equal #t (vector-empty? #()))
  (test-equal #t (vector-contains? #(1 2) 2))
  (test-equal 3 (vector-count #(1 2 1 3 1) 1))
  (test-equal 'b (vector-ref #(a b c) 1))
  (test-equal 'none (vector-ref #(a) 9 (lambda () 'none)))
  (test-error (vector-ref #(a) 9))
  (test-equal 'c (vector-get-right #(a b c)))
  (test-equal #(a x c) (vector-set #(a b c) 1 'x))
  (test-equal #(b c) (vector-copy #(a b c) 1))
  (test-equal #(a) (vector-copy #(a b c) 0 1))
  (test-equal #t (vector= eqv? #(1 2) #(1 2)))
  (test-equal #f (vector= eqv? #(1 2) #(1 2 3))))

(test-group "strings"
  (test-equal 3 (string-size "abc"))
  (test-equal 2 (string-count "abca" #\a))
  (test-equal #\b (string-ref "abc" 1))
  (test-equal #\z (string-ref "abc" 7 (lambda () #\z)))
  (test-equal #\c (string-get-right "abc"))
  (test-equal "axc" (string-set "abc" 1 #\x))
  (test-equal "bc" (string-copy "abc" 1))
  (test-equal #t (string= char=? "ab" "ab"))
  (test-equal #f (string= char=? "ab" "ac")))

(test-end "srfi 44")
