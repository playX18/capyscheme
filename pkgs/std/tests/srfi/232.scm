;;; Cases from the SRFI 232 text and the old smoke test, in SRFI 64 form.
(import (rnrs) (srfi 64) (srfi 232))

(test-begin "srfi 232")

(define add* (curried (a b c) (+ a b c)))

(test-group "application in pieces"
  (test-equal 6 (add* 1 2 3))
  (test-equal 6 ((add* 1) 2 3))
  (test-equal 6 (((add* 1) 2) 3))
  (test-equal 6 ((add* 1 2) 3))
  (test-equal '(3 4 5) (map (curried (x y) (+ x y)) '(1 2 3) '(2 2 2)))
  (test-equal '(3 4 5) (map ((curried (x y) (+ x y)) 2) '(1 2 3))))

(test-group "define-curried"
  (define-curried (add-two x y) (+ x y))
  (test-equal 3 (add-two 1 2))
  (test-equal '(3 4 5) (map (add-two 2) '(1 2 3)))
  (define-curried (fold* proc base lis) (fold-left proc base lis))
  (let ((sum (fold* + 0)) (product (fold* * 1)) (lis '(1 2 3 4 5)))
    (test-equal '(15 120) (list (sum lis) (product lis)))))

(test-group "rest arguments"
  (define foo (curried (a b . rest) (list a b rest)))
  (test-equal '(1 2 (3 4)) ((foo 1) 2 3 4))
  (test-equal '(a b ()) ((foo 'a) 'b))
  (test-equal '(1 2 ()) (foo 1 2))
  (define r (curried (a b . r) (cons a (cons b r))))
  (test-equal '(1 2) (r 1 2))
  (test-equal '(1 2 3 4) (r 1 2 3 4))
  (test-equal '(1 2 3) ((r 1) 2 3)))

(test-group "bodies returning procedures"
  (test-equal 6 ((curried (a) (curried (b) (curried (c) (+ a b c)))) 1 2 3))
  (test-equal 5 ((curried () (curried (x y) (+ x y))) 2 3))
  (test-equal '(4 30)
    (((curried (x) (curried () (curried (y z) (list x (* y z))))) 4 5) 6)))

(test-group "single identifier formals"
  (define c (curried args args))
  (test-equal '(1 2 3) (c 1 2 3))
  (test-equal '() (c)))

(test-end "srfi 232")
