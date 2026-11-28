;;; SRFI 148 tests, ported from the old smoke test.
(import (rnrs) (srfi 64) (srfi 148))

(test-begin "srfi 148")
(let-syntax ((swap (em-syntax-rules ()
                     ((swap a b) '(b a)))))
  (test-equal "basic" (swap 1 2) '(2 1)))

(let-syntax ((my-list (em-syntax-rules ()
                        ((my-list x ...) '(x ...)))))
  (test-equal "ellipsis" (my-list 1 2 3) '(1 2 3)))

(let-syntax ((my-or (em-syntax-rules (else)
                      ((my-or) #f)
                      ((my-or else e) e)
                      ((my-or e1 e2 ...) (if e1 e1 (my-or e2 ...))))))
  (test-equal "literal" (my-or #f #f 3) 3))

(let-syntax ((pair-up (em-syntax-rules ()
                        ((pair-up x y)
                         ((list x y) => (h a b))
                         '(b a h)))))
  (test-equal "spec-basic" (pair-up 1 2) '(2 1 list)))

(let-syntax ((twice (em-syntax-rules ()
                      ((twice x)
                       ((list x) => (h1 v1))
                       ((list v1 v1) => (h2 w1 w2))
                       '(w2 w1)))))
  (test-equal "spec-chain" (twice 9) '(9 9)))

(let-syntax ((first-raw (em-syntax-rules ()
                          ((first-raw 'x) 'x))))
  (test-equal "quoted-pat" (first-raw (+ 1 2)) '(+ 1 2)))

(let-syntax ((my-list2 (em-syntax-rules ::: ()
                         ((my-list2 x :::) '(x :::)))))
  (test-equal "custom-ell" (my-list2 4 5) '(4 5)))

(let-syntax ((transpose (em-syntax-rules ()
                          ((transpose ((x ...) ...)) '((x ...) ...)))))
  (test-equal "nested" (transpose ((1 2) (3 4))) '((1 2) (3 4))))


(test-end "srfi 148")
