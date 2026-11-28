;;; Tests for SRFI 188 (splicing binding constructs).
(import (rnrs)
  (srfi 64)
  (srfi 188))

(test-begin "srfi 188")

(test-group "splicing-let-syntax"
  (splicing-let-syntax ((twice (syntax-rules () ((twice e) (+ e e)))))
    (define spliced-plus (twice 21)))
  (test-equal 42 spliced-plus)

  (test-equal 42
    (let ()
      (splicing-let-syntax ((thrice (syntax-rules () ((thrice e) (+ e e e)))))
        (thrice 14)))))

(test-group "splicing-letrec-syntax"
  (splicing-letrec-syntax ((quad (syntax-rules () ((quad e) (+ e e e e)))))
    (define spliced-quad (quad 10)))
  (test-equal 40 spliced-quad))

(test-group "keyword in the body"
  (splicing-let-syntax ((swap! (syntax-rules ()
                                 ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp))))))
    (define x 1)
    (define y 2)
    (swap! x y))
  (test-equal '(2 1) (list x y)))

(test-end "srfi 188")
