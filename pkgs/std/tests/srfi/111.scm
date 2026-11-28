;;; Ported from the SRFI 111 smoke test, with cases from the SRFI document.
(import (rnrs) (srfi 64) (srfi 111))

(test-begin "srfi 111")

(test-group "boxes"
  (define b (box 10))
  (test-assert (box? b))
  (test-assert (not (box? 10)))
  (test-assert (not (box? (vector 1))))
  (test-equal 10 (unbox b))
  (set-box! b 20)
  (test-equal 20 (unbox b))
  (define b2 (box b))
  (test-assert (eq? (unbox b2) b))
  (test-equal 'x (unbox (box 'x)))
  (test-equal 1 (begin (set-box! b2 1) (unbox b2))))

(test-end "srfi 111")
