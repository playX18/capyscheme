;;; Adapted from the old smoke test for SRFI 195, with cases from the SRFI text.
(import (rnrs) (srfi 64) (srfi 195))

(test-begin "srfi 195")

(define (values->list . vs) vs)

(test-group "construction"
  (test-assert (box? (box 1 2 3)))
  (test-assert (not (box? '(1 2))))
  (test-equal 3 (box-arity (box 1 2 3)))
  (test-equal 0 (box-arity (box)))
  (test-equal 1 (box-arity (box 'only))))

(test-group "unbox"
  (test-equal '(1 2 3) (call-with-values (lambda () (unbox (box 1 2 3))) list))
  (test-equal '() (call-with-values (lambda () (unbox (box))) list))
  (test-equal 'only (unbox (box 'only))))

(test-group "set-box!"
  (let ([b (box 1 2 3)])
    (set-box! b 4 5 6)
    (test-equal '(4 5 6) (call-with-values (lambda () (unbox b)) list))
    (test-error (set-box! b 1 2))
    (test-equal '(4 5 6) (call-with-values (lambda () (unbox b)) list))))

(test-group "indexed access"
  (let ([b (box 'a 'b 'c)])
    (test-equal 'a (unbox-value b 0))
    (test-equal 'c (unbox-value b 2))
    (test-error (unbox-value b 3))
    (test-error (unbox-value b -1))
    (set-box-value! b 1 'x)
    (test-equal '(a x c) (call-with-values (lambda () (unbox b)) list))
    (test-error (set-box-value! b 3 'y))))

(test-group "errors"
  (test-error (unbox '(1 2)))
  (test-error (box-arity 5))
  (test-error (unbox-value 5 0)))

(test-end "srfi 195")
