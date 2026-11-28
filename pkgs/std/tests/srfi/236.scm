;;; Adapted from the old smoke test for SRFI 236, with the SRFI text's cases.
(import (rnrs) (rnrs mutable-pairs) (srfi 64) (srfi 236))

(test-begin "srfi 236")

(test-group "effects happen"
  (let ([p (cons 0 0)])
    (independently (set-car! p 3) (set-cdr! p 4))
    (test-equal '(3 . 4) p))
  (let ([log '()])
    (independently (set! log (cons 'a log)) (set! log (cons 'b log)))
    (test-equal 2 (length log))
    (test-assert (memq 'a log))
    (test-assert (memq 'b log))))

(test-group "no expressions"
  (test-equal '() (call-with-values (lambda () (independently)) list)))

(test-group "zero values"
  (test-equal '() (call-with-values (lambda () (independently 1 2)) list)))

(test-end "srfi 236")
