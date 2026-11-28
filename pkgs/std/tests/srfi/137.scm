;;; SRFI 137 tests: the old port's smoke tests in SRFI 64 form.
(import (scheme base) (srfi 64) (srfi 137))

(test-begin "srfi 137")

(define-values (meta make pred ref sub) (make-type 'reia))
(define r (make 42))

(test-group "base type"
  (test-assert (pred r))
  (test-equal 42 (ref r))
  (test-assert (not (pred 42))))

(define-values (smeta smake spred sref ssub) (sub 'sub-reia))
(define s (smake 7))

(test-group "subtype"
  (test-assert (spred s))
  (test-assert (pred s))
  (test-assert (not (spred r)))
  (test-equal 7 (sref s)))

(test-group "disjoint types"
  (let-values (((m2 mk2 p2 r2 s2) (make-type 'other)))
    (test-assert (not (p2 r)))
    (test-assert (not (p2 s)))))

(test-end "srfi 137")
