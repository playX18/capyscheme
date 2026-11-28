;;; Ported from the old SRFI 66 smoke test.
(import (rnrs) (srfi 64) (srfi 66))

(test-begin "srfi 66")

(test-group "construction and access"
  (test-assert (u8vector? (u8vector 1 2 3)))
  (test-equal #f (u8vector? '#(1 2 3)))
  (test-equal '(0 0 0) (u8vector->list (make-u8vector 3 0)))
  (test-equal '(1 2 3) (u8vector->list (u8vector 1 2 3)))
  (test-equal 3 (u8vector-length (u8vector 1 2 3)))
  (test-equal 2 (u8vector-ref (u8vector 1 2 3) 1))
  (test-equal '(4 5 6) (u8vector->list (list->u8vector '(4 5 6))))
  (test-error (u8vector-ref (u8vector 1) 5))
  (test-error (u8vector 1 256))
  (test-error (u8vector-length '#(1))))

(test-group "mutation and copying"
  (let ((u (u8vector 1 2 3)))
    (u8vector-set! u 1 9)
    (test-equal '(1 9 3) (u8vector->list u)))
  (let ((src (u8vector 1 2 3 4)) (dst (u8vector 0 0 0 0)))
    (u8vector-copy! src 1 dst 2 2)
    (test-equal '(0 0 2 3) (u8vector->list dst)))
  (test-equal '(1 2) (u8vector->list (u8vector-copy (u8vector 1 2))))
  (test-error (u8vector-copy! (u8vector 1) 0 (u8vector 1) 0 2)))

(test-group "comparison"
  (test-equal #t (u8vector=? (u8vector 1 2) (u8vector 1 2)))
  (test-equal #f (u8vector=? (u8vector 1 2) (u8vector 1 3)))
  (test-equal #f (u8vector=? (u8vector 1) (u8vector 1 2)))
  (test-equal 0 (u8vector-compare (u8vector 1 2) (u8vector 1 2)))
  (test-equal -1 (u8vector-compare (u8vector 1 2) (u8vector 1 3)))
  (test-equal 1 (u8vector-compare (u8vector 1 3) (u8vector 1 2)))
  (test-equal -1 (u8vector-compare (u8vector 1) (u8vector 1 2)))
  (test-equal 1 (u8vector-compare (u8vector 1 2) (u8vector 1))))

(test-end "srfi 66")
