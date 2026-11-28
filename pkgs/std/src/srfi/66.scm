;;; SRFI 66: Octet Vectors.
;;;
;;; An octet vector is a bytevector, as in (srfi 4), so the u8vector procedures come from
;;; (srfi 4) and the rest are the R6RS bytevector builtins under their SRFI names. Only
;;; u8vector-compare is defined here, since R6RS has no lexicographic bytevector comparison.
;;;
;;; Deviations from the specification:
;;; - make-u8vector takes an optional fill, as the R6RS make-bytevector does.
(library (srfi 66)
  (export u8vector? make-u8vector u8vector
          u8vector->list list->u8vector
          u8vector-length u8vector-ref u8vector-set!
          u8vector=? u8vector-compare
          u8vector-copy! u8vector-copy)
  (import
    (rnrs)
    (srfi 4)
    (rename (rnrs)
      (bytevector=? u8vector=?)
      (bytevector-copy! u8vector-copy!)
      (bytevector-copy u8vector-copy)))

  (define (u8vector-compare u1 u2)
    (let ((l1 (bytevector-length u1))
          (l2 (bytevector-length u2)))
      (let loop ((i 0))
        (cond ((and (fx=? i l1) (fx=? i l2)) 0)
              ((fx=? i l1) -1)
              ((fx=? i l2) 1)
              (else
               (let ((a (bytevector-u8-ref u1 i))
                     (b (bytevector-u8-ref u2 i)))
                 (cond ((fx<? a b) -1)
                       ((fx>? a b) 1)
                       (else (loop (fx+ i 1))))))))))

)
