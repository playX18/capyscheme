;;; SRFI 70: Numbers.
;;;
;;; The numeric tower (exact and inexact numbers, infinities, NaN, complex arithmetic) is the
;;; host's (rnrs) and is not redefined. This library adds the exact-floor family, which
;;; returns exact integers, and passes non-finite arguments through unchanged, since they have
;;; no exact integer equivalent.
;;;
;;; Deviations from the specification:
;;; - The rounding procedures return a non-finite argument unchanged instead of raising an
;;;   error. The numeric tower is not re-exported; import (rnrs) for it.

(library (srfi 70)
  (export exact-floor exact-ceiling exact-truncate exact-round)
  (import (rnrs))
  (begin
    ;; Exact integer versions of the rounding operations.  Non-finite
    ;; inputs are returned unchanged (they have no exact integer).
    (define (exact-floor x)
      (if (and (inexact? x) (or (nan? x) (infinite? x)))
          x
          (inexact->exact (floor x))))

    (define (exact-ceiling x)
      (if (and (inexact? x) (or (nan? x) (infinite? x)))
          x
          (inexact->exact (ceiling x))))

    (define (exact-truncate x)
      (if (and (inexact? x) (or (nan? x) (infinite? x)))
          x
          (inexact->exact (truncate x))))

    (define (exact-round x)
      (if (and (inexact? x) (or (nan? x) (infinite? x)))
          x
          (inexact->exact (round x))))))
