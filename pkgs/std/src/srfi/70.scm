;;; SRFI 70: Numbers. Adds the exact-floor family to the host's (rnrs) tower, which is not
;;; re-exported.
;;; Deviation: non-finite arguments are returned unchanged instead of raising an error.

(library (srfi 70)
  (export exact-floor exact-ceiling exact-truncate exact-round)
  (import (rnrs))
  (begin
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
