;;; SRFI 174: POSIX Timespecs.
;;;
;;; A timespec is an immutable record holding an exact integer number of seconds and an exact
;;; integer number of nanoseconds in [0, 10^9). Comparison and hashing work on the total
;;; nanosecond count, so seconds may be negative.
;;;
;;; Deviations from the specification:
;;; - `timespec` accepts nanoseconds outside [0, 10^9) and carries them into the seconds
;;;   component instead of rejecting them.
;;; - `timespec-hash` is the total nanosecond count, which is exact and non-negative only for
;;;   non-negative seconds.
(library (srfi 174)
  (export timespec timespec? timespec-seconds timespec-nanoseconds
          inexact->timespec timespec->inexact
          timespec=? timespec<? timespec-hash)
  (import (rnrs))

  (define-record-type (%timespec %make-timespec timespec?)
    (fields (immutable seconds %ts-seconds)
            (immutable nanoseconds %ts-nanoseconds)))

  (define (timespec-seconds ts)
    (check-timespec 'timespec-seconds ts)
    (%ts-seconds ts))

  (define (timespec-nanoseconds ts)
    (check-timespec 'timespec-nanoseconds ts)
    (%ts-nanoseconds ts))

  (define billion 1000000000)

  (define (check-timespec who ts)
    (unless (timespec? ts)
      (assertion-violation who "not a timespec" ts)))

  (define (timespec seconds nanoseconds)
    (unless (and (exact-integer? seconds) (exact-integer? nanoseconds))
      (assertion-violation 'timespec "seconds and nanoseconds must be exact integers"
                           seconds nanoseconds))
    (%make-timespec (+ seconds (div nanoseconds billion)) (mod nanoseconds billion)))

  ;; Total nanoseconds, used for comparison.
  (define (total ts)
    (+ (* (%ts-seconds ts) billion) (%ts-nanoseconds ts)))

  (define (timespec=? a b)
    (check-timespec 'timespec=? a)
    (check-timespec 'timespec=? b)
    (= (total a) (total b)))

  (define (timespec<? a b)
    (check-timespec 'timespec<? a)
    (check-timespec 'timespec<? b)
    (< (total a) (total b)))

  (define (timespec-hash ts)
    (check-timespec 'timespec-hash ts)
    (total ts))

  (define (timespec->inexact ts)
    (check-timespec 'timespec->inexact ts)
    (+ (exact->inexact (%ts-seconds ts))
       (/ (exact->inexact (%ts-nanoseconds ts)) 1e9)))

  (define (inexact->timespec x)
    (unless (and (real? x) (not (nan? x)) (not (infinite? x)))
      (assertion-violation 'inexact->timespec "not a finite real number" x))
    (let* ((seconds (floor x))
           (nanoseconds (round (* (- x seconds) 1e9))))
      (timespec (inexact->exact seconds) (inexact->exact nanoseconds)))))
