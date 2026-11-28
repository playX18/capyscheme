;;; Tests for SRFI 174 (POSIX timespecs), ported from the old smoke test and the specification.
(import (rnrs)
  (srfi 64)
  (srfi 174))

(test-begin "srfi 174")

(test-group "constructors and accessors"
  (test-assert (timespec? (timespec 5 1500000000)))
  (test-equal 6 (timespec-seconds (timespec 5 1500000000)))
  (test-equal 500000000 (timespec-nanoseconds (timespec 5 1500000000)))
  (test-equal 0 (timespec-seconds (timespec 1 -1)))
  (test-equal 999999999 (timespec-nanoseconds (timespec 1 -1)))
  (test-equal -1 (timespec-seconds (timespec -1 0)))
  (test-equal 0 (timespec-nanoseconds (timespec -1 0)))
  (test-equal 0 (timespec-seconds (timespec 0 0)))
  (test-assert (not (timespec? 42)))
  (test-assert (not (timespec? '(1 . 2))))
  (test-error (timespec 1.5 0)))

(test-group "comparison"
  (test-assert (timespec=? (timespec 2 3) (timespec 2 3)))
  (test-assert (not (timespec=? (timespec 2 3) (timespec 2 4))))
  (test-assert (timespec<? (timespec 2 3) (timespec 2 4)))
  (test-assert (not (timespec<? (timespec 2 4) (timespec 2 3))))
  (test-assert (timespec<? (timespec -1 999999999) (timespec 0 0)))
  (test-assert (timespec=? (timespec 1 1000000000) (timespec 2 0))))

(test-group "hash"
  (test-equal 2000000003 (timespec-hash (timespec 2 3)))
  (test-equal (timespec-hash (timespec 7 9)) (timespec-hash (timespec 7 9))))

(test-group "inexact conversion"
  (test-equal 1.5 (timespec->inexact (timespec 1 500000000)))
  (test-equal 1.5 (timespec->inexact (inexact->timespec 1.5)))
  (test-assert (timespec=? (inexact->timespec 1.5) (timespec 1 500000000)))
  (test-assert (timespec=? (inexact->timespec -1.5) (timespec -2 500000000))))

(test-end "srfi 174")
