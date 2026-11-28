;;; Shared driver for the srfi4-*.scm benchmarks: runs a thunk until it is hot, then times
;;; `runs` calls and reports the median time and the bytes allocated per call.
;;; Allocation is (live bytes + reclaimed bytes) from `gc-statistics`, before and after.
(library (benchmarks srfi4-harness)
  (export bench)
  (import (rnrs) (only (capy) gc-statistics) (only (scheme time) current-jiffy jiffies-per-second))

  (define (allocated)
    (let ([s (gc-statistics)])
      (+ (vector-ref s 1) (vector-ref s 2))))

  (define (median xs)
    (let ([v (list->vector (list-sort < xs))])
      (vector-ref v (div (vector-length v) 2))))

  ;; Prints: name, median ms, bytes allocated per call, result (to keep the work live).
  (define (bench name thunk)
    (do ([i 0 (+ i 1)]) ((= i 5)) (thunk))
    (let loop ([i 0] [times '()] [bytes 0] [result #f])
      (if (= i 7)
        (begin
          (display name) (display "\t")
          (display (/ (round (* 10 (median times))) 10.)) (display " ms\t")
          (display (div bytes 7)) (display " B/call\t")
          (write result) (newline))
        (let* ([a0 (allocated)]
               [t0 (current-jiffy)]
               [r (thunk)]
               [t1 (current-jiffy)]
               [a1 (allocated)])
          (loop (+ i 1)
            (cons (/ (* 1000. (- t1 t0)) (jiffies-per-second)) times)
            (+ bytes (- a1 a0))
            r))))))
