(import (rnrs) (srfi 64))
(test-begin "opt hot global writes")

(define seen 0)
(define (bump!) (set! seen (+ seen 1)))
(define (peek x) (+ x seen))

(define (drive n)
  (let loop ([i 0] [acc 0])
    (if (< i n)
        (begin (bump!) (loop (+ i 1) (+ acc (peek 1))))
        acc)))

(do ([k 0 (+ k 1)]) ((= k 30)) (drive 2000))
(define before seen)
(test-equal "counter after warmup" 60000 before)
(test-equal "reads see every write" (+ (* 1000 1001 1/2) 1000 (* 1000 before)) (drive 1000))
(test-equal "counter after the run" (+ before 1000) seen)
(test-equal "read after the last write" (+ 5 seen) (peek 5))

(test-end)
