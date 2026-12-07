(import (srfi 64)
        (scheme time)
        (capy)
        (only (capy mop) slot-ref-using-class standard-instance-access))
(test-begin "opt gvn keeps constants of different types apart")

;; The folded fixnum test of the flonum product is a bool 0 and the compare
;; against #f is an any 0: numbering them together left a tagged branch.
(define-class <plain> () ((n #:init-value 1 #:accessor plain-n)))
(define-class <direct> () ((n #:init-value 1 #:accessor direct-n)))
(define reads 0)
(define-method (slot-ref-using-class (class <class>) (obj <direct>) slot . fallback)
  (set! reads (+ reads 1))
  (standard-instance-access obj 0))

(define calls 1000000)

(define-syntax define-read-case
  (syntax-rules ()
    [(_ name read)
     (define (name o)
       (let loop ([i 0] [sum 0])
         (if (= i calls) sum (loop (+ i 1) (+ sum (read o))))))]))
(define-read-case run-plain plain-n)
(define-read-case run-direct direct-n)

(define (timed run object counter)
  (let ([deadline (+ (current-jiffy) (quotient (jiffies-per-second) 10))])
    (let loop ()
      (when (< (current-jiffy) deadline)
        (run object)
        (loop))))
  (let repeat ([r 0] [best 1e18])
    (if (< r 6)
        (begin
          (set! reads 0)
          (let* ([start (current-jiffy)]
                 [result (run object)]
                 [elapsed (- (current-jiffy) start)])
            (unless (and (= result calls) (or (not counter) (>= (counter) calls)))
              (error 'timed "wrong result" result reads))
            (repeat (+ r 1) (min best elapsed))))
        (/ (round (/ (* 1e10 best) (jiffies-per-second) calls)) 10.))))

(define (read-count) reads)

(do ([k 0 (+ k 1)])
    ((= k 3))
  (test-assert (positive? (timed run-plain (make <plain>) #f)))
  (test-assert (positive? (timed run-direct (make <direct>) read-count))))

(test-end)
