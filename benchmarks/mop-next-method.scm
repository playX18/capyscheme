(import (scheme time) (capy))

(define-class <nm-a> () ((n #:init-value 1 #:accessor nm-n)))
(define-class <nm-b> (<nm-a>) ())
(define-class <nm-c> (<nm-b>) ())

(define-generic g-plain)
(define-method (g-plain (o <nm-a>)) (nm-n o))

(define-generic g-zero)
(define-method (g-zero (o <nm-a>)) (nm-n o))
(define-method (g-zero (o <nm-b>)) (+ 1 (next-method)))
(define-method (g-zero (o <nm-c>)) (+ 1 (next-method)))

(define-generic g-args)
(define-method (g-args (o <nm-a>)) (nm-n o))
(define-method (g-args (o <nm-b>)) (+ 1 (next-method o)))
(define-method (g-args (o <nm-c>)) (+ 1 (next-method o)))

(define-generic g-around)
(define-method (g-around (o <nm-a>)) (nm-n o))
(define-method (g-around (o <nm-b>)) #:around (+ 1 (next-method)))

(define-generic g-rest)
(define-method (g-rest (o <nm-a>) . more) (nm-n o))
(define-method (g-rest (o <nm-b>) . more) (+ 1 (apply next-method o more)))

(define calls 3000000)

(define-syntax define-case
  (syntax-rules ()
    [(_ name f)
     (define (name o)
       (let loop ([i 0] [sum 0])
         (if (= i calls)
             sum
             (loop (+ i 1) (+ sum (f o))))))]))

(define-case run-no-next g-plain)
(define-case run-next-depth-2 g-zero)
(define-case run-next-depth-3 g-zero)
(define-case run-next-args-depth-2 g-args)
(define-case run-next-args-depth-3 g-args)
(define-case run-around g-around)
(define-case run-rest-apply-next g-rest)

(define (timed label run object expected)
  (let repeat ([r 0] [best 1e18])
    (if (< r 6)
        (let* ([start (current-jiffy)]
               [result (run object)]
               [elapsed (- (current-jiffy) start)])
          (unless (= result (* expected calls))
            (error 'mop-next-method "wrong result" label result))
          (repeat (+ r 1) (min best elapsed)))
        (begin
          (display (list label 'ns (/ (round (/ (* 1e10 best) (jiffies-per-second) calls)) 10.)))
          (newline)))))

(timed 'no-next run-no-next (make <nm-c>) 1)
(timed 'next-depth-2 run-next-depth-2 (make <nm-b>) 2)
(timed 'next-depth-3 run-next-depth-3 (make <nm-c>) 3)
(timed 'next-args-depth-2 run-next-args-depth-2 (make <nm-b>) 2)
(timed 'next-args-depth-3 run-next-args-depth-3 (make <nm-c>) 3)
(timed 'around run-around (make <nm-b>) 2)
(timed 'rest-apply-next run-rest-apply-next (make <nm-b>) 2)
