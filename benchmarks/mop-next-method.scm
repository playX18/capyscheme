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

(define (report label jiffies)
  (let ([ns (/ (* 1e9 jiffies) (jiffies-per-second) calls)])
    (display (list label 'ns (/ (round (* 10 ns)) 10)))
    (newline)))

(define-syntax timed
  (syntax-rules ()
    [(_ label f object expected)
     (let ([o object])
       (define (run)
         (let loop ([i 0] [sum 0])
           (if (= i calls)
               sum
               (loop (+ i 1) (+ sum (f o))))))
       (run)
       (let repeat ([r 0] [best 1e18])
         (if (< r 5)
             (let* ([start (current-jiffy)]
                    [result (run)]
                    [elapsed (- (current-jiffy) start)])
               (unless (= result (* expected calls))
                 (error 'mop-next-method "wrong result" label result))
               (repeat (+ r 1) (min best elapsed)))
             (report label best))))]))

(define a (make <nm-a>))
(define b (make <nm-b>))
(define c (make <nm-c>))

(timed 'no-next g-plain c 1)
(timed 'next-depth-2 g-zero b 2)
(timed 'next-depth-3 g-zero c 3)
(timed 'next-args-depth-2 g-args b 2)
(timed 'next-args-depth-3 g-args c 3)
(timed 'around g-around b 2)
(timed 'rest-apply-next g-rest b 2)
