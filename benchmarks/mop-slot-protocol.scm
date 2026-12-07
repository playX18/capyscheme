(import (scheme time) (capy)
  (only (capy mop) slot-ref-using-class slot-set-using-class! standard-instance-access))

(define-class <sp-plain> () ((n #:init-value 1 #:accessor sp-plain-n)))

(define reads 0)

(define-class <sp-direct> () ((n #:init-value 1 #:accessor sp-direct-n)))
(define-method (slot-ref-using-class (class <class>) (obj <sp-direct>) slot . fallback)
  (set! reads (+ reads 1))
  (standard-instance-access obj 0))

(define-class <sp-next> () ((n #:init-value 1 #:accessor sp-next-n)))
(define-method (slot-ref-using-class (class <class>) (obj <sp-next>) slot . fallback)
  (set! reads (+ reads 1))
  (next-method))

(define-class <sp-apply> () ((n #:init-value 1 #:accessor sp-apply-n)))
(define-method (slot-ref-using-class (class <class>) (obj <sp-apply>) slot . fallback)
  (set! reads (+ reads 1))
  (apply next-method class obj slot fallback))

(define writes 0)

(define-class <sp-set> () ((n #:init-value 1 #:accessor sp-set-n)))
(define-method (slot-set-using-class! (class <class>) (obj <sp-set>) slot value)
  (set! writes (+ writes 1))
  (next-method))

(define calls 1000000)

(define (sp-slot-ref-n o) (slot-ref o 'n))

(define-syntax define-read-case
  (syntax-rules ()
    [(_ name read)
     (define (name o)
       (let loop ([i 0] [sum 0])
         (if (= i calls)
             sum
             (loop (+ i 1) (+ sum (read o))))))]))

(define-syntax define-write-case
  (syntax-rules ()
    [(_ name accessor)
     (define (name o)
       (do ([i 0 (+ i 1)]) ((= i calls))
         (set! (accessor o) i))
       (accessor o))]))

(define-read-case run-plain-read sp-plain-n)
(define-read-case run-override-direct sp-direct-n)
(define-read-case run-override-next sp-next-n)
(define-read-case run-override-apply-next sp-apply-n)
(define-read-case run-override-slot-ref sp-slot-ref-n)
(define-write-case run-plain-write sp-plain-n)
(define-write-case run-override-write-next sp-set-n)

(define (warm-up run object)
  (let ([deadline (+ (current-jiffy) (jiffies-per-second))])
    (let loop ()
      (when (< (current-jiffy) deadline)
        (run object)
        (loop)))))

(define (timed label run object expected counter)
  (let repeat ([r 0] [best 1e18])
    (if (< r 6)
        (begin
          (set! reads 0)
          (set! writes 0)
          (let* ([start (current-jiffy)]
                 [result (run object)]
                 [elapsed (- (current-jiffy) start)])
            (unless (and (= result expected) (or (not counter) (>= (counter) calls)))
              (error 'mop-slot-protocol "wrong result" label result reads writes))
            (repeat (+ r 1) (min best elapsed))))
        (begin
          (display (list label 'ns (/ (round (/ (* 1e10 best) (jiffies-per-second) calls)) 10.)))
          (newline)))))

(define-syntax measure
  (syntax-rules ()
    [(_ label run object expected counter)
     (let ([o object])
       (warm-up run o)
       (timed label run o expected counter))]))

(define (read-count) reads)
(define (write-count) writes)

(measure 'plain-read run-plain-read (make <sp-plain>) calls #f)
(measure 'override-direct run-override-direct (make <sp-direct>) calls read-count)
(measure 'override-next run-override-next (make <sp-next>) calls read-count)
(measure 'override-apply-next run-override-apply-next (make <sp-apply>) calls read-count)
(measure 'override-slot-ref run-override-slot-ref (make <sp-next>) calls read-count)
(measure 'plain-write run-plain-write (make <sp-plain>) (- calls 1) #f)
(measure 'override-write-next run-override-write-next (make <sp-set>) (- calls 1) write-count)
