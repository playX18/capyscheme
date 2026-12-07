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

(define (report label jiffies)
  (let ([ns (/ (* 1e9 jiffies) (jiffies-per-second) calls)])
    (display (list label 'ns (/ (round (* 10 ns)) 10)))
    (newline)))

(define-syntax timed-read
  (syntax-rules ()
    [(_ label read object)
     (let ([o object])
       (define (run)
         (let loop ([i 0] [sum 0])
           (if (= i calls)
               sum
               (loop (+ i 1) (+ sum (read o))))))
       (run)
       (let repeat ([r 0] [best 1e18])
         (if (< r 5)
             (begin
               (set! reads 0)
               (let* ([start (current-jiffy)]
                      [result (run)]
                      [elapsed (- (current-jiffy) start)])
                 (unless (and (= result calls) (or (is-a? o <sp-plain>) (= reads calls)))
                   (error 'mop-slot-protocol "wrong result" label result reads))
                 (repeat (+ r 1) (min best elapsed))))
             (report label best))))]))

(define-syntax timed-write
  (syntax-rules ()
    [(_ label write! read object)
     (let ([o object])
       (define (run)
         (do ([i 0 (+ i 1)]) ((= i calls))
           (write! o i)))
       (run)
       (let repeat ([r 0] [best 1e18])
         (if (< r 5)
             (begin
               (set! writes 0)
               (let ([start (current-jiffy)])
                 (run)
                 (let ([elapsed (- (current-jiffy) start)])
                   (unless (and (= (read o) (- calls 1)) (or (is-a? o <sp-plain>) (= writes calls)))
                     (error 'mop-slot-protocol "wrong result" label (read o) writes))
                   (repeat (+ r 1) (min best elapsed)))))
             (report label best))))]))

(timed-read 'plain-read sp-plain-n (make <sp-plain>))
(timed-read 'override-direct sp-direct-n (make <sp-direct>))
(timed-read 'override-next sp-next-n (make <sp-next>))
(timed-read 'override-apply-next sp-apply-n (make <sp-apply>))
(timed-read 'override-slot-ref (lambda (o) (slot-ref o 'n)) (make <sp-next>))
(timed-write 'plain-write (lambda (o v) (set! (sp-plain-n o) v)) sp-plain-n (make <sp-plain>))
(timed-write 'override-write-next (lambda (o v) (set! (sp-set-n o) v)) sp-set-n (make <sp-set>))
