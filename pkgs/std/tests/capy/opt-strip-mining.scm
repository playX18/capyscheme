(import (rnrs)
        (srfi 64)
        (capy concurrency))
(test-begin "opt strip mining")

(define (warm thunk)
  (do ([k 0 (+ k 1)]) ((= k 5000)) (thunk)))

(define trips '(0 1 2 3 7 1022 1023 1024 1025 1026 2047 2048 2049 5000))

;; Each procedure returns the number of trips and the sum of the counters it saw.
(define-syntax counted
  (syntax-rules ()
    [(_ name start more? step)
     (define (name n)
       (let loop ([i (start n)] [count 0] [sum 0])
         (if (more? i n)
             (loop (step i) (+ count 1) (+ sum i))
             (list count sum))))]))

(define (zero n) 0)
(define (itself n) n)
(define (up i) (+ i 1))
(define (down i) (- i 1))
(define (fxup i) (fx+ i 1))
(define (fxdown i) (fx- i 1))

(counted below zero (lambda (i n) (< i n)) up)
(counted through zero (lambda (i n) (<= i n)) up)
(counted above itself (lambda (i n) (> i 0)) down)
(counted down-to itself (lambda (i n) (>= i 0)) down)
(counted until zero (lambda (i n) (not (= i n))) up)
(counted until-down itself (lambda (i n) (not (= i 0))) down)
(counted fx-below zero (lambda (i n) (fx<? i n)) fxup)
(counted fx-through zero (lambda (i n) (fx<=? i n)) fxup)
(counted fx-above itself (lambda (i n) (fx>? i 0)) fxdown)
(counted fx-until zero (lambda (i n) (not (fx=? i n))) fxup)
(counted by-three zero (lambda (i n) (< i n)) (lambda (i) (+ i 3)))

(define (triangle k) (div (* k (- k 1)) 2))

(define-syntax check-counts
  (syntax-rules ()
    [(_ name expected)
     (begin
       (warm (lambda () (name 9)))
       (test-equal (symbol->string 'name)
         (map expected trips)
         (map name trips)))]))

(check-counts below (lambda (n) (list n (triangle n))))
(check-counts through (lambda (n) (list (+ n 1) (triangle (+ n 1)))))
(check-counts above (lambda (n) (list n (triangle (+ n 1)))))
(check-counts down-to (lambda (n) (list (+ n 1) (triangle (+ n 1)))))
(check-counts until (lambda (n) (list n (triangle n))))
(check-counts until-down (lambda (n) (list n (triangle (+ n 1)))))
(check-counts fx-below (lambda (n) (list n (triangle n))))
(check-counts fx-through (lambda (n) (list (+ n 1) (triangle (+ n 1)))))
(check-counts fx-above (lambda (n) (list n (triangle (+ n 1)))))
(check-counts fx-until (lambda (n) (list n (triangle n))))
(check-counts by-three
  (lambda (n)
    (let ([k (div (+ n 2) 3)])
      (list k (* 3 (triangle k))))))

;; Counters next to the ends of the fixnum and int64 ranges.
(define (count-range from to)
  (let loop ([i from] [count 0])
    (if (< i to) (loop (+ i 1) (+ count 1)) count)))
(warm (lambda () (count-range 0 9)))
(define top (- (expt 2 63) 1))
(test-equal "up to the end of int64" 10 (count-range (- top 10) top))
(test-equal "up to the end of the fixnums" 3000
  (count-range (- (greatest-fixnum) 3000) (greatest-fixnum)))
(test-equal "a negative range" 3000 (count-range -1500 1500))
(test-equal "an empty range from above" 0 (count-range 5000 0))

;; An early exit from a chunk.
(define (find v x)
  (let loop ([i 0])
    (cond [(not (< i (vector-length v))) #f]
          [(eqv? (vector-ref v i) x) i]
          [else (loop (+ i 1))])))
(define haystack
  (let ([v (make-vector 5000 0)])
    (vector-set! v 3000 'needle)
    v))
(warm (lambda () (find (vector 1 2 3) 2)))
(test-equal "early exit" 3000 (find haystack 'needle))
(test-equal "no exit" #f (find haystack 'missing))

(define (fill! bv n)
  (do ([i 0 (+ i 1)]) ((= i n)) (bytevector-u8-set! bv i (mod i 251))))
(define filled (make-bytevector 5000 0))
(warm (lambda () (fill! filled 16)))
(fill! filled 5000)
(test-equal "fill across chunks" '(0 250 0 1024)
  (list (bytevector-u8-ref filled 0)
        (bytevector-u8-ref filled 250)
        (bytevector-u8-ref filled 251)
        (+ 1004 (bytevector-u8-ref filled 1024))))
(test-equal "fill past the end raises" 'raised
  (guard (c [#t 'raised]) (fill! filled 5001)))

;; One long call, so the loop reaches Tier 2 while it runs.
(define (long-count n)
  (let loop ([i 0] [odd 0])
    (if (< i n) (loop (+ i 1) (if (even? i) odd (+ odd 1))) odd)))
(test-equal "loop entered while running" 10000000 (long-count 20000000))

;; The loop has no calls, so only the outer poll can deliver these. The thunk records
;; whether the loop was still running when it ran.
(define (spin n)
  (let loop ([i 0])
    (if (< i n) (loop (+ i 1)) i)))
(warm (lambda () (spin 100)))

(define (allocate-for-collections)
  (do ([k 0 (+ k 1)]) ((= k 500)) (make-vector 10000 k)))

(test-equal "a spinning thread is interrupted while the collector runs" 'while-spinning
  (let* ([started (make-atomic #f)]
         [finished (make-atomic #f)]
         [seen 'never]
         [worker (go
                   (lambda ()
                     (atomic-set! started #t)
                     (spin (expt 2 31))
                     (atomic-set! finished #t)))])
    (let wait () (unless (atomic-ref started) (wait)))
    (sleep 0.05)
    (thread-interrupt! worker
      (lambda () (set! seen (if (atomic-ref finished) 'after 'while-spinning))))
    (allocate-for-collections)
    (thread-join worker)
    seen))

;; Cancelling a thread needs a poll too. The thread must stop in the middle of its loop.
(test-equal "a spinning thread is cancelled" 'stopped-in-the-loop
  (let* ([started (make-atomic #f)]
         [finished (make-atomic #f)]
         [worker (go
                   (lambda ()
                     (atomic-set! started #t)
                     (spin (expt 2 33))
                     (atomic-set! finished #t)))])
    (let wait () (unless (atomic-ref started) (wait)))
    (sleep 0.05)
    (thread-cancel! worker)
    (guard (c [#t #t]) (thread-join worker))
    (if (atomic-ref finished) 'ran-to-the-end 'stopped-in-the-loop)))

(test-end "opt strip mining")
