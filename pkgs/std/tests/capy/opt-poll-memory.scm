(import (rnrs)
        (srfi 64)
        (capy concurrency))
(test-begin "opt poll memory")

(define limit 20000000)

(define (spin flag)
  (let loop ([n 0])
    (cond [(atomic-ref flag) 'seen]
          [(< n limit) (loop (+ n 1))]
          [else 'timeout])))

(test-equal "atomic set by another thread" 'seen
  (let* ([flag (make-atomic #f)]
         [result #f]
         [worker (go (lambda () (set! result (spin flag))))])
    (sleep 0.2)
    (atomic-set! flag #t)
    (thread-join worker)
    result))

(test-end "opt poll memory")
