(define (spawn n body)
  (let loop ([i 0] [acc '()])
    (if (= i n)
      (reverse acc)
      (loop (+ i 1) (cons (go (lambda () (body i))) acc)))))

(define (join-all threads) (for-each thread-join threads))
