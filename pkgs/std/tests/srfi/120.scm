;;; The tests wait for the timer thread, so they use short delays.
(import (rnrs) (srfi 64) (srfi 120) (only (capy concurrency) sleep))

(test-begin "srfi 120")

(define (wait-until pred)
  (let loop ([n 0])
    (cond [(pred) #t]
          [(> n 400) #f]
          [else (sleep 0.005) (loop (+ n 1))])))

(test-group "deltas"
  (test-assert (timer-delta? (make-timer-delta 5 's)))
  (test-assert (not (timer-delta? 5)))
  (test-assert (timer? (make-timer)))
  (test-assert (not (timer? 'x)))
  (test-error (make-timer-delta 1.5 's))
  (test-error (make-timer-delta 1 "s")))

(test-group "scheduling"
  (let* ([t (make-timer)]
         [ran #f]
         [id (timer-schedule! t (lambda () (set! ran #t)) 0)])
    (test-assert (wait-until (lambda () ran)))
    (test-assert (wait-until (lambda () (not (timer-task-exists? t id)))))
    (timer-cancel! t))
  (let* ([t (make-timer)]
         [ran #f]
         [id (timer-schedule! t (lambda () (set! ran #t)) 100000)])
    (test-assert (timer-task-remove! t id))
    (test-assert (not (timer-task-remove! t id)))
    (test-assert (not (timer-task-exists? t id)))
    (timer-cancel! t)
    (test-assert (not ran)))
  (let* ([t (make-timer)]
         [count 0]
         [id (timer-schedule! t (lambda () (set! count (+ count 1))) 0 (make-timer-delta 5 'ms))])
    (test-assert (wait-until (lambda () (>= count 3))))
    (timer-cancel! t)
    (test-assert (>= count 3)))
  (let* ([t (make-timer)]
         [ran #f]
         [id (timer-schedule! t (lambda () (set! ran #t)) 100000)])
    (test-equal id (timer-reschedule! t id 0))
    (test-assert (wait-until (lambda () ran)))
    (timer-cancel! t)))

(test-group "error handling"
  (let* ([seen #f]
         [t (make-timer (lambda (e) (set! seen #t)))])
    (timer-schedule! t (lambda () (error "boom")) 0)
    (test-assert (wait-until (lambda () seen)))
    (timer-cancel! t))
  (let* ([ran #f]
         [t (make-timer)])
    (timer-schedule! t (lambda () (set! ran #t) (error "boom")) 0)
    (test-assert (wait-until (lambda () ran)))
    ; the error is saved a little after the task has started, so cancel until it shows up
    (test-assert (wait-until (lambda () (guard (e [else #t]) (timer-cancel! t) #f))))))

(test-end "srfi 120")
