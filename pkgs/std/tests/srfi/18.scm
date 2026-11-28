;;; SRFI 18 tests: threads, mutex states and ownership, timeouts, condition variables,
;;; termination and abandoned mutexes.
(import (rnrs) (srfi 64) (srfi 18))

(test-begin "srfi 18")

(test-group "threads"
  (test-assert (thread? (current-thread)))
  (test-assert (eq? (current-thread) (current-thread)))
  (let ([t (make-thread (lambda () 'v) 'worker)])
    (test-equal 'worker (thread-name t))
    (thread-specific-set! t 42)
    (test-equal 42 (thread-specific t))
    (test-assert (eq? t (thread-start! t)))
    (test-equal 'v (thread-join! t))
    (test-equal 'v (thread-join! t))
    (test-error (thread-start! t)))
  (let ([t (thread-start! (make-thread (lambda () (current-thread))))])
    (test-assert (eq? t (thread-join! t))))
  (test-assert (not (thread-name (make-thread (lambda () #f)))))
  (test-error (make-thread 5)))

(test-group "join outcomes"
  (let ([t (thread-start! (make-thread (lambda () (raise 'boom))))])
    (test-equal 'boom
      (guard (e [(uncaught-exception? e) (uncaught-exception-reason e)])
        (thread-join! t))))
  (let ([t (thread-start! (make-thread (lambda () (thread-sleep! 10))))])
    (test-equal 'late (thread-join! t 0.05 'late))
    (test-assert
      (guard (e [(join-timeout-exception? e) #t])
        (thread-join! t 0.01)
        #f))
    (thread-terminate! t)
    (test-assert
      (guard (e [(terminated-thread-exception? e) #t])
        (thread-join! t)
        #f)))
  (let ([t (make-thread (lambda () 'never))])
    (thread-terminate! t)
    (test-assert
      (guard (e [(terminated-thread-exception? e) #t])
        (thread-join! t)
        #f))))

(test-group "terminate unwinds"
  (let* ([unwound #f]
         [t (thread-start!
              (make-thread
                (lambda ()
                  (dynamic-wind
                    (lambda () #f)
                    (lambda () (thread-sleep! 10))
                    (lambda () (set! unwound #t))))))])
    (thread-sleep! 0.02)
    (thread-terminate! t)
    (test-assert unwound))
  (let ([t (thread-start! (make-thread (lambda () (thread-terminate! (current-thread)) 'no)))])
    (test-assert
      (guard (e [(terminated-thread-exception? e) #t])
        (thread-join! t)
        #f))))

(test-group "mutex"
  (let ([m (make-mutex 'm)])
    (test-assert (mutex? m))
    (test-equal 'm (mutex-name m))
    (mutex-specific-set! m 'data)
    (test-equal 'data (mutex-specific m))
    (test-equal 'not-abandoned (mutex-state m))
    (test-assert (mutex-lock! m))
    (test-assert (eq? (current-thread) (mutex-state m)))
    (mutex-unlock! m)
    (test-equal 'not-abandoned (mutex-state m))
    (mutex-lock! m #f #f)
    (test-equal 'not-owned (mutex-state m))
    ;; Any thread may unlock a mutex.
    (thread-join! (thread-start! (make-thread (lambda () (mutex-unlock! m)))))
    (test-equal 'not-abandoned (mutex-state m)))
  (let ([m (make-mutex)])
    (mutex-lock! m)
    (test-equal #f (thread-join! (thread-start! (make-thread (lambda () (mutex-lock! m 0.05))))))
    (test-equal #f (thread-join! (thread-start!
                                   (make-thread (lambda () (mutex-lock! m (seconds->time 0)))))))
    (mutex-unlock! m))
  (let ([m (make-mutex)] [count 0])
    (define (bump)
      (do ([i 0 (+ i 1)]) ((= i 500))
        (mutex-lock! m)
        (set! count (+ count 1))
        (mutex-unlock! m)))
    (let ([ts (map (lambda (i) (thread-start! (make-thread bump))) '(1 2 3 4))])
      (for-each thread-join! ts))
    (test-equal 2000 count)))

(test-group "abandoned"
  (let* ([m (make-mutex)]
         [t (thread-start! (make-thread (lambda () (mutex-lock! m) 'held)))])
    (test-equal 'held (thread-join! t))
    (test-equal 'abandoned (mutex-state m))
    (test-assert
      (guard (e [(abandoned-mutex-exception? e) #t])
        (mutex-lock! m)
        #f))
    ;; The exception is raised after the mutex is acquired.
    (test-assert (eq? (current-thread) (mutex-state m)))
    (mutex-unlock! m))
  ;; A waiter is woken when the owner is terminated.
  (let* ([m (make-mutex)]
         [owner (thread-start! (make-thread (lambda () (mutex-lock! m) (thread-sleep! 10))))])
    (thread-sleep! 0.02)
    (let ([waiter (thread-start!
                    (make-thread
                      (lambda ()
                        (guard (e [(abandoned-mutex-exception? e) 'abandoned])
                          (mutex-lock! m)
                          'clean))))])
      (thread-sleep! 0.02)
      (thread-terminate! owner)
      (test-equal 'abandoned (thread-join! waiter 2 'hung)))))

(test-group "condition variables"
  (let ([cv (make-condition-variable 'cv)])
    (test-assert (condition-variable? cv))
    (test-equal 'cv (condition-variable-name cv))
    (condition-variable-specific-set! cv 1)
    (test-equal 1 (condition-variable-specific cv)))
  (let ([m (make-mutex)] [cv (make-condition-variable)] [ready #f])
    (let ([consumer
           (thread-start!
             (make-thread
               (lambda ()
                 (let loop ()
                   (mutex-lock! m)
                   (if ready
                     (begin (mutex-unlock! m) 'got-it)
                     (begin (mutex-unlock! m cv 1) (loop)))))))])
      (thread-sleep! 0.02)
      (mutex-lock! m)
      (set! ready #t)
      (condition-variable-signal! cv)
      (mutex-unlock! m)
      (test-equal 'got-it (thread-join! consumer 2 'hung))))
  (let ([m (make-mutex)] [cv (make-condition-variable)])
    (mutex-lock! m)
    (test-equal #f (mutex-unlock! m cv 0.02))
    (test-equal 'not-abandoned (mutex-state m)))
  (let ([m (make-mutex)] [cv (make-condition-variable)] [n 0])
    (let ([ts (map (lambda (i)
                     (thread-start!
                       (make-thread
                         (lambda ()
                           (mutex-lock! m)
                           (set! n (+ n 1))
                           (mutex-unlock! m cv)
                           'woken))))
                '(1 2 3))])
      (let wait () (unless (= n 3) (thread-yield!) (wait)))
      (thread-sleep! 0.02)
      (mutex-lock! m)
      (condition-variable-broadcast! cv)
      (mutex-unlock! m)
      (test-equal '(woken woken woken) (map (lambda (t) (thread-join! t 2 'hung)) ts)))))

(test-group "time"
  (let ([t (current-time)])
    (test-assert (time? t))
    (test-assert (real? (time->seconds t)))
    (test-assert (time? (seconds->time 1.5)))
    (test-equal 1.5 (time->seconds (seconds->time 1.5))))
  (let ([start (time->seconds (current-time))])
    (thread-sleep! 0.05)
    (test-assert (>= (- (time->seconds (current-time)) start) 0.04)))
  (thread-sleep! (seconds->time 0)))

(test-group "exceptions"
  (test-equal 'x
    (call/cc
      (lambda (k)
        (with-exception-handler
          (lambda (e) (k e))
          (lambda () (raise 'x))))))
  (test-equal 11
    (with-exception-handler
      (lambda (e) (+ e 1))
      (lambda () ((current-exception-handler) 10)))))

(test-end "srfi 18")
