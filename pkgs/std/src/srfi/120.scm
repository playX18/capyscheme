;;; SRFI 120: Timer APIs.
;;;
;;; Each timer runs a scheduler goroutine (from `(capy concurrency)`) that keeps its tasks in a
;;; list, guarded by a read-write lock, and runs the due ones. The timer checks the list about
;;; every 5 ms. Times are in milliseconds for integer `when` and `period` arguments.
;;;
;;; Deviations from the specification:
;;; - Tasks run in a fresh dynamic environment, since Capy's goroutines do not inherit parameters.
;;; - Scheduling is polled rather than event-driven, so a task can run up to about 5 ms late.
;;; - A `when` value is an offset from the time of the call, not an absolute time.
(define-library (srfi 120)
  (export make-timer timer? timer-cancel! timer-schedule!
          timer-reschedule! timer-task-remove! timer-task-exists?
          make-timer-delta timer-delta?)
  (import (scheme base)
          (only (capy concurrency) go sleep make-rw-mutex
                rw-write-lock! rw-write-unlock!)
          (only (capy timer) after)
          (only (capy channel) channel-recv))
  (begin
    (define-record-type <%delta>
      (%make-delta ms)
      timer-delta?
      (ms delta-ms))

    (define (unit->ms unit)
      (cond ((eq? unit 'h) 3600000)
            ((eq? unit 'm) 60000)
            ((eq? unit 's) 1000)
            ((eq? unit 'ms) 1)
            ((eq? unit 'us) 0.001)
            ((eq? unit 'ns) 0.000001)
            (else (error "make-timer-delta: unsupported unit" unit))))

    (define (make-timer-delta n unit)
      (unless (integer? n) (error "make-timer-delta: not an integer" n))
      (unless (symbol? unit) (error "make-timer-delta: not a symbol" unit))
      (%make-delta (* n (unit->ms unit))))

    (define (delay->ms w who)
      (cond ((timer-delta? w) (delta-ms w))
            ((and (integer? w) (not (negative? w))) w)
            (else (error who "when/period must be a timer delta or non-negative integer" w))))

    (define-record-type <%timer>
      (%make-timer mutex tasks next-id alive? saved-error error-handler current)
      timer?
      (mutex timer-mutex)
      (tasks timer-tasks timer-tasks-set!)
      (next-id timer-next-id timer-next-id-set!)
      (alive? timer-alive? timer-alive?-set!)
      (saved-error timer-saved-error timer-saved-error-set!)
      (error-handler timer-error-handler)
      (current timer-current timer-current-set!))

    (define (%now) (channel-recv (after 0)))

    (define (lock! t) (rw-write-lock! (timer-mutex t)))
    (define (unlock! t) (rw-write-unlock! (timer-mutex t)))

    ;; Run due tasks outside the lock so tasks may schedule other tasks.
    (define (scheduler-loop t)
      (let loop ()
        (lock! t)
        (cond ((not (timer-alive? t)) (unlock! t))
              (else
               (let ((now (%now)))
                 (let collect ((es (timer-tasks t)) (due '()) (rest '()))
                   (cond ((null? es)
                          (timer-tasks-set! t (reverse rest))
                          (unlock! t)
                          (for-each (lambda (e) (run-task! t e)) (reverse due))
                          (sleep 0.005)
                          (loop))
                         ((<= (car (cdr (car es))) now)
                          (let ((e (car es)))
                            (if (car (cdr (cdr (cdr e))))
                                ;; periodic: next = when + period
                                (collect (cdr es) (cons e due)
                                         (cons (list (car e)
                                                     (+ (car (cdr e))
                                                        (car (cdr (cdr (cdr e)))))
                                                     (car (cdr (cdr e)))
                                                     (car (cdr (cdr (cdr e)))))
                                               rest))
                                (collect (cdr es) (cons e due) rest))))
                         (else (collect (cdr es) due (cons (car es) rest))))))))))

    ;; entry: (id deadline thunk period-or-#f)
    (define (run-task! t e)
      (lock! t)
      (timer-current-set! t (car e))
      (unlock! t)
      (guard (ex (else (handle-task-error! t ex)))
        ((car (cdr (cdr e))))
        (lock! t)
        (timer-current-set! t #f)
        (unlock! t))
      (lock! t)
      (timer-current-set! t #f)
      (unlock! t))

    (define (handle-task-error! t ex)
      (lock! t)
      (let ((h (timer-error-handler t)))
        (unlock! t)
        (if h
            (guard (ex2 (else (lock! t)
                              (timer-saved-error-set! t ex2)
                              (timer-alive?-set! t #f)
                              (unlock! t)))
              (h ex))
            (begin (lock! t)
                   (timer-saved-error-set! t ex)
                   (timer-alive?-set! t #f)
                   (unlock! t)))))

    (define (make-timer . maybe-handler)
      (let ((h (if (null? maybe-handler) #f (car maybe-handler))))
        (when (and h (not (procedure? h)))
          (error "make-timer: error handler must be a procedure" h))
        (let ((t (%make-timer (make-rw-mutex) '() 0 #t #f h #f)))
          (go (lambda () (scheduler-loop t)))
          t)))

    (define (check-live! t who)
      (unless (timer? t) (error who "not a timer" t))
      (unless (timer-alive? t) (error who "timer is stopped" t)))

    (define (timer-schedule! timer thunk at . maybe-period)
      (check-live! timer 'timer-schedule!)
      (unless (procedure? thunk) (error "timer-schedule!: not a procedure" thunk))
      (let ((wms (delay->ms at 'timer-schedule!))
            (pms (if (null? maybe-period) #f
                     (delay->ms (car maybe-period) 'timer-schedule!))))
        (when (and pms (< pms 0)) (error "timer-schedule!: negative period" pms))
        ;; period 0 cancels periodicity: the task runs once more, then stops
        (set! pms (and pms (not (zero? pms)) pms))
        (lock! timer)
        (let ((id (timer-next-id timer)))
          (timer-next-id-set! timer (+ id 1))
          (timer-tasks-set! timer
            (cons (list id (+ (%now) (/ wms 1000)) thunk
                        (and pms (/ pms 1000)))
                  (timer-tasks timer)))
          (unlock! timer)
          id)))

    (define (find-entry t id)
      (let loop ((es (timer-tasks t)))
        (cond ((null? es) #f)
              ((= (car (car es)) id) (car es))
              (else (loop (cdr es))))))

    (define (timer-reschedule! timer id at . maybe-period)
      (check-live! timer 'timer-reschedule!)
      (let ((wms (delay->ms at 'timer-reschedule!))
            (pms (if (null? maybe-period) #f
                     (delay->ms (car maybe-period) 'timer-reschedule!))))
        (set! pms (and pms (not (zero? pms)) pms))
        (lock! timer)
        (let ((e (find-entry timer id)))
          (cond ((not e) (unlock! timer)
                         (error "timer-reschedule!: unknown task id" id))
                ((eqv? (timer-current timer) id) (unlock! timer)
                 (error "timer-reschedule!: task cannot reschedule itself" id))
                (else
                 (timer-tasks-set! timer
                   (cons (list id (+ (%now) (/ wms 1000))
                               (car (cdr (cdr e))) (and pms (/ pms 1000)))
                         (let loop ((es (timer-tasks timer)))
                           (cond ((null? es) '())
                                 ((= (car (car es)) id) (cdr es))
                                 (else (cons (car es) (loop (cdr es))))))))
                 (unlock! timer)
                 id)))))

    (define (timer-task-remove! timer id)
      (unless (timer? timer) (error "timer-task-remove!: not a timer" timer))
      (lock! timer)
      (let ((e (find-entry timer id)))
        (cond ((not e) (unlock! timer) #f)
              ((eqv? (timer-current timer) id) (unlock! timer)
               (error "timer-task-remove!: task cannot remove itself" id))
              (else
               (timer-tasks-set! timer
                 (let loop ((es (timer-tasks timer)))
                   (cond ((null? es) '())
                         ((= (car (car es)) id) (cdr es))
                         (else (cons (car es) (loop (cdr es)))))))
               (unlock! timer)
               #t))))

    (define (timer-task-exists? timer id)
      (unless (timer? timer) (error "timer-task-exists?: not a timer" timer))
      (lock! timer)
      (let ((found? (and (find-entry timer id) #t)))
        (unlock! timer)
        found?))

    (define (timer-cancel! timer)
      (unless (timer? timer) (error "timer-cancel!: not a timer" timer))
      (lock! timer)
      (timer-alive?-set! timer #f)
      (timer-tasks-set! timer '())
      (let ((e (timer-saved-error timer)))
        (timer-saved-error-set! timer #f)
        (unlock! timer)
        (when e (raise e))))))
