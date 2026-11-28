;;; SRFI 18: Multithreading support.
;;;
;;; Built on Capy's own threads, `(core thread)`. An SRFI 18 thread is a record around a Capy
;;; thread handle; mutexes are a state word (owner, abandoned) guarded by a native mutex and
;;; condition variable, so `mutex-lock!` can take an owner other than the caller, or none, and
;;; `mutex-unlock!` can atomically release and wait. Condition variables are the native ones.
;;; Threads started with `thread-start!` are detached: no thread scope waits for them.
;;;
;;; The condition objects are Capy's: `thread-join!` raises the same `&uncaught-exception` and
;;; `&terminated-thread-exception` as `thread-join` from `(capy concurrency)`, and
;;; `mutex-lock!` raises `&abandoned-mutex-exception`. Timeouts are either a time object
;;; (absolute) or a real number of seconds from now.
;;;
;;; Deviations from the specification:
;;; - `thread-terminate!` unwinds the thread, running its `dynamic-wind` after thunks.
;;; - A thread that was not created by `make-thread` (the primordial thread, or one started
;;;   with `go`) is wrapped on its first `current-thread` call. Mutexes it owns are not
;;;   abandoned when it ends unless it is terminated with `thread-terminate!`.
;;; - `current-exception-handler` returns a procedure that raises its argument continuably in
;;;   the dynamic environment where it is called, not where it was obtained.
(library (srfi 18)
  (export
    current-thread thread? make-thread thread-name thread-specific thread-specific-set!
    thread-start! thread-yield! thread-sleep! thread-terminate! thread-join!
    mutex? make-mutex mutex-name mutex-specific mutex-specific-set! mutex-state
    mutex-lock! mutex-unlock!
    condition-variable? make-condition-variable condition-variable-name
    condition-variable-specific condition-variable-specific-set!
    condition-variable-signal! condition-variable-broadcast!
    current-time time? time->seconds seconds->time
    current-exception-handler with-exception-handler raise
    join-timeout-exception? abandoned-mutex-exception? terminated-thread-exception?
    uncaught-exception? uncaught-exception-reason)
  (import
    (rnrs)
    (only (core primitives) make-thread-parameter)
    (only (scheme time) current-second)
    (prefix (core thread) core:)
    (only (core thread)
      abandoned-mutex-exception? terminated-thread-exception?
      uncaught-exception? uncaught-exception-reason
      &abandoned-mutex-exception &terminated-thread-exception &uncaught-exception))

  ;; --- Conditions ----------------------------------------------------------------------------

  (define-condition-type &join-timeout-exception &error
    make-join-timeout-exception join-timeout-exception?)

  (define make-uncaught
    (record-constructor (record-constructor-descriptor &uncaught-exception)))
  (define make-terminated
    (record-constructor (record-constructor-descriptor &terminated-thread-exception)))
  (define make-abandoned
    (record-constructor (record-constructor-descriptor &abandoned-mutex-exception)))

  (define (current-exception-handler)
    (lambda (obj) (raise-continuable obj)))

  ;; --- Time ----------------------------------------------------------------------------------

  (define-record-type (time make-time time?)
    (fields (immutable seconds time->seconds))
    (sealed #t))

  (define (current-time) (make-time (current-second)))

  (define (seconds->time s)
    (unless (real? s) (assertion-violation 'seconds->time "expected a real number" s))
    (make-time (inexact s)))

  ;; A timeout as an absolute deadline in seconds, or #f for none.
  (define (deadline who timeout)
    (cond
      [(not timeout) #f]
      [(time? timeout) (time->seconds timeout)]
      [(real? timeout) (+ (current-second) timeout)]
      [else (assertion-violation who "expected a time, a number of seconds or #f" timeout)]))

  (define (remaining dl) (- dl (current-second)))

  ;; --- Threads -------------------------------------------------------------------------------

  ;; `state` is new, runnable or terminated. `outcome` is (ok value ...), (exn obj) or (term).
  ;; `owned` lists the mutexes the thread owns. A foreign thread was not made by `make-thread`.
  (define-record-type (thread %make-thread thread?)
    (fields
      (immutable thunk thread-thunk)
      (immutable name thread-name)
      (mutable specific thread-specific thread-specific-set!)
      (mutable core thread-core thread-core-set!)
      (mutable state thread-state thread-state-set!)
      (mutable outcome thread-outcome thread-outcome-set!)
      (mutable owned thread-owned thread-owned-set!)
      (mutable watched? thread-watched? thread-watched-set!)
      (immutable foreign? thread-foreign?)
      (immutable lock thread-lock)
      (immutable cond thread-cond))
    (sealed #t))

  (define (new-thread thunk name core state foreign?)
    (%make-thread thunk name (if #f #f) core state #f '() #f foreign?
      (core:make-mutex) (core:make-condition-variable)))

  (define %self (make-thread-parameter #f))

  (define (current-thread)
    (or (%self)
        (let ([t (new-thread #f #f (core:current-thread) 'runnable #t)])
          (%self t)
          t)))

  (define make-thread
    (case-lambda
      [(thunk) (make-thread thunk #f)]
      [(thunk name)
       (unless (procedure? thunk) (assertion-violation 'make-thread "expected a thunk" thunk))
       (new-thread thunk name #f 'new #f)]))

  (define (check-thread who t)
    (unless (thread? t) (assertion-violation who "expected a thread" t)))

  (define-syntax with-lock
    (syntax-rules ()
      [(_ m body ...)
       (begin
         (core:mutex-acquire m)
         (let-values ([vals (begin body ...)])
           (core:mutex-release m)
           (apply values vals)))]))

  (define (finish! t outcome)
    (let ([owned
           (with-lock (thread-lock t)
             (if (memq (thread-state t) '(ending terminated))
               #f
               (let ([owned (thread-owned t)])
                 (thread-outcome-set! t outcome)
                 (thread-state-set! t 'ending)
                 (thread-owned-set! t '())
                 owned)))])
      (when owned
        (for-each (lambda (m) (abandon! m t)) owned)
        (with-lock (thread-lock t)
          (thread-state-set! t 'terminated)
          (core:condition-variable-broadcast (thread-cond t))))))

  (define (run t)
    (%self t)
    (let ([name (thread-name t)])
      (when (string? name) (core:set-thread-name! name)))
    (let ([outcome #f])
      (dynamic-wind
        (lambda () #f)
        (lambda ()
          (set! outcome
            (guard (e [#t (list 'exn e)])
              (call-with-values (thread-thunk t) (lambda vals (cons 'ok vals))))))
        (lambda () (finish! t (or outcome '(term)))))))

  (define (thread-start! t)
    (check-thread 'thread-start! t)
    (with-lock (thread-lock t)
      (unless (eq? (thread-state t) 'new)
        (assertion-violation 'thread-start! "thread was already started" t))
      (thread-state-set! t 'runnable)
      ;; Set under the lock, so `thread-terminate!` never sees a runnable thread without it.
      (thread-core-set! t (core:go-detached (lambda () (run t)))))
    t)

  (define (thread-yield!) (core:thread-yield))

  (define (thread-sleep! timeout)
    (let ([dl (deadline 'thread-sleep! timeout)])
      (unless dl (assertion-violation 'thread-sleep! "expected a timeout" timeout))
      (let ([s (remaining dl)])
        (when (> s 0) (core:thread-sleep s)))))

  ;; A foreign thread has no runner to record its end; a helper joins it instead.
  (define (watch-foreign! t)
    (let ([start?
           (with-lock (thread-lock t)
             (and (not (thread-watched? t))
                  (begin (thread-watched-set! t #t) #t)))])
      (when start?
        (core:go-detached
          (lambda ()
            (finish! t
              (guard (e [(core:uncaught-exception? e)
                         (list 'exn (core:uncaught-exception-reason e))]
                        [#t '(term)])
                (call-with-values (lambda () (core:thread-join (thread-core t)))
                  (lambda vals (cons 'ok vals))))))))))

  (define (thread-terminate! t)
    (check-thread 'thread-terminate! t)
    (let ([action
           (with-lock (thread-lock t)
             (case (thread-state t)
               [(terminated) 'none]
               ;; It is abandoning its mutexes; cancelling it now would leave some locked.
               [(ending) (if (eq? t (current-thread)) 'none 'wait)]
               [(new)
                (thread-outcome-set! t '(term))
                (thread-state-set! t 'terminated)
                (core:condition-variable-broadcast (thread-cond t))
                'none]
               [else (if (eq? t (current-thread)) 'self 'other)]))])
      (case action
        [(self)
         (finish! t '(term))
         (core:thread-cancel! (thread-core t))]
        [(wait) (wait-terminated t)]
        [(other)
         (core:thread-cancel! (thread-core t))
         (if (thread-foreign? t)
           (begin
             (guard (e [#t #f]) (core:thread-join (thread-core t)))
             (finish! t '(term)))
           ;; The runner records the end as it unwinds.
           (wait-terminated t))]
        [else (if #f #f)])))

  (define (wait-terminated t)
    (with-lock (thread-lock t)
      (let loop ()
        (unless (eq? (thread-state t) 'terminated)
          (core:condition-variable-wait (thread-cond t) (thread-lock t))
          (loop)))))

  (define (outcome-values t outcome)
    (case (car outcome)
      [(ok) (apply values (cdr outcome))]
      [(exn) (raise (make-uncaught (cadr outcome)))]
      [else (raise (make-terminated t))]))

  (define thread-join!
    (case-lambda
      [(t) (join t #f #f #f)]
      [(t timeout) (join t timeout #f #f)]
      [(t timeout timeout-val) (join t timeout #t timeout-val)]))

  (define (join t timeout default? default)
    (check-thread 'thread-join! t)
    (when (eq? t (current-thread))
      (assertion-violation 'thread-join! "a thread cannot join itself" t))
    (let ([dl (deadline 'thread-join! timeout)])
      (when (and (thread-foreign? t) (thread-core t))
        (watch-foreign! t))
      (let ([outcome
             (with-lock (thread-lock t)
               (let loop ()
                 (cond
                   [(eq? (thread-state t) 'terminated) (thread-outcome t)]
                   [(not dl)
                    (core:condition-variable-wait (thread-cond t) (thread-lock t))
                    (loop)]
                   [else
                    (let ([s (remaining dl)])
                      (if (<= s 0)
                        #f
                        (begin
                          (core:condition-variable-wait (thread-cond t) (thread-lock t) s)
                          (loop))))])))])
        (cond
          [outcome (outcome-values t outcome)]
          [default? default]
          [else
           (raise (condition (make-join-timeout-exception)
                    (make-who-condition 'thread-join!)
                    (make-message-condition "timed out waiting for the thread")
                    (make-irritants-condition (list t))))]))))

  ;; --- Mutexes -------------------------------------------------------------------------------

  ;; `state` is unlocked, abandoned or locked; `owner` is the owning thread or #f.
  (define-record-type (mutex %make-mutex mutex?)
    (fields
      (immutable name mutex-name)
      (mutable specific mutex-specific mutex-specific-set!)
      (mutable state %mutex-state %mutex-state-set!)
      (mutable owner mutex-owner mutex-owner-set!)
      (immutable lock mutex-lock)
      (immutable cond mutex-cond))
    (sealed #t))

  (define make-mutex
    (case-lambda
      [() (make-mutex #f)]
      [(name)
       (%make-mutex name (if #f #f) 'unlocked #f (core:make-mutex)
         (core:make-condition-variable))]))

  (define (check-mutex who m)
    (unless (mutex? m) (assertion-violation who "expected a mutex" m)))

  (define (mutex-state m)
    (check-mutex 'mutex-state m)
    (with-lock (mutex-lock m)
      (case (%mutex-state m)
        [(locked) (or (mutex-owner m) 'not-owned)]
        [(abandoned) 'abandoned]
        [else 'not-abandoned])))

  ;; The owner `t` ended while owning `m`.
  (define (abandon! m t)
    (with-lock (mutex-lock m)
      (when (eq? (mutex-owner m) t)
        (%mutex-state-set! m 'abandoned)
        (mutex-owner-set! m #f)
        (core:condition-variable-broadcast (mutex-cond m)))))

  (define mutex-lock!
    (case-lambda
      [(m) (lock! m #f (current-thread))]
      [(m timeout) (lock! m timeout (current-thread))]
      [(m timeout owner) (lock! m timeout owner)]))

  (define (lock! m timeout owner)
    (check-mutex 'mutex-lock! m)
    (when owner (check-thread 'mutex-lock! owner))
    (let ([dl (deadline 'mutex-lock! timeout)])
      (let ([result
             (with-lock (mutex-lock m)
               (let loop ()
                 (cond
                   [(not (eq? (%mutex-state m) 'locked))
                    (let ([was-abandoned? (eq? (%mutex-state m) 'abandoned)])
                      (take! m owner)
                      (if was-abandoned? 'abandoned 'ok))]
                   [(not dl)
                    (core:condition-variable-wait (mutex-cond m) (mutex-lock m))
                    (loop)]
                   [else
                    (let ([s (remaining dl)])
                      (if (<= s 0)
                        'timeout
                        (begin
                          (core:condition-variable-wait (mutex-cond m) (mutex-lock m) s)
                          (loop))))])))])
        (case result
          [(ok) #t]
          [(timeout) #f]
          [else (raise (make-abandoned m))]))))

  ;; Locks `m` for `owner`. Called with the mutex's lock held. A terminated owner leaves the
  ;; mutex abandoned, as the SRFI says.
  (define (take! m owner)
    (cond
      [(not owner)
       (%mutex-state-set! m 'locked)
       (mutex-owner-set! m #f)]
      [(with-lock (thread-lock owner)
         (and (not (memq (thread-state owner) '(ending terminated)))
              (begin (thread-owned-set! owner (cons m (thread-owned owner))) #t)))
       (%mutex-state-set! m 'locked)
       (mutex-owner-set! m owner)]
      [else
       (%mutex-state-set! m 'abandoned)
       (mutex-owner-set! m #f)]))

  (define (disown! m t)
    (with-lock (thread-lock t)
      (thread-owned-set! t (remq m (thread-owned t)))))

  (define mutex-unlock!
    (case-lambda
      [(m) (unlock! m #f #f)]
      [(m cv) (unlock! m cv #f)]
      [(m cv timeout) (unlock! m cv timeout)]))

  (define (unlock! m cv timeout)
    (check-mutex 'mutex-unlock! m)
    (when cv (check-condition-variable 'mutex-unlock! cv))
    (let ([dl (deadline 'mutex-unlock! timeout)])
      (with-lock (mutex-lock m)
        (let ([owner (mutex-owner m)])
          (when owner (disown! m owner)))
        (%mutex-state-set! m 'unlocked)
        (mutex-owner-set! m #f)
        (core:condition-variable-broadcast (mutex-cond m))
        (cond
          [(not cv) #t]
          [(not dl)
           (core:condition-variable-wait (condition-variable-native cv) (mutex-lock m))
           #t]
          [else
           (let ([s (remaining dl)])
             (and (> s 0)
                  (core:condition-variable-wait (condition-variable-native cv)
                    (mutex-lock m) s)))]))))

  ;; --- Condition variables -------------------------------------------------------------------

  (define-record-type (condition-variable %make-condition-variable condition-variable?)
    (fields
      (immutable name condition-variable-name)
      (mutable specific condition-variable-specific condition-variable-specific-set!)
      (immutable native condition-variable-native))
    (sealed #t))

  (define make-condition-variable
    (case-lambda
      [() (make-condition-variable #f)]
      [(name) (%make-condition-variable name (if #f #f) (core:make-condition-variable))]))

  (define (check-condition-variable who cv)
    (unless (condition-variable? cv)
      (assertion-violation who "expected a condition variable" cv)))

  (define (condition-variable-signal! cv)
    (check-condition-variable 'condition-variable-signal! cv)
    (core:condition-variable-signal (condition-variable-native cv)))

  (define (condition-variable-broadcast! cv)
    (check-condition-variable 'condition-variable-broadcast! cv)
    (core:condition-variable-broadcast (condition-variable-native cv))))
