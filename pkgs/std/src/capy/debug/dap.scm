;;; A debug adapter: the Debug Adapter Protocol over the standard input and output, for
;;; editors. `capy --dap` runs it.
;;;
;;; The program runs on a thread of its own while this one reads requests. A stopped program
;;; waits for a command; the frames it stopped with are plain data, which the requests for
;;; frames, variables and evaluation read here. What the program writes to its current output
;;; and error ports is sent as `output` events.

(library (capy debug dap)
  (export run-dap)
  (import (rnrs)
    (only (capy) current-output-port current-error-port load print-condition
      open-binary-fd-input-port open-binary-fd-output-port
      term/nonblocking!)
    (only (core parameters) parameterize)
    (only (capy concurrency) go make-channel channel-send channel-recv make-mutex with-mutex)
    (capy json)
    (capy json-rpc)
    (capy debug))

  (define in #f)
  (define out #f)
  (define write-lock (make-mutex))
  (define sequence 0)

  ;; Writes the message FIELDS, numbered. Both threads send.
  (define (send! fields)
    (with-mutex write-lock
      (set! sequence (+ sequence 1))
      (write-frame out (json->bytes (cons (cons 'seq sequence) fields)))))

  (define (respond! request body)
    (send! `((type . "response")
             (request_seq . ,(json-ref request 'seq))
             (success . #t)
             (command . ,(json-ref request 'command))
             (body . ,body))))

  (define (fail! request message)
    (send! `((type . "response")
             (request_seq . ,(json-ref request 'seq))
             (success . #f)
             (command . ,(json-ref request 'command))
             (message . ,message))))

  (define (event! name body)
    (send! `((type . "event") (event . ,name) (body . ,body))))

  ;; ---- the program ----

  (define program #f)
  (define stop-on-entry? #f)
  (define commands (make-channel 16))
  ;; the stop the program waits at, or #f while it runs
  (define current #f)
  ;; The values whose parts the client may ask for, by reference number, as long as the
  ;; program is stopped.
  (define handles (make-eqv-hashtable))
  (define last-handle 0)

  (define (handle! parts)
    (set! last-handle (+ last-handle 1))
    (hashtable-set! handles last-handle parts)
    last-handle)

  (define (condition-text c)
    (if (condition? c)
      (call-with-string-output-port (lambda (p) (print-condition c p)))
      (value->display c 400)))

  (define (on-stop stop)
    (let ([reason (stop-reason stop)])
      (set! current stop)
      (refresh-breakpoints!)
      (for-each
        (lambda (b)
          (when (breakpoint-resolved? b)
            (event! "breakpoint"
              `((reason . "changed")
                (breakpoint . ((id . ,(breakpoint-id b)) (verified . #t)))))))
        (breakpoints))
      (event! "stopped"
        (if (pair? reason)
          `((reason . "exception") (threadId . 1) (allThreadsStopped . #t)
            (text . ,(condition-text (cdr reason))))
          `((reason . ,(symbol->string reason)) (threadId . 1) (allThreadsStopped . #t))))
      (let ([command (channel-recv commands)])
        (set! current #f)
        (hashtable-clear! handles)
        command)))

  (define (output-port category)
    (make-custom-textual-output-port category
      (lambda (string start count)
        (when (> count 0)
          (event! "output"
            `((category . ,category) (output . ,(substring string start (+ start count))))))
        count)
      #f #f #f))

  (define (start-program!)
    (go (lambda ()
          (let ([stdout (output-port "stdout")]
                [stderr (output-port "stderr")]
                [status 0])
            (parameterize ([current-output-port stdout] [current-error-port stderr])
              (guard (c [#t
                         (set! status 1)
                         (put-string stderr (condition-text c))])
                (debug-run (lambda () (load program)) on-stop stop-on-entry?))
              (flush-output-port stdout)
              (flush-output-port stderr))
            (event! "exited" `((exitCode . ,status)))
            (event! "terminated" '())))))

  ;; ---- requests ----

  (define (frames) (if current (stop-frames current) '()))

  ;; The frame with the id ID: its position, counted from 1.
  (define (frame-by-id id)
    (let ([fs (frames)])
      (and (integer? id) (< 0 id (+ 1 (length fs))) (list-ref fs (- id 1)))))

  (define (basename path)
    (let loop ([i (- (string-length path) 1)])
      (cond
        [(< i 0) path]
        [(char=? (string-ref path i) #\/)
          (substring path (+ i 1) (string-length path))]
        [else (loop (- i 1))])))

  (define (stack-trace)
    (let loop ([fs (frames)] [i 1] [acc '()])
      (if (null? fs)
        (list->vector (reverse acc))
        (let ([f (car fs)])
          (loop (cdr fs) (+ i 1)
            (cons `((id . ,i)
                    (name . ,(frame-name f))
                    (line . ,(frame-line f))
                    (column . ,(+ 1 (frame-column f)))
                    (source . ((name . ,(basename (frame-file f))) (path . ,(frame-file f)))))
              acc))))))

  (define (variable name value)
    (let ([parts (value-children value)])
      `((name . ,name)
        (value . ,(value->display value 200))
        (type . ,(value-type value))
        (variablesReference . ,(if (null? parts) 0 (handle! parts))))))

  (define (variables reference)
    (list->vector
      (map (lambda (part) (variable (car part) (cdr part)))
        (hashtable-ref handles reference '()))))

  (define (breakpoint-body b)
    `((id . ,(breakpoint-id b))
      (verified . ,(breakpoint-resolved? b))
      (line . ,(breakpoint-line b))))

  (define (read-expression text)
    (read (open-string-input-port text)))

  (define (set-breakpoints! request arguments)
    (let ([path (json-ref arguments '(source path))]
          [wanted (vector->list (json-ref arguments 'breakpoints '#()))])
      (let ([new (set-file-breakpoints! path
                   (map (lambda (w)
                          (let ([condition (json-ref w 'condition)])
                            (cons (json-ref w 'line)
                              (and (string? condition) (> (string-length condition) 0)
                                (read-expression condition)))))
                     wanted))])
        (respond! request
          `((breakpoints . ,(list->vector (map breakpoint-body new))))))))

  (define (resume! request command body)
    (if current
      (begin
        (respond! request body)
        (channel-send commands command))
      (fail! request "the program is not stopped")))

  ;; Answers REQUEST. Returns #f when the session is over.
  (define (handle-request request)
    (let ([command (json-ref request 'command)]
          [arguments (json-ref request 'arguments '())])
      (case (string->symbol command)
        [(initialize)
          (respond! request
            '((supportsConfigurationDoneRequest . #t)
              (supportsConditionalBreakpoints . #t)
              (supportsEvaluateForHovers . #t)))
          (event! "initialized" '())]
        [(launch)
          (set! program (json-ref arguments 'program))
          (set! stop-on-entry? (eq? #t (json-ref arguments 'stopOnEntry #f)))
          (if (and (string? program) (file-exists? program))
            (respond! request '())
            (begin (set! program #f) (fail! request "launch needs the program to run")))]
        [(setBreakpoints) (set-breakpoints! request arguments)]
        [(setExceptionBreakpoints) (respond! request '())]
        [(configurationDone)
          (respond! request '())
          (when program (start-program!))]
        [(threads)
          (respond! request '((threads . #(((id . 1) (name . "main"))))))]
        [(stackTrace)
          (let ([trace (stack-trace)])
            (respond! request
              `((stackFrames . ,trace) (totalFrames . ,(vector-length trace)))))]
        [(scopes)
          (let ([frame (frame-by-id (json-ref arguments 'frameId))])
            (if frame
              (let ([parts (map (lambda (v)
                                  (cons (symbol->string (vector-ref v 0)) (vector-ref v 1)))
                             (frame-variables frame))])
                (respond! request
                  `((scopes . ,(vector `((name . "Locals")
                                         (variablesReference . ,(handle! parts))
                                         (expensive . #f)))))))
              (fail! request "no such frame")))]
        [(variables)
          (respond! request
            `((variables . ,(variables (json-ref arguments 'variablesReference)))))]
        [(evaluate)
          (let ([frame (frame-by-id (json-ref arguments 'frameId 1))])
            (if frame
              (guard (c [#t (fail! request (condition-text c))])
                (let* ([results (frame-evaluate frame
                                  (read-expression (json-ref arguments 'expression)))]
                       [value (if (null? results) (if #f #f) (car results))]
                       [v (variable "result" value)])
                  (respond! request
                    `((result . ,(cdr (assq 'value v)))
                      (type . ,(cdr (assq 'type v)))
                      (variablesReference . ,(cdr (assq 'variablesReference v)))))))
              (fail! request "the program is not stopped")))]
        [(continue) (resume! request 'continue '((allThreadsContinued . #t)))]
        [(next) (resume! request 'next '())]
        [(stepIn) (resume! request 'step '())]
        [(stepOut) (resume! request 'out '())]
        [(pause) (respond! request '()) (debug-pause!)]
        [(disconnect terminate) (respond! request '())]
        [else (fail! request (string-append "unsupported request " command))])
      (not (member command '("disconnect" "terminate")))))

  (define (run-dap)
    ;; Reading must park only this thread: the program runs while requests are awaited.
    (term/nonblocking! 0 #t)
    (set! in (open-binary-fd-input-port "debug adapter input" 0 'block))
    (set! out (open-binary-fd-output-port "debug adapter output" 1 'block))
    (let loop ()
      (let ([frame (read-frame in)])
        (unless (eof-object? frame)
          (let ([request (bytes->json frame)])
            (when (guard (c [#t (fail! request (condition-text c)) #t])
                    (handle-request request))
              (loop)))))))
)
