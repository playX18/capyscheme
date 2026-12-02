;;; An in-process debugger: breakpoints, stepping, frames and their variables, and a
;;; debugger on the terminal.
;;;
;;; The runtime must have been started with `--debuggable` (`--debugger` and `--dap` imply
;;; it): it then compiles at debug level 0 and runs the Rust engine. Only code compiled like
;;; that can be stopped in or looked into; libraries compiled without `-g` run through.
;;;
;;; `(debug-run thunk handler stop-on-entry?)` runs THUNK. Each time the program stops, it
;;; calls `(handler stop)`, which returns how to go on: `continue`, `step` (the next line
;;; anywhere), `next` (the next line of this procedure or its callers) or `out` (until this
;;; procedure returns). One thread at a time is debugged.

(library (capy debug)
  (export
    debug-run debug-program debug-pause!
    ;; breakpoints
    add-breakpoint! remove-breakpoint! set-file-breakpoints! breakpoints
    breakpoint? breakpoint-id breakpoint-file breakpoint-line breakpoint-condition
    breakpoint-resolved? refresh-breakpoints!
    ;; stops and frames
    stop? stop-reason stop-frames
    frame-name frame-file frame-line frame-column frame-variables frame-evaluate
    frame-disassembly
    ;; values
    value->display value-type value-children
    ;; the terminal debugger
    make-terminal-handler)
  (import (rnrs)
    (only (capy) %debug-hook! %debug-breakpoints! %debug-step! %debuggable? %raise-frames
      %eval-in-frame shadow-stack load current-namespace
      print-condition canonicalize-path-string disassembly))

  ;; ---- breakpoints ----

  (define-record-type (breakpoint make-breakpoint breakpoint?)
    (fields id file line condition (mutable resolved breakpoint-resolved? set-resolved!)))

  (define all-breakpoints '())
  (define last-id 0)

  (define (breakpoints) (reverse all-breakpoints))

  ;; Tells the runtime the breakpoints, and notes which are set in code loaded by now.
  (define (refresh-breakpoints!)
    (let ([resolved (%debug-breakpoints!
                      (map (lambda (b) (cons (breakpoint-file b) (breakpoint-line b)))
                        all-breakpoints))])
      (for-each set-resolved! all-breakpoints resolved)))

  ;; The name code knows FILE by: its canonical path when there is such a file.
  (define (source-name file)
    (if (file-exists? file) (canonicalize-path-string file) file))

  (define (new-breakpoint file line condition)
    (set! last-id (+ last-id 1))
    (make-breakpoint last-id (source-name file) line condition #f))

  ;; A breakpoint at LINE of FILE, which stops only when the expression CONDITION, if not
  ;; #f, is true in the frame.
  (define (add-breakpoint! file line condition)
    (let ([b (new-breakpoint file line condition)])
      (set! all-breakpoints (cons b all-breakpoints))
      (refresh-breakpoints!)
      b))

  (define (remove-breakpoint! file line)
    (let ([file (source-name file)])
      (set! all-breakpoints
        (filter (lambda (b)
                  (not (and (string=? file (breakpoint-file b)) (= line (breakpoint-line b)))))
          all-breakpoints)))
    (refresh-breakpoints!))

  ;; Replaces the breakpoints of FILE with those of WANTED, a list of (line . condition).
  (define (set-file-breakpoints! file wanted)
    (let ([new (map (lambda (w) (new-breakpoint file (car w) (cdr w))) wanted)])
      (set! all-breakpoints
        (append (reverse new)
          (let ([file (source-name file)])
            (filter (lambda (b) (not (string=? file (breakpoint-file b)))) all-breakpoints))))
      (refresh-breakpoints!)
      new))

  ;; ---- frames ----

  ;; A frame is #(source procedure arguments name definition-source variables). A source
  ;; is a vector of the file, the line and the column.
  (define (frame-name frame)
    (let ([name (vector-ref frame 3)])
      (if name (symbol->string* name) "<anonymous>")))
  (define (symbol->string* x) (if (symbol? x) (symbol->string x) x))
  (define (frame-file frame) (vector-ref (vector-ref frame 0) 0))
  (define (frame-line frame) (vector-ref (vector-ref frame 0) 1))
  (define (frame-column frame) (vector-ref (vector-ref frame 0) 2))

  ;; The bytecode of FRAME's procedure with the instruction it is at marked, or #f for a
  ;; procedure that has no frame of its own.
  (define (frame-disassembly frame)
    (let ([procedure (vector-ref frame 1)]
          [pc (vector-ref frame 6)])
      (and (procedure? procedure)
        (if pc (disassembly procedure pc) (disassembly procedure)))))

  ;; The variables of FRAME as (name value box) vectors, of each name the innermost.
  (define (frame-variables frame)
    (let loop ([vs (reverse (or (vector-ref frame 5) '()))] [seen '()] [acc '()])
      (cond
        [(null? vs) acc]
        [(memq (vector-ref (car vs) 0) seen) (loop (cdr vs) seen acc)]
        [else (loop (cdr vs) (cons (vector-ref (car vs) 0) seen) (cons (car vs) acc))])))

  ;; The frames that can be looked into: those of code compiled for debugging.
  (define (debuggable-frames frames)
    (filter (lambda (f) (and (vector-ref f 5) (vector? (vector-ref f 0)))) frames))

  ;; Evaluates EXPRESSION where FRAME's variables are bound, in the environment of the
  ;; program, and returns the list of its values. Assigning a variable the program assigns
  ;; changes it in the program; assigning another changes only the evaluation.
  (define (frame-evaluate frame expression)
    (%eval-in-frame (frame-variables frame) expression (current-namespace)))

  ;; ---- stopping ----

  (define-record-type (stop make-stop stop?)
    (fields reason frames))

  (define handler #f)
  (define mode 'continue)
  (define start-depth 0)
  (define start-location #f)
  ;; whether the handler is running: a stop it causes is passed over
  (define handling? #f)

  (define (location frame)
    (and (vector? (vector-ref frame 0)) (cons (frame-file frame) (frame-line frame))))

  (define (step-done? here depth)
    (case mode
      [(entry pause) #t]
      [(step) (or (not (equal? here start-location)) (not (= depth start-depth)))]
      [(next) (or (< depth start-depth)
                (and (= depth start-depth) (not (equal? here start-location))))]
      [(out) (< depth start-depth)]
      [else #f]))

  ;; Whether the condition of a breakpoint at the frame's line holds. A condition that
  ;; raises stops, so that its mistake is seen.
  (define (condition-holds? frame)
    (let ([here (filter
                  (lambda (b)
                    (and (= (breakpoint-line b) (frame-line frame))
                      (same-file? (breakpoint-file b) (frame-file frame))))
                  all-breakpoints)])
      (or (null? here)
        (exists
          (lambda (b)
            (or (not (breakpoint-condition b))
              (guard (c [#t #t])
                (car (frame-evaluate frame (breakpoint-condition b))))))
          here))))

  (define (same-file? a b)
    (let* ([long (if (>= (string-length a) (string-length b)) a b)]
           [short (if (eq? long a) b a)]
           [at (- (string-length long) (string-length short))])
      (and (string=? short (substring long at (string-length long)))
        (or (= at 0) (char=? (string-ref long (- at 1)) #\/)))))

  (define (resume! command here depth)
    (set! mode command)
    (set! start-location here)
    (set! start-depth depth)
    (%debug-step! (not (eq? command 'continue))))

  (define (call-handler reason frames)
    (set! handling? #t)
    (let ([command (handler (make-stop reason frames))])
      (set! handling? #f)
      command))

  (define (on-trap frames at-breakpoint?)
    (unless (or handling? (null? frames))
      (let* ([top (car frames)]
             [here (location top)]
             [depth (length frames)]
             [reason
               (cond
                 [(not here) #f]
                 [(and at-breakpoint? (begin (set! handling? #t)
                                        (let ([holds (condition-holds? top)])
                                          (set! handling? #f)
                                          holds)))
                   'breakpoint]
                 [(step-done? here depth) (if (memq mode '(entry pause)) mode 'step)]
                 [else #f])])
        (when reason
          (resume! (call-handler reason (debuggable-frames frames)) here depth)))))

  ;; Stops the running program at its next stop point.
  (define (debug-pause!)
    (set! mode 'pause)
    (%debug-step! #t))

  (define (debug-run thunk on-stop stop-on-entry?)
    (unless (%debuggable?)
      (error 'debug-run "the runtime was not started with --debuggable"))
    (set! handler on-stop)
    (dynamic-wind
      (lambda ()
        (%debug-hook! on-trap)
        (refresh-breakpoints!)
        (set! mode (if stop-on-entry? 'entry 'continue))
        (%debug-step! stop-on-entry?))
      (lambda ()
        (with-exception-handler
          (lambda (c)
            ;; an error nothing in the program handles
            (unless (or handling? (warning? c))
              (call-handler (cons 'exception c)
                (debuggable-frames (append (%raise-frames c) (shadow-stack)))))
            (raise-continuable c))
          thunk))
      (lambda ()
        (%debug-step! #f)
        (%debug-hook! #f))))

  ;; ---- values ----

  (define max-items 100)

  ;; VALUE as one line of at most about LIMIT characters.
  (define (value->display value limit)
    (let-values ([(port get) (open-string-output-port)])
      (let ([used 0])
        (define (emit! s)
          (set! used (+ used (string-length s)))
          (put-string port s))
        (define (written x)
          (call-with-string-output-port (lambda (p) (write x p))))
        (define (show x depth)
          (cond
            [(> used limit) (emit! "...")]
            [(pair? x)
              (if (> depth 4)
                (emit! "(...)")
                (begin
                  (emit! "(")
                  (let loop ([x x] [first #t])
                    (cond
                      [(> used limit) (emit! " ...")]
                      [(pair? x)
                        (unless first (emit! " "))
                        (show (car x) (+ depth 1))
                        (loop (cdr x) #f)]
                      [(not (null? x))
                        (emit! " . ")
                        (show x (+ depth 1))]))
                  (emit! ")")))]
            [(vector? x)
              (if (> depth 4)
                (emit! "#(...)")
                (begin
                  (emit! "#(")
                  (let ([n (vector-length x)])
                    (do ([i 0 (+ i 1)]) ((or (= i n) (> used limit))
                                          (when (< i n) (emit! " ...")))
                      (unless (= i 0) (emit! " "))
                      (show (vector-ref x i) (+ depth 1))))
                  (emit! ")")))]
            [(string? x)
              (if (> (string-length x) limit)
                (emit! (string-append (written (substring x 0 limit)) "..."))
                (emit! (written x)))]
            [else (emit! (written x))]))
        (show value 0)
        (get))))

  (define (value-type value)
    (cond
      [(pair? value) "pair"]
      [(null? value) "empty list"]
      [(boolean? value) "boolean"]
      [(fixnum? value) "fixnum"]
      [(flonum? value) "flonum"]
      [(number? value) "number"]
      [(char? value) "char"]
      [(string? value) "string"]
      [(symbol? value) "symbol"]
      [(vector? value) "vector"]
      [(bytevector? value) "bytevector"]
      [(procedure? value) "procedure"]
      [(hashtable? value) "hashtable"]
      [(record? value) (symbol->string (record-type-name (record-rtd value)))]
      [else "object"]))

  (define (indexed count ref)
    (let loop ([i (- (min count max-items) 1)] [acc '()])
      (if (< i 0)
        acc
        (loop (- i 1) (cons (cons (number->string i) (ref i)) acc)))))

  ;; The fields of the record VALUE, those of its parent types first.
  (define (record-fields value)
    (let loop ([rtd (record-rtd value)] [acc '()])
      (if (not rtd)
        acc
        (let* ([names (record-type-field-names rtd)]
               [fields
                 (let each ([i 0])
                   (if (= i (vector-length names))
                     '()
                     (cons (cons (symbol->string (vector-ref names i))
                             ((record-accessor rtd i) value))
                       (each (+ i 1)))))])
          (loop (record-type-parent rtd) (append fields acc))))))

  ;; The parts of VALUE as (name . value) pairs, none for an atom.
  (define (value-children value)
    (cond
      [(pair? value)
        (if (list? value)
          (let ([v (list->vector value)])
            (indexed (vector-length v) (lambda (i) (vector-ref v i))))
          (list (cons "car" (car value)) (cons "cdr" (cdr value))))]
      [(vector? value) (indexed (vector-length value) (lambda (i) (vector-ref value i)))]
      [(bytevector? value)
        (indexed (bytevector-length value) (lambda (i) (bytevector-u8-ref value i)))]
      [(hashtable? value)
        (let-values ([(keys values) (hashtable-entries value)])
          (indexed (vector-length keys)
            (lambda (i) (cons (vector-ref keys i) (vector-ref values i)))))]
      [(record? value) (guard (c [#t '()]) (record-fields value))]
      [else '()]))

  ;; ---- the terminal debugger ----

  (define help
    "  bt                      the frames
  frame N                 look into frame N
  locals                  the variables of the frame
  p EXPR                  evaluate EXPR in the frame
  disasm                  the bytecode of the frame
  break FILE:LINE [EXPR]  stop there, when EXPR is true
  delete FILE:LINE        remove a breakpoint
  breakpoints             list them
  step | s                to the next line
  next | n                to the next line, over calls
  out                     until this procedure returns
  continue | c            run
  quit | q                end the program
")

  (define (split-word line)
    (let ([n (string-length line)])
      (let skip ([i 0])
        (cond
          [(and (< i n) (char-whitespace? (string-ref line i))) (skip (+ i 1))]
          [else
            (let word ([j i])
              (if (and (< j n) (not (char-whitespace? (string-ref line j))))
                (word (+ j 1))
                (let gap ([k j])
                  (if (and (< k n) (char-whitespace? (string-ref line k)))
                    (gap (+ k 1))
                    (values (substring line i j) (substring line k n))))))]))))

  ;; "FILE:LINE" as (values file line), or #f twice.
  (define (parse-place text)
    (let loop ([i (- (string-length text) 1)])
      (cond
        [(< i 0) (values #f #f)]
        [(char=? (string-ref text i) #\:)
          (let ([line (string->number (substring text (+ i 1) (string-length text)))])
            (if (and line (fixnum? line))
              (values (substring text 0 i) line)
              (values #f #f)))]
        [else (loop (- i 1))])))

  ;; A handler for `debug-run` that reads commands from IN and writes to OUT.
  (define (make-terminal-handler in out)
    (define (say . parts)
      (for-each
        (lambda (p) (if (string? p) (put-string out p) (write p out)))
        parts)
      (newline out)
      (flush-output-port out))
    (define (place frame)
      (string-append (frame-name frame) " at " (frame-file frame) ":"
        (number->string (frame-line frame)) ":" (number->string (frame-column frame))))
    (define (show-variables frame)
      (let ([variables (frame-variables frame)])
        (if (null? variables)
          (say "  no variables")
          (for-each
            (lambda (v)
              (say "  " (symbol->string (vector-ref v 0)) " = "
                (value->display (vector-ref v 1) 200)))
            variables))))
    (define (report-condition c)
      (put-string out "  ")
      (if (condition? c) (print-condition c out) (say (value->display c 200)))
      (flush-output-port out))
    (lambda (stop)
      (let* ([frames (stop-frames stop)]
             [reason (stop-reason stop)]
             [current 0])
        (define (frame)
          (and (< current (length frames)) (list-ref frames current)))
        (if (pair? reason)
          (begin
            (say "Stopped: uncaught exception")
            (report-condition (cdr reason)))
          (say "Stopped (" (symbol->string reason) ")"))
        (when (frame) (say "  " (place (frame))))
        (let prompt ()
          (put-string out "(capy-debug) ")
          (flush-output-port out)
          (let ([line (get-line in)])
            (if (eof-object? line)
              'continue
              (let-values ([(command argument) (split-word line)])
                (case (string->symbol command)
                  [(c continue) 'continue]
                  [(s step) 'step]
                  [(n next) 'next]
                  [(out finish) 'out]
                  [(q quit) (exit 0)]
                  [(bt backtrace)
                    (let loop ([fs frames] [i 0])
                      (unless (null? fs)
                        (say (if (= i current) "* " "  ") i ". " (place (car fs)))
                        (loop (cdr fs) (+ i 1))))
                    (prompt)]
                  [(frame f)
                    (let ([n (string->number argument)])
                      (if (and n (fixnum? n) (< -1 n (length frames)))
                        (begin (set! current n) (say "  " (place (frame))))
                        (say "  no such frame")))
                    (prompt)]
                  [(locals)
                    (if (frame) (show-variables (frame)) (say "  no frame"))
                    (prompt)]
                  [(disasm)
                    (let ([listing (and (frame) (frame-disassembly (frame)))])
                      (if listing
                        (put-string out listing)
                        (say "  no bytecode for this frame")))
                    (prompt)]
                  [(p print)
                    (guard (c [#t (report-condition c)])
                      (let ([expression (read (open-string-input-port argument))])
                        (if (frame)
                          (for-each (lambda (v) (say "  " (value->display v 400)))
                            (frame-evaluate (frame) expression))
                          (say "  no frame"))))
                    (prompt)]
                  [(break b)
                    (let*-values ([(where condition) (split-word argument)]
                                  [(file line) (parse-place where)])
                      (if file
                        (let ([b (add-breakpoint! file line
                                   (and (> (string-length condition) 0)
                                     (guard (c [#t #f])
                                       (read (open-string-input-port condition)))))])
                          (say "  breakpoint at " file ":" line
                            (if (breakpoint-resolved? b) "" " (no code there yet)")))
                        (say "  usage: break FILE:LINE [EXPR]")))
                    (prompt)]
                  [(delete)
                    (let-values ([(file line) (parse-place argument)])
                      (if file
                        (remove-breakpoint! file line)
                        (say "  usage: delete FILE:LINE")))
                    (prompt)]
                  [(breakpoints)
                    (refresh-breakpoints!)
                    (for-each
                      (lambda (b)
                        (say "  " (breakpoint-file b) ":" (breakpoint-line b)
                          (if (breakpoint-resolved? b) "" " (no code there yet)")))
                      (breakpoints))
                    (prompt)]
                  [(help h ?) (put-string out help) (prompt)]
                  [else
                    (unless (string=? command "") (say "  unknown command, try help"))
                    (prompt)]))))))))

  ;; Runs the program in FILE under the terminal debugger, stopped before it starts.
  (define (debug-program file)
    (debug-run
      (lambda () (load file))
      (make-terminal-handler (current-input-port) (current-output-port))
      #t))
)
