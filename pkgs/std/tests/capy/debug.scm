;; The debuggers, driven as separate processes: the terminal debugger through its
;; standard input, and the debug adapter through the Debug Adapter Protocol.
(import (rnrs) (srfi 64) (capy process) (capy json) (capy json-rpc)
  (only (capy) executable-path microsecond delete-file
    canonicalize-path-string))

(test-begin "capy debug")

(define program
  (string-append "/tmp/capy-debug-test-" (number->string (microsecond)) ".scm"))

(when (file-exists? program) (delete-file program))
(call-with-output-file program
  (lambda (port)
    (for-each (lambda (line) (put-string port line) (newline port))
      '("(import (rnrs))"                                ; 1
        "(define (area w h)"                             ; 2
        "  (let ([product (* w h)])"                      ; 3
        "    product))"                                  ; 4
        "(define (main)"                                 ; 5
        "  (define total 0)"                             ; 6
        "  (let loop ([i 1])"                            ; 7
        "    (when (<= i 3)"                             ; 8
        "      (set! total (+ total (area i 10)))"       ; 9
        "      (loop (+ i 1))))"                         ; 10
        "  (display \"total \")"                         ; 11
        "  (display total)"                              ; 12
        "  (newline))"                                   ; 13
        "(main)"))))                                     ; 14

(define (at line)
  (string-append (canonicalize-path-string program) ":" (number->string line)))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) #f]
        [(string=? (substring text i (+ i m)) part) #t]
        [else (loop (+ i 1))]))))

;; ---- the terminal debugger ----

;; The output of a session that reads the lines `commands'.
(define (session . commands)
  (let ([p (spawn (executable-path) (list "--debugger" program)
             #:stdin 'pipe #:stdout 'string #:stderr 'stdout)])
    (put-bytevector (process-stdin p)
      (string->utf8
        (apply string-append (map (lambda (c) (string-append c "\n")) commands))))
    (close-port (process-stdin p))
    (process-wait p)
    (process-stdout-string p)))

(let ([out (session
             (string-append "break " (at 4))
             "c"
             "locals"
             "p (+ w h)"
             "bt"
             (string-append "delete " (at 4))
             (string-append "break " (at 9) " (= i 3)")
             "c"
             "p total"
             "p (set! total 1000)"
             "c")])
  (test-assert "stops before the program" (contains? out "Stopped (entry)"))
  (test-assert "stops at a breakpoint" (contains? out (string-append "area at " (at 4))))
  (test-assert "shows an argument" (contains? out "w = 1"))
  (test-assert "shows a local" (contains? out "product = 10"))
  (test-assert "evaluates in the frame" (contains? out "  11\n"))
  (test-assert "lists the callers" (contains? out (string-append "loop at " (at 9))))
  (test-assert "a condition picks the iteration" (contains? out "  30\n"))
  (test-assert "assigning a variable changes the program" (contains? out "total 1030")))

(let ([out (session
             (string-append "break " (at 4))
             "c"
             "disasm"
             "frame 1"
             "disasm"
             "q")])
  (test-assert "marks the instruction a frame is stopped at"
    (contains? out (string-append "*> ")))
  (test-assert "lists the instructions a breakpoint patched"
    (not (or (contains? out "(trap") (contains? out ".byte"))))
  (test-assert "marks where a caller resumes" (contains? out "-> ")))

(let ([out (session
             (string-append "break " (at 9))
             "c"
             "s"
             "s"
             "out"
             (string-append "delete " (at 9))
             "c")])
  (test-assert "step enters a call" (contains? out (string-append "area at " (at 3))))
  (test-assert "step moves to the next line" (contains? out (string-append "area at " (at 4))))
  (test-assert "the program finishes" (contains? out "total 60")))

(let ([out (session
             (string-append "break " (at 9))
             "c"
             "n"
             (string-append "delete " (at 9))
             "c")])
  (test-assert "next passes over a call"
    (and (contains? out (string-append "loop at " (at 10)))
      (not (contains? out "area at ")))))

;; ---- the debug adapter ----

(define adapter
  (spawn (executable-path) (list "--dap") #:stdin 'pipe #:stdout 'pipe))

(define sequence 0)

(define (request! command arguments)
  (set! sequence (+ sequence 1))
  (write-frame (process-stdin adapter)
    (json->bytes `((seq . ,sequence) (type . "request") (command . ,command)
                   (arguments . ,arguments)))))

(define output "")

;; The next message that `wanted?' accepts. Output events met on the way are kept.
(define (await wanted?)
  (let loop ()
    (let ([frame (read-frame (process-stdout adapter))])
      (if (eof-object? frame)
        (error 'await "the adapter closed" output)
        (let ([message (bytes->json frame)])
          (when (equal? (json-ref message 'event) "output")
            (set! output (string-append output (json-ref message '(body output)))))
          (if (wanted? message) message (loop)))))))

(define (response command)
  (await (lambda (m) (equal? (json-ref m 'command) command))))

(define (event name)
  (await (lambda (m) (equal? (json-ref m 'event) name))))

(define (call command arguments)
  (request! command arguments)
  (response command))

(test-assert "initialize"
  (json-ref (call "initialize" '()) '(body supportsConfigurationDoneRequest)))
(test-assert "launch" (json-ref (call "launch" `((program . ,program))) 'success))

(call "setBreakpoints"
  `((source . ((path . ,program)))
    (breakpoints . ,(vector '((line . 4) (condition . "(= w 2)"))))))
(call "configurationDone" '())

(test-equal "stopped at the breakpoint" "breakpoint"
  (json-ref (event "stopped") '(body reason)))

(let ([top (vector-ref (json-ref (call "stackTrace" '((threadId . 1))) '(body stackFrames)) 0)])
  (test-equal "the top frame" '("area" 4) (list (json-ref top 'name) (json-ref top 'line))))

(let* ([scopes (json-ref (call "scopes" '((frameId . 1))) '(body scopes))]
       [reference (json-ref (vector-ref scopes 0) 'variablesReference)]
       [variables (vector->list
                    (json-ref (call "variables" `((variablesReference . ,reference)))
                      '(body variables)))])
  (test-equal "a variable's value" "2"
    (exists (lambda (v) (and (equal? (json-ref v 'name) "w") (json-ref v 'value))) variables)))

(test-equal "evaluate" "20"
  (json-ref (call "evaluate" '((frameId . 1) (expression . "(* w h)"))) '(body result)))

(call "next" '((threadId . 1)))
(test-equal "stopped after next" "step" (json-ref (event "stopped") '(body reason)))

(call "setBreakpoints" `((source . ((path . ,program))) (breakpoints . #())))
(call "continue" '((threadId . 1)))
(event "terminated")
(test-assert "the program's output arrives as events" (contains? output "total 60"))
(call "disconnect" '())
(test-equal "the adapter exits" 0 (process-wait adapter))

(delete-file program)

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
