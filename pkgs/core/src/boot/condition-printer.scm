(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot raise) (boot exceptions) (boot expand) (boot interpreter) (boot enums) (boot sys) (boot osdep) (boot ports-core) (boot transcoder) (boot binary-ports) (boot textual-ports) (boot custom-ports) (boot file-ports) (boot console-ports) (boot port-api) (boot print) (boot format))
(|#%provide| all-defined)

;;; Printing of conditions
;;;
;;; This file prints conditions and reports the exceptions nobody handles. It sits after the
;;; ports and `format`; the files before it (conditions.scm, exceptions.scm, print.scm) call it
;;; through the hooks installed at the end.

(define (warning who message . irritants)
  ;; Prints a warning through the exception printer and continues; does not
  ;; raise (a warning should not abort the program).
  (if (or (not who) (string? who) (symbol? who))
    (if (string? message)
      (begin
        ((current-exception-printer)
          (apply
            condition
            (filter
              values
              (list
                (make-warning)
                (and who (make-who-condition who))
                (make-message-condition message)
                (make-irritants-condition irritants))))
          (current-error-port))
        #t)
      #f)
    #f))

;; Render the source line of FILE at LINE (1-based) with a caret under column
;; COL (0-based), extended to END-COL when the span lies on the same line.
;; For a span that continues past LINE, the caret covers the rest of LINE and
;; the last line of the span is rendered underneath. Prints to port P; returns
;; #t when a line was printed, #f otherwise.
(define (render-source-line p file line col end-line end-col)
  (define (ref src index default)
    (if (and (vector? src) (< index (vector-length src)))
      (vector-ref src index)
      default))
  (define (caret-run start end len)
    (display (make-string (min start len) #\space) p)
    (display (make-string (max 1 (- (min end len) (min start len))) #\^) p)
    (newline p))
  (if (and (string? file) (exact-integer? line) (exact-integer? col)
       (>= line 1) (>= col 0))
    (if (file-exists? file)
      (call-with-input-file
        file
        (lambda (in)
          (let skip ([n (- line 1)])
            (if (> n 0)
              (if (eof-object? (get-line in))
                #f
                (skip (- n 1)))
              (let ([text (get-line in)])
                (if (eof-object? text)
                  #f
                  (let* ([len (string-length text)]
                         [caret-start (min col len)]
                         [same-line? (and (exact-integer? end-line)
                                      (= end-line line)
                                      (exact-integer? end-col)
                                      (> end-col caret-start))]
                         [multi-line? (and (exact-integer? end-line)
                                       (> end-line line))]
                         [caret-end (cond
                                      [same-line? (min end-col len)]
                                      [multi-line? len]
                                      [else (+ caret-start 1)])])
                    (display text p)
                    (newline p)
                    (caret-run caret-start caret-end len)
                    (if multi-line?
                      ;; render the last line of the span too
                      (let skip-end ([n (- end-line line 1)])
                        (if (> n 0)
                          (if (eof-object? (get-line in))
                            #t
                            (skip-end (- n 1)))
                          (let ([last (get-line in)])
                            (if (eof-object? last)
                              #t
                              (let ([last-len (string-length last)])
                                (display last p)
                                (newline p)
                                (caret-run 0
                                  (if (exact-integer? end-col)
                                    (min end-col last-len)
                                    last-len)
                                  last-len)
                                #t)))))
                      #t))))))))
      #f)
    #f))


;; When set to #f, print-condition prints only the summary line and source
;; location; the full component dump is available on demand.
(define print-condition-verbose? (make-parameter #t))

(define (print-condition exn p)
  (define (print-summary)
    (when (condition? exn)
      (display (if (warning? exn) "warning" "error") p)
      (when (who-condition? exn)
        (format p ": ~a" (condition-who exn)))
      (when (message-condition? exn)
        (format p ": ~a" (condition-message exn)))
      (when (and (irritants-condition? exn) (pair? (condition-irritants exn)))
        (format p ": ~s" (condition-irritants exn)))
      (newline p)))
  (define (sourcev-ref src index default)
    (if (and (vector? src) (< index (vector-length src)))
      (vector-ref src index)
      default))
  (define (fmt-source src)
    (define file (sourcev-ref src 0 #f))
    (define line (sourcev-ref src 1 #f))
    (define col (sourcev-ref src 2 #f))
    (define end-line (sourcev-ref src 3 #f))
    (define end-col (sourcev-ref src 4 #f))
    (cond
      [(and file line col end-line end-col)
        (format p "~a:~a:~a-~a:~a" file line col end-line end-col)]
      [(and file line col)
        (format p "~a:~a:~a" file line col)]
      [else (write src p)]))
  (define (alist-ref alist key)
    (let ((entry (and (pair? alist) (assq key alist))))
      (and entry (cdr entry))))
  (define (print-datum p x)
    ;; Convert any datum that may embed syntax objects (a &syntax form can be
    ;; either a syntax object or a raw list of syntax objects, depending on
    ;; the caller) into a plain datum before printing.
    (define (convert x)
      (cond
        ; The same as `syntax->datum` of the expander, without a dependency on it.
        [(syntax? x) (convert (syntax-expression x))]
        [(pair? x) (cons (convert (car x)) (convert (cdr x)))]
        [(vector? x) (list->vector (map convert (vector->list x)))]
        [else x]))
    (format p "~a" (convert x)))
  (define (print-expansion-frame frame index)
    (let ((name (alist-ref frame 'macro))
          (use-source (alist-ref frame 'use-site))
          (transformer-source (alist-ref frame 'transformer-site))
          (use-form (alist-ref frame 'use-form)))
      (format p "~%       ~a. " index)
      (if name
        (format p "while expanding ~a" name)
        (format p "while expanding macro"))
      (when use-source
        (format p " at ")
        (fmt-source use-source))
      (when use-form
        (format p "~%          in: ")
        (print-datum p use-form))
      (when transformer-source
        (format p "~%          transformer defined at ")
        (fmt-source transformer-source))))
  (define (print-expansion-trace frames)
    (if (pair? frames)
      (let loop ([frames frames] [index 1])
        (unless (null? frames)
          (print-expansion-frame (car frames) index)
          (loop (cdr frames) (+ index 1))))
      (write frames p)))
  ;; Print one &syntax field (form or subform), followed by the source of the
  ;; datum when it is a syntax object carrying one.
  (define (print-syntax-field label x p)
    (when x
      (format p "~%     ~a: " label)
      (print-datum p x)
      (when (syntax? x)
        (let ((src (syntax-sourcev x)))
          (when src
            (format p "~%           in ")
            (fmt-source src))))))

  (define (print-type-chain rtd p)
    (let loop ([rtd rtd])
      (format p "~a" (record-type-name rtd))
      (let ([parent (record-type-parent rtd)])
        (unless (or (not parent) (eq? parent (record-type-rtd &condition)))
          (format p " ")
          (loop parent)))))
  (define (print-irritants x p)
    (display "(" p)
    (let loop ([x x])
      (unless (null? x)
        (write (car x) p)
        (unless (null? (cdr x))
          (display "\n                 " p)
          (loop (cdr x)))))
    (display ")" p))
  (define (print-generic-component c p)
    (define rtd (record-rtd c))
    (print-type-chain rtd p)
    (let loop ([rtd rtd])
      (let ([f* (record-type-field-names rtd)])
        (when (vector? f*)
          (do ([i 0 (+ i 1)])
            [(= i (vector-length f*))]
            (format p "~%     ~a: " (vector-ref f* i))
            (write ((record-accessor rtd i) c) p))))
      (let ([parent (record-type-parent rtd)])
        (unless (or (not parent) (eq? parent (record-type-rtd &condition)))
          (loop parent)))))
  (define (print-message-component c p)
    (display "&message: " p)
    (write (condition-message c) p))
  (define (print-who-component c p)
    (display "&who: " p)
    (write (condition-who c) p))
  (define (print-marks-component c p)
    (display "&marks: " p)
    (write (condition-marks c) p))
  (define (print-irritants-component c p)
    (display "&irritants: " p)
    (print-irritants (condition-irritants c) p))
  (define (print-syntax-component c p)
    (print-type-chain (record-rtd c) p)
    (print-syntax-field "form" (syntax-violation-form c) p)
    (print-syntax-field "subform" (syntax-violation-subform c) p))
  (define (print-trace-component c p)
    (print-type-chain (record-rtd c) p)
    (format p "~%     frames: ")
    (print-expansion-trace (condition-expansion-trace c)))
  (define (print-component c p)
    (let ([rtd (record-rtd c)])
      (cond
        [(eq? rtd (record-type-rtd &message)) (print-message-component c p)]
        [(eq? rtd (record-type-rtd &who)) (print-who-component c p)]
        [(eq? rtd (record-type-rtd &irritants)) (print-irritants-component c p)]
        [(eq? rtd (record-type-rtd &marks)) (print-marks-component c p)]
        [(eq? rtd (record-type-rtd &syntax)) (print-syntax-component c p)]
        [(eq? rtd (record-type-rtd &expansion-trace)) (print-trace-component c p)]
        [else (print-generic-component c p)])))
  ;; The expansion trace is (innermost ... outermost); the outermost frame is
  ;; the user's macro invocation. Its `use-site` source vector carries the
  ;; full span of the call, which is the most useful location to point at.
  (define (last-pair ls)
    (if (and (pair? ls) (pair? (cdr ls)))
      (last-pair (cdr ls))
      ls))
  (define (invocation-sourcev exn)
    (and (expansion-trace? exn)
      (let ((frames (condition-expansion-trace exn)))
        (and (pair? frames)
          (alist-ref (car (last-pair frames)) 'use-site)))))

  (cond
    [(condition? exn)
      (print-summary)
      (when (syntax-violation? exn)
        (let ((form (syntax-violation-form exn))
              (subform (syntax-violation-subform exn)))
          (when form
            (format p "in: ")
            (print-datum p form)
            (newline p))
          (when subform
            (format p "in: ")
            (print-datum p subform)
            (newline p))))
      (let ((src (or (invocation-sourcev exn) (condition-sourcev exn))))
        (when src
          (format p "At: ")
          (fmt-source src)
          (newline p)
          (render-source-line p
            (sourcev-ref src 0 #f)
            (sourcev-ref src 1 #f)
            (sourcev-ref src 2 #f)
            (sourcev-ref src 3 #f)
            (sourcev-ref src 4 #f))))
      (let ((trace (and (expansion-trace? exn) (condition-expansion-trace exn))))
        (when (pair? trace)
          (format p "Expansion trace:")
          (print-expansion-trace trace)
          (newline p)))
      (when (print-condition-verbose?)
        (let ([c* (simple-conditions exn)])
          (format p "The condition has ~a components:~%" (length c*))
          (do ([i 1 (+ 1 i)]
               [c* c* (cdr c*)])
            [(null? c*)]
            (format p " ~a. " i)
            (print-component (car c*) p)
            (newline p))))]
    [else
      (format p "A non-condition object was raised:~%~s" exn)]))

;;; Backtraces

;; Frames printed by `print-backtrace` before it only counts the rest.
(define backtrace-frames-shown 20)

;; Whether FILE belongs to the runtime: the boot libraries, which sit next to this file,
;; or a native procedure.
(define (runtime-source-file? file)
  (define (suffix? suffix)
    (let ([n (string-length file)] [m (string-length suffix)])
      (and (>= n m) (string=? (substring file (- n m) n) suffix))))
  (define (directory path)
    (let loop ([i (- (string-length path) 1)])
      (cond
        [(< i 0) ""]
        [(char=? (string-ref path i) #\/) (substring path 0 i)]
        [else (loop (- i 1))])))
  (or (suffix? ".rs")
    (let ([own (procedure-sourcev print-condition)])
      (and own (string=? (directory file) (directory (vector-ref own 0)))))))

;; Print to PORT the frames of program code in FRAMES, a list as `shadow-stack` returns it, by
;; default the current stack. Given the condition raised instead, from a handler in the
;; dynamic context of the raise, the stack starts at the procedure that raised it. Prints
;; nothing when there are none.
(define (print-backtrace p . maybe-frames)
  (define frames
    (cond
      [(null? maybe-frames) (shadow-stack)]
      [(list? (car maybe-frames)) (car maybe-frames)]
      ;; the procedure an instruction raised in is no longer on the stack
      [else (append (%raise-frames (car maybe-frames)) (shadow-stack))]))
  (define (program-frame? frame)
    (let ([source (vector-ref frame 0)])
      (and (vector? source) (not (runtime-source-file? (vector-ref source 0))))))
  (define (print-frame frame index)
    (let ([source (vector-ref frame 0)]
          [name (vector-ref frame 3)])
      (format p "  ~a. ~a at ~a:~a:~a~%" index (or name "<anonymous>")
        (vector-ref source 0) (vector-ref source 1) (vector-ref source 2))))
  (let ([frames (filter program-frame? frames)])
    (unless (null? frames)
      (format p "Backtrace (innermost first):~%")
      (let loop ([frames frames] [index 0])
        (cond
          [(null? frames) #f]
          [(= index backtrace-frames-shown)
            (format p "  ... ~a more frames~%" (length frames))]
          [else
            (print-frame (car frames) index)
            (loop (cdr frames) (+ index 1))])))))

;; The printer `current-exception-printer` starts with: the condition goes to PORT, by default
;; the current error port. A handler calls it in the dynamic context of the raise, so the stack
;; it prints is the one that raised. Warnings have no backtrace.
(define (default-exception-printer exn . port)
  (define p (if (null? port) (current-error-port) (car port)))
  (print-condition exn p)
  (unless (warning? exn)
    (print-backtrace p exn)))

;; What the default uncaught exception handler does to report EXN.
(define (report-uncaught-exception exn)
  (define out (current-output-port))
  ((current-exception-printer) exn out)
  (format out "~%~!"))

($set-exception-printer-hook! default-exception-printer)
($set-uncaught-report-hook! report-uncaught-exception)
($set-print-condition-hook! print-condition)
