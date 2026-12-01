;;; Watching sources, and reloading what changes while the program runs.
;;;
;;; `(start-watching dir ...)` forks a thread that looks at the source files of the loaded
;;; libraries a few times a second. Once a file has changed and then stayed as it is for one
;;; interval, the change is applied (`(core reload)` does the libraries):
;;;
;;;   - by the thread itself, as the program runs, or
;;;   - by `(reload-point)`, when the program has ever called it, so that a reload happens
;;;     only where the program expects one.
;;;
;;; A script run with `--watch` is reloaded too. Its definitions are evaluated again, and so
;;; are the top-level expressions that are new or were edited, but not the others: the call
;;; that runs the program is not repeated while it runs. Once the script has returned, a
;;; change runs all of it again.

(library (core reload watch)
  (export reload-point start-watching stop-watching run-program-reloading)

  (import (capy) (core control) (core exceptions) (core lists) (core parameters) (core reload)
    (core thread))

  ;; Seconds between two looks at the files.
  (define interval 0.2)

  ;; The directories whose files are watched, or #t for every file.
  (define roots '())
  ;; The directories that were named.
  (define named-roots '())

  ;; The watcher that is current: a thread stops when this is no longer its number.
  (define generation 0)
  (define watching? #f)

  ;; path -> #(stamp hash): what was last seen of the file, and the hash of the contents
  ;; the last change was measured against
  (define seen (make-core-hash-equal))
  ;; The files that changed and have not been quiet for an interval yet.
  (define unsettled '())
  ;; The files compiled since the watcher started, which includes the ones of libraries that
  ;; failed to load: they are not among the loaded libraries, and still have to be watched.
  (define compiled '())

  (define point-used? #f)
  ;; Whether there is a change that has not been applied.
  (define pending? #f)
  ;; Whether the script that is watched has returned.
  (define idle? #f)

  ;; Whether the current thread is a watcher.
  (define on-watcher? (make-parameter #f))

  ;;; The watched script

  ;; #f, or #(path namespace data), where `data` is the top-level forms last evaluated, as
  ;; data, or #f when none were.
  (define program #f)

  (define (program-path) (vector-ref program 0))
  (define (program-namespace) (vector-ref program 1))
  (define (program-data) (vector-ref program 2))
  (define (program-data! data) (vector-set! program 2 data))

  (define (read-forms path)
    (call-with-input-file path
      (lambda (port)
        (let loop ([out '()])
          (let ([form (read-syntax port)])
            (if (eof-object? form)
              (reverse out)
              (loop (cons form out))))))))

  ;; Whether DATUM, a top-level form, only defines or imports.
  (define (definition? datum)
    (and (pair? datum)
      (let ([head (car datum)])
        (cond
          [(eq? head 'import) #t]
          [(eq? head 'begin)
            (and (list? (cdr datum)) (for-all definition? (cdr datum)))]
          [(symbol? head)
            (let ([name (symbol->string head)])
              (and (>= (string-length name) 6)
                (string=? (substring name 0 6) "define")
                ; a library is declared once
                (not (eq? head 'define-library))))]
          [else #f]))))

  ;; DATA without its first element equal to DATUM.
  (define (remove-one datum data)
    (cond
      [(null? data) '()]
      [(equal? (car data) datum) (cdr data)]
      [else (cons (car data) (remove-one datum (cdr data)))]))

  ;; The forms of FORMS to evaluate when the ones evaluated before were OLD.
  (define (changed-forms forms data old)
    (let loop ([forms forms] [data data] [old old] [out '()])
      (cond
        [(null? forms) (reverse out)]
        [(setup? (car data))
          (loop (cdr forms) (cdr data) old (cons (car forms) out))]
        [(member (car data) old)
          (loop (cdr forms) (cdr data) (remove-one (car data) old) out)]
        [else
          (loop (cdr forms) (cdr data) old (cons (car forms) out))])))

  ;; Whether DATUM makes definitions or registers what a changed one needs.
  (define (setup? datum)
    (or (definition? datum)
      (and (pair? datum) (eq? (car datum) 'set-record-migration!))))

  ;; FORMS with a call after the last one that sets up, where the records of the types that
  ;; changed are migrated before the script goes on to use them.
  (define (with-records-finished forms)
    (let loop ([rest (reverse forms)] [after '()])
      (cond
        [(null? rest) forms]
        [(setup? (syntax->datum (car rest)))
          (append (reverse rest)
            (cons (read-syntax (open-input-string "(%reload-finish-records!)")) after))]
        [else (loop (cdr rest) (cons (car rest) after))])))

  ;; Compiles FORMS in the namespace of the script, notes DATA as evaluated, and runs them.
  (define (evaluate! forms data)
    (let* ([path (program-path)]
           [ns (program-namespace)]
           [thunk (begin
                    (namespace-define! ns '%reload-finish-records! finish-program-records!)
                    (compile-forms-to-thunk (with-records-finished forms) ns path))])
      (program-data! data)
      ; what is evaluated may not return, and the watching has to go on
      (when (on-watcher?) (fork-watcher!))
      (capy:call-with-file-language path (capy:execution-mode)
        (lambda ()
          (call-with-current-namespace ns
            (lambda ()
              (call-redefining-program-records
                (lambda () (linker-run-thunk thunk ns)))))))))

  (define (run-whole-program!)
    (let ([forms (read-forms (program-path))])
      (evaluate! forms (map syntax->datum forms))))

  ;; Evaluates what changed in the script. With EXPAND-AGAIN?, the definitions are evaluated
  ;; even though the script is as it was.
  (define (reload-program! expand-again?)
    (let* ([forms (read-forms (program-path))]
           [data (map syntax->datum forms)]
           [old (program-data)])
      (when (or expand-again? (not (equal? data old)))
        (evaluate! (changed-forms forms data (or old '())) data))))

  ;;; Applying changes

  (define (report . parts)
    (let ([port (current-error-port)])
      (display ";; " port)
      (for-each (lambda (part) (display part port)) parts)
      (newline port)
      (flush-output-port port)))

  ;; The value of THUNK, or #f after printing what it raised.
  (define (reporting what thunk)
    (guard (c [else
                (report what " failed")
                (print-condition c (current-error-port))
                (flush-output-port (current-error-port))
                #f])
      (thunk)))

  (define (exports-macro? key)
    (let ([decl (library-registered-decl key)])
      (and decl
        (exists (lambda (export) (eq? (caddr export) 'macro)) (library-decl-exports decl)))))

  (define (reload-libraries!)
    (let ([reloaded (reload)])
      (unless (null? reloaded)
        (report "reloaded " reloaded))
      reloaded))

  ;; Applies the changes to the running program: the libraries, then the script. Returns the
  ;; keys of the libraries reloaded.
  (define (apply-changes!)
    (set! pending? #f)
    (or (reporting "reload"
          (lambda ()
            (let ([reloaded (reload-libraries!)])
              (when program
                ; the script may use a macro that changed
                (reload-program! (exists exports-macro? reloaded)))
              reloaded)))
      '()))

  ;; A place where the program can be reloaded. After the first call, the watcher no longer
  ;; applies changes itself: they wait for the next one. Returns the keys of the libraries
  ;; reloaded.
  (define (reload-point)
    (set! point-used? #t)
    (if pending? (apply-changes!) '()))

  ;;; The watcher

  ;; What changes when a file is written, or #f when there is no file.
  (define (stamp path)
    (guard (c [else #f])
      (cons (file-stat-mtime path) (file-size-in-bytes path))))

  (define (contents path)
    (guard (c [else #f])
      (%file-hash path)))

  (define (canonical path)
    (guard (c [else path])
      (canonicalize-path-string path)))

  (define (under? path root)
    (let ([n (string-length root)])
      (and (> (string-length path) n)
        (string=? (substring path 0 n) root)
        (char=? (string-ref path n) #\/))))

  (define (under-roots? path)
    (or (eq? roots #t)
      (exists (lambda (root) (under? path root)) roots)))

  (define (watched-files)
    (let ([libraries (apply append (map cdr (reload-watched-files)))])
      (append
        (if program (list (canonical (program-path))) '())
        (filter under-roots? (map canonical (append libraries compiled))))))

  ;; Whether a file has been looked at for the first time since this was last cleared.
  (define appeared? #f)

  ;; Takes what FILE is now as what its changes are measured against, unless it has that.
  (define (note! file)
    (unless (core-hash-ref seen file #f)
      (let ([now (stamp file)])
        (when now
          (core-hash-put! seen file (vector now (contents file)))
          (set! appeared? #t)))))

  ;; Looks at FILE. Returns whether it was written since the last look.
  (define (written? file)
    (let ([now (stamp file)]
          [before (core-hash-ref seen file #f)])
      (cond
        [(not now) #f]
        [(not before)
          (note! file)
          #f]
        [(equal? now (vector-ref before 0)) #f]
        [else
          (vector-set! before 0 now)
          (unless (member file unsettled)
            (set! unsettled (cons file unsettled)))
          #t])))

  ;; Whether the contents of one of FILES differ from what they were, which they no longer do
  ;; afterwards.
  (define (take-changes! files)
    (fold-left
      (lambda (found file)
        (let ([entry (core-hash-ref seen file #f)]
              [hash (contents file)])
          (cond
            [(or (not hash) (equal? hash (vector-ref entry 1))) found]
            [else
              (vector-set! entry 1 hash)
              #t])))
      #f
      files))

  (define (changed!)
    (set! pending? #t)
    ; a script that has returned is run again by the thread that ran it
    (unless (or idle? point-used?)
      (apply-changes!)))

  (define (poll!)
    (let ([busy? (fold-left (lambda (busy? file) (or (written? file) busy?)) #f
                   (watched-files))])
      (cond
        [busy?]
        [(pair? unsettled)
          (let ([files unsettled])
            (set! unsettled '())
            (set! appeared? #f)
            (when (take-changes! files)
              (changed!)))]
        [appeared?
          ; a library may have been written between being loaded and being looked at
          (set! appeared? #f)
          (when (reload-stale?)
            (changed!))])))

  (define (watch mine)
    (parameterize ([on-watcher? #t])
      (let loop ()
        (thread-sleep interval)
        (when (= mine generation)
          (reporting "watching the sources" poll!)
          (loop)))))

  ;; Starts a watcher thread, which replaces the one there is.
  (define (fork-watcher!)
    (set! generation (+ generation 1))
    (let ([mine generation])
      (go-detached (lambda () (watch mine)))))

  ;; Watches the files of the libraries that can be reloaded, and reloads what changes. With
  ;; directories, only the files under them are watched; each call adds its directories.
  (define (start-watching . directories)
    (enable-loader-lock!)
    (unit-live-reload!)
    (cond
      [(null? directories) (set! roots #t)]
      [else
        (let ([directories (map canonical directories)])
          ; the libraries of a libmap are reloaded only when their directory is named
          (set! named-roots (append named-roots directories))
          (unless (eq? roots #t)
            (set! roots (append roots directories))))])
    (linker-set-libmap-reload-hook!
      (lambda (source)
        (let ([source (canonical source)])
          (exists (lambda (root) (under? source root)) named-roots))))
    ; the compiled files a libmap lists are optimized ones: a watched library is compiled
    ; from its source, so that it can be reloaded while it runs
    (for-each
      (lambda (key)
        (unless (or (core-library-key? key) (linker-libmap-pinned? key))
          (linker-libmap-use-source! key)))
      (linker-libmap-keys))
    (unless watching?
      (set! watching? #t)
      (set-compile-observer!
        (lambda (file)
          (let ([file (canonical file)])
            ; before the compiler reads it, so that a later write counts
            (note! file)
            (unless (member file compiled)
              (set! compiled (cons file compiled))))))
      ; take what the files are now as what changes are measured against
      (poll!)
      (fork-watcher!)))

  (define (stop-watching)
    (set! watching? #f)
    (set! generation (+ generation 1)))

  ;;; Scripts

  ;; Runs the script PATH so that it, and the libraries it imports, can be reloaded. With
  ;; WATCH?, the sources under DIRECTORIES are watched, errors are printed, and when the
  ;; script returns the next change runs it again.
  (define (run-program-reloading path watch? directories)
    (unit-live-reload!)
    (set! program (vector path (current-namespace) #f))
    (cond
      [(not watch?) (run-whole-program!)]
      [else
        (apply start-watching directories)
        (let again ()
          (set! idle? #f)
          (reporting path run-whole-program!)
          (flush-output-port (current-output-port))
          (set! idle? #t)
          (report "watching for changes")
          (let wait ()
            (unless pending?
              (thread-sleep interval)
              (wait)))
          (set! pending? #f)
          (reporting "reload" reload-libraries!)
          (again))])))
