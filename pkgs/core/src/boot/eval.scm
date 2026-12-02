(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot raise) (boot exceptions) (boot expand) (boot interpreter) (boot enums) (boot sys) (boot osdep) (boot ports-core) (boot transcoder) (boot binary-ports) (boot textual-ports) (boot custom-ports) (boot file-ports) (boot console-ports) (boot port-api) (boot print) (boot format) (boot log) (boot match-syntax) (boot units) (boot environments) (boot library-manager) (boot linker) (boot psyntax-exp) (boot str2num) (boot reader) (boot time))
(|#%provide| all-defined)

(define *compile-backtrace-key* (list 'backtrace))

(define (%runtime-stats-timed-reader thunk)
  (let ([token #f])
    (dynamic-wind
      (lambda ()
        (set! token (%runtime-stats-begin-reader)))
      thunk
      (lambda ()
        (%runtime-stats-end-reader token)))))

(define (%runtime-stats-timed-psyntax thunk)
  (let ([token #f])
    (dynamic-wind
      (lambda ()
        (set! token (%runtime-stats-begin-psyntax)))
      thunk
      (lambda ()
        (%runtime-stats-end-psyntax token)))))

(define (file-unit-key filename)
  (let* ([n (string-length filename)]
         [start (string-length (linker-path-directory filename))]
         [end (let loop ([i (- n 1)])
                (cond
                  [(<= i start) n]
                  [(char=? (string-ref filename i) #\.) i]
                  [else (loop (- i 1))]))])
    (list 'boot (string->symbol (substring filename start end)))))


(define (linklets->il linklets)
  (cond
    [(null? linklets) (make-void #f)]
    [(null? (cdr linklets)) (car linklets)]
    [else
      (make-application #f (make-primref #f 'make-linklet-directory) linklets)]))

(define (il->linklets code)
  (cond
    [(linklet-term? code) (list code)]
    [(and (application? code) (primref? (application-operator code))
        (eq? (primref-prim (application-operator code)) 'make-linklet-directory))
      (application-operands code)]
    [else '()]))

(define current-program-load (make-parameter #f))

(define (call-with-program-load program? thunk)
  (let ([saved #f])
    (dynamic-wind
      (lambda ()
        (set! saved (current-program-load))
        (current-program-load program?))
      thunk
      (lambda ()
        (current-program-load saved)))))

(define (form-head-is? form heads)
  (let ([d (syntax->datum form)])
    (and (pair? d) (memq (car d) heads) #t)))

(define (sps-file? filename)
  (let ([n (string-length filename)])
    (and (> n 4) (string=? (substring filename (- n 4) n) ".sps"))))


;; Returns syntax objects for a syntax form, so diagnostics keep source spans.
(define (import-form-specs f)
  (let ([e (if (syntax? f) (syntax-expression f) f)])
    (if (and (pair? e) (list? (cdr e)))
      (cdr e)
      (cdr (syntax->datum f)))))

(define (program-forms forms filename)
  (and (current-program-load) filename
    (not (let loop ([fs forms])
           (and (pair? fs)
             (or (form-head-is? (car fs) '(library define-library)) (loop (cdr fs))))))
    (let ([imports (filter (lambda (f) (form-head-is? f '(import))) forms)])
      (and (or (pair? imports) (sps-file? filename))
        (list
          (cons 'library
            (cons (list '%program (string->symbol filename))
              (cons '(export)
                (cons (cons 'import
                        (apply append (map import-form-specs imports)))
                  (filter (lambda (f) (not (form-head-is? f '(import)))) forms))))))))))

;; Expands forms X0 of FILENAME (or #f) in E to linklet terms, collecting recoverable errors
;; in SINK, in `expansion-error-mode` MODE.
(define (expand-forms-to-terms x0 e filename mode sink)
  (define key (and filename (file-unit-key filename)))
  (define x (or (and filename (program-forms x0 filename)) x0))
  (define declared? #f)
  (call-with-expansion-errors mode sink
    (lambda ()
      (expand-file-units x e key
        (lambda (exp)
          (if (not declared?)
            (begin
              (set! declared? #t)
              (unit-predeclare! (current-unit) x syntax->datum)))
          (%runtime-stats-timed-psyntax
            (lambda ()
              (macroexpand exp 'c '(compile load eval)))))))))

(define (compile-tree-il x0 e . maybe-filename)
  (define sink (make-diagnostic-sink))
    ; recoverable errors are collected and raised together, see `raise-collected-errors`
  (define il
    (linklets->il
      (expand-forms-to-terms x0 e (and (pair? maybe-filename) (car maybe-filename)) 'collect sink)))
  (raise-collected-errors sink il)
    ; warnings (`sink-warnings`) go to the caller's handler, if any
  (let ([handler (compile-warning-handler)])
    (when handler
      (let ([warnings (sink-warnings sink)])
        (when (pair? warnings)
          (handler warnings)))))
  il)

;; #f, or a procedure given the non-failing diagnostics of a compilation; `capyc` prints them.
(define compile-warning-handler (make-parameter #f))

(set-condition-diagnostician!
  (lambda (c)
    (let ([key '(core diagnostics)])
      (if (not (library-instance (current-library-registry) key))
        (resolve-env key))
      ((instance-ref (library-instance (current-library-registry) key) 'condition->diagnostic) c))))

;; `(core suggest)` is loaded only when there is an unbound variable to explain.
(set-unbound-suggester!
  (lambda (sym visible)
    (let ([key '(core suggest)])
      (if (not (library-instance (current-library-registry) key))
        (resolve-env key))
      ((instance-ref (library-instance (current-library-registry) key) 'suggest-unbound)
        sym visible))))

;; The default output is the compile cache file the loader looks in (`try-load-compiled`).
(define (compiled-file-name file)
  (%cache-artifact-path (canonicalize-path-string file)))

;; The active file compiler.
(define %%file-compiler (make-parameter #f))

;; Seeds a bootstrap runtime; `(boot compiler)` replaces it with the Scheme compiler.
(%%file-compiler
  (lambda (filename compiled-path env load-thunk? . maybe-dump-options)
    (define dump-options
      (if (null? maybe-dump-options) '() (car maybe-dump-options)))
    (define (read-all in)
      (let lp ([exps '()])
        (let ([exp (%runtime-stats-timed-reader (lambda () (read-syntax in)))])
          (cond
            [(eof-object? exp) (reverse exps)]
            [else (lp (cons exp exps))]))))
    (define output-file (or compiled-path (compiled-file-name filename)))
    (define module (or env (current-namespace) (expansion-env)))
    (*raw-log* log:debug
      '(capy)
      'compile-file
      "Compiling file ~a to ~a"
      filename
      output-file)
    (dynamic-wind
      (lambda ()
        (%runtime-stats-begin-compilation))
      (lambda ()
        (call-with-source-hash (source-file-hash filename) filename
         (lambda ()
         (call-with-input-file filename
          (lambda (in)
            (define exps (read-all in))
            (define reader (get-port-reader in #f))
            (with-continuation-mark *compile-backtrace-key* (not (reader-nobacktrace? reader))
              (let ([code (compile-tree-il exps module filename)])
                (unless (%bootstrapping?)
                  (error 'compile-file
                    "no compiler is installed: (boot compiler) did not load (core compiler pipeline)"
                    filename))
                                ;; The seed emitter with the native Tree IL passes (`preprocessed` #f) compiles
                                ;; the compiler's own libraries in stage-0.
                (%compile-seed code output-file load-thunk? dump-options #f))))))))
      (lambda ()
        (%runtime-stats-end-compilation)))))

;; Needed once a second thread loads or reloads code.
(define loader-mutex #f)
(define (enable-loader-lock!)
  (unless loader-mutex
    (set! loader-mutex (make-mutex #t))
    (linker-set-locker!
      (lambda (thunk)
        (dynamic-wind
          (lambda () (mutex-acquire loader-mutex))
          thunk
          (lambda () (mutex-release loader-mutex)))))))

;; Called with every file `compile-file` is asked to compile, see `(core reload watch)`.
(define compile-observer (lambda (file) #f))
(define (set-compile-observer! observer) (set! compile-observer observer))

;; ENV is the module the file is compiled in. With LOAD-THUNK? returns the init thunk.
(define (compile-file file compiled-path env load-thunk? . maybe-dump-options)
    ; Sources are named canonically, relative to the working directory when below it, so output
    ; does not depend on tree location or spelling (toolchain stages are byte-identical).
  (define filename
    (if (file-exists? file)
      (let* ([abs (canonicalize-path-string file)]
             [cwd (canonicalize-path-string (current-directory))]
             [prefix (string-append cwd "/")]
             [n (string-length prefix)])
        (if (and (> (string-length abs) n) (string=? (substring abs 0 n) prefix))
          (substring abs n (string-length abs))
          abs))
      file))
  (define (compile)
    (capy:call-with-file-language filename (capy:execution-mode)
      (lambda ()
        (call-with-own-imports env
          (lambda ()
            ((%%file-compiler)
              filename
              compiled-path
              env
              load-thunk?
              (if (null? maybe-dump-options) '() (car maybe-dump-options))))))))
  (compile-observer file)
  (linker-call-locked
    (lambda ()
      (if (%time-loads?)
        ($as-time-goes-by (list 'compile-file filename) compile)
        (compile)))))

;;; Compiled files live in the compiled load path or the cache. Freshness is by decl hashes, not
;;; mtimes (`fasl-needs-recompile?`); `library-fasl-resolver` first makes imports current.

;; Library key -> current fasl path, for those checked in the outermost load.
(define current-fasls (make-core-hash-equal))
(define current-fasls-depth 0)
;; Stops cycles.
(define checking-fasls '())

;; Checks are remembered for the outermost load: a widely imported library is checked once.
(define (call-with-fasl-epoch thunk)
  (dynamic-wind
    (lambda ()
      (if (= current-fasls-depth 0)
        (core-hash-clear! current-fasls))
      (set! current-fasls-depth (+ current-fasls-depth 1)))
    thunk
    (lambda ()
      (set! current-fasls-depth (- current-fasls-depth 1)))))

;; Forgets what the surrounding load checked, since a source may have changed since.
(define (call-with-new-fasl-epoch thunk)
  (let ([saved #f] [saved-depth 0])
    (dynamic-wind
      (lambda ()
        (set! saved current-fasls)
        (set! saved-depth current-fasls-depth)
        (set! current-fasls (make-core-hash-equal))
        (set! current-fasls-depth 0))
      (lambda () (call-with-fasl-epoch thunk))
      (lambda ()
        (set! current-fasls saved)
        (set! current-fasls-depth saved-depth)))))

;; RESOLVER defaults to `library-fasl-resolver`.
(define (fresh-compiled-candidate source candidates . maybe-resolver)
  (let ([resolver (if (pair? maybe-resolver) (car maybe-resolver) library-fasl-resolver)])
    (let loop ([candidates candidates])
      (cond
        [(null? candidates) #f]
        [(fasl-needs-recompile? (car candidates) source resolver)
          (loop (cdr candidates))]
        [else (car candidates)]))))

;; Current fasl path of KEY, compiling if needed, or #f without a file. It must be current:
;; staleness depends on the interface hash the library has now.
(define (library-fasl-resolver requested)
  (let ([key (linker-canonical-key requested)])
    (cond
      [(core-hash-ref current-fasls key #f)]
      [(member key checking-fasls) #f]
      [else
        (let ([saved checking-fasls])
          (dynamic-wind
            (lambda () (set! checking-fasls (cons key checking-fasls)))
            (lambda ()
              (let ([path (current-library-fasl key)])
                (if path (core-hash-put! current-fasls key path))
                path))
            (lambda () (set! checking-fasls saved))))])))

;; Runtime libraries and, unless watched, libmap ones are not reloadable.
(unit-set-reloadable-library-hook!
  (lambda (key) (not (or (core-library-key? key) (linker-libmap-pinned? key)))))

;; The libmap is trusted: a library it lists is current.
(define (current-library-fasl key)
  (or (linker-libmap-fasl key)
    (let* ([file (linker-library-source key)]
           [found (try-load-thunk-in-vicinity file #t)])
      (cond
        [(procedure? found) #f]
        [(not found) #f]
        [else
          (let* ([source (list-ref found 1)]
                 [destination (list-ref found 2)]
                 [fresh (fresh-compiled-candidate source (list-ref found 3))])
            (or fresh
              (begin
                (compile-file source destination (script-env) #f)
                destination)))]))))

;; #f for a lean build, else debug level 0-3. Levels 0 and 1 keep every frame (no inlining);
;; 2 and 3 produce lean code that records inline origins (`(core compiler cps inline-chain)`).
(define compile-debug-level
  (make-parameter #f
    (lambda (level)
      (unless (memv level '(#f 0 1 2 3))
        (assertion-violation 'compile-debug-level "expected #f or a level from 0 to 3" level))
      level)))

;; Also switches to that level's part of the compile cache.
(define (use-debug-level! level)
  (compile-debug-level level)
  (%compile-cache-use-subdirectory! (string-append "debug-" (number->string level))))

;;; `foo.wpo` (`--wpo`, `CAPY_WPO=1`, `compile-wpo?`), next to `foo.fasl`, holds
;;; `#(#%wpo 1 compile-id linklets)`: tree-IL taken before closure conversion, for the static
;;; linker only. A compile-id (`library-compile-id`) differing from the fasl's is ignored.

(define compile-wpo?
  (make-parameter
    (let ([flag (getenv "CAPY_WPO")])
      (and flag (not (equal? flag "")) (not (equal? flag "0"))))))

(define (wpo-path fasl-path)
  (let ([n (string-length fasl-path)])
    (if (and (> n 5) (string=? (substring fasl-path (- n 5) n) ".fasl"))
      (string-append (substring fasl-path 0 (- n 5)) ".wpo")
      (string-append fasl-path ".wpo"))))

;; CODE is pre-closure-conversion; files without libraries or boot linklets get none. A boot
;; file has no decl, so its id is `(boot source-hash fasl-hash)` (see `boot-wpo-linklets`).
(define (write-wpo! code fasl-path)
  (let* ([linklets (il->linklets code)]
         [decls (map linklet-term-meta linklets)]
         [directory (map (lambda (t)
                           (list (linklet-term-name t) (linklet-term-imports t)
                             (linklet-term-exports t) (linklet-term-meta t)))
                      linklets)])
    (cond
      [(and (pair? decls) (for-all library-decl? decls))
        (fasl-write
          (vector '|#%wpo| 1 (library-compile-id decls) (map term->datum linklets))
          (wpo-path fasl-path) directory)]
      [(and (pair? decls) (for-all boot-meta? decls) (current-source-hash))
        (fasl-write
          (vector '|#%wpo| 1 (boot-compile-id (current-source-hash) (%file-hash fasl-path))
            (map term->datum linklets))
          (wpo-path fasl-path) directory)])))

(define (boot-meta? meta) (and (pair? meta) (eq? (car meta) '|#%boot|)))

(define (boot-compile-id source-hash fasl-hash) (list 'boot source-hash fasl-hash))

;; #f when the fasl or `.wpo` is missing, their ids differ, or the source changed since.
(define (boot-wpo-linklets key source-path)
  (let* ([fasl (linker-libmap-fasl key)]
         [wpo (and fasl (wpo-path fasl))])
    (and wpo (file-exists? wpo) (file-exists? source-path)
      (call/cc
        (lambda (escape)
          (with-exception-handler
            (lambda (cause) (escape #f))
            (lambda ()
              (let ([image (fasl-read wpo)])
                (and (vector? image)
                  (= (vector-length image) 4)
                  (eq? (vector-ref image 0) '|#%wpo|)
                  (eqv? (vector-ref image 1) 1)
                  (equal? (vector-ref image 2)
                    (boot-compile-id (source-file-hash source-path) (%file-hash fasl)))
                  (cons wpo (map datum->term (vector-ref image 3))))))))))))

;; #f when missing, unreadable or from another compilation than FASL-PATH.
(define (wpo-linklets fasl-path . maybe-wpo)
  (let ([path (if (pair? maybe-wpo) (car maybe-wpo) (wpo-path fasl-path))]
        [decls (fasl-library-decls fasl-path)])
    (and decls (pair? decls) path (file-exists? path)
      (call/cc
        (lambda (escape)
          (with-exception-handler
            (lambda (cause) (escape #f))
            (lambda ()
              (let ([image (fasl-read path)])
                (and (vector? image)
                  (= (vector-length image) 4)
                  (eq? (vector-ref image 0) '|#%wpo|)
                  (eqv? (vector-ref image 1) 1)
                  (equal? (vector-ref image 2) (library-compile-id decls))
                  (map datum->term (vector-ref image 3)))))))))))

;; Like `library-fasl-resolver` but never compiles; imports must be fresh too.
(define (library-fasl-lookup requested)
  (let ([key (linker-canonical-key requested)])
    (cond
      [(core-hash-ref current-fasls key #f)]
      [(member key checking-fasls) #f]
      [else
        (let ([saved checking-fasls])
          (dynamic-wind
            (lambda () (set! checking-fasls (cons key checking-fasls)))
            (lambda ()
              (let ([path (existing-library-fasl key)])
                (if path (core-hash-put! current-fasls key path))
                path))
            (lambda () (set! checking-fasls saved))))])))

(define (existing-library-fasl key)
  (or (linker-libmap-fasl key)
    (let* ([file (linker-library-source key)]
           [found (try-load-thunk-in-vicinity file #t)])
      (and (pair? found)
        (fresh-compiled-candidate (list-ref found 1) (list-ref found 3) library-fasl-lookup)))))

;; Returns the terms and the path, or #f. Nothing is compiled; the caller expands the source.
(define (library-wpo-linklets key)
  (call-with-fasl-epoch
    (lambda ()
      (let* ([fasl (library-fasl-lookup key)]
             [wpo (cond
                    [(not fasl) #f]
                    [(linker-libmap-entry key) (linker-libmap-wpo key)]
                    [else (wpo-path fasl)])])
        (and wpo
          (let ([terms (wpo-linklets fasl wpo)])
            (and terms (cons wpo terms))))))))

;; The thunk of a fresh compiled file, else `(source full-source compiled-path)` to compile.
(define (try-load-compiled filename resolve-relative . vicinity)
  (let ([found (apply try-load-thunk-in-vicinity filename resolve-relative vicinity)])
    (if (procedure? found)
      found
      (let ([fresh (fresh-compiled-candidate (list-ref found 1) (list-ref found 3))])
        (if fresh
          (load-thunk-in-vicinity fresh #t)
          (list (list-ref found 0) (list-ref found 1) (list-ref found 2)))))))

(define (load-in-vicinity filename directory)
  (call-with-fasl-epoch (lambda () (load-in-vicinity* filename directory))))

(define load-in-vicinity*
  (lambda (filename directory)
    (let ()
      (define thunk-or-path (try-load-compiled filename #t directory))
      (cond
        [(procedure? thunk-or-path)
          (capy:call-with-file-language filename (capy:execution-mode)
            (lambda () (linker-run-thunk thunk-or-path (script-env))))]
        [else
          (let ([filename (list-ref thunk-or-path 0)]
                [full-filename (list-ref thunk-or-path 1)]
                [compiled-path (list-ref thunk-or-path 2)])
            (capy:call-with-file-language full-filename (capy:execution-mode)
              (lambda ()
                (linker-run-thunk
                  (compile-file full-filename compiled-path (expansion-env) #t)
                  (script-env)))))]))))

(define (script-env)
  (or (current-namespace) (expansion-env)))

; so the script's top-level definitions and references go to the current namespace
(define (in-script-namespace thunk)
  (if (current-namespace)
    (call-with-expansion-env (current-namespace) thunk)
    (thunk)))

;; A file with an `import` form is compiled as a closed unit (`program-forms`), else `load`ed.
(define (load-program filename)
  (%load filename #t))

(define (load filename)
  (%load filename #f))

(define (%load filename program?)
  (call-with-fasl-epoch (lambda () (%load* filename program?))))

(define %load*
  (lambda (filename program?)
    (if (and (string? filename) (file-exists? filename) (%static-bundle-file? filename))
      ; A static bundle is a whole program image: run it in a child capy.
      (exit (%run-static-bundle filename '()))
    (let ()
       (in-script-namespace (lambda ()
        (define thunk-or-path (try-load-compiled filename #t))
        (cond
          [(procedure? thunk-or-path)
            (capy:call-with-file-language filename (capy:execution-mode)
              (lambda ()
                (with-exception-handler
                  (lambda (exn)
                    (format (current-error-port) ";; Error loading file '~a'~%" filename)
                    (raise exn))
                  (lambda ()
                    (*raw-log* log:info
                      '(capy)
                      'load
                      "Loading file ~a"
                      filename)
                    (if (%time-loads?)
                      ($as-time-goes-by
                        (list 'load filename)
                        (lambda () (linker-run-thunk thunk-or-path (script-env))))
                      (linker-run-thunk thunk-or-path (script-env)))))))]
          [else
            (let* ([filename (list-ref thunk-or-path 0)]
                   [full-filename (list-ref thunk-or-path 1)]
                   [compiled-path (list-ref thunk-or-path 2)])
              (capy:call-with-file-language full-filename (capy:execution-mode)
                (lambda ()
                  (define unit
                    (with-exception-handler
                      (lambda (exn)
                        (format (current-error-port) ";; Error compiling file '~a'~%" filename)
                        (raise exn))
                      (lambda ()
                        (*raw-log* log:info
                          '(capy)
                          'load
                          "Compiling file ~a"
                          filename)
                        (call-with-program-load program?
                          (lambda ()
                            (compile-file full-filename compiled-path (script-env) #t))))))
                  (with-exception-handler
                    (lambda (exn)
                      (format (current-error-port) ";; Error loading file '~a'~%" filename)
                      (raise exn))
                    (lambda ()
                      (linker-run-thunk unit (script-env)))))))]))))))
    )

(define (library-form? x)
  (and (pair? x) (memq (car x) '(library define-library)) #t))

(define (eval x . m)
  (let ([env (if (or (null? m) (not (car m))) (script-env) (car m))])
    (if (and (namespace? env)
          (env-library-registry env)
          (not (eq? (env-library-registry env) (current-library-registry))))
            ; the code sees that registry's libraries
      (call-with-current-namespace env (lambda () (eval x env)))
      (%eval x env))))

(define (%eval x env)
    ; `eval` raises expansion errors, whatever compiles the calling code
  (call-with-expansion-errors 'raise #f (lambda () (%eval* x env))))

(define (%eval* x env)
  (begin
    (if (library-form? x)
      (begin
        (for-each
          (lambda (term) (linker-run-thunk (lambda () (primitive-eval term)) (script-env)))
          (expand-file-units (list x) (script-env) #f
            (lambda (exp) (macroexpand exp 'c '(compile load eval)))))
        (if #f #f))
      (call-with-unit (make-file-unit env #f 'e)
        (lambda ()
          (primitive-eval
            (linker-call-locked (lambda () (macroexpand x 'e '(eval))))))))))

;; The library manager is defined before the ports and `load`, so they are handed to it here.
($set-library-services! open-input-file read-char close-port load)

;; Evaluates EXPRESSION in ENVIRONMENT with VARIABLES, a list of #(name value box), bound,
;; and returns the list of its values. A box is the variable object of a variable the program
;; assigns: assigning that one changes it in the program.
(define (%eval-in-frame variables expression environment)
  (let* ([boxed (filter (lambda (v) (vector-ref v 2)) variables)]
         [plain (filter (lambda (v) (not (vector-ref v 2))) variables)]
         [boxes (let loop ([i 0] [bs boxed])
                  (if (null? bs)
                    '()
                    (cons (string->symbol (string-append "%box" (number->string i)))
                      (loop (+ i 1) (cdr bs)))))]
         [accessor
           (lambda (v box)
             (list (vector-ref v 0)
               (list 'identifier-syntax
                 (list '_ (list '%ref box))
                 (list (list 'set! '_ 'value) (list '%set box 'value)))))]
         [procedure
           (eval
             (list 'lambda (append (list '%ref '%set) boxes (map (lambda (v) (vector-ref v 0)) plain))
               (list 'let-syntax (map accessor boxed boxes) expression))
             environment)])
    (call-with-values
      (lambda ()
        (apply procedure variable-ref variable-set!
          (append (map (lambda (v) (vector-ref v 2)) boxed)
            (map (lambda (v) (vector-ref v 1)) plain))))
      list)))
