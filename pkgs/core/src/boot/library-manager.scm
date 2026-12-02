;;; -*- mode: scheme; coding: utf-8; -*-
;;; The library manager maps a library key such as `(srfi 1)` to a file, found on `%load-path`
;;; with `%load-extensions`, and loads it on demand. Libraries already loading (cyclic
;;; imports) or defined are not loaded again; `(core reload)` reruns loaded ones in place.

(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations)
  (boot raise) (boot exceptions) (boot environments) (boot linker) (boot units))
(|#%provide| all-defined)

(define capy:r7rs-load-extensions '())
(define capy:r6rs-load-extensions '())
(define capy:compat-load-extensions '())
(define capy:all-mode-load-extensions '())

(let* ([host-arch (host-arch)]
       [host-os (host-os)]
       [host-family (host-family)]
       [host-os-scm (string-append host-os ".scm")]
       [host-family-scm (string-append host-family ".scm")]
       [arch-scm (string-append host-arch ".scm")]
       [host-os-sld (string-append host-os ".sld")]
       [host-family-sld (string-append host-family ".sld")]
       [arch-sld (string-append host-arch ".sld")]
       [host-os-sls (string-append host-os ".sls")]
       [host-family-sls (string-append host-family ".sls")]
       [arch-sls (string-append host-arch ".sls")]
       [common (list host-os-scm host-family-scm arch-scm
                "capy.scm"
                "scm"
                "sch"
                "ss")]
       [r7rs (list host-os-sld host-family-sld arch-sld
              "capy.sld"
              "sld")]
       [r6rs (list host-os-sls host-family-sls arch-sls
              "capy.sls"
              "sls"
              "sps")])
    ; Every mode searches both families (own first, common last), so that mixed-language
    ; programs find their dependencies; the mode only decides syntax.
  (set! capy:r7rs-load-extensions
    (append r7rs r6rs common))
  (set! capy:r6rs-load-extensions
    (append r6rs r7rs common))
  (set! capy:compat-load-extensions
    (append r7rs r6rs common))
  (set! capy:all-mode-load-extensions
    (append capy:r7rs-load-extensions capy:r6rs-load-extensions)))

(define (capy:mode-load-extensions mode)
  (case mode
    [(r7rs) capy:r7rs-load-extensions]
    [(r6rs) capy:r6rs-load-extensions]
    [(compat) capy:compat-load-extensions]
    [else
      (assertion-violation 'capy:execution-mode
        "invalid execution mode"
        mode)]))

(define (capy:mode-load-extension? ext)
  (member ext capy:all-mode-load-extensions))

;; User-added extensions stay behind the MODE ones.
(define (capy:update-load-extensions! mode)
  (let ([extra (filter (lambda (ext)
                        (not (capy:mode-load-extension? ext)))
                %load-extensions)])
    (set! %load-extensions
      (append (capy:mode-load-extensions mode) extra))))

(define capy:execution-mode
  (let ([mode 'compat])
    (lambda args
      (if (null? args)
        mode
        (let ([old mode]
              [new-mode (car args)])
          (capy:mode-load-extensions new-mode)
          (set! mode new-mode)
          (capy:update-load-extensions! new-mode)
          old)))))

(capy:update-load-extensions! (capy:execution-mode))

(define (install-r7rs!)
  (capy:execution-mode 'r7rs))

(define (install-r6rs!)
  (capy:execution-mode 'r6rs))

;; The default: files declare their language by `#!` directive or extension; undeclared ones
;; get the permissive mode (both import styles and extension families).
(define (install-compat!)
  (capy:execution-mode 'compat))

;; #f for .scm, which is written in the ambient language.
(define (capy:string-suffix? s suffix)
  (let ([n (string-length s)]
        [m (string-length suffix)])
    (and (>= n m) (string=? (substring s (- n m) n) suffix))))

(define (capy:file-extension-language path)
  (and (string? path)
    (cond
      [(or (capy:string-suffix? path ".sls")
           (capy:string-suffix? path ".sps")) 'r6rs]
      [(capy:string-suffix? path ".sld") 'r7rs]
      [else #f])))

;; IO and `load` are defined later; eval.scm installs them.
(define $lm-open-input-file #f)
(define $lm-read-char #f)
(define $lm-close-port #f)
(define $lm-load #f)
(define ($set-library-services! open-input-file read-char close-port load)
  (set! $lm-open-input-file open-input-file)
  (set! $lm-read-char read-char)
  (set! $lm-close-port close-port)
  (set! $lm-load load))

;; Enough to see the language directives at the top of a file; #f when unreadable.
(define (capy:read-prefix path)
  (capy:read-file-prefix path))

(define (capy:read-file-prefix path)
  (call/cc
    (lambda (escape)
      (with-exception-handler
        (lambda (cause) (escape #f))
        (lambda ()
          (let ([port ($lm-open-input-file path)])
            (dynamic-wind
              (lambda () #f)
              (lambda ()
                (let loop ([i 0] [acc '()])
                  (cond
                    [(= i 4096) (list->string (reverse acc))]
                    [else
                      (let ([c ($lm-read-char port)])
                        (if (eof-object? c)
                          (list->string (reverse acc))
                          (loop (+ i 1) (cons c acc))))])))
              (lambda () ($lm-close-port port)))))))))

(define (capy:char-at s i)
  (and (< i (string-length s)) (string-ref s i)))

(define (capy:skip-to-line-end s i)
  (let loop ([i i])
    (cond
      [(>= i (string-length s)) i]
      [(char=? (string-ref s i) #\newline) (+ i 1)]
      [else (loop (+ i 1))])))

(define (capy:skip-block-comment s i depth)
  (let loop ([i i] [depth depth])
    (cond
      [(>= i (string-length s)) i]
      [(zero? depth) i]
      [(and (char=? (string-ref s i) #\|)
            (eqv? (capy:char-at s (+ i 1)) #\#))
        (loop (+ i 2) (- depth 1))]
      [(and (char=? (string-ref s i) #\#)
            (eqv? (capy:char-at s (+ i 1)) #\|))
        (loop (+ i 2) (+ depth 1))]
      [else (loop (+ i 1) depth)])))

(define (capy:skip-space-and-comments s i)
  (let loop ([i i])
    (cond
      [(>= i (string-length s)) i]
      [(char-whitespace? (string-ref s i)) (loop (+ i 1))]
      [(char=? (string-ref s i) #\;)
        (loop (capy:skip-to-line-end s (+ i 1)))]
      [(and (char=? (string-ref s i) #\#)
            (eqv? (capy:char-at s (+ i 1)) #\|))
        (loop (capy:skip-block-comment s (+ i 2) 1))]
      [else i])))

;; Skips comments and a `#!/...` line before a `#!r6rs` or `#!r7rs` directive.
(define (capy:directive-end s start)
  (let find ([j start])
    (if (or (>= j (string-length s))
            (char-whitespace? (string-ref s j))
            (char=? (string-ref s j) #\())
      j
      (find (+ j 1)))))

(define (capy:shebang-line? s start)
  (and (< start (string-length s))
    (let ([d (string-ref s start)])
      (or (char=? d #\/) (char=? d #\space)))))

(define (capy:file-declared-language path)
  (and (string? path)
    (let ([s (capy:read-prefix path)])
      (and s
        (let loop ([i (capy:skip-space-and-comments s 0)])
          (cond
            [(>= i (string-length s)) #f]
            [(not (and (char=? (string-ref s i) #\#)
                       (eqv? (capy:char-at s (+ i 1)) #\!)))
              #f]
            [else
              (let ([start (+ i 2)])
                (if (capy:shebang-line? s start)
                  ; a shebang line, not a language directive
                  (loop (capy:skip-to-line-end s start))
                  (let* ([end (capy:directive-end s start)]
                         [word (substring s start end)])
                    (cond
                      [(string=? word "r6rs") 'r6rs]
                      [(string=? word "r7rs") 'r7rs]
                      [else (loop (capy:skip-space-and-comments s end))]))))]))))))

;; In compat mode only the reader's lexical mode is narrowed; a pinned R6RS/R7RS mode is
;; switched to the file's declared language.
(define (capy:call-with-file-language path fallback thunk)
  (let* ([declared (capy:file-declared-language path)]
         [extension (capy:file-extension-language path)]
         [language (or declared extension fallback)]
         [mode (capy:execution-mode)]
         [saved-reader (%source-reader-mode)]
         [reader-mode (cond
                        ; the directive sets the reader mode itself
                        [declared 'capy]
                        [extension extension]
                        ; a .scm file keeps the permissive reader default
                        [else 'capy])]
         [switch? (and (not (eq? mode 'compat))
                       (not (eq? language mode)))])
    (dynamic-wind
      (lambda ()
        (%source-reader-mode reader-mode)
        (when switch? (capy:execution-mode language)))
      thunk
      (lambda ()
        (%source-reader-mode saved-reader)
        (when switch? (capy:execution-mode mode))))))

;; Innermost first; breaks cyclic imports.
(define %libraries-loading '())

(define (library-loading? key)
  (and (member key %libraries-loading) #t))

;; The libmap locates a compiled library it lists; others are found on the load path.
(define (default-library-resolver key)
  (or (linker-libmap-load! key)
    ($lm-load (linker-library-source key))))

(set-registry-resolver! (root-library-registry) default-library-resolver)

(define %last-library-load-failure (make-parameter #f))

;; Returns #f if already loading; failures go to `%last-library-load-failure`.
(define (load-library key)
  (let ([parts (linker-name->path-parts key)]
        [saved %libraries-loading]
        [saved-unit #f]
        [saved-sink #f])
    (and (not (library-loading? key))
      (let ([loaded? #f])
        (dynamic-wind
                    ;; Outside the current unit: otherwise names in a compiled file would depend on
                    ;; which imports the compiler had to compile.
          (lambda ()
            (set! %libraries-loading (cons key saved))
            (set! saved-unit (current-unit))
            (set! saved-sink (current-unit-sink))
            (current-unit #f)
            (current-unit-sink #f))
          (lambda ()
            (call/cc (lambda (escape)
                      (with-exception-handler
                        (lambda (cause)
                          (%last-library-load-failure (cons parts cause))
                          (escape #f))
                        (lambda ()
                          (linker-require! key)
                          (set! loaded? #t))))))
          (lambda ()
            (set! %libraries-loading saved)
            (current-unit saved-unit)
            (current-unit-sink saved-sink)))
        loaded?))))

(define (library-defined? key)
  (env-registered-defined? key))

;; " [reason]" or ""; forgets the failure.
(define (take-library-load-failure-reason)
  (let* ([failure (%last-library-load-failure)]
         [reason (if (and failure (message-condition? (cdr failure)))
                   ($boot-format #f " [~a]" (condition-message (cdr failure)))
                   "")])
    (%last-library-load-failure #f)
    reason))

;; Loads if needed; raises if not found. A cyclic import sees the environment so far.
(define (resolve-library key)
  (cond
    [(library-defined? key) (ensure-env key)]
    [(library-loading? key) (ensure-env key)]
    [else
      (load-library key)
      (if (library-defined? key)
        (ensure-env key)
        (error 'resolve-library
          ($boot-format #f "no library ~a~a" (library-key->string key) (take-library-load-failure-reason))
          key))]))

;; Reads the libmap's or the source-adjacent (possibly outdated) compiled file without
;; running it, so the expander can go on when a library cannot be loaded.
(define (library-decl-without-loading key)
  (define (decl-of path)
    (and path (file-exists? path)
      (let ([decls (fasl-library-decls path)])
        (and decls (find-library-decl decls key)))))
  (call/cc
    (lambda (return)
      (with-exception-handler
        (lambda (c) (return #f))
        (lambda ()
          (or (decl-of (linker-libmap-fasl key))
            (let ([found (try-load-thunk-in-vicinity (linker-library-source key) #t)])
              (and (pair? found)
                (let loop ([candidates (list-ref found 3)])
                  (and (pair? candidates)
                    (or (decl-of (car candidates)) (loop (cdr candidates)))))))))))))

;; `(json) from github.com/x/json@1` for packages other than `core` and `std`.
(define (library-key->string key)
  (if (linker-package-key? key)
    ($boot-format #f "~a from ~a" (linker-key-name key) (linker-key-package key))
    ($boot-format #f "~a" key)))

(define (library-suggestion-suffix name)
  (let ([hint (import-suggestion-string 'module name)])
    (if hint (string-append "; " hint) "")))

(define (library-not-visible-message view name)
  ($boot-format #f "no library ~a is visible from package ~a~a"
    name (linker-view-package view)
    (library-suggestion-suffix name)))

(define (libmap-package-built? package)
  (let loop ([keys (linker-libmap-keys)])
    (and (pair? keys)
      (or (and (linker-package-key? (car keys)) (eq? (linker-key-package (car keys)) package))
        (loop (cdr keys))))))

;; With a view, includes the view's name for the library and the importing package.
(define (library-missing-message key view)
  (let ([imported-as (if view
                       (let ([names (linker-view-names view key)])
                         (if (pair? names)
                           ($boot-format #f ", imported as ~a in package ~a" (car names)
                             (linker-view-package view))
                           ""))
                       "")])
    (if (linker-package-key? key)
      (if (libmap-package-built? (linker-key-package key))
        ($boot-format #f "no library ~a~a: the package has no such library~a"
          (library-key->string key) imported-as
          (library-suggestion-suffix (linker-key-name key)))
        ($boot-format #f "no library ~a~a: it is not in the libmap, so its package has to be built first~a"
          (library-key->string key) imported-as
          (library-suggestion-suffix (linker-key-name key))))
      ($boot-format #f "no library ~a (searched: ~a)~a"
        key (join-search-directories %load-path)
        (library-suggestion-suffix key)))))

;; Lists the searched directories if the file is missing, else the load failure (forgotten).
;; KEY may be a name the view does not see.
(define (library-not-found-message key)
  (let* ([failure (%last-library-load-failure)]
         [cause (and failure (cdr failure))]
         [view (current-library-view)]
         [missing? (or (not (and cause (message-condition? cause)))
                     (string=? (condition-message cause)
                       (string-append "File not found: " (linker-name->path key))))])
    (%last-library-load-failure #f)
    (cond
      [(and view (not (linker-view-key view key)))
        (library-not-visible-message view key)]
      [missing? (library-missing-message key view)]
      [else
        ($boot-format #f "no library ~a [~a]" (library-key->string key)
          (condition-message cause))])))

(define (join-search-directories dirs)
  (if (null? dirs)
    "none"
    (let loop ([dirs (cdr dirs)] [out (car dirs)])
      (if (null? dirs)
        out
        (loop (cdr dirs) (string-append out ", " (car dirs)))))))

($set-library-manager-hooks! capy:execution-mode load-library library-not-found-message)
