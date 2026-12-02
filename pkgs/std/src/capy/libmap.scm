;;; Builds libmaps (see boot/linker.scm): where each compiled library is and what each package can
;;; import, read from `%fasl-directory` headers without running library code.
;;;   (write-libmap! "stage-1/capy.libmap" '("stage-1/core/fasl") '(("pkgs/core/src" . core)) '())
;;; A driver building library by library uses `read-libmap`, `fasl-libraries`, `make-libmap` and
;;; `write-libmap-file!` instead.

(library (capy libmap)
  (export build-libmap
    write-libmap!
    make-package-view
    libmap-library-keys
    read-libmap
    make-libmap
    write-libmap-file!
    libmap-entries
    libmap-views
    libmap-native
    native-entries
    libmap-compiler-id
    libmap-view
    view-library-key
    view-package
    view-entries
    relative-path
    fasl-libraries
    decl-key
    decl-exports
    decl-knowns
    decl-source-hash
    decl-interface-hash
    decl-deps
    decl-compiler-id
    decl-compile-deps
    decl-compile-deps-current?
    file-hash
    source-file-family
    prefer-edition-sources)
  (import (rnrs)
    (rnrs hashtables)
    (rnrs sorting)
    (only (capy path) path-relative)
    (capy))

  (define (string-suffix? s suffix)
    (let ([n (string-length s)] [m (string-length suffix)])
      (and (>= n m) (string=? (substring s (- n m) n) suffix))))

  ;; Sorted paths, starting with DIR, of files with one of the SUFFIXES.
  (define (files-under dir suffixes)
    (let walk ([dir dir])
      (apply append
        (map (lambda (name)
              (let ([path (string-append dir "/" name)])
                (cond
                  [(file-directory? path) (walk path)]
                  [(exists (lambda (suffix) (string-suffix? name suffix)) suffixes) (list path)]
                  [else '()])))
          (list-sort string<? (directory-list dir))))))

  ;; r7rs for `.sld`, r6rs for `.sls`/`.sps`, else #f (`.scm` follows the package edition).
  (define (source-file-family path)
    (cond
      [(string-suffix? path ".sld") 'r7rs]
      [(or (string-suffix? path ".sls") (string-suffix? path ".sps")) 'r6rs]
      [else #f]))

  ;; Drops the twin (e.g. `foo.sls` beside `foo.sld` under r7rs) not matching EDITION, with a
  ;; warning; #f drops nothing. Variants like `foo.capy.sld` have their own stem.
  (define (prefer-edition-sources files edition)
    (if (not edition)
      files
      (let ([stems (make-hashtable string-hash string=?)]
            [stem (lambda (path) (substring path 0 (- (string-length path) 4)))])
        (for-each
          (lambda (file)
            (when (eq? (source-file-family file) edition)
              (hashtable-set! stems (stem file) file)))
          files)
        (filter
          (lambda (file)
            (let ([family (source-file-family file)])
              (cond
                [(or (not family) (eq? family edition)) #t]
                [(hashtable-ref stems (stem file) #f)
                  => (lambda (twin)
                      (let ([port (current-error-port)])
                        (put-string port "warning: ")
                        (put-string port twin)
                        (put-string port " and ")
                        (put-string port file)
                        (put-string port " define the same library; using the first (edition ")
                        (put-string port (symbol->string edition))
                        (put-string port ")\n"))
                      #f)]
                [else #t])))
          files))))

  ;; Relative, so a libmap and the files it names can be moved together.
  (define (relative-path path directory)
    (path-relative (canonicalize-path-string path) (canonicalize-path-string directory)))

  ;; Sources are found by reading only the library form headers: nothing is run or expanded.

  ;; `(a b (1 2))` -> `(a b)`.
  (define (library-name-without-version name)
    (if (and (pair? name) (pair? (cdr name)) (let last? ([l name]) (if (null? (cdr l)) (list? (car l)) (last? (cdr l)))))
      (let drop-last ([l name])
        (if (null? (cdr l)) '() (cons (car l) (drop-last (cdr l)))))
      name))

  ;; Top-level `library` and `define-library` forms.
  (define (source-library-names path)
    (call-with-input-file path
      (lambda (port)
        (let loop ([out '()])
          (let ([form (read port)])
            (if (and (pair? form) (memq (car form) '(library define-library)) (pair? (cdr form)) (pair? (cadr form)))
              (loop (cons (library-name-without-version (cadr form)) out))
              (reverse out)))))))

  ;; `(key . source-path)` pairs of the libraries under SRC-DIR; EDITION picks between `.sld` and
  ;; `.sls`. A key in two other files is an error.
  (define (source-entries src-dir key-id edition)
    (let loop ([files (prefer-edition-sources (files-under src-dir '(".scm" ".sld" ".sls")) edition)]
               [out '()])
      (if (null? files)
        (reverse out)
        (loop (cdr files)
          (let inner ([names (source-library-names (car files))] [out out])
            (if (null? names)
              out
              (let ([key (linker-package-key key-id (car names))])
                (cond
                  [(assoc key out)
                    => (lambda (other)
                        (error 'build-libmap "library is defined in two source files"
                          key (cdr other) (car files)))]
                  [else (inner (cdr names) (cons (cons key (car files)) out))]))))))))

  ;; `(key index decl wpo)`. DECL is #f for boot files; WPO is the `.wpo` file only if from the
  ;; same compilation.
  (define (file-libraries fasl)
    (let ([dir (%fasl-directory fasl)]
          [decls (fasl-library-decls fasl)])
      (if (not dir)
        '()
        (let ([wpo (wpo-path fasl)])
          (let loop ([entries dir] [index 0] [out '()])
            (if (null? entries)
              (reverse out)
              (let* ([entry (car entries)]
                     [meta (cadddr entry)]
                     [decl? (and (vector? meta) (> (vector-length meta) 0)
                              (eq? (vector-ref meta 0) '|#%library|))]
                     ;; the meta of a boot linklet is `(#%boot key)`
                     [boot? (and (pair? meta) (eq? (car meta) '|#%boot|))])
                (loop (cdr entries) (+ index 1)
                  (if (or decl? boot?)
                    (cons
                      (list (if decl? (library-decl-key meta) (car entry)) index
                        (and decl? meta)
                        (and decl? decls (file-exists? wpo) (wpo-current? wpo decls) wpo))
                      out)
                    out)))))))))

  ;; From the same compilation as DECLS.
  (define (wpo-current? wpo decls)
    (let ([wpo-decls (fasl-library-decls wpo)])
      (and wpo-decls (pair? wpo-decls)
        (equal? (library-compile-id wpo-decls) (library-compile-id decls)))))

  ;; `(key fasl-path index decl wpo)`; a library in two files is an error.
  (define (compiled-libraries dirs)
    (let ([seen (make-hashtable equal-hash equal?)])
      (let loop ([files (apply append (map (lambda (dir) (files-under dir '(".fasl"))) dirs))]
                 [out '()])
        (if (null? files)
          (reverse out)
          (loop (cdr files)
            (let inner ([libs (file-libraries (car files))] [out out])
              (cond
                [(null? libs) out]
                [(hashtable-ref seen (car (car libs)) #f)
                  => (lambda (other)
                      (error 'build-libmap "library is in two compiled files"
                        (car (car libs)) other (car files)))]
                [else
                  (hashtable-set! seen (car (car libs)) (car files))
                  (inner (cdr libs) (cons (cons (car (car libs)) (cons (car files) (cdr (car libs)))) out))])))))))

  ;; Only current libraries (this compiler, unchanged source and dependencies) are listed with a
  ;; compiled file; the others are compiled from source on import.

  (define (decl-current? decl source deps-hash)
    (and (equal? (library-decl-compiler-id decl) (%compiler-id))
      (or (not source)
        (equal? (library-decl-source-hash decl) (%file-hash source)))
      (compile-dependencies-current? (library-decl-compile-deps decl) source)
      (for-all
        (lambda (dep)
          (let ([hash (hashtable-ref deps-hash (car dep) 'unknown)])
            ;; a library the libmap does not know is not one of the toolchain's
            (or (eq? hash 'unknown) (equal? hash (cdr dep)))))
        (library-decl-deps decl))))

  ;; SOURCES are `(key . source-path)`. Currency depends on imports, so iterate to a fixpoint.
  (define (current-libraries compiled sources)
    (let loop ([live compiled])
      (let ([hashes (make-hashtable equal-hash equal?)])
        ;; Interface hashes of libraries believed current; a library with a source but no such file
        ;; gets #f, which no dependency matches.
        (for-each (lambda (source) (hashtable-set! hashes (car source) #f)) sources)
        (for-each
          (lambda (lib)
            (if (cadddr lib)
              (hashtable-set! hashes (car lib) (library-decl-interface-hash (cadddr lib)))))
          live)
        (let ([kept (filter
                      (lambda (lib)
                        (or (not (cadddr lib))
                          (decl-current? (cadddr lib)
                            (let ([s (assoc (car lib) sources)]) (and s (cdr s)))
                            hashes)))
                      live)])
          (if (= (length kept) (length live)) kept (loop kept))))))

  ;; `(boot name)` source in SOURCE-DIRS, or #f.
  (define (boot-source key source-dirs)
    (and (pair? key) (eq? (car key) 'boot) (pair? (cdr key)) (null? (cddr key))
      (let ([file (string-append "boot/" (symbol->string (cadr key)) ".scm")])
        (let loop ([dirs source-dirs])
          (cond
            [(null? dirs) #f]
            [(file-exists? (string-append (car dirs) "/" file)) (string-append (car dirs) "/" file)]
            [else (loop (cdr dirs))])))))

  ;; `(key source fasl index interface-hash wpo)`, paths relative to DIRECTORY. SOURCE-ROOTS are
  ;; `(dir . key-id)` or `(dir key-id edition)`.
  (define (library-entries fasl-dirs source-roots directory)
    (let* ([sources (apply append
                      (map (lambda (root)
                             (if (pair? (cdr root))
                               (source-entries (car root) (cadr root) (caddr root))
                               (source-entries (car root) (cdr root) #f)))
                        source-roots))]
           [_ (let ([seen (make-hashtable equal-hash equal?)])
                (for-each
                  (lambda (source)
                    (if (hashtable-ref seen (car source) #f)
                      (error 'build-libmap "library is defined in two packages" (car source)))
                    (hashtable-set! seen (car source) #t))
                  sources))]
           [compiled (current-libraries (compiled-libraries fasl-dirs) sources)]
           [rel (lambda (path) (and path (relative-path path directory)))]
           [source-dirs (map car source-roots)]
           [entry (lambda (key source lib)
                    (list key (rel source)
                      (and lib (rel (cadr lib)))
                      (and lib (caddr lib))
                      (and lib (cadddr lib) (library-decl-interface-hash (cadddr lib)))
                      (and lib (rel (car (cddddr lib))))))])
      (append
        (map (lambda (source) (entry (car source) (cdr source) (assoc (car source) compiled)))
          sources)
        ;; compiled libraries with no source found: boot files (`boot/NAME.scm`) and compiled-only
        ;; trees
        (map (lambda (lib) (entry (car lib) (boot-source (car lib) source-dirs) lib))
          (filter (lambda (lib) (not (assoc (car lib) sources))) compiled)))))

  (define (libmap-library-keys libmap)
    (map car (vector-ref libmap 3)))

  ;; (make-package-view id provides deps no-std? [key-id]): PROVIDES are patterns, (json *) for
  ;; all below; DEPS are (id provides renames); two providing one name is an error. NO-STD? hides
  ;; std (list `core` in DEPS). Own names win, plus the generated `(capy c gen *)`.

  (define (pattern-prefix? pattern)
    (and (pair? pattern)
      (if (null? (cdr pattern)) (eq? (car pattern) '*) (pattern-prefix? (cdr pattern)))))

  (define (pattern-base pattern)
    (if (null? (cdr pattern)) '() (cons (car pattern) (pattern-base (cdr pattern)))))

  ;; #f if PREFIX does not match.
  (define (list-tail-after prefix list)
    (cond
      [(null? prefix) list]
      [(and (pair? list) (equal? (car prefix) (car list))) (list-tail-after (cdr prefix) (cdr list))]
      [else #f]))

  (define (rename-pattern pattern renames)
    (let* ([prefix? (pattern-prefix? pattern)]
           [base (if prefix? (pattern-base pattern) pattern)])
      (let loop ([renames renames])
        (cond
          [(null? renames) pattern]
          [(list-tail-after (car (car renames)) base)
            => (lambda (rest)
                (let ([renamed (append (cdr (car renames)) rest)])
                  (if prefix? (append renamed '(*)) renamed)))]
          [else (loop (cdr renames))]))))

  (define (name->string name)
    (call-with-string-output-port (lambda (port) (write name port))))

  ;; Libraries a package generates at compile time (`c-include`): visible to its own view, not to
  ;; dependents.
  (define generated-libraries-pattern '((capy c gen *)))

  (define (make-package-view id provides deps no-std? . maybe-key-id)
    (let ([table (make-hashtable equal-hash equal?)]
          [key-id (if (pair? maybe-key-id) (car maybe-key-id) id)])
      ;; visible pattern -> providing dependency
      (for-each
        (lambda (dep)
          (let ([dep-id (car dep)] [renames (if (pair? (cddr dep)) (caddr dep) '())])
            (for-each
              (lambda (real)
                (let* ([visible (rename-pattern real renames)]
                       [other (hashtable-ref table visible #f)])
                  (if (and other (not (eq? (car other) dep-id)))
                    (error 'make-package-view
                      (string-append "the dependencies " (symbol->string (car other)) " and "
                        (symbol->string dep-id) " of " (symbol->string id) " both provide "
                        (name->string visible) "; rename one of them, for example "
                        "(rename (" (name->string (pattern-base-or-name real)) " -> "
                        (name->string (cons 'z (pattern-base-or-name real))) "))"))
                    (hashtable-set! table visible (cons dep-id real)))))
              (cadr dep))))
        deps)
      (for-each
        (lambda (own) (hashtable-set! table own (cons key-id own)))
        (if (eq? key-id 'core) provides (append provides generated-libraries-pattern)))
      (let-values ([(keys values) (hashtable-entries table)])
        (linker-make-view id
          (append
            (map (lambda (visible entry) (cons visible entry))
              (vector->list keys) (vector->list values))
            (if no-std?
              '()
              (list (cons '(*) (cons 'std '(*))))))))))

  (define (pattern-base-or-name pattern)
    (if (pattern-prefix? pattern) (pattern-base pattern) pattern))

  ;; The libmap datum; SOURCE-ROOTS as in `library-entries`, VIEWS from `make-package-view`, paths
  ;; relative to DIRECTORY (the libmap's). NATIVE-DIRS hold packages' `<package>/native`.
  (define (build-libmap fasl-dirs source-roots views directory . maybe-native-dirs)
    (vector '|#%libmap| 2 (%compiler-id)
      (library-entries fasl-dirs source-roots directory)
      (map (lambda (view) (cons (vector-ref view 1) view)) views)
      (native-entries (if (pair? maybe-native-dirs) (car maybe-native-dirs) '()) directory)))

  ;; `(key path identity)` per shared library, described by `NAME.native`:
  ;; `(native KEY IDENTITY FILE ...)`. A missing directory is fine.
  (define (native-entries dirs directory)
    (apply append
      (map
        (lambda (dir)
          (if (and (file-exists? dir) (file-directory? dir))
            (filter values
              (map
                (lambda (name)
                  (and (string-suffix? name ".native")
                    (let ([d (call-with-input-file (string-append dir "/" name) read)])
                      (and (pair? d) (eq? (car d) 'native)
                        (list (cadr d)
                          (relative-path (string-append dir "/" (cadddr d)) directory)
                          (caddr d))))))
                (list-sort string<? (directory-list dir))))
            '()))
        dirs)))

  ;; ENTRIES are `(key source fasl index interface-hash wpo)`, paths relative to the file or
  ;; absolute.
  (define (make-libmap entries views . maybe-native)
    (vector '|#%libmap| 2 (%compiler-id) entries
      (map (lambda (view) (cons (vector-ref view 1) view)) views)
      (if (pair? maybe-native) (car maybe-native) '())))

  ;; It must have been made by this compiler.
  (define (read-libmap path)
    (let ([data (fasl-read path)])
      (cond
        [(not (and (vector? data) (= (vector-length data) 6) (eq? (vector-ref data 0) '|#%libmap|)
                (eqv? (vector-ref data 1) 2)))
          (error 'read-libmap "not a libmap" path)]
        [(not (equal? (vector-ref data 2) (%compiler-id)))
          (error 'read-libmap "the libmap was made by another build of the compiler" path)]
        [else data])))

  (define (libmap-compiler-id libmap) (vector-ref libmap 2))
  (define (libmap-entries libmap) (vector-ref libmap 3))
  ;; ((package-id . view) ...)
  (define (libmap-views libmap) (vector-ref libmap 4))
  ;; ((key path identity) ...), see `native-entries`; paths relative to the libmap or absolute.
  (define (libmap-native libmap) (vector-ref libmap 5))
  (define (libmap-view libmap package)
    (let ([found (assq package (libmap-views libmap))])
      (and found (cdr found))))

  (define (view-library-key view name) (linker-view-key view name))
  (define (view-package view) (linker-view-package view))
  (define (view-entries view) (linker-view-entries view))

  ;; See `file-libraries`.
  (define (fasl-libraries fasl) (file-libraries fasl))

  (define (decl-key decl) (library-decl-key decl))
  ;; ((external internal kind origin) ...): kind is `macro` or `variable`; origin is the
  ;; `(key . name)` a re-export resolves to, else #f.
  (define (decl-exports decl) (library-decl-exports decl))
  ;; ((name procedure arity-mask) | (name constant datum) ...): what an importer may rely on.
  (define (decl-knowns decl) (library-decl-knowns decl))
  (define (decl-source-hash decl) (library-decl-source-hash decl))
  (define (decl-interface-hash decl) (library-decl-interface-hash decl))
  (define (decl-deps decl) (library-decl-deps decl))
  (define (decl-compiler-id decl) (library-decl-compiler-id decl))
  ;; ((path . hash) ...): files the expansion read, see `note-compile-dependency!`.
  (define (decl-compile-deps decl) (library-decl-compile-deps decl))
  ;; Whether files hash and native identities are unchanged; relative files resolve against SOURCE.
  ;; NATIVE-IDENTITY maps a key to its identity, by default from the installed libmap.
  (define decl-compile-deps-current?
    (case-lambda
      [(deps source) (compile-dependencies-current? deps source)]
      [(deps source native-identity) (compile-dependencies-current?/native deps native-identity source)]))
  (define (file-hash path) (%file-hash path))

  ;; Written to another file first, so concurrent readers see the old or new libmap.
  (define (write-libmap-file! path libmap)
    (let ([tmp (string-append path ".tmp")])
      (fasl-write libmap tmp)
      (rename-file tmp path)
      path))

  (define (write-libmap! path fasl-dirs source-roots views . maybe-native-dirs)
    (let ([directory (let loop ([i (- (string-length path) 1)])
                       (cond
                         [(< i 0) "."]
                         [(char=? (string-ref path i) #\/) (if (= i 0) "/" (substring path 0 i))]
                         [else (loop (- i 1))]))])
      (fasl-write
        (apply build-libmap fasl-dirs source-roots views directory maybe-native-dirs)
        path)
      path)))
