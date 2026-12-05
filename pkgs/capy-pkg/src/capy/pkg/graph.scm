;;; The package graph and the library graph.

(library (capy pkg graph)
  (export resolve-packages
    resolve-package-tree
    package?
    package-name
    package-manifest
    package-directory
    package-dependencies
    package-view
    package-view-set!
    package-units
    package-out-directory
    package-out-directory-set!
    make-views!
    scan-packages!
    scan-generated!
    unit?
    unit-package
    unit-path
    unit-relative-path
    unit-names
    unit-keys
    unit-dependencies
    unit-kind
    unit-boot-name
    unit-built?
    unit-requires
    library-graph
    program-dependencies
    source-extensions
    source-file-name?)
  (import (rnrs)
    (rnrs hashtables)
    (only (capy) canonicalize-path-string file-directory? file-exists?)
    (capy libmap)
    (capy path)
    (capy headers)
    (capy pkg manifest)
    (capy pkg resolve)
    (capy pkg toolchain)
    (capy pkg ui)
    (only (capy pkg util) directory? walk-files string-join written))

  (define-record-type package
    (fields name manifest directory dependencies (mutable view) (mutable units)
      ;; the output directory of the build, or #f
      (mutable out-directory)))

    ;; KIND is `library`, `boot` (a headerless file psyntax compiles) or `expander` (compiled by
    ;; the Rust expander). Boot files go by BOOT-NAME and list REQUIRES; the libraries defined
    ;; after their header are the keys.
  (define-record-type unit
    (fields package path relative-path names keys imports (mutable dependencies)
      kind boot-name requires))

    ;; Dependencies come first; the package in DIR is last.
  (define (resolve-packages dir resolution)
    (let ([nodes '()] [order '()])
      (define (visit dir visiting id)
        (let* ([dir (canonicalize-path-string dir)]
               [seen (assoc dir nodes)])
          (cond
            [seen (cdr seen)]
            [(member dir visiting)
              (fail "the dependencies form a cycle through" dir)]
            [else
              (let* ([manifest (read-manifest (path-join dir "package.scm"))]
                     [deps (map
                            (lambda (dependency)
                              (cond
                                [(dependency-path dependency)
                                  => (lambda (relative)
                                      (let ([target (path-join dir relative)])
                                        (unless (file-exists? (path-join target "package.scm"))
                                          (fail (string-append "the dependency "
                                                 (symbol->string (dependency-name dependency))
                                                 " of " (symbol->string (manifest-name manifest))
                                                 " has no package.scm:")
                                            target))
                                        (cons dependency (visit target (cons dir visiting) #f))))]
                                [(resolution-lookup resolution dependency)
                                  => (lambda (node)
                                      (cons dependency
                                        (visit (node-directory node) (cons dir visiting) (node-id node))))]
                                [else
                                  (fail (string-append "the dependency "
                                         (symbol->string (dependency-name dependency))
                                         " of " (symbol->string (manifest-name manifest))
                                         " was not resolved"))]))
                            (manifest-dependencies manifest))]
                     [pkg (make-package (or id (manifest-name manifest)) manifest dir deps #f '() #f)])
                (set! nodes (cons (cons dir pkg) nodes))
                (set! order (cons pkg order))
                pkg)])))
      (for-each (lambda (dir) (visit dir '() #f)) (if (string? dir) (list dir) dir))
      (let ([packages (reverse order)])
        (let loop ([ps packages])
          (when (pair? ps)
            (for-each
              (lambda (other)
                (when (eq? (package-name (car ps)) (package-name other))
                  (fail (string-append "two packages are named " (symbol->string (package-name other)) ":")
                    (package-directory (car ps)) (package-directory other))))
              (cdr ps))
            (loop (cdr ps))))
        packages)))

    ;; Every `DIR/*/package.scm`, dependencies first, with directories as given.
  (define (resolve-package-tree dir)
    (let ([manifests (read-manifest-tree dir)] [made '()])
      (for-each
        (lambda (manifest)
          (let ([deps (map (lambda (pair) (cons (car pair) (cdr (assq (cdr pair) made))))
                       (manifest-path-dependencies manifest manifests))])
            (set! made
              (cons (cons manifest
                      (make-package (manifest-name manifest) manifest (manifest-directory manifest)
                        deps #f '() #f))
                made))))
        manifests)
      (map cdr (reverse made))))

  (define (core-provides toolchain)
    (let ([view (libmap-view (toolchain-libmap toolchain) 'core)])
      (if view
        (let loop ([entries (view-entries view)] [out '()])
          (cond
            [(null? entries)
              (append (reverse out)
                (filter (lambda (lib) (not (member lib out))) native-libraries))]
            [(eq? (car (cdr (car entries))) 'core) (loop (cdr entries) (cons (car (car entries)) out))]
            [else (loop (cdr entries) out)]))
        '())))

    ;; A view holds the package's provides, its dependencies (after `rename`), `core` and,
    ;; unless `no-std`, `std`.
  (define (make-views! packages toolchain)
    (define bootstrap? (toolchain-bootstrap? toolchain))
    (define (key-id pkg) (manifest-stage-key (package-manifest pkg)))
    (define core-package (find (lambda (pkg) (manifest-boot-package? (package-manifest pkg))) packages))
    (for-each
      (lambda (pkg)
        (when (memq (package-name pkg) (toolchain-package-ids toolchain))
          (fail (string-append "the package name " (symbol->string (package-name pkg))
                 " is the name of a package of the toolchain:")
            (package-directory pkg)))
        (let* ([manifest (package-manifest pkg)]
               [deps (map (lambda (pair)
                           (list (if bootstrap? (key-id (cdr pair)) (package-name (cdr pair)))
                             (manifest-provides (package-manifest (cdr pair)))
                             (dependency-renames (car pair))))
                      (package-dependencies pkg))]
               [core-entry
                 (cond
                   [(not bootstrap?) (list (list 'core (core-provides toolchain) '()))]
                   [(or (eq? pkg core-package) (assq 'core deps) (not core-package)) '()]
                   [else (list (list 'core (manifest-provides (package-manifest core-package)) '()))])])
          (package-view-set! pkg
            (if bootstrap?
              (make-package-view (package-name pkg) (manifest-provides manifest)
                (append deps core-entry) (manifest-no-std? manifest) (key-id pkg))
              (make-package-view (package-name pkg) (manifest-provides manifest)
                (append deps core-entry) (manifest-no-std? manifest))))))
      packages))

  ;; The language server follows this list.
  (define source-extensions '(".scm" ".sld" ".sls"))

  (define (source-file-name? name)
    (let ([n (string-length name)])
      (exists (lambda (ext)
                (let ([m (string-length ext)])
                  (and (> n m) (string=? (substring name (- n m) n) ext))))
        source-extensions)))

  (define (files-under dir)
    (map (lambda (file) (path-join dir file))
      (filter (lambda (file) (source-file-name? (path-file-name file)))
        (walk-files dir (lambda (name) #f) file-directory?))))

  (define (unit-built? unit) (not (eq? (unit-kind unit) 'source)))

  ;; The headers of the files at PATHS, in order: what psyntax reads at the top of each without
  ;; loading anything it imports.
  (define (file-headers paths)
    (map (lambda (path header)
           (let ([failure (file-header-failure header)])
             (if failure (fail (string-append path ": " failure)) header)))
      paths (read-file-headers paths)))

  (define (header-names header)
    (cons (library-header-name header) (library-header-imports header)))

  (define (boot-requires names)
    (filter values
      (map (lambda (name) (and (= (length name) 2) (eq? (car name) 'boot) (cadr name))) names)))

  (define (without-extension path)
    (let ([n (string-length path)])
      (if (and (> n 4) (member (substring path (- n 4) n) source-extensions))
        (substring path 0 (- n 4))
        path)))

    ;; Paths in SEEN are skipped; unit paths are relative to ROOT. Boot files are units too.
  (define (directory-units pkg root seen)
    (let* ([expanders (map (lambda (file) (path-join root file))
                       (manifest-boot-expander (package-manifest pkg)))]
           [files (filter (lambda (file) (not (member file seen)))
                    (prefer-edition-sources (files-under root)
                      (manifest-edition (package-manifest pkg))))]
           [tops (map cons files (file-headers files))]
           [boot-file (lambda (name) (path-join root (string-append "boot/" (symbol->string name) ".scm")))]
           [name-of (lambda (file)
                      (string->symbol (without-extension (path-file-name file))))]
           [boots (filter (lambda (entry) (eq? (file-header-kind (cdr entry)) 'boot)) tops)]
           [expander-set
             (let loop ([todo expanders] [done '()])
               (cond
                 [(null? todo) done]
                 [(member (car todo) done) (loop (cdr todo) done)]
                 [else
                   (let ([entry (assoc (car todo) boots)])
                     (loop (append (cdr todo)
                             (if entry
                               (map boot-file (boot-requires (file-header-requires (cdr entry))))
                               '()))
                       (cons (car todo) done)))]))])
      (let loop ([entries tops] [out '()])
        (cond
          [(null? entries) (reverse out)]
          [else
            (let* ([file (car (car entries))]
                   [top (cdr (car entries))]
                   [relative (without-extension (path-relative file root))]
                   [expander? (member file expander-set)])
              (define (unit headers imports kind boot-name requires)
                (make-unit pkg file relative
                  (if (null? headers) (list (list 'boot (name-of file))) (map car headers))
                  (map (lambda (header)
                         (or (view-library-key (package-view pkg) (car header))
                           (fail (string-append file ": the library "
                                  (written (car header))
                                  " is not provided by the package "
                                  (symbol->string (package-name pkg))
                                  "; its provides are")
                             (manifest-provides (package-manifest pkg)))))
                    headers)
                  (append (apply append (map cdr headers)) imports)
                  '() kind boot-name requires))
              (loop (cdr entries)
                (case (file-header-kind top)
                  [(boot)
                    (let ([requires (boot-requires (file-header-requires top))])
                      (if expander?
                        (cons (unit '() '() 'expander (name-of file) requires) out)
                        (cons (unit (map header-names (file-header-libraries top))
                                (file-header-imports top)
                                'boot (name-of file) requires)
                          out)))]
                  [(libraries)
                    (let ([headers (map header-names (file-header-libraries top))])
                      (cons (unit headers '()
                              (if (for-all (lambda (header)
                                             (member (car header) (manifest-source-only (package-manifest pkg))))
                                    headers)
                                'source
                                'library)
                              #f '())
                        out))]
                  [else
                    (if expander? (cons (unit '() '() 'expander #f '()) out) out)])))]))))


  (define (generated-units pkg seen)
    (let ([out (package-out-directory pkg)])
      (if (and out (directory? out))
        (directory-units pkg out seen)
        '())))

    ;; Includes the libraries already in the output directories.
  (define (scan-packages! packages)
    (for-each
      (lambda (pkg)
        (package-units-set! pkg
          (append (directory-units pkg (manifest-source-directory (package-manifest pkg)) '())
            (generated-units pkg '()))))
      packages))

    ;; Adds the units for libraries generated since the last scan, and returns them.
  (define (scan-generated! packages)
    (apply append
      (map
        (lambda (pkg)
          (let ([fresh (generated-units pkg (map unit-path (package-units pkg)))])
            (package-units-set! pkg (append (package-units pkg) fresh))
            fresh))
        packages)))

  (define (unknown-library! pkg path name)
    (let ([deps (map (lambda (pair) (symbol->string (package-name (cdr pair))))
                 (package-dependencies pkg))])
      (fail (string-append path ": no library " (written name)
             " in the view of package " (symbol->string (package-name pkg))
             " (it provides "
             (call-with-string-output-port (lambda (p) (write (manifest-provides (package-manifest pkg)) p)))
             (if (null? deps) "" (string-append ", and depends on the packages: "
                                  (string-join deps ", ")))
             (if (manifest-no-std? (package-manifest pkg)) "; it has no std" "")
             ")"))))

    ;; Rejects duplicate definitions and import cycles. Returns each unit after its imports.
  (define (library-graph packages toolchain)
    (let ([table (make-hashtable equal-hash equal?)]
          [boot-table #f]
          [units (apply append (map package-units packages))])
      (for-each
        (lambda (unit)
          (for-each
            (lambda (key)
              (let ([other (hashtable-ref table key #f)])
                (when other
                  (fail "a library is defined in two files:" (unit-path other) (unit-path unit)))
                (hashtable-set! table key unit)))
            (unit-keys unit)))
        units)
      (let ([boots (make-eq-hashtable)])
        (for-each
          (lambda (unit)
            (when (unit-boot-name unit) (hashtable-set! boots (unit-boot-name unit) unit)))
          units)
        (for-each
          (lambda (unit)
            (for-each
              (lambda (name)
                (unless (hashtable-ref boots name #f)
                  (fail (string-append (unit-path unit) ": no boot file " (symbol->string name)))))
              (unit-requires unit)))
          units)
        (set! boot-table boots))
      (for-each
        (lambda (unit)
          (let ([pkg (unit-package unit)])
            (unit-dependencies-set! unit
              (let loop ([names (unit-imports unit)]
                         [out (reverse (map (lambda (name) (hashtable-ref boot-table name #f))
                                        (unit-requires unit)))])
                (if (null? names)
                  (reverse out)
                  (let* ([key (view-library-key (package-view pkg) (car names))]
                         [dep (and key (hashtable-ref table key #f))])
                    (cond
                      [(not key) (unknown-library! pkg (unit-path unit) (car names))]
                      [dep (loop (cdr names)
                             (if (or (eq? dep unit) (memq dep out) (not (unit-built? dep))) out (cons dep out)))]
                      [(toolchain-has-library? toolchain key) (loop (cdr names) out)]
                      [else (unknown-library! pkg (unit-path unit) (car names))])))))))
        units)
      (let ([state (make-eq-hashtable)] [order '()])
        (define (visit unit trail)
          (case (hashtable-ref state unit 'new)
            [(done) #f]
            [(visiting)
              (fail "the libraries import each other in a cycle:"
                (let loop ([trail (cons unit trail)] [out '()])
                  (if (eq? (car trail) unit)
                    (if (null? out)
                      (loop (cdr trail) (cons (unit-path unit) out))
                      (string-append (unit-path unit) " -> " (string-join out " -> ")))
                    (loop (cdr trail) (cons (unit-path (car trail)) out)))))]
            [else
              (hashtable-set! state unit 'visiting)
              (for-each (lambda (dep) (visit dep (cons unit trail))) (unit-dependencies unit))
              (hashtable-set! state unit 'done)
              (set! order (cons unit order))]))
        (for-each (lambda (unit) (visit unit '())) units)
        (reverse order))))

    ;; Only the `import` forms before the first other form count.
  (define (program-imports path)
    (file-header-imports (car (file-headers (list path)))))

  (define (program-dependencies pkg path units toolchain)
    (let ([table (make-hashtable equal-hash equal?)]
          [seen '()]
          [direct '()])
      (for-each
        (lambda (unit) (for-each (lambda (key) (hashtable-set! table key unit)) (unit-keys unit)))
        units)
      (define (visit unit)
        (unless (memq unit seen)
          (for-each visit (unit-dependencies unit))
          (set! seen (cons unit seen))))
      (for-each
        (lambda (name)
          (let* ([key (view-library-key (package-view pkg) name)]
                 [unit (and key (hashtable-ref table key #f))])
            (cond
              [unit (set! direct (cons unit direct)) (visit unit)]
              [(and key (toolchain-has-library? toolchain key)) #f]
              [else (unknown-library! pkg path name)])))
        (program-imports path))
      (values (reverse seen) (reverse direct)))))
