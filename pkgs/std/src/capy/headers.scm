;;; The headers of source files: the libraries a file defines and imports, read without loading
;;; them. The driver is linked without the expander, so a toolchain runtime process reads them.
;;; `read-file-definitions` expands the files with (core analysis).

(library (capy headers)
  (export read-file-headers runtime-executable
    file-header-failure file-header-kind file-header-requires file-header-libraries
    file-header-imports
    library-header-name library-header-imports library-header-exports
    read-file-definitions file-definitions-failure file-definitions-definitions
    definition-key definition-name definition-kind definition-signatures definition-patterns
    definition-docstring definition-line definition-introduced? library-header-line)
  (import (rnrs)
    (only (capy) getenv executable-path file-exists?)
    (capy path)
    (capy process))

  ;; The runtime that reads the files: $CAPY_RT, or `capy-rt` next to the running executable. #f
  ;; when there is none.
  (define (runtime-executable)
    (let ([runtime (or (let ([env (getenv "CAPY_RT")]) (and env (not (string=? env "")) env))
                     (path-join (path-directory (executable-path)) "capy-rt"))])
      (and (file-exists? runtime) runtime)))

  ;; FAILURE is the message of why the file could not be read, or #f. KIND is `boot`, `libraries`,
  ;; `program` or `other` (see `read-unit-header` in boot/psyntax.scm); REQUIRES and IMPORTS are
  ;; library names and LIBRARIES are `library-header`s.
  (define-record-type file-header
    (fields failure kind requires libraries imports))

  (define-record-type library-header
    (fields name imports exports line))

  (define reader-program
    '(let* ([psyntax (library-instance (root-library-registry) '(boot psyntax-exp))]
            [ref (lambda (name) (instance-ref psyntax name))]
            [read-header (ref 'read-unit-header)]
            [kind (ref 'unit-header-kind)]
            [requires (ref 'unit-header-requires)]
            [libraries (ref 'unit-header-libraries)]
            [imports (ref 'unit-header-imports)]
            [library-name (ref 'library-header-name)]
            [library-imports (ref 'library-header-imports)]
            [library-exports (ref 'library-header-exports)]
            [library-span (ref 'library-header-span)]
            [ref-name (ref 'import-ref-name)]
            [names (lambda (refs) (map ref-name refs))])
       (for-each
         (lambda (path)
           (write
             (guard (e [#t (list 'failed (if (message-condition? e) (condition-message e) "cannot be read"))])
               (call-with-input-file path
                 (lambda (port)
                   (let ([header (read-header (lambda () (read-syntax port)))])
                     (list (kind header) (names (requires header))
                       (map (lambda (library)
                              (list (library-name library) (names (library-imports library))
                                (library-exports library)
                                (let ([span (library-span library)]) (and (vector? span) (vector-ref span 1)))))
                         (libraries header))
                       (names (imports header))))))))
           (newline))
         paths)))

  (define definitions-program
    '(for-each
       (lambda (path)
         (write
           (guard (e [#t (list 'failed (if (message-condition? e) (condition-message e) "cannot be read"))])
             (let ([result (expand-for-analysis path (call-with-input-file path get-string-all))])
               (if (analysis-failure result)
                 (list 'failed (let ([c (analysis-failure result)])
                                 (if (message-condition? c) (condition-message c) "cannot be expanded")))
                 (map (lambda (d)
                        (list (definition-key d) (definition-name d) (definition-kind d)
                          (definition-signatures d) (definition-patterns d) (definition-docstring d)
                          (definition-line d) (definition-introduced? d)))
                   (vector->list (expansion-record-definitions (analysis-record result))))))))
         (newline))
       paths))

  (define definitions-imports '((import (core analysis))))

  (define (program-for paths reader imports)
    (append imports (list (list 'let (list (list 'paths (list 'quote paths))) reader))))

  (define (run-reader paths reader imports . options)
    (if (null? paths)
      '()
      (let* ([runtime (or (runtime-executable)
                        (error 'read-file-headers "cannot find the runtime executable (set CAPY_RT)"))]
             [text (call-with-string-output-port (lambda (port) (for-each (lambda (form) (write form port) (put-char port #\space)) (program-for paths reader imports))))]
             [arguments (if (and (pair? options) (car options))
                          (list "--libmap" (car options) "--view" (symbol->string (cadr options)))
                          '())]
             [port (open-string-input-port (run/string runtime (append arguments (list "-c" text))))])
        (map (lambda (path) (read port)) paths))))

  (define (datum->header datum)
    (if (eq? (car datum) 'failed)
      (make-file-header (cadr datum) #f '() '() '())
      (make-file-header #f (car datum) (cadr datum)
        (map (lambda (library) (apply make-library-header library)) (caddr datum))
        (cadddr datum))))

  ;; The `file-header`s of PATHS in order.
  (define (read-file-headers paths)
    (map datum->header (run-reader paths reader-program '())))

  ;; FAILURE is the message of why the file could not be read, or #f; DEFINITIONS are the
  ;; `definition`s that expanding it made, see `expansion-record-definitions` in
  ;; core/analysis.scm. KEY is the key of the library the definition is in.
  (define-record-type file-definitions (fields failure definitions))
  (define-record-type definition (fields key name kind signatures patterns docstring line introduced?))

  (define (datum->definitions datum)
    (if (and (pair? datum) (eq? (car datum) 'failed))
      (make-file-definitions (cadr datum) '())
      (make-file-definitions #f (map (lambda (d) (apply make-definition d)) datum))))

  ;; The `file-definitions` of PATHS in order. The libraries a file imports are looked for as the
  ;; view of the package VIEW in the libmap LIBMAP, or as the runtime does when they are #f.
  (define (read-file-definitions paths libmap view)
    (map datum->definitions (run-reader paths definitions-program definitions-imports libmap view)))
)
