;; The headers of files, read by the runtime in another process: what a file defines and imports,
;; and that a file that cannot be read is a value.
(import (scheme base)
  (scheme cxr)
  (scheme file)
  (srfi 64)
  (only (capy) create-directory*)
  (capy headers))

(test-begin "headers")

(define (write-file path text)
  (call-with-port (open-output-file path)
    (lambda (port) (write-string text port))))

(define directory "/tmp/capy-headers-test")
(unless (file-exists? directory) (create-directory* directory))

(define (fixture name text)
  (let ([path (string-append directory "/" name)])
    (when (file-exists? path) (delete-file path))
    (write-file path text)
    path))

(define files
  (list (fixture "libs.scm"
          "(library (h one) (export a (rename b c)) (import (rnrs) (only (h two) x)))\n(define-library (h two) (export x) (import (scheme base)) (begin (define x 1)))\n")
    (fixture "boot.scm" "(|#%require| (boot prim))\n(import (core lists))\n(define z 1)\n")
    (fixture "program.scm" "(import (scheme base) (srfi 1))\n(display 1)\n")
    (fixture "plain.scm" "(define x 1)\n")
    (fixture "broken.scm" "(library (h broken\n")
    "/tmp/capy-headers-test/missing.scm"))

(define headers (read-file-headers files))

(define (library-view h)
  (map (lambda (l) (list (library-header-name l) (library-header-imports l) (library-header-exports l)))
    (file-header-libraries h)))

(test-equal "libraries" '(libraries ((h one) (h two)))
  (list (file-header-kind (list-ref headers 0)) (map car (library-view (list-ref headers 0)))))
(test-equal "what a library imports and exports"
  '(((rnrs) (h two)) (a c))
  (let ([l (car (file-header-libraries (list-ref headers 0)))])
    (list (library-header-imports l) (library-header-exports l))))
(test-equal "a boot file" '(boot ((boot prim)) ((core lists)))
  (let ([h (list-ref headers 1)])
    (list (file-header-kind h) (file-header-requires h) (file-header-imports h))))
(test-equal "a program" '(program ((scheme base) (srfi 1)))
  (let ([h (list-ref headers 2)]) (list (file-header-kind h) (file-header-imports h))))
(test-equal "no header" 'other (file-header-kind (list-ref headers 3)))
(test-assert "text that cannot be read" (string? (file-header-failure (list-ref headers 4))))
(test-assert "a file that is not there" (string? (file-header-failure (list-ref headers 5))))
(test-equal "nothing to read" '() (read-file-headers '()))

;; The definitions of the libraries of a file.
(define definitions
  (read-file-definitions
    (list (fixture "defs.scm"
            (string-append "(library (h defs) (export f m) (import (rnrs))\n"
              "  (define (f x) \"Doc.\" x)\n"
              "  (define-syntax m (syntax-rules () [(_ a) a])))\n"))
      (fixture "bad-defs.scm" "(library (h bad\n")
      "/tmp/capy-headers-test/missing-defs.scm")
    #f #f))

(test-equal "what a file defines"
  '(((h defs) f procedure ((x)) () "Doc." 2)
    ((h defs) m macro () ((a)) #f 3))
  (map (lambda (d)
         (list (definition-key d) (definition-name d) (definition-kind d) (definition-signatures d)
           (definition-patterns d) (definition-docstring d) (definition-line d)))
    (file-definitions-definitions (car definitions))))
(test-assert "the line a library starts on"
  (equal? '(1)
    (map library-header-line (file-header-libraries (car (read-file-headers (list "/tmp/capy-headers-test/defs.scm")))))))
(test-assert "definitions of text that cannot be read" (file-definitions-failure (cadr definitions)))
(test-assert "definitions of a file that is not there" (string? (file-definitions-failure (caddr definitions))))

(test-end "headers")
