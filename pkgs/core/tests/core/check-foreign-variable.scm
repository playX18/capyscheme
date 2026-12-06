;; A macro of one library that refers to a variable the library does not define makes the library
;; using the macro fail to link. `capy check` reports it on the file with the reference, not as an
;; import failure of the files that import that library.
(import (rnrs) (srfi 64) (capy process) (capy path) (capy json)
  (only (capy) getenv create-directory* delete-directory* canonicalize-path-string))

(test-begin "check foreign variable")

(define root "target/foreign-variable-fixture")

(define (write-file! relative text)
  (let ([path (path-join root relative)])
    (create-directory* (path-directory path))
    (call-with-output-file path (lambda (port) (put-string port text)))))

(when (file-exists? root) (delete-directory* root))
(write-file! "package.scm"
  (string-append
    "(package (name fv) (version \"1.0.0\") (edition r6rs) (provides (fv *)) (source \"src\")\n"
    "  (programs (fv \"src/main.scm\")))\n"))
(write-file! "src/fv/decl.sls"
  (string-append
    "(library (fv decl) (export cell)\n"
    "  (import (rnrs))\n"
    "  (define-syntax cell\n"
    "    (make-variable-transformer\n"
    "      (lambda (x)\n"
    "        (syntax-case x (set!)\n"
    "          [(set! _ e) #'(set! missing-cell e)]\n"
    "          [_ (identifier? x) #'missing-cell])))))\n"))
(write-file! "src/fv/user.sls"
  (string-append
    "(library (fv user) (export x)\n"
    "  (import (rnrs) (only (capy) define-values) (fv decl))\n"
    "  (define-values () (begin (set! cell 1) (values)))\n"
    "  (define x 1))\n"))
(write-file! "src/main.scm"
  "(import (rnrs) (fv user))\n(display x)\n")

(define (split-lines text)
  (let loop ([chars (string->list text)] [line '()] [lines '()])
    (cond
      [(null? chars) (reverse (if (null? line) lines (cons (list->string (reverse line)) lines)))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
      [else (loop (cdr chars) (cons (car chars) line) lines)])))

(define (contains? s part)
  (let ([n (string-length part)])
    (let lp ([i 0])
      (and (<= (+ i n) (string-length s))
        (or (string=? (substring s i (+ i n)) part)
          (lp (+ i 1)))))))

;; The diagnostics of `capy check`, as (code . the JSON line).
(define (diagnostics)
  (let ([p (spawn (getenv "CAPY") '("check" "--message-format" "json")
             #:cwd (canonicalize-path-string root) #:stdout 'string #:stderr 'string)])
    (process-wait p)
    (let loop ([lines (split-lines (process-stdout-string p))] [out '()])
      (cond
        [(null? lines) (reverse out)]
        [(and (> (string-length (car lines)) 0) (char=? (string-ref (car lines) 0) #\{))
          (let ([o (string->json (car lines))])
            (loop (cdr lines)
              (if (equal? (json-ref o 'kind) "diagnostic")
                (cons (cons (json-ref o 'code) (car lines)) out)
                out)))]
        [else (loop (cdr lines) out)]))))

(define found (diagnostics))

(test-assert "the unbound variable is reported on the file that refers to it"
  (exists (lambda (d)
            (and (equal? (car d) "unbound-variable")
              (contains? (cdr d) "missing-cell")
              (contains? (cdr d) "user.sls")))
    found))

(test-assert "the importer of that library has no import error of its own"
  (not (exists (lambda (d) (equal? (car d) "import/library-failed")) found)))

(test-end "check foreign variable")
