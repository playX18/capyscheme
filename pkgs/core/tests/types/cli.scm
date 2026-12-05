;; `capy check --types` reports the type diagnostics of a package that declares types, and `capy
;; check` without it does not.
(import (rnrs) (srfi 64) (capy process) (capy path) (capy json)
  (only (capy) getenv create-directory* delete-directory* canonicalize-path-string))

(test-begin "types cli")

(define root "target/types-fixture")

(define (write-file! relative text)
  (let ([path (path-join root relative)])
    (create-directory* (path-directory path))
    (call-with-output-file path (lambda (port) (put-string port text)))))

(when (file-exists? root) (delete-directory* root))
(write-file! "package.scm"
  "(package (name typed) (version \"1.0.0\") (edition r6rs) (provides (typed *)) (source \"src\"))\n")
(write-file! "src/typed/lib.sls"
  (string-append
    "(library (typed lib) (export f g h)\n"
    "  (import (rnrs) (capy types))\n"
    "  (: f fixnum -> string)\n"
    "  (define (f x) x)\n"
    "  (: g fixnum -> fixnum)\n"
    "  (define (g n) n)\n"
    "  (define (h) (g 1 2)))\n"))

(define (split-lines text)
  (let loop ([chars (string->list text)] [line '()] [lines '()])
    (cond
      [(null? chars) (reverse (if (null? line) lines (cons (list->string (reverse line)) lines)))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
      [else (loop (cdr chars) (cons (car chars) line) lines)])))

(define (diagnostic-codes arguments)
  (let ([p (spawn (getenv "CAPY") arguments
             #:cwd (canonicalize-path-string root) #:stdout 'string #:stderr 'string)])
    (process-wait p)
    (let loop ([lines (split-lines (process-stdout-string p))] [out '()])
      (cond
        [(null? lines) (reverse out)]
        [(and (> (string-length (car lines)) 0) (char=? (string-ref (car lines) 0) #\{))
          (let ([o (string->json (car lines))])
            (loop (cdr lines)
              (if (equal? (json-ref o 'kind) "diagnostic") (cons (json-ref o 'code) out) out)))]
        [else (loop (cdr lines) out)]))))

(test-equal "capy check --types"
  '("type/mismatch" "type/arity")
  (diagnostic-codes '("check" "--types" "--message-format" "json")))

(test-equal "capy check does not check types" '("call/arity")
  (diagnostic-codes '("check" "--message-format" "json")))

(test-end "types cli")
