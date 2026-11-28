;;; SRFI 138 tests: option parsing and the wrapper text that compile-r7rs-program writes.
(import (scheme base) (scheme file) (scheme write) (srfi 64) (srfi 138))

(test-begin "srfi 138")

(define (write-file path text)
  (let ((p (open-output-file path)))
    (display text p)
    (close-output-port p)))

(define (read-file path)
  (let ((p (open-input-file path)))
    (let loop ((cs '()))
      (let ((c (read-char p)))
        (if (eof-object? c)
            (begin (close-input-port p) (list->string (reverse cs)))
            (loop (cons c cs)))))))

(define (has-substring? s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring s i (+ i m)) sub) #t)
            (else (loop (+ i 1)))))))

(define src "srfi-138-hello.scm")
(define out "srfi-138-prog")

(test-group "options"
  (test-equal '(("feat") ("/a") ("/b") "out" "x.scm")
    (parse-compile-r7rs-options '("-D" "feat" "-I" "/a" "-A" "/b" "-o" "out" "x.scm")))
  (test-assert (> (string-length (compile-r7rs-usage)) 10)))

(test-group "wrapper"
  (write-file src "(import (scheme base) (scheme write))(display \"hi\")(newline)\n")
  (test-equal out (compile-r7rs-program src out '("/x") '("/y") '("feat")))
  (let ((body (read-file out)))
    (test-assert (has-substring? body "exec capy"))
    (test-assert (has-substring? body "srfi-138-hello.scm"))
    (test-assert (has-substring? body "/x"))
    (test-assert (has-substring? body "feat")))
  (delete-file out)
  (delete-file src))

(test-group "no source"
  (test-equal #f (compile-r7rs-program #f #f '() '() '())))

(test-end "srfi 138")
