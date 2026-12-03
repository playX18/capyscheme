;; R6RS 7.1: an identifier can be imported with the same name only if the bindings are the same.
(import (srfi 64) (rnrs) (rnrs eval) (only (capy) load microsecond))

(define (message-of thunk)
  (guard (e [#t (if (message-condition? e) (condition-message e) "other")])
    (thunk)
    #f))

(define (contains? s part)
  (let ([n (string-length part)])
    (let lp ([i 0])
      (and (<= (+ i n) (string-length s))
        (or (string=? (substring s i (+ i n)) part)
          (lp (+ i 1)))))))

(define base (environment '(rnrs)))

(define (define-library! form) (eval form base))

(define (try-library name imports)
  (message-of
    (lambda ()
      (define-library! `(library ,name (export) (import (rnrs) ,@imports))))))

(define-library! '(library (ic a) (export x y) (import (rnrs)) (define x 1) (define y 2)))
(define-library! '(library (ic b) (export x z) (import (rnrs)) (define x 10) (define z 3)))
(define-library! '(library (ic c) (export x) (import (ic a))))

(test-begin "import-conflict")

(test-assert "two libraries binding a name differently are rejected, naming both and the identifier"
  (let ([m (try-library '(ic t1) '((ic a) (ic b)))])
    (and m (contains? m "`x`") (contains? m "(ic a)") (contains? m "(ic b)"))))

(test-assert "a library conflicting with the name of (rnrs) is rejected"
  (let ([m (try-library '(ic t2) '((capy)))])
    (and m (contains? m "(rnrs)") (contains? m "(capy)"))))

(test-equal "the same binding through two libraries is allowed"
  #f
  (try-library '(ic t3) '((ic a) (ic c))))

(test-equal "the same binding of car through (rnrs) and (rnrs base) is allowed"
  #f
  (try-library '(ic t4) '((rnrs base))))

(test-equal "except resolves a conflict"
  #f
  (try-library '(ic t5) '((ic a) (except (ic b) x))))

(test-equal "only resolves a conflict"
  #f
  (try-library '(ic t6) '((ic a) (only (ic b) z))))

(test-equal "rename resolves a conflict"
  #f
  (try-library '(ic t7) '((ic a) (rename (ic b) (x bx)))))

(test-equal "prefix resolves a conflict"
  #f
  (try-library '(ic t8) '((ic a) (prefix (ic b) b:))))

(define (run-program text)
  (let ([path (string-append "/tmp/import-conflict-" (number->string (microsecond)) ".scm")])
    (call-with-output-file path (lambda (p) (display text p)))
    (let ([m (message-of (lambda () (load path)))])
      (delete-file path)
      m)))

(test-assert "a conflict in a program is rejected"
  (let ([m (run-program "(import (rnrs) (ic a) (ic b))\n")])
    (and m (contains? m "`x`"))))

(test-equal "a program importing one binding twice is allowed"
  #f
  (run-program "(import (rnrs) (ic a) (ic c))\n"))

(test-end "import-conflict")
