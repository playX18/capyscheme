;; `set!` of library variables that macros define: names from `syntax-rules` templates,
;; `datum->syntax` and `generate-temporaries`, assigned in the library, in the output of its macros
;; used by other libraries, and in programs. R6RS 7.1: an importer cannot assign an imported
;; variable, the library that defines it can.
(import (srfi 64) (rnrs) (rnrs eval)
  (only (capy) getenv create-directory* delete-directory* canonicalize-path-string)
  (capy process) (capy path))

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
(define (run form . imports) (eval form (apply environment '(rnrs) imports)))

(define-library!
  '(library (ms gen)
     (export get-a bump-a get-b bump-b get-c bump-c get-d bump-d a-var)
     (import (rnrs))
     (define-syntax def-sr
       (syntax-rules () ((_ name val) (define name val))))
     (define-syntax def-hidden-sr
       (syntax-rules ()
         ((_ getter bumper)
          (begin (define hidden 0)
                 (define (getter) hidden)
                 (define (bumper) (set! hidden (+ hidden 1)))))))
     (define-syntax def-datum-sc
       (lambda (x)
         (syntax-case x ()
           ((_ getter bumper)
            (with-syntax ((v (datum->syntax #'getter 'c-var)))
              #'(begin (define v 0)
                       (define (getter) v)
                       (define (bumper) (set! v (+ v 10)))))))))
     (define-syntax def-temp-sc
       (lambda (x)
         (syntax-case x ()
           ((_ getter bumper)
            (with-syntax (((t) (generate-temporaries '(t))))
              #'(begin (define t 0)
                       (define (getter) t)
                       (define (bumper) (set! t (+ t 100)) (set! t (+ t 100)))))))))
     (def-sr a-var 1)
     (define (get-a) a-var)
     (define (bump-a) (set! a-var (+ a-var 1)))
     (def-hidden-sr get-b bump-b)
     (def-datum-sc get-c bump-c)
     (def-temp-sc get-d bump-d)))

;; A macro that defines a hidden cell and a variable transformer whose `set!` assigns it: the
;; assignment is in the output of the macro, in the library that uses it.
(define-library!
  '(library (ms cell)
     (export declare-cell)
     (import (rnrs))
     (define-syntax declare-cell
       (lambda (x)
         (syntax-case x ()
           ((_ name getter)
            (with-syntax (((cell) (generate-temporaries '(cell))))
              #'(begin
                  (define cell #f)
                  (define (getter) cell)
                  (define-syntax name
                    (make-variable-transformer
                      (lambda (y)
                        (syntax-case y (set!)
                          ((set! _ e) #'(set! cell e))
                          (_ (identifier? y) #'cell)))))))))))))

(define-library!
  '(library (ms cell decl)
     (export cell-a get-a)
     (import (rnrs) (ms cell))
     (declare-cell cell-a get-a)))

(define-library!
  '(library (ms cell user)
     (export run-user set-early)
     (import (rnrs) (only (capy) define-values) (ms cell decl))
     (define-values () (begin (set! cell-a 'at-load) (values)))
     (define set-early cell-a)
     (define (run-user v) (set! cell-a v) (list cell-a (get-a)))))

(define-library!
  '(library (ms ex)
     (export v bump-v get-v)
     (import (rnrs))
     (define v 0)
     (define (bump-v) (set! v (+ v 1)))
     (define (get-v) v)))

(test-begin "macro-set")

(test-equal "set! of a name a syntax-rules template defines"
  '(2 2)
  (run '(begin (bump-a) (list (get-a) a-var)) '(ms gen)))

(test-equal "set! of a renamed name a syntax-rules template introduces"
  '(0 1)
  (run '(let ([before (get-b)]) (bump-b) (list before (get-b))) '(ms gen)))

(test-equal "set! of a datum->syntax name"
  10
  (run '(begin (bump-c) (get-c)) '(ms gen)))

(test-equal "set! of a generate-temporaries name"
  200
  (run '(begin (bump-d) (get-d)) '(ms gen)))

(test-equal "set! in the output of a macro of the defining library, in another library"
  '(at-load (x x))
  (run '(list set-early (run-user 'x)) '(ms cell user)))

(test-equal "the defining library assigns its exported variable"
  1
  (run '(begin (bump-v) (get-v)) '(ms ex)))

(test-assert "an importer cannot assign an imported variable"
  (let ([m (message-of
             (lambda ()
               (define-library!
                 '(library (ms bad) (export f) (import (rnrs) (ms ex))
                    (define (f) (set! v 9))))))])
    (and m (contains? m "imported"))))

;; Programs: the same names at the top level of a program.
(define root "target/macro-set-fixture")
(when (file-exists? root) (delete-directory* root))
(create-directory* root)

(define (run-program text)
  (let ([path (path-join root "p.sps")])
    (call-with-output-file path (lambda (port) (put-string port text)))
    (let ([p (spawn (getenv "CAPY") (list (canonicalize-path-string path))
               #:stdout 'string #:stderr 'string)])
      (process-wait p)
      (process-stdout-string p))))

(test-equal "set! of a generate-temporaries name in a program"
  "(5 5)\n"
  (run-program
    (string-append
      "(import (rnrs))\n"
      "(define-syntax d (lambda (x) (syntax-case x () ((_ g b)\n"
      "  (with-syntax (((t) (generate-temporaries '(t))))\n"
      "    #'(begin (define t 0) (set! t 4) (define (g) t) (define (b) (set! t (+ t 1)))))))))\n"
      "(d g b)\n"
      "(define before (g))\n"
      "(b)\n"
      "(write (list (+ before 1) (g)))\n"
      "(newline)\n")))

(test-end "macro-set")
