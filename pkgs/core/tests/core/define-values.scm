;; `define-values` with every shape of formals (R7RS 5.3.3), in library bodies, programs and
;; internal bodies, and `(define-values () expr)` in a library body.
(import (srfi 64) (rnrs) (rnrs eval))

(define (define-library! form) (eval form (environment '(rnrs))))
(define (run form . imports) (eval form (apply environment '(rnrs) imports)))

(define-library!
  '(library (dv shapes)
     (export a b c rest all one loaded)
     (import (rnrs) (only (capy) define-values))
     (define loaded '())
     (define-values () (begin (set! loaded (cons 'first loaded)) (values)))
     (define-values (a b) (values 1 2))
     (define-values (c . rest) (values 3 4 5))
     (define-values all (values 6 7))
     (define-values (one) 8)
     (define-values () (begin (set! loaded (cons 'second loaded)) (values)))))

(define-library!
  '(library (dv macro)
     (export run-at-load)
     (import (rnrs) (only (capy) define-values))
     (define-syntax run-at-load
       (syntax-rules () ((_ e ...) (define-values () (begin e ... (values))))))))

(define-library!
  '(library (dv user)
     (export counter)
     (import (rnrs) (dv macro))
     (define counter 0)
     (run-at-load (set! counter (+ counter 1)))
     (run-at-load (set! counter (+ counter 10)))))

(test-begin "define-values")

(test-equal "every shape of formals in a library body"
  '(1 2 3 (4 5) (6 7) 8 (second first))
  (run '(list a b c rest all one loaded) '(dv shapes)))

(test-equal "(define-values () expr) from a macro of another library"
  11
  (run 'counter '(dv user)))

(test-equal "every shape of formals in an internal body"
  '(1 2 3 (4 5) (6 7) ())
  (run '(let ()
          (define-values () (values))
          (define-values (a b) (values 1 2))
          (define-values (c . rest) (values 3 4 5))
          (define-values all (values 6 7))
          (define-values none (values))
          (list a b c rest all none))
    '(only (capy) define-values)))

(test-assert "(define-values () expr) with values for the empty formals is an error"
  (guard (e [#t #t])
    (define-library!
      '(library (dv bad) (export) (import (rnrs) (only (capy) define-values))
         (define-values () (values 1))))
    (run '(begin #f) '(dv bad))
    #f))

(test-end "define-values")
