;;; SRFI 71: Extended LET-syntax for multiple values. Also provides values->list and
;;; values->vector.

(define-library (srfi 71)
  (export let let* letrec let-values let*-values
          values->list values->vector)
  (import (scheme base))
  (begin

    (define %undefined (list 'srfi-71-undefined))

    (define-syntax let
      (syntax-rules ()
        ((let name ((v e) ...) body1 body2 ...)
         (letrec ((name (lambda (v ...) body1 body2 ...)))
           (name e ...)))
        ((let (clause ...) body1 body2 ...)
         (%let-aux (clause ...) (body1 body2 ...)))))

    ;; All inits go into temporaries before any user variable is bound (simultaneous semantics).
    ;; ff/tt accumulate formals and values; rest entries (v r t) are destructured in a final let.
    (define-syntax %let-nest
      (syntax-rules ()
        ((%let-nest () (ff ...) (tt ...) (rest ...) (body ...))
         (apply (lambda (ff ...) (%let-rest-bind (rest ...) body ...))
                (append tt ...)))
        ((%let-nest (((f ...) e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%let-nest more (ff ... f ...) (tt ... t) (rest ...) body))))
        ((%let-nest (((v . r) e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%let-nest more (ff ...) (tt ...) (rest ... (v r t)) body))))
        ((%let-nest ((v e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%let-nest more (ff ... v) (tt ... t) (rest ...) body))))))
    (define-syntax %let-aux
      (syntax-rules ()
        ((%let-aux (clause ...) (body ...))
         (%let-nest (clause ...) () () () (body ...)))))

    (define-syntax let*
      (syntax-rules ()
        ((let* () body1 body2 ...)
         (begin body1 body2 ...))
        ((let* (((f ...) e) . more) body1 body2 ...)
         (call-with-values (lambda () e)
           (lambda (f ...) (let* more body1 body2 ...))))
        ((let* (((v . r) e) . more) body1 body2 ...)
         (call-with-values (lambda () e)
           (lambda (v . r) (let* more body1 body2 ...))))
        ((let* ((v e) . more) body1 body2 ...)
         ((lambda (v) (let* more body1 body2 ...)) e))))

    (define-syntax letrec
      (syntax-rules ()
        ((letrec (clause ...) body1 body2 ...)
         (%letrec-aux (clause ...) () () (body1 body2 ...)))))

    (define-syntax %letrec-aux
      (syntax-rules ()
        ((%letrec-aux () (vars ...) (assigns ...) (body ...))
         (apply (lambda (vars ...) assigns ... body ...)
                (map (lambda (x) %undefined) '(vars ...))))
        ((%letrec-aux (((f ...) e) . more) (vars ...) (assigns ...) body)
         (%letrec-aux more (vars ... f ...)
                      (assigns ...
                       (call-with-values (lambda () e)
                         (lambda t (%assign-vals (f ...) t))))
                      body))
        ((%letrec-aux (((v . r) e) . more) (vars ...) (assigns ...) body)
         (%letrec-aux more (vars ... v r)
                      (assigns ...
                       (call-with-values (lambda () e)
                         (lambda t (set! v (car t)) (set! r (cdr t)))))
                      body))
        ((%letrec-aux ((v e) . more) (vars ...) (assigns ...) body)
         (%letrec-aux more (vars ... v)
                      (assigns ... (set! v e))
                      body))))

    (define-syntax %assign-vals
      (syntax-rules ()
        ((%assign-vals () vals)
         (if #f #f))
        ((%assign-vals (f . fs) vals)
         (begin (set! f (car vals))
                (%assign-vals fs (cdr vals))))))

    (define-syntax let-values
      (syntax-rules ()
        ((let-values (clause ...) body1 body2 ...)
         (%letvals-aux (clause ...) (body1 body2 ...)))))

    (define-syntax %letvals-nest
      (syntax-rules ()
        ((%letvals-nest () (ff ...) (tt ...) (rest ...) (body ...))
         (apply (lambda (ff ...) (%let-rest-bind (rest ...) body ...))
                (append tt ...)))
        ((%letvals-nest (((f ...) e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%letvals-nest more (ff ... f ...) (tt ... t)
                            (rest ...) body))))
        ((%letvals-nest (((v . r) e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%letvals-nest more (ff ...) (tt ...)
                             (rest ... (v r t)) body))))
        ((%letvals-nest ((vr e) . more) (ff ...) (tt ...) (rest ...) body)
         (call-with-values (lambda () e)
           (lambda t
             (%letvals-nest more (ff ... vr) (tt ... (list t))
                             (rest ...) body))))))
    (define-syntax %letvals-aux
      (syntax-rules ()
        ((%letvals-aux (clause ...) (body ...))
         (%letvals-nest (clause ...) () () () (body ...)))))

    (define-syntax let*-values
      (syntax-rules ()
        ((let*-values () body1 body2 ...)
         (begin body1 body2 ...))
        ((let*-values (((f ...) e) . more) body1 body2 ...)
         (call-with-values (lambda () e)
           (lambda (f ...) (let*-values more body1 body2 ...))))
        ((let*-values (((v . r) e) . more) body1 body2 ...)
         (call-with-values (lambda () e)
           (lambda (v . r) (let*-values more body1 body2 ...))))
        ((let*-values ((vr e) . more) body1 body2 ...)
         (call-with-values (lambda () e)
           (lambda t
             ((lambda (vr) (let*-values more body1 body2 ...)) t))))))

    (define-syntax %let-rest-bind
      (syntax-rules ()
        ((%let-rest-bind () body ...)
         (begin body ...))
        ((%let-rest-bind ((v r t) . more) body ...)
         (let ((v (car t)) (r (cdr t)))
           (%let-rest-bind more body ...)))))

    (define-syntax values->list
      (syntax-rules ()
        ((values->list e)
         (call-with-values (lambda () e) list))))

    (define-syntax values->vector
      (syntax-rules ()
        ((values->vector e)
         (call-with-values (lambda () e) vector))))))
