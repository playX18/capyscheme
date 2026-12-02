;;; SRFI 190: Coroutine generators. Calling a generator resumes its body until `yield`; once the
;;; body returns, every call returns the end-of-file object. Each coroutine-generator form binds
;;; `yield` in the use site's context; outside such a body `yield` is a syntax error.
(library (srfi 190)
  (export coroutine-generator yield define-coroutine-generator)
  (import (rnrs))

  (define (make-coroutine-generator proc)
    (let ((resume #f)
          (return #f)
          (alive? #t))
      (define (yield-proc value)
        (call/cc
         (lambda (k)
           (set! resume k)
           (return value))))
      (lambda ()
        (if (not alive?)
            (eof-object)
            (call/cc
             (lambda (k)
               (set! return k)
               (if resume
                   (resume #f)
                   (proc yield-proc))
               (set! alive? #f)
               (return (eof-object))))))))

  (define-syntax yield
    (lambda (stx)
      (syntax-violation 'yield "yield used outside a coroutine generator" stx)))

  (define-syntax coroutine-generator
    (lambda (stx)
      (syntax-case stx ()
        ((_ body ...)
         (with-syntax ((yld (datum->syntax stx 'yield)))
           #'(make-coroutine-generator
              (lambda (yld) body ...)))))))

  (define-syntax define-coroutine-generator
    (lambda (stx)
      (syntax-case stx ()
        ((_ name body ...)
         (identifier? #'name)
         (with-syntax ((yld (datum->syntax stx 'yield)))
           #'(define name
               (make-coroutine-generator
                (lambda (yld) body ...)))))
        ((_ (name . formals) body ...)
         (with-syntax ((yld (datum->syntax stx 'yield)))
           #'(define (name . formals)
               (make-coroutine-generator
                (lambda (yld) body ...))))))))

  )
