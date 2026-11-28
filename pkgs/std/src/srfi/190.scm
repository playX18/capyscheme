;;; SRFI 190: Coroutine generators.
;;;
;;; A coroutine generator is a nullary procedure built on first-class continuations. Calling it
;;; resumes the body until `yield` is called, which returns the yielded value to the caller.
;;; When the body returns, the generator and every later call return the end-of-file object.
;;; `yield` is bound by each coroutine-generator form: the macro introduces that binding with the
;;; use-site's context, so a `yield` written in the body refers to the coroutine's yielding
;;; procedure. Outside such a body, `yield` is a syntax error.
;;;
;;; Deviations from the specification: none known.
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
