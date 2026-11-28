;;; SRFI 45: Primitives for expressing iterative lazy algorithms.
;;;
;;; A promise is a box holding a tagged pair: (eager . value) once computed, or (lazy . thunk)
;;; before. force runs the thunks iteratively, so a long chain of lazy promises does not grow
;;; the stack. These promises are separate from the R7RS delay in (scheme lazy), so the two
;;; libraries do not share a promise type.
;;;
;;; Deviations from the specification:
;;; - Promises are not records; the box helpers are internal and not exported.
;;; - Forcing a value that is not one of these promises is not detected; force applies the
;;;   tag test to whatever it is given.
(library (srfi 45)
  (export lazy eager delay force)
  (import (rnrs))

  (define (box x) (list x))
  (define unbox car)
  (define set-box! set-car!)

  (define-syntax lazy
    (syntax-rules ()
      ((lazy exp)
       (box (cons 'lazy (lambda () exp))))))

  (define (eager x)
    (box (cons 'eager x)))

  (define-syntax delay
    (syntax-rules ()
      ((delay exp) (lazy (eager exp)))))

  (define (force promise)
    (let ((content (unbox promise)))
      (case (car content)
        ((eager) (cdr content))
        ((lazy) (let* ((promise* ((cdr content)))
                       ;; Re-fetch: forcing promise* may have forced promise already.
                       (content (unbox promise)))
                  (if (not (eqv? (car content) 'eager))
                      (begin (set-car! content (car (unbox promise*)))
                             (set-cdr! content (cdr (unbox promise*)))
                             (set-box! promise* content)))
                  (force promise)))))))
