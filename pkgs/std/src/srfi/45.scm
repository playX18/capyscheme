;;; SRFI 45: Primitives for expressing iterative lazy algorithms. `force` iterates, so long lazy
;;; chains do not grow the stack. These promises are not the (scheme lazy) type.
;;; Deviation: forcing a value that is not one of these promises is not detected.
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
