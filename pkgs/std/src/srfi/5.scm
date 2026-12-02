;;; SRFI 5: A compatible let form with signatures and rest arguments.
(library (srfi 5)
  (export let)
  (import
    (except (rnrs) let)
    (rename (only (rnrs) let) (let %core-let)))

  (define-syntax %let-loop
    (syntax-rules ()
      ((_ name ((var0 val0) binding ...) (var ...) (val ...) (b ...))
       (%let-loop name (binding ...) (var ... var0) (val ... val0) (b ...)))
      ((_ #f (rest-var rest-val ...) (var ...) (val ...) (b ...))
       (%core-let ((var val) ... (rest-var (list rest-val ...))) b ...))
      ((_ name () (var ...) (val ...) (b ...))
       (letrec ((name (lambda (var ...) b ...)))
         (name val ...)))
      ((_ name (rest-var rest-val ...) (var ...) (val ...) (b ...))
       (letrec ((name (lambda (var ... . rest-var) b ...)))
         (name val ... rest-val ...)))))

  (define-syntax let
    (syntax-rules ()
      ((_ () b1 b2 ...) (%core-let () b1 b2 ...))
      ((_ ((var val) ...) b1 b2 ...) (%core-let ((var val) ...) b1 b2 ...))
      ((_ ((var val) . bindings) b1 b2 ...)
       (%let-loop #f bindings (var) (val) (b1 b2 ...)))
      ((_ (name binding ...) b1 b2 ...)
       (%let-loop name (binding ...) () () (b1 b2 ...)))
      ((_ name bindings b1 b2 ...)
       (%let-loop name bindings () () (b1 b2 ...))))))
