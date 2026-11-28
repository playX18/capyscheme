;;; SRFI 5: A compatible let form with signatures and rest arguments.
;;;
;;; The five binding shapes are matched by one syntax-rules macro that accumulates the
;;; variables and values into lists and then emits either a plain `let` or a `letrec`-bound
;;; lambda. The R6RS `let` is kept under another name for the plain cases.
;;;
;;; Deviations from the specification: none known.
(library (srfi 5)
  (export let)
  (import
    (except (rnrs) let)
    (rename (only (rnrs) let) (let %core-let)))

  (define-syntax %let-loop
    (syntax-rules ()
      ;; Standard binding: accumulate and loop.
      ((_ name ((var0 val0) binding ...) (var ...) (val ...) (b ...))
       (%let-loop name (binding ...) (var ... var0) (val ... val0) (b ...)))
      ;; Rest binding, no name: plain let with the rest values listed.
      ((_ #f (rest-var rest-val ...) (var ...) (val ...) (b ...))
       (%core-let ((var val) ... (rest-var (list rest-val ...))) b ...))
      ;; No bindings left, named: call a letrec-bound lambda.
      ((_ name () (var ...) (val ...) (b ...))
       (letrec ((name (lambda (var ...) b ...)))
         (name val ...)))
      ;; Rest binding, named: call a letrec-bound lambda with a rest argument.
      ((_ name (rest-var rest-val ...) (var ...) (val ...) (b ...))
       (letrec ((name (lambda (var ... . rest-var) b ...)))
         (name val ... rest-val ...)))))

  (define-syntax let
    (syntax-rules ()
      ;; No bindings.
      ((_ () b1 b2 ...) (%core-let () b1 b2 ...))
      ;; All standard bindings.
      ((_ ((var val) ...) b1 b2 ...) (%core-let ((var val) ...) b1 b2 ...))
      ;; One standard binding, then more (possibly a rest binding).
      ((_ ((var val) . bindings) b1 b2 ...)
       (%let-loop #f bindings (var) (val) (b1 b2 ...)))
      ;; Signature-style name.
      ((_ (name binding ...) b1 b2 ...)
       (%let-loop name (binding ...) () () (b1 b2 ...)))
      ;; Classic named let (or any other name and bindings shape).
      ((_ name bindings b1 b2 ...)
       (%let-loop name bindings () () (b1 b2 ...))))))
