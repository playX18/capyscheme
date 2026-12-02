;;; SRFI 17: Generalized set!. The exported `set!` rewrites `(set! (proc arg ...) value)` to
;;; `((setter proc) arg ... value)`; setters live in an eq-hashtable keyed by the getter.
;;; Deviations: `getter-with-setter` returns a new procedure forwarding to GETTER, not GETTER
;;; itself, so one getter can be registered with several setters.
(library (srfi 17)
  (export setter getter-with-setter set!)
  (import
    (except (rnrs) set!)
    (rename (only (rnrs) set!) (set! %core-set!))
    (only (rnrs hashtables) make-eq-hashtable hashtable-ref hashtable-set!))

  (define %setters (make-eq-hashtable))

  (define (setter proc)
    (or (hashtable-ref %setters proc #f)
        (error 'setter "procedure has no setter" proc)))

  (define (getter-with-setter get set)
    (unless (procedure? get)
      (assertion-violation 'getter-with-setter "getter must be a procedure" get))
    (unless (procedure? set)
      (assertion-violation 'getter-with-setter "setter must be a procedure" set))
    (let ((proc (lambda args (apply get args))))
      (hashtable-set! %setters proc set)
      proc))

  (define-syntax set!
    (syntax-rules ()
      ((_ (proc arg ...) val)
       ((setter proc) arg ... val))
      ((_ var val)
       (%core-set! var val)))))
