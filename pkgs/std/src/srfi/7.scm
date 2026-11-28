;;; SRFI 7: Feature-based program configuration language.
;;;
;;; `program' is a macro. Its clauses are expanded into one flat `begin' at the
;;; top level, so included files and code blocks may contain definitions.
;;; `requires' and `feature-cond' expand to `cond-expand' and `files' to `include'.
;;;
;;; Deviations from the specification: none known.
(define-library (srfi 7)
  (import (scheme base))
  (export program)
  (begin
    (define-syntax %check-feature
      (syntax-rules ()
        ((_ f)
         (cond-expand (f (if #f #f))
                      (else (error "srfi-7: required feature missing" 'f))))))

    (define-syntax %program-acc
      (syntax-rules (requires files code feature-cond)
        ((_ (acc ...) ()) (begin acc ...))
        ((_ (acc ...) ((requires f) . rest))
         (%program-acc (acc ... (%check-feature f)) rest))
        ((_ (acc ...) ((requires f1 f2 ...) . rest))
         (%program-acc (acc ... (%check-feature f1)) ((requires f2 ...) . rest)))
        ((_ (acc ...) ((files) . rest))
         (%program-acc (acc ...) rest))
        ((_ (acc ...) ((files fn . fns) . rest))
         (%program-acc (acc ... (include fn)) ((files . fns) . rest)))
        ((_ (acc ...) ((code) . rest))
         (%program-acc (acc ...) rest))
        ((_ (acc ...) ((code c . cs) . rest))
         (%program-acc (acc ... c) ((code . cs) . rest)))
        ((_ (acc ...) ((feature-cond cl ...) . rest))
         (%program-acc (acc ... (cond-expand cl ...)) rest))))

    (define-syntax program
      (syntax-rules ()
        ((_ c1 . rest) (%program-acc ((if #f #f)) (c1 . rest)))))))
