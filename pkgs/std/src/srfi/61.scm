;;; SRFI 61: A more general COND clause.
;;;
;;; The cond macro adds (generator guard => receiver) clauses. The generator's values are
;;; passed to the guard and, when it is true, to the receiver. The auxiliary macro
;;; cond/maybe-more builds an if with or without the remaining clauses. The macro is the
;;; reference implementation, placed in the public domain by its author.
;;;
;;; Deviations from the specification: none known.
;;;
;;; Import with (except (rnrs) cond) to use this cond.
(library (srfi 61)
  (export cond cond/maybe-more)
  (import (rnrs))

  (define-syntax cond
    (syntax-rules (=> else)
      ((cond (else else1 else2 ...))
       (if #t (begin else1 else2 ...)))
      ((cond (test => receiver) more-clause ...)
       (let ((t test))
         (cond/maybe-more t (receiver t) more-clause ...)))
      ((cond (generator guard => receiver) more-clause ...)
       (call-with-values (lambda () generator)
         (lambda t
           (cond/maybe-more (apply guard t)
                            (apply receiver t)
                            more-clause ...))))
      ((cond (test) more-clause ...)
       (let ((t test))
         (cond/maybe-more t t more-clause ...)))
      ((cond (test body1 body2 ...) more-clause ...)
       (cond/maybe-more test
                        (begin body1 body2 ...)
                        more-clause ...))))

  (define-syntax cond/maybe-more
    (syntax-rules ()
      ((cond/maybe-more test consequent)
       (if test consequent))
      ((cond/maybe-more test consequent clause clause2 ...)
       (if test consequent (cond clause clause2 ...))))))
