;;; SRFI 260: Generated symbols.
;;;
;;; Each call returns a standard symbol whose name is the pretty name, a marker and a counter.
;;; The counter makes each name new within a run. The marker is a character that the
;;; symbols a program writes rarely use.
;;;
;;; Deviations from the specification:
;;; - Uniqueness is by name, not by identity with all existing symbols. A program that writes
;;;   a symbol with exactly the generated name collides with it. The name is built eagerly,
;;;   not lazily.
(library (srfi 260)
  (export generate-symbol)
  (import (rnrs))

  (define counter 0)

  (define generate-symbol
    (case-lambda
      [()
       (generate-symbol "g")]
      [(pretty-name)
       (unless (string? pretty-name)
         (assertion-violation 'generate-symbol "pretty name must be a string" pretty-name))
       (set! counter (+ counter 1))
       (string->symbol
         (string-append pretty-name "%" (number->string counter)))])))
