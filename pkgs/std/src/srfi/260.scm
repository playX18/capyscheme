;;; SRFI 260: Generated symbols. Each is a standard symbol: the pretty name, a rare marker
;;; character and a counter that makes it new within a run.
;;; Deviations: uniqueness is by name only (a program writing exactly the generated name collides
;;; with it), and the name is built eagerly.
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
