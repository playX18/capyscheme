;;; SRFI 258: Uninterned symbols, over Capy's (core primitives). The names made by
;;; `generate-uninterned-symbol` only help readers of printed output; identity is by `eq?`.
;;; The printed form of an uninterned symbol is Capy's own.
(library (srfi 258)
  (export string->uninterned-symbol symbol-interned? generate-uninterned-symbol)
  (import (rnrs) (only (core primitives) string->uninterned-symbol uninterned-symbol?))

  (define counter 0)

  (define (symbol-interned? sym)
    (unless (symbol? sym)
      (assertion-violation 'symbol-interned? "not a symbol" sym))
    (not (uninterned-symbol? sym)))

  (define generate-uninterned-symbol
    (case-lambda
      [()
       (generate-uninterned-symbol "g")]
      [(prefix)
       (let ([text (cond [(string? prefix) prefix]
                         [(symbol? prefix) (symbol->string prefix)]
                         [else (assertion-violation 'generate-uninterned-symbol
                                 "prefix must be a string or symbol" prefix)])])
         (set! counter (+ counter 1))
         (string->uninterned-symbol
           (string-append text (number->string counter))))])))
