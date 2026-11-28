;;; SRFI 258: Uninterned symbols.
;;;
;;; Capy's `string->uninterned-symbol` and `uninterned-symbol?` from (core primitives) are
;;; re-exported as the SRFI's procedures, with `symbol-interned?` as the negation of the
;;; predicate. `generate-uninterned-symbol` names each new symbol from its prefix and a counter.
;;; The name only helps a reader of printed output, since uninterned symbols compare by identity.
;;;
;;; Deviations from the specification: none known. The printed form of an uninterned symbol is
;;; Capy's own.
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
