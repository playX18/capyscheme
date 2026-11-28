;;; SRFI 88: Keyword objects.
;;;
;;; A keyword is a symbol whose name ends in a colon and has at least one more
;;; character before it. The keyword's name is the symbol's name without the colon.
;;; `string->keyword' interns through `string->symbol', so keywords with the same
;;; name are eq?.
;;;
;;; Deviations from the specification:
;;; - Keywords are symbols, so `symbol?' is true of them, and `keyword?' is a
;;;   name test.
;;; - The `#:' and `:' prefix notations are not provided. Only the postfix form,
;;;   which is what Capy's reader reads as a symbol, is recognized.
;;; - A `foo:' in source is read as the plain symbol, and is not self-evaluating
;;;   as the SRFI requires. Quote it when it is used as data.
;;; - `string->keyword' of "" returns the symbol `:', which `keyword?' does not
;;;   count as a keyword. The name of a keyword must be non-empty.
(define-library (srfi 88)
  (import (scheme base))
  (export keyword? keyword->string string->keyword)
  (begin
    (define (%keyword-name obj)
      (and (symbol? obj)
           (let ((s (symbol->string obj)))
             (and (> (string-length s) 1)
                  (char=? (string-ref s (- (string-length s) 1)) #\:)
                  s))))

    (define (keyword? obj)
      (if (%keyword-name obj) #t #f))

    (define (keyword->string keyword)
      (let ((s (%keyword-name keyword)))
        (if s
            (substring s 0 (- (string-length s) 1))
            (error "keyword->string: not a keyword" keyword))))

    (define (string->keyword string)
      (unless (string? string)
        (error "string->keyword: not a string" string))
      (string->symbol (string-append string ":")))))
