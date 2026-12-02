;;; SRFI 88: Keywords are symbols of two or more characters ending in a colon, interned, so eq?.
;;; Deviations: `symbol?' is true of them. There are no `#:' or `:' prefix notations. A `foo:' in
;;; source is a plain symbol, not self-evaluating, so quote it as data. (string->keyword "")
;;; returns `:', which `keyword?' rejects since keyword names must be non-empty.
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
