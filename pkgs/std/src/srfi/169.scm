;;; SRFI 169: Underscores in numbers.
;;;
;;; The reader implements the SRFI (`get-number` in pkgs/core/src/boot/reader.scm): a numeric
;;; literal may have single underscores between digits of its radix, so `1_000_000`,
;;; `#xdead_beef` and `3.141_592` read as numbers. This library adds the SRFI's reference
;;; `read-number`, which reads one number with that grammar from the current input port.
;;;
;;; Deviations from the specification:
;;; - `string->number` does not accept underscores; only the reader and `read-number` do.
;;; - `read-number` does not read complex numbers (the reference reader does not either).
(library (srfi 169)
  (export read-number)
  (import (scheme base) (scheme char) (scheme inexact))

  ;; Reads one character if it is one of CHARS (given the limit on the index).
  (define (read-char-limit? chars limit)
    (let ((ch (peek-char)))
      (let loop ((i 0))
        (cond ((>= i limit) #f)
              ((eqv? ch (string-ref chars i)) (read-char) i)
              (else (loop (+ i 1)))))))

  (define (read-char? chars)
    (read-char-limit? chars (string-length chars)))

  ;; Reads a span of digits in RADIX, allowing single underscores between them. Returns
  ;; the value and the digit count; both are #f and 0 if there are no digits.
  (define (read-and-count-digits? radix)
    (let ((radix (or radix 10))
          (lodigits "0123456789abcdef")
          (updigits "0123456789ABCDEF"))
      (let loop ((was-digit? #f) (count 0) (value #f))
        (if (read-char? "_")
            (cond (was-digit? (loop #f count value))
                  (value (error "More than one consecutive underscore"))
                  (else (error "Underscore before digits")))
            (let ((digit (or (read-char-limit? lodigits radix)
                             (read-char-limit? updigits radix))))
              (cond (digit
                     (loop #t (+ count 1) (+ digit (* radix (or value 0)))))
                    ((and value (not was-digit?))
                     (error "Underscore after digits"))
                    (else (values value count))))))))

  (define (read-digits? radix)
    (let-values (((value _) (read-and-count-digits? radix)))
      value))

  (define (read-fractional-part)
    (let-values (((value count) (read-and-count-digits? 10)))
      (inexact (/ (or value 0) (expt 10 count)))))

  (define (read-prefix? old chars values error-msg)
    (let ((new (read-char? chars)))
      (cond ((and old new) (error error-msg))
            (new (vector-ref values new))
            (else #f))))

  (define (read-radix-prefix? old)
    (read-prefix? old "bodx" #(2 8 10 16) "More than one radix prefix"))

  (define (read-exactness-prefix? old)
    (read-prefix? old "ei" #(e i) "More than one exactness prefix"))

  (define (read-number-prefixes)
    (let loop ((radix #f) (exactness #f))
      (if (not (read-char? "#"))
          (values radix exactness)
          (let ((new-radix (read-radix-prefix? radix)))
            (if new-radix
                (loop new-radix exactness)
                (let ((new-exactness (read-exactness-prefix? exactness)))
                  (if new-exactness
                      (loop radix new-exactness)
                      (error "Unknown # prefix"))))))))

  (define (make-decimal integer-part fractional-part exponent-part)
    (* (+ integer-part fractional-part) (expt 10 (or exponent-part 0))))

  (define (read-exponent? radix)
    (cond ((not (read-char? "e")) #f)
          (radix (error "Exponent not allowed with radix prefix"))
          (else (or (read-digits? 10) (error "No exponent")))))

  (define (read-decimal-part radix integer-part)
    (when radix (error "Decimal point not allowed with radix prefix"))
    (let ((fractional-part (read-fractional-part)))
      (make-decimal integer-part fractional-part (read-exponent? radix))))

  (define (read-ureal? radix)
    (if (read-char? ".")
        (read-decimal-part radix 0)
        (let ((first-digits (read-digits? radix)))
          (cond ((not first-digits) #f)
                ((read-char? ".") (read-decimal-part radix first-digits))
                ((read-char? "/")
                 (let ((other-digits (read-digits? radix)))
                   (if other-digits
                       (/ first-digits other-digits)
                       (error "Missing denominator in ratio"))))
                (else
                 (make-decimal first-digits 0 (read-exponent? radix)))))))

  (define (read-number)
    (let-values (((radix exactness) (read-number-prefixes)))
      (let* ((sign (if (read-char? "-") -1 (begin (read-char? "+") 1)))
             (magnitude (read-ureal? radix)))
        (unless (eof-object? (peek-char)) (error "Junk after number"))
        (cond ((and (not magnitude) (or radix exactness))
               (error "Missing numeric value after # prefix"))
              ((not magnitude)
               (error "Missing numeric value"))
              (else (let ((value (* sign magnitude)))
                      (case exactness
                        ((e) (exact value))
                        ((i) (inexact value))
                        (else value))))))))
  )
