;;; SRFI 109: Extended string quasi-literals, portable subset. (extended-string-read [port]) parses
;;; &{...} into ($string$ ...) forms; $string$, $<<$, $>>$ and the $entity$:* bindings run.
;;; Deviations: no &~ or &% format specifiers; entity names are ASCII letters, digits, hyphen,
;;; underscore and period; $string$ renders strings, characters, numbers, booleans and symbols only.

(define-library (srfi 109)
  (export $string$ $<<$ $>>$
          $entity$:lt $entity$:gt $entity$:amp $entity$:quot $entity$:apos
          $entity$:null $entity$:alarm $entity$:backspace $entity$:tab
          $entity$:newline $entity$:return $entity$:escape $entity$:space
          $entity$:delete
          extended-string-read)
  (import (scheme base) (srfi private reader) (srfi private content-reader))
  (begin
    (define (%show a)
      (cond ((or (eq? a $<<$) (eq? a $>>$)) "")
            ((string? a) a)
            ((char? a) (string a))
            ((number? a) (number->string a))
            ((boolean? a) (if a "#t" "#f"))
            ((symbol? a) (symbol->string a))
            (else (error "srfi-109 $string$ cannot render" a))))
    (define ($string$ . args)
      (let loop ((xs args) (acc ""))
        (if (null? xs) acc
            (loop (cdr xs) (string-append acc (%show (car xs)))))))
    (define (extended-string-read . maybe)
      (let ((port (if (pair? maybe) (car maybe) (current-input-port))))
        (parameterize ((%error-prefix "srfi-109: "))
          (if (not (char=? (read-char port) #\&))
              (%read-error "extended literal must start with &")
              (if (not (char=? (read-char port) #\{))
                  (%read-error "extended literal must start with &{")
                  (cons '$string$ (%read-literal-body port %amp-letter)))))))
))
