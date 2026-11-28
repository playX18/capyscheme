;;; SRFI 185: Linear adjustable-length strings.
;;;
;;; A variable-length string is a box holding a fixed-length string, as the specification's
;;; storage model describes. The procedures here return a freshly allocated string, which the
;;; specification allows in place of mutating `dst`. The macros `string-append!` and
;;; `string-replace!` store the result back into their place.
;;;
;;; Deviations from the specification: none known.
(library (srfi 185)
  (export string-append-linear! string-replace-linear!
          string-append! string-replace!)
  (import (rnrs))

  (define (check-string who x)
    (unless (string? x)
      (assertion-violation who "not a string" x)))

  (define (->string who x)
    (cond ((string? x) x)
          ((char? x) (string x))
          (else (assertion-violation who "not a string or character" x))))

  (define (string-append-linear! dst . args)
    (check-string 'string-append-linear! dst)
    (apply string-append dst (map (lambda (x) (->string 'string-append-linear! x)) args)))

  (define (string-replace-linear! dst dst-start dst-end src . opt)
    (check-string 'string-replace-linear! dst)
    (check-string 'string-replace-linear! src)
    (let* ((src-start (if (pair? opt) (car opt) 0))
           (src-end (if (and (pair? opt) (pair? (cdr opt)))
                        (cadr opt)
                        (string-length src)))
           (len (string-length dst)))
      (unless (and (<= 0 dst-start) (<= dst-start dst-end) (<= dst-end len))
        (assertion-violation 'string-replace-linear! "invalid destination range"
                             dst-start dst-end))
      (unless (and (<= 0 src-start) (<= src-start src-end) (<= src-end (string-length src)))
        (assertion-violation 'string-replace-linear! "invalid source range"
                             src-start src-end))
      (string-append (substring dst 0 dst-start)
                     (substring src src-start src-end)
                     (substring dst dst-end len))))

  (define-syntax string-append!
    (syntax-rules ()
      ((_ place x ...)
       (set! place (string-append-linear! place x ...)))))

  (define-syntax string-replace!
    (syntax-rules ()
      ((_ place dst-start dst-end src . opt)
       (set! place (string-replace-linear! place dst-start dst-end src . opt))))))
