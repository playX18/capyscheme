;;; SRFI 10: Sharp-comma external form (#,(name arg ...)).
;;;
;;; The library keeps the registry of constructors. `read-tagged-datum' reads a
;;; datum from a port and applies the constructors of #, forms as it reads them.
;;; Lists, vectors, quote forms and #, are read here; atoms, strings and the other
;;; # syntaxes are read by the built-in reader with `get-datum'.
;;; `expand-reader-ctors' applies the constructors to an already-read datum.
;;;
;;; Deviations from the specification:
;;; - Capy's built-in reader is not changed, so `read' and the reader of source
;;;   files do not understand #,. Use `read-tagged-datum' on a port instead.
;;; - `expand-reader-ctors' also applies a constructor to a list that happens to
;;;   start with a registered name, even inside quoted data. A #, form naming an
;;;   unregistered constructor is an error when read, but is left alone by
;;;   `expand-reader-ctors'.
(define-library (srfi 10)
  (import (scheme base) (scheme char))
  (export define-reader-ctor
          unregister-reader-ctor!
          reader-ctor-names
          expand-reader-ctors
          read-tagged-datum)
  (begin
    (define %table '())

    (define (%lookup name)
      (let ((entry (assq name %table)))
        (and entry (cdr entry))))

    ;; Define (or replace) the constructor for the symbol NAME.
    (define (define-reader-ctor name proc)
      (unless (symbol? name)
        (error "define-reader-ctor: name must be a symbol" name))
      (unless (procedure? proc)
        (error "define-reader-ctor: constructor must be a procedure" proc))
      (set! %table (cons (cons name proc)
                         (let loop ((t %table))
                           (cond ((null? t) '())
                                 ((eq? (caar t) name) (cdr t))
                                 (else (cons (car t) (loop (cdr t))))))))
      name)

    (define (unregister-reader-ctor! name)
      (set! %table (let loop ((t %table))
                     (cond ((null? t) '())
                           ((eq? (caar t) name) (cdr t))
                           (else (cons (car t) (loop (cdr t)))))))
      name)

    (define (reader-ctor-names) (map car %table))

    (define (%apply-ctor name args)
      (let ((ctor (%lookup name)))
        (if ctor
            (apply ctor args)
            (error "#,: no reader constructor registered for" name))))

    (define (expand-reader-ctors datum)
      (cond ((pair? datum)
             (let ((items (%expand-items datum)))
               (if (and (symbol? (car datum)) (%lookup (car datum)))
                   (%apply-ctor (car datum) (cdr items))
                   items)))
            ((vector? datum)
             (list->vector (map expand-reader-ctors (vector->list datum))))
            (else datum)))

    ;; Expand each element of a (possibly dotted) list, keeping its shape.
    (define (%expand-items lst)
      (cond ((pair? lst) (cons (expand-reader-ctors (car lst)) (%expand-items (cdr lst))))
            (else (expand-reader-ctors lst))))

    ;; Reader.

    (define (%delimiter? c)
      (or (char-whitespace? c)
          (memv c '(#\( #\) #\[ #\] #\" #\; #\' #\` #\,))))

    ;; Skip whitespace and line comments, and return the next character (or eof).
    (define (%skip-ws port)
      (let loop ()
        (let ((c (peek-char port)))
          (cond ((eof-object? c) c)
                ((char-whitespace? c) (read-char port) (loop))
                ((char=? c #\;)
                 (let eat ()
                   (let ((d (read-char port)))
                     (if (or (eof-object? d) (char=? d #\newline))
                         (loop)
                         (eat)))))
                (else c)))))

    (define (read-tagged-datum . maybe-port)
      (let ((port (if (pair? maybe-port) (car maybe-port) (current-input-port))))
        (%read-item port)))

    (define (%read-item port)
      (let ((c (%skip-ws port)))
        (cond ((eof-object? c) c)
              ((char=? c #\()
               (read-char port)
               (%read-list-tail port #\)))
              ((char=? c #\[)
               (read-char port)
               (%read-list-tail port #\]))
              ((or (char=? c #\)) (char=? c #\]))
               (error "read-tagged-datum: unexpected close parenthesis"))
              ((char=? c #\')
               (read-char port)
               (list 'quote (%read-required port)))
              ((char=? c #\`)
               (read-char port)
               (list 'quasiquote (%read-required port)))
              ((char=? c #\,)
               (read-char port)
               (list 'unquote (%read-required port)))
              ((char=? c #\")
               (get-datum port))
              ((char=? c #\#)
               (read-char port)
               (let ((d (peek-char port)))
                 (cond ((eof-object? d) (error "read-tagged-datum: bad # syntax"))
                       ((char=? d #\,)
                        (read-char port)
                        (%read-ctor-form port))
                       ((char=? d #\()
                        (read-char port)
                        (list->vector (%read-list-tail port #\))))
                       (else (%hash-datum port)))))
              (else (%atom-datum (%read-atom port))))))

    (define (%read-required port)
      (let ((d (%read-item port)))
        (if (eof-object? d)
            (error "read-tagged-datum: unexpected end of input")
            d)))

    ;; The items of a list up to CLOSE. A lone "." before the last item makes a dotted tail.
    (define (%read-list-tail port close)
      (let loop ((acc '()))
        (let ((c (%skip-ws port)))
          (cond ((eof-object? c) (error "read-tagged-datum: unterminated list"))
                ((char=? c close) (read-char port) (reverse acc))
                (else
                 (let ((d (%read-item port)))
                   (if (and (symbol? d) (string=? (symbol->string d) "."))
                       (let ((tail (%read-required port)))
                         (let ((e (%skip-ws port)))
                           (unless (and (char? e) (char=? e close))
                             (error "read-tagged-datum: bad dotted list"))
                           (read-char port))
                         (append (reverse acc) tail))
                       (loop (cons d acc)))))))))

    ;; #,(name arg ...): the constructor is applied to the datums of the arguments.
    (define (%read-ctor-form port)
      (let ((form (%read-required port)))
        (unless (and (pair? form) (symbol? (car form)))
          (error "#,: expected (name arg ...)" form))
        (%apply-ctor (car form) (cdr form))))

    ;; The # syntaxes other than #, and #( : the built-in reader reads them.
    ;; The character after the # is already consumed by the caller's peek.
    (define (%hash-datum port)
      (let ((c (peek-char port)))
        (if (and (char? c) (char=? c #\\))
            (begin
              (read-char port)
              (let ((first (read-char port)))
                (if (eof-object? first)
                    (error "read-tagged-datum: bad character syntax")
                    (get-datum (open-string-input-port
                                (string-append "#\\" (string first) (%read-atom port)))))))
            (get-datum (open-string-input-port (string-append "#" (%read-atom port)))))))

    (define (%read-atom port)
      (let loop ((acc '()))
        (let ((c (peek-char port)))
          (if (or (eof-object? c) (%delimiter? c))
              (list->string (reverse acc))
              (begin (read-char port) (loop (cons c acc)))))))

    (define (%atom-datum text)
      (or (string->number text)
          (string->symbol text)))))
