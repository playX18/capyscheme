;;; SRFI 29: Localization.
;;;
;;; Bundles are association lists kept in two tables, the live one and the stored one. A bundle
;;; specifier is (package language country details ...), all symbols. `localized-template`
;;; tries the most specific specifier for the current locale first and drops trailing elements
;;; until it finds a bundle with the template, ending at the package-only default.
;;;
;;; Deviations from the specification:
;;; - `format` (SRFI 28) is not exported. SRFI 28 is not in this library; templates are returned
;;;   as plain strings for the caller to format.
(library (srfi 29)
  (export current-language current-country current-locale-details
          declare-bundle! store-bundle load-bundle!
          localized-template)
  (import (rnrs))

  (define %language 'en)
  (define %country #f)
  (define %details '())

  (define (current-language . args)
    (if (null? args)
        %language
        (begin (set! %language (car args)) %language)))

  (define (current-country . args)
    (if (null? args)
        %country
        (begin (set! %country (car args)) %country)))

  (define (current-locale-details . args)
    (if (null? args)
        %details
        (begin (set! %details (car args)) %details)))

  ;; A table is a box holding an alist from specifier to bundle.
  (define (%table-set! table spec bundle)
    (set-car! table (cons (cons spec bundle)
                          (remp (lambda (e) (equal? (car e) spec)) (car table)))))

  (define (%table-ref table spec)
    (let ((e (assoc spec (car table))))
      (and e (cdr e))))

  (define %live (list '()))
  (define %stored (list '()))

  (define (%check-specifier spec who)
    (if (and (pair? spec)
             (symbol? (car spec))
             (let loop ((rest (cdr spec)))
               (or (null? rest)
                   (and (symbol? (car rest)) (loop (cdr rest))))))
        spec
        (assertion-violation who "bundle specifier must be a non-empty list of symbols" spec)))

  ;; An entry is (name . template); a (name template) list is accepted too.
  (define (%normalize-entry entry)
    (cond ((and (pair? entry) (string? (cdr entry))) entry)
          ((and (pair? entry) (pair? (cdr entry))
                (string? (cadr entry))
                (null? (cddr entry)))
           (cons (car entry) (cadr entry)))
          (else (assertion-violation 'declare-bundle! "bad template entry" entry))))

  (define (declare-bundle! specifier alist)
    (%check-specifier specifier 'declare-bundle!)
    (unless (list? alist)
      (assertion-violation 'declare-bundle! "bundle contents must be an association list" alist))
    (%table-set! %live specifier (map %normalize-entry alist))
    specifier)

  (define (store-bundle specifier)
    (%check-specifier specifier 'store-bundle)
    (let ((bundle (%table-ref %live specifier)))
      (and bundle
           (begin (%table-set! %stored specifier bundle) #t))))

  (define (load-bundle! specifier)
    (%check-specifier specifier 'load-bundle!)
    (let ((bundle (%table-ref %stored specifier)))
      (and bundle
           (begin (%table-set! %live specifier bundle) #t))))

  ;; The specifiers to try for PACKAGE, most specific first.
  (define (%candidates package)
    (let* ((lang (list package %language))
           (with-country (if (symbol? %country)
                             (append lang (cons %country %details))
                             (append lang %details))))
      (let loop ((s with-country) (acc '()))
        (if (null? (cdr s))
            (reverse (cons s acc))
            (loop (reverse (cdr (reverse s)))
                  (cons s acc))))))

  (define (localized-template package template-name)
    (unless (symbol? package)
      (assertion-violation 'localized-template "package name must be a symbol" package))
    (unless (symbol? template-name)
      (assertion-violation 'localized-template "template name must be a symbol" template-name))
    (let loop ((specs (%candidates package)))
      (if (null? specs)
          #f
          (let ((bundle (%table-ref %live (car specs))))
            (let ((entry (and bundle (assq template-name bundle))))
              (if entry
                  (cdr entry)
                  (loop (cdr specs))))))))
)
