;;; SRFI 150: Hygienic ERR5RS record syntax (reduced).
;;;
;;; `define-record-type` with optional single inheritance, an omissible constructor or
;;; predicate, and field names that may be constants as well as identifiers. Instances are
;;; vectors `#(rtd own-alist parent-instance)` and the type name is bound to a descriptor
;;; vector, so instances are not R6RS records and do not print as records. Field names are
;;; resolved at run time, which lets a subtype's constructor name its parent's fields without
;;; the macro knowing the parent's layout.
;;;
;;; Deviations from the specification:
;;; - Instances are vectors, so `record?`-style inspection from R6RS does not see them.
;;; - Constructor field names are resolved at run time with `equal?`, so a misspelt name is a
;;;   run-time error rather than a syntax error.
(library (srfi 150)
  (export define-record-type)
  (import (rnrs))
  (define %rtd-tag (list 'srfi-150-record-type))
  (define %unspecified (list 'unspecified))

  (define (%make-rtd name parent own-names)
    (vector %rtd-tag name parent own-names))

  (define (%rtd? x)
    (and (vector? x)
         (= (vector-length x) 4)
         (eq? (vector-ref x 0) %rtd-tag)))

  (define (%rtd-parent r) (vector-ref r 2))
  (define (%rtd-own-names r) (vector-ref r 3))

  (define (%rtd-all-names r)
    (let ((p (%rtd-parent r)))
      (if p
          (append (%rtd-all-names p) (%rtd-own-names r))
          (%rtd-own-names r))))

  (define (%rtd-subtype? r sup)
    (or (eq? r sup)
        (let ((p (%rtd-parent r)))
          (and p (%rtd-subtype? p sup)))))

  (define (%instance? x rtd)
    (and (vector? x)
         (= (vector-length x) 3)
         (%rtd? (vector-ref x 0))
         (%rtd-subtype? (vector-ref x 0) rtd)))

  (define (%iref x name)
    (let loop ((inst x))
      (let ((hit (assoc name (vector-ref inst 1))))
        (if hit
            (cdr hit)
            (let ((parent (vector-ref inst 2)))
              (if parent
                  (loop parent)
                  (error "srfi-150: uninitialized field" name)))))))

  (define (%iset! x name value)
    (let loop ((inst x))
      (let ((hit (assoc name (vector-ref inst 1))))
        (if hit
            (set-cdr! hit value)
            (let ((parent (vector-ref inst 2)))
              (if parent
                  (loop parent)
                  (error "srfi-150: uninitialized field" name)))))))

  (define (%split-at lst k)
    (if (zero? k)
        (cons '() lst)
        (let ((rest (%split-at (cdr lst) (- k 1))))
          (cons (cons (car lst) (car rest)) (cdr rest)))))

  (define (%build-instance rtd args)
    (let ((all (%rtd-all-names rtd)))
      (unless (= (length args) (length all))
        (error "srfi-150: wrong number of constructor arguments" args))
      (let loop ((r rtd) (as args))
        (let* ((names (%rtd-own-names r))
               (n (length names))
               (split (%split-at as (- (length as) n))))
          (vector r
                  (map cons names (cdr split))
                  (let ((p (%rtd-parent r)))
                    (and p (loop p (car split)))))))))

  (define-syntax define-record-type
    (lambda (stx)
      (define (bad what sub)
        (syntax-violation 'define-record-type what stx sub))
      (define (quoted datum)
        (datum->syntax stx (list 'quote datum)))
      (define (stx-list->list s)
        (syntax-case s ()
          (() '())
          ((h . t) (cons #'h (stx-list->list #'t)))))
      (syntax-case stx ()
        ((_ tspec cspec pspec . fspecs)
         (let ((type-id #f)
               (parent-expr #f))
           (syntax-case #'tspec ()
             (t (identifier? #'t)
                (set! type-id #'t))
             ((t p) (identifier? #'t)
              (begin (set! type-id #'t)
                     (set! parent-expr #'p)))
             (else (bad "bad type spec" #'tspec)))
           (unless (identifier? type-id)
             (bad "bad type spec" #'tspec))
           (let ((fnames '())
                 (acc-pairs '())
                 (mut-pairs '()))
             (for-each
              (lambda (f)
                (syntax-case f ()
                  ((fname acc)
                   (begin
                     (set! fnames
                           (append fnames (list (syntax->datum #'fname))))
                     (set! acc-pairs
                           (append acc-pairs (list (cons (syntax->datum #'fname) #'acc))))))
                  ((fname acc mut)
                   (begin
                     (set! fnames
                           (append fnames (list (syntax->datum #'fname))))
                     (set! acc-pairs
                           (append acc-pairs (list (cons (syntax->datum #'fname) #'acc))))
                     (set! mut-pairs
                           (append mut-pairs (list (cons (syntax->datum #'fname) #'mut))))))
                  (else (bad "bad field spec" f))))
              (stx-list->list #'fspecs))
             (let ((acc-defs
                    (map (lambda (pair)
                           (with-syntax ((acc (cdr pair))
                                         (qname (quoted (car pair))))
                             #'(define acc
                                 (lambda (x) (%iref x qname)))))
                         acc-pairs))
                   (mut-defs
                    (map (lambda (pair)
                           (with-syntax ((mut (cdr pair))
                                         (qname (quoted (car pair))))
                             #'(define mut
                                 (lambda (x v) (%iset! x qname v)))))
                         mut-pairs))
                   (ctor-defs
                    (syntax-case #'cspec ()
                      (#f '())
                      (c (identifier? #'c)
                         (with-syntax ((c #'c))
                           (list #'(define c
                                     (lambda args
                                       (let ((all (%rtd-all-names rtd-tmp)))
                                         (unless (= (length args) (length all))
                                           (error "srfi-150: wrong number of constructor arguments" args))
                                         (%build-instance rtd-tmp args)))))))
                      ((c f ...)
                       (let ((params (generate-temporaries #'(f ...))))
                         (with-syntax
                             ((c #'c)
                              ((p ...) params)
                              (((fq pr) ...)
                               (map (lambda (fi pi)
                                      (list (quoted fi) pi))
                                    (syntax->datum #'(f ...))
                                    params)))
                           (list #'(define c
                                     (lambda (p ...)
                                       (let ((given (list (cons fq pr) ...)))
                                         (let ((all (%rtd-all-names rtd-tmp)))
                                           (%build-instance
                                            rtd-tmp
                                            (map (lambda (nm)
                                                   (let ((hit (assoc nm given)))
                                                     (if hit
                                                         (cdr hit)
                                                         %unspecified)))
                                                 all))))))))))
                      (else (bad "bad constructor spec" #'cspec))))
                   (pred-defs
                    (syntax-case #'pspec ()
                      (#f '())
                      (p (identifier? #'p)
                         (with-syntax ((p #'p))
                           (list #'(define p
                                     (lambda (x) (%instance? x rtd-tmp))))))
                      (else (bad "bad predicate spec" #'pspec)))))
               (with-syntax ((type type-id)
                             (parent (or parent-expr #'#f))
                             (qtype (quoted (syntax->datum type-id)))
                             (qnames (quoted fnames))
                             ((acc-def ...) acc-defs)
                             ((mut-def ...) mut-defs)
                             ((ctor-def ...) ctor-defs)
                             ((pred-def ...) pred-defs))
                 #'(begin
                     (define rtd-tmp (%make-rtd qtype parent qnames))
                     (define type rtd-tmp)
                     ctor-def ...
                     pred-def ...
                     acc-def ...
                     mut-def ...))))))))))
