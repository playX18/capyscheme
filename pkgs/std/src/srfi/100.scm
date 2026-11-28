;;; SRFI 100: define-lambda-object (lambda objects with fields).
;;;
;;; An object is a procedure that dispatches on field-name symbols: (obj (quote f)) reads a field
;;; and (obj (quote f) v) writes a read-write one. The define-lambda-object macro (syntax-case)
;;; parses the field specs at expansion time and generates the constructors, predicates, and
;;; the group introspection procedures. Inheritance is checked when the group is defined.
;;;
;;; Deviations from the specification: none known.

(define-library (srfi 100)
  (export define-lambda-object
          ;; internal helpers referenced by macro expansions; do not use
          %group-member? %parse-byname %check-parents)
  (import (scheme base) (rnrs syntax-case (6)))
  (begin
    ;; ---- object runtime ----
    ;; ---- group membership (transitive) ----
    (define (%group-member? g group)
      (or (eq? g group)
          (let loop ((ps (g 'parent)))
            (cond ((null? ps) #f)
                  ((eq? (car ps) group) #t)
                  (else (or (%group-member? (car ps) group)
                            (loop (cdr ps))))))))

    ;; ---- by-name argument parsing ----
    (define (%parse-byname args ok-names)
      (let loop ((as args) (acc '()))
        (cond ((null? as) acc)
              ((null? (cdr as))
               (error "make-by-name: odd number of arguments" args))
              ((not (memq (car as) ok-names))
               (error "make-by-name: unknown field" (car as)))
              ((assq (car as) acc)
               (error "make-by-name: duplicate field" (car as)))
              (else (loop (cdr (cdr as))
                          (cons (cons (car as) (car (cdr as))) acc))))))

    ;; ---- inheritance check at group-definition time ----
    ;; parent-specs: ((parent-proc . amendable?) ...).
    ;; child-table: ((name kind rw default) ...).
    (define (%check-parents gname parent-specs child-table)
      (for-each
       (lambda (pspec)
         (let ((pproc (car pspec)) (amendable? (cdr pspec)))
           (let ((ptable (pproc 'field-table)))
             (for-each
              (lambda (pentry)
                (let ((n (car pentry)) (k (car (cdr pentry))))
                  (let ((centry (assq n child-table)))
                    (if (not centry)
                        (error "define-lambda-object: child misses parent field"
                               gname n))
                    (if (not amendable?)
                        (if (not (and (eq? k (car (cdr centry)))
                                      (equal? (car (cdr (cdr centry)))
                                              (car (cdr (cdr pentry))))
                                      (equal? (car (cdr (cdr (cdr centry))))
                                              (car (cdr (cdr (cdr pentry)))))))
                            (error "define-lambda-object: incompatible field"
                                   gname n))))))
              ptable))))
       parent-specs))

    ;; ---- expansion-time parsing (plain Scheme on datums) ----
    ;; field entry: (name kind rw default-or-#f)
    (define (%parse-field f)
      (cond ((symbol? f) (list f 'req #f #f))
            ((and (pair? f) (null? (cdr f)) (symbol? (car f)))
             (list (car f) 'req #t #f))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (symbol? (car f)))
             (list (car f) 'opt #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (null? (cdr (car f)))
                  (symbol? (car (car f))))
             (list (car (car f)) 'opt #t (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (pair? (cdr (car f)))
                  (null? (cdr (cdr (car f))))
                  (eq? (car (car f)) 'quote)
                  (symbol? (car (cdr (car f)))))
             (list (car (cdr (car f))) 'hidden #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (pair? (cdr (car f)))
                  (null? (cdr (cdr (car f))))
                  (eq? (car (car f)) 'unquote)
                  (symbol? (car (cdr (car f)))))
             (list (car (cdr (car f))) 'auto #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (null? (cdr (car f)))
                  (pair? (car (car f)))
                  (pair? (cdr (car (car f))))
                  (null? (cdr (cdr (car (car f)))))
                  (eq? (car (car (car f))) 'unquote)
                  (symbol? (car (cdr (car (car f))))))
             (list (car (cdr (car (car f)))) 'auto #t (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (pair? (cdr (car f)))
                  (null? (cdr (cdr (car f))))
                  (eq? (car (car f)) 'quote)
                  (pair? (car (cdr (car f))))
                  (pair? (cdr (car (cdr (car f)))))
                  (null? (cdr (cdr (car (cdr (car f))))))
                  (eq? (car (car (cdr (car f)))) 'unquote)
                  (symbol? (car (cdr (car (cdr (car f)))))))
             (list (car (cdr (car (cdr (car f))))) 'autohidden #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (pair? (cdr (car f)))
                  (null? (cdr (cdr (car f))))
                  (eq? (car (car f)) 'quasiquote)
                  (pair? (car (cdr (car f))))
                  (pair? (cdr (car (cdr (car f)))))
                  (null? (cdr (cdr (car (cdr (car f))))))
                  (eq? (car (car (cdr (car f)))) 'unquote)
                  (symbol? (car (cdr (car (cdr (car f)))))))
             (list (car (cdr (car (cdr (car f))))) 'virtual #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (pair? (cdr (car f)))
                  (null? (cdr (cdr (car f))))
                  (eq? (car (car f)) 'unquote)
                  (pair? (car (cdr (car f))))
                  (pair? (cdr (car (cdr (car f)))))
                  (null? (cdr (cdr (car (cdr (car f))))))
                  (eq? (car (car (cdr (car f)))) 'unquote)
                  (symbol? (car (cdr (car (cdr (car f)))))))
             (list (car (cdr (car (cdr (car f))))) 'common #f (car (cdr f))))
            ((and (pair? f) (pair? (cdr f)) (null? (cdr (cdr f)))
                  (pair? (car f)) (null? (cdr (car f)))
                  (pair? (car (car f)))
                  (pair? (cdr (car (car f))))
                  (null? (cdr (cdr (car (car f)))))
                  (eq? (car (car (car f))) 'unquote)
                  (pair? (car (cdr (car (car f)))))
                  (pair? (cdr (car (cdr (car (car f))))))
                  (null? (cdr (cdr (car (cdr (car (car f)))))))
                  (eq? (car (car (cdr (car (car f))))) 'unquote)
                  (symbol? (car (cdr (car (cdr (car (car f))))))))
             (list (car (cdr (car (cdr (car (car f))))))
                   'common #t (car (cdr f))))
            (else (error "define-lambda-object: bad field spec" f))))

    (define (%parse-group g)
      (cond ((symbol? g) (list g '()))
            ((and (pair? g) (symbol? (car g)))
             (list (car g)
                   (map (lambda (p)
                          (cond ((symbol? p) (cons p #f))
                                ((and (pair? p) (symbol? (car p))
                                      (null? (cdr p)))
                                 (cons (car p) #t))
                                (else (error "define-lambda-object: bad parent" p))))
                        (cdr g))))
            (else (error "define-lambda-object: bad group spec" g))))

    ;; ---- expansion builder (returns a datum) ----
    (define (%build-dlo gspec fdatums)
      (define ginfo (%parse-group gspec))
      (define gname (car ginfo))
      (define parents (car (cdr ginfo)))
      (define fields (map %parse-field fdatums))
      ;; duplicate field names are an error
      (let dup ((fs fields))
        (if (null? fs)
            #t
            (begin
              (if (assq (car (car fs)) (cdr fs))
                  (error "define-lambda-object: duplicate field"
                         (car (car fs)))
                  (dup (cdr fs))))))
      (define mk (string->symbol (string-append "make-" (symbol->string gname))))
      (define mkbn (string->symbol
                    (string-append "make-" (symbol->string gname) "-by-name")))
      (define pred (string->symbol (string-append (symbol->string gname) "?")))
      (define cell (string->symbol
                    (string-append "%" (symbol->string gname) "-commons")))
      (define (reqopt? f) (memq (car (cdr f)) (quote (req opt))))
      (define positionals
        (let loop ((fs fields) (acc (quote ())))
          (cond ((null? fs) (reverse acc))
                ((reqopt? (car fs)) (loop (cdr fs) (cons (car fs) acc)))
                (else (loop (cdr fs) acc)))))
      (define commons
        (let loop ((fs fields) (acc (quote ())))
          (cond ((null? fs) (reverse acc))
                ((eq? (car (cdr (car fs))) (quote common))
                 (loop (cdr fs) (cons (car fs) acc)))
                (else (loop (cdr fs) acc)))))
      (define cindex
        (let loop ((cs commons) (i 0) (acc (quote ())))
          (if (null? cs)
              acc
              (loop (cdr cs) (+ i 1)
                    (cons (cons (car (car cs)) i) acc)))))
      (define pos-inits
        (let loop ((ps positionals) (i 0) (acc (quote ())))
          (if (null? ps)
              (reverse acc)
              (let ((f (car ps)))
                (loop (cdr ps) (+ i 1)
                      (cons (list (car f)
                                  (if (eq? (car (cdr f)) (quote req))
                                      (quasiquote
                                       (if (>= %dlo-np (unquote (+ i 1)))
                                           (list-ref %dlo-pvals (unquote i))
                                           (error "make" (quote (unquote gname))
                                                  "missing required field"
                                                  (quote (unquote (car f))))))
                                      (quasiquote
                                       (if (>= %dlo-np (unquote (+ i 1)))
                                           (list-ref %dlo-pvals (unquote i))
                                           (unquote (car (cdr (cdr (cdr f)))))))))
                            acc))))))
      (define (pos-index name)
        (let loop ((ps positionals) (j 0))
          (cond ((null? ps) #f)
                ((eq? (car (car ps)) name) j)
                (else (loop (cdr ps) (+ j 1))))))
      (define val-binds-raw
        (map (lambda (f)
               (let ((k (car (cdr f))))
                 (cond ((eq? k (quote virtual))
                        (list (car f)
                              (quasiquote
                               (lambda () (unquote (car (cdr (cdr (cdr f)))))))))
                       ((eq? k (quote common)) #f)
                       (else
                        (let ((pi (pos-index (car f))))
                          (if pi
                              (list (car f)
                                    (car (cdr (list-ref pos-inits pi))))
                              (list (car f) (car (cdr (cdr (cdr f)))))))))))
             fields))
      (define val-binds
        (let loop ((bs val-binds-raw) (acc (quote ())))
          (if (null? bs)
              (reverse acc)
              (loop (cdr bs)
                    (if (car bs) (cons (car bs) acc) acc)))))
      (define by-inits-raw
        (map (lambda (f)
               (let ((k (car (cdr f))))
                 (cond ((eq? k (quote virtual))
                        (list (car f)
                              (quasiquote
                               (lambda () (unquote (car (cdr (cdr (cdr f)))))))))
                       ((eq? k (quote common)) #f)
                       ((memq k (quote (req opt hidden)))
                        (list (car f)
                              (quasiquote
                               (let ((e (assq (quote (unquote (car f))) %dlo-al)))
                                 (if e
                                     (cdr e)
                                     (unquote
                                      (if (eq? k (quote req))
                                          (quasiquote
                                           (error "make-by-name"
                                                  (quote (unquote gname))
                                                  "missing required field"
                                                  (quote (unquote (car f)))))
                                          (car (cdr (cdr (cdr f)))))))))))
                       (else
                        (list (car f) (car (cdr (cdr (cdr f)))))))))
             fields))
      (define by-inits
        (let loop ((bs by-inits-raw) (acc (quote ())))
          (if (null? bs)
              (reverse acc)
              (loop (cdr bs)
                    (if (car bs) (cons (car bs) acc) acc)))))
      (define clauses
        (let loop ((fs fields) (acc (quote ())))
          (if (null? fs)
              (reverse acc)
              (let ((f (car fs)) (rest-fs (cdr fs)))
                (loop rest-fs
                      (if (eq? (car (cdr f)) (quote hidden))
                          acc
                          (cons
                           (quasiquote
                            ((eq? %dlo-k (quote (unquote (car f))))
                             (unquote
                              (if (eq? (car (cdr f)) (quote virtual))
                                  (quasiquote
                                   (if (null? %dlo-rest)
                                       ((unquote (car f)))
                                       (error "lambda-object: immutable virtual field"
                                              (quote (unquote (car f))))))
                                  (quasiquote
                                   (if (null? %dlo-rest)
                                       (unquote (car f))
                                       (if (unquote (car (cdr (cdr f))))
                                           (begin (set! (unquote (car f))
                                                        (car %dlo-rest))
                                                  (car %dlo-rest))
                                           (error "lambda-object: read-only field"
                                                  (quote (unquote (car f)))))))))))
                           acc)))))))
      (define csyns
        (map (lambda (f)
               (let ((idx (cdr (assq (car f) cindex))))
                 (quasiquote
                  (define-syntax (unquote (car f))
                    (identifier-syntax
                     ((unquote (car f))
                      (vector-ref (unquote cell) (unquote idx)))
                     ((set! (unquote (car f)) %dlo-v)
                      (vector-set! (unquote cell) (unquote idx) %dlo-v)))))))
             commons))
      (define (names-of keep?)
        (map car
             (let loop ((fs fields) (a (quote ())))
               (if (null? fs)
                   (reverse a)
                   (loop (cdr fs)
                         (if (keep? (car fs)) (cons (car fs) a) a))))))
      (define (pairs-of keep?)
        (map (lambda (f) (list (car f) (car (cdr (cdr (cdr f))))))
             (let loop ((fs fields) (a (quote ())))
               (if (null? fs)
                   (reverse a)
                   (loop (cdr fs)
                         (if (keep? (car fs)) (cons (car fs) a) a))))))
      (define rw-names (names-of (lambda (f) (car (cdr (cdr f))))))
      (define ro-names
        (names-of (lambda (f)
                    (and (not (car (cdr (cdr f))))
                         (not (memq (car (cdr f))
                                    (quote (hidden autohidden))))))))
      (define req-names (names-of (lambda (f) (eq? (car (cdr f)) (quote req)))))
      (define opt-pairs
        (pairs-of (lambda (f) (memq (car (cdr f)) (quote (opt hidden))))))
      (define com-pairs
        (pairs-of (lambda (f) (eq? (car (cdr f)) (quote common)))))
      (define hid-pairs
        (pairs-of (lambda (f) (memq (car (cdr f)) (quote (hidden autohidden))))))
      (define vir-pairs
        (pairs-of (lambda (f) (eq? (car (cdr f)) (quote virtual)))))
      (define aut-pairs
        (pairs-of (lambda (f) (memq (car (cdr f))
                                    (quote (auto autohidden common virtual))))))
      (define full-table
        (map (lambda (f)
               (list (car f) (car (cdr f))
                     (car (cdr (cdr f))) (car (cdr (cdr (cdr f))))))
             fields))
      (define set-names
        (names-of (lambda (f) (memq (car (cdr f)) (quote (req opt hidden))))))
      (quasiquote
       (begin
         (define (unquote cell)
           (vector (unquote-splicing (map (lambda (f) (car (cdr (cdr (cdr f)))))
                                           commons))))
         (define ((unquote mk) . %dlo-pargs)
           (let ((%dlo-np (length %dlo-pargs))
                 (%dlo-pvals %dlo-pargs))
             (if (> %dlo-np (unquote (length positionals)))
                 (error "make" (quote (unquote gname)) "too many arguments"))
             (let () (unquote-splicing csyns)
               (let* (unquote val-binds)
                 (define (%dlo-obj . %dlo-msg)
                   (if (null? %dlo-msg)
                       (error "lambda-object: missing field name")
                       (let ((%dlo-k (car %dlo-msg))
                             (%dlo-rest (cdr %dlo-msg)))
                         (cond ((eq? %dlo-k (quote %group)) (unquote gname))
                               (unquote-splicing clauses)
                               (else (error "lambda-object: absent field"
                                            %dlo-k))))))
                 %dlo-obj))))
         (define ((unquote mkbn) . %dlo-bargs)
           (let ((%dlo-al (%parse-byname %dlo-bargs (quote (unquote set-names)))))
             (let () (unquote-splicing csyns)
               (let* (unquote by-inits)
                 (define (%dlo-obj . %dlo-msg)
                   (if (null? %dlo-msg)
                       (error "lambda-object: missing field name")
                       (let ((%dlo-k (car %dlo-msg))
                             (%dlo-rest (cdr %dlo-msg)))
                         (cond ((eq? %dlo-k (quote %group)) (unquote gname))
                               (unquote-splicing clauses)
                               (else (error "lambda-object: absent field"
                                            %dlo-k))))))
                 %dlo-obj))))
         (define ((unquote pred) obj)
           (and (procedure? obj)
                (let ((g (guard (e (else #f)) (obj (quote %group)))))
                  (and g (%group-member? g (unquote gname))))))
         (define ((unquote gname) key)
           (cond ((eq? key (quote parent))
                  (list (unquote-splicing (map car parents))))
                 ((eq? key (quote constructor))
                  (list (unquote mk) (unquote mkbn)))
                 ((eq? key (quote predicate)) (unquote pred))
                 ((eq? key (quote read-write-field))
                  (quote (unquote rw-names)))
                 ((eq? key (quote read-only-field))
                  (quote (unquote ro-names)))
                 ((eq? key (quote required-field))
                  (quote (unquote req-names)))
                 ((eq? key (quote optional-field))
                  (quote (unquote opt-pairs)))
                 ((eq? key (quote common-field))
                  (quote (unquote com-pairs)))
                 ((eq? key (quote hidden-field))
                  (quote (unquote hid-pairs)))
                 ((eq? key (quote virtual-field))
                  (quote (unquote vir-pairs)))
                 ((eq? key (quote automatic-field))
                  (quote (unquote aut-pairs)))
                 ((eq? key (quote field-table))
                  (quote (unquote full-table)))
                 (else (error "group: unknown key" key))))
         (%check-parents
          (quote (unquote gname))
          (list (unquote-splicing (map (lambda (p)
                                         (quasiquote
                                          (cons (unquote (car p))
                                                (unquote (cdr p)))))
                                       parents)))
          (quote (unquote full-table))))))

    (define-syntax define-lambda-object
      (lambda (stx)
        (syntax-case stx ()
          ((_ gspec . fspecs)
           (datum->syntax
            stx
            (%build-dlo (syntax->datum #'gspec)
                        (syntax->datum #'fspecs)))))))
))
