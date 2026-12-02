;;; SRFI 136 extensible record types on the R6RS records of `(core records)`, keeping their
;;; inline fast paths. The type name is a keyword: `(T)` is the record-type descriptor,
;;; `(T (k datum ...))` expands to `(k datum ... parent field-spec ...)`, and `T` alone is the
;;; R6RS record type, usable in `(parent T)` and `set-rtd-printer!`. Unnamed fields are R6RS
;;; fields named "%unnamed ..."; `record-type-fields` reports them as #f.
(library (core extensible-records)
  (export define-record-type
    record? record-type-descriptor? record-type-descriptor record-type-predicate
    record-type-name record-type-parent record-type-fields make-record-type-descriptor
    make-record)
  (import
    (except (core primitives) record? record-type-descriptor? record-type-name
      record-type-parent make-record-type-descriptor)
    (core syntax-case)
    (only (core control) case-lambda)
    (prefix (core records) r6:)
    (only (capy) tuple rtd-field-count))

  ;; The private request a subtype's definition sends to its parent's keyword:
  ;; `(P %info (k datum ...))` expands to `(k datum ... rcd arity)`.
  (define-syntax %info
    (lambda (x) (syntax-violation #f "misplaced auxiliary syntactic keyword" x)))

  (define unnamed-prefix "%unnamed ")

  (define-syntax define-record-type
    (lambda (x)
      (syntax-case x ()
        [(_ (type-name parent) ctor pred field ...)
         (and (identifier? #'type-name) (identifier? #'parent))
         #'(parent %info (%define-record-type (type-name parent) ctor pred field ...))]
        [(_ (type-name #f) ctor pred field ...)
         (identifier? #'type-name)
         #'(%define-record-type (type-name #f) ctor pred field ... #f 0)]
        [(_ type-name ctor pred field ...)
         (identifier? #'type-name)
         #'(%define-record-type (type-name #f) ctor pred field ... #f 0)])))

  (define-syntax %define-record-type
    (lambda (x)
      (define (index-of id ids)
        (let loop ([ids ids] [i 0])
          (cond
            [(null? ids) #f]
            [(and (identifier? (car ids)) (bound-identifier=? id (car ids))) i]
            [else (loop (cdr ids) (+ i 1))])))

      (define (key name) (datum->syntax #'here name))
      (define (role id kind . details) #`(declare-role #,id #,(key kind) #,@details))
      (define (detail name . values) #`(#,(key name) #,@values))

      (syntax-case x ()
        [(_ (type-name parent) ctor-spec pred-spec field ... parent-rcd parent-arity)
         (let* ([has-parent? (identifier? #'parent)]
                [np (syntax->datum #'parent-arity)]
                [fields #'(field ...)]
                [k (length fields)]
                [hidden (datum->syntax #'here (syntax->datum #'type-name))]
                ;; Each field as (name-or-#f accessor mutator-or-#f).
                [parsed
                  (map (lambda (f)
                         (syntax-case f ()
                           [(name acc) (identifier? #'acc) (list #'name #'acc #f)]
                           [(name acc mod) (and (identifier? #'acc) (identifier? #'mod))
                            (list #'name #'acc #'mod)]
                           [_ (syntax-violation 'define-record-type "malformed field spec" x f)]))
                    fields)]
                [names (map (lambda (p) (and (identifier? (car p)) (car p))) parsed)]
                [accessors (map cadr parsed)]
                [r6-fields
                  (let loop ([ps parsed] [i 0])
                    (if (null? ps)
                      '()
                      (let* ([p (car ps)]
                             [name (if (identifier? (car p))
                                     (car p)
                                     (datum->syntax #'here
                                       (string->symbol
                                         (string-append "%unnamed " (number->string i)))))])
                        (cons (if (caddr p)
                                (list #'r6:mutable name (cadr p) (caddr p))
                                (list #'r6:immutable name (cadr p)))
                          (loop (cdr ps) (+ i 1))))))]
                [unspecified #'(if #f #f)])
           (with-syntax ([hidden hidden]
                         [(new rcd) (generate-temporaries '(new rcd))]
                         [pred (if (identifier? #'pred-spec)
                                 #'pred-spec
                                 (car (generate-temporaries '(pred))))]
                         [(r6-field ...) r6-fields]
                         [(p ...) (generate-temporaries (let loop ([i 0]) (if (= i np) '() (cons i (loop (+ i 1))))))]
                         [(f ...) (generate-temporaries fields)])
             (with-syntax
               ([(parent-clause ...)
                 (if has-parent?
                   #'((r6:parent-rtd (parent) parent-rcd)
                      (r6:protocol
                        (lambda (pnew) (lambda (p ... f ...) ((pnew p ...) f ...)))))
                   #'())])
               ;; The user's constructor, the descriptor subtypes build on, and its arity.
               (let-values
                 ([(ctor-def rcd-def arity)
                   (syntax-case #'ctor-spec ()
                     [#f
                      (values #'(begin)
                        (with-syntax ([(u ...) (map (lambda (_) unspecified) fields)])
                          #`(define rcd
                              (r6:make-record-constructor-descriptor
                                (r6:record-type-descriptor hidden)
                                #,(if has-parent? #'parent-rcd #f)
                                (lambda (pnew)
                                  (lambda (p ...)
                                    #,(if has-parent? #'((pnew p ...) u ...) #'(pnew u ...)))))))
                        np)]
                     [name
                      (identifier? #'name)
                      (values #'(define (name p ... f ...) (new p ... f ...))
                        #'(define rcd (r6:record-constructor-descriptor hidden))
                        (+ np k))]
                     [(name arg ...)
                      (identifier? #'name)
                      (let ([args #'(arg ...)])
                        (unless (for-all identifier? args)
                          (syntax-violation 'define-record-type "constructor arguments must be identifiers" x #'ctor-spec))
                        (when (< (length args) np)
                          (syntax-violation 'define-record-type
                            "the constructor takes fewer arguments than the parent constructor" x #'ctor-spec))
                        (let loop ([as args])
                          (unless (null? as)
                            (when (index-of (car as) (cdr as))
                              (syntax-violation 'define-record-type "duplicate constructor argument" x (car as)))
                            (loop (cdr as))))
                        ;; Field names take precedence over accessor names.
                        (let* ([own (list-tail args np)]
                               [targets
                                 (map (lambda (a)
                                        (or (index-of a names)
                                            (index-of a accessors)
                                            (syntax-violation 'define-record-type
                                              "constructor argument names no field" x a)))
                                   own)]
                               [values-of
                                 (let loop ([i 0])
                                   (if (= i k)
                                     '()
                                     (cons (let find ([as own] [ts targets])
                                             (cond
                                               [(null? as) unspecified]
                                               [(= (car ts) i) (car as)]
                                               [else (find (cdr as) (cdr ts))]))
                                       (loop (+ i 1)))))])
                          (with-syntax ([(pa ...) (list-head args np)]
                                        [(v ...) values-of])
                            (values
                              #'(define (name arg ...) (new pa ... v ...))
                              #`(define rcd
                                  (r6:make-record-constructor-descriptor
                                    (r6:record-type-descriptor hidden)
                                    #,(if has-parent? #'parent-rcd #f)
                                    (lambda (pnew)
                                      (lambda (arg ...)
                                        #,(if has-parent? #'((pnew pa ...) v ...) #'(pnew v ...))))))
                              (length args)))))]
                     [_ (syntax-violation 'define-record-type "malformed constructor spec" x #'ctor-spec)])])
                 (with-syntax ([ctor-def ctor-def] [rcd-def rcd-def] [arity arity]
                                [(declaration ...)
                                  (let ([of-type (detail 'record #'type-name)]
                                        [ctor-id (syntax-case #'ctor-spec ()
                                                   [name (identifier? #'name) #'name]
                                                   [(name arg ...) (identifier? #'name) #'name]
                                                   [_ #f])])
                                    (append
                                      (list (apply role #'type-name 'record
                                              (apply detail 'fields
                                                (map (lambda (n) #`(quote #,n)) (filter (lambda (n) n) names)))
                                              (if has-parent? (list (detail 'parent #'parent)) '())))
                                      (if ctor-id (list (role ctor-id 'constructor of-type)) '())
                                      (if (identifier? #'pred-spec) (list (role #'pred-spec 'predicate of-type)) '())
                                      (apply append
                                        (map (lambda (p)
                                               (let ([named (if (identifier? (car p))
                                                              (list (detail 'field #`(quote #,(car p))))
                                                              '())])
                                                 (cons (apply role (cadr p) 'accessor of-type named)
                                                   (if (caddr p)
                                                     (list (apply role (caddr p) 'mutator of-type named))
                                                     '()))))
                                          parsed))))])
                   #'(begin
                       (r6:define-record-type (hidden new pred)
                         parent-clause ...
                         (r6:fields r6-field ...))
                       rcd-def
                       ctor-def
                       (define-syntax type-name
                         (lambda (x)
                           (syntax-case x (%info)
                             [id (identifier? #'id) #'hidden]
                             [(_) #'(r6:record-type-descriptor hidden)]
                             [(_ %info (kw datum (... ...))) #'(kw datum (... ...) rcd arity)]
                             [(_ (kw datum (... ...))) #'(kw datum (... ...) parent field ...)])))
                       declaration ...))))))])))

  (define (record? obj) (r6:record? obj))

  (define (record-type-descriptor? obj) (r6:record-type-descriptor? obj))

  (define (record-type-descriptor record) (r6:record-rtd record))

  (define (record-type-predicate rtd) (r6:record-predicate rtd))

  (define (record-type-name rtd) (r6:record-type-name rtd))

  (define (record-type-parent rtd) (r6:record-type-parent rtd))

  (define (unnamed? name)
    (let ([s (symbol->string name)] [n (string-length unnamed-prefix)])
      (and (>= (string-length s) n) (string=? (substring s 0 n) unnamed-prefix))))

  ;; The type's own fields as (name accessor mutator-or-#f).
  (define (record-type-fields rtd)
    (let ([names (r6:record-type-field-names rtd)])
      (let loop ([i (- (vector-length names) 1)] [acc '()])
        (if (< i 0)
          acc
          (let ([name (vector-ref names i)])
            (loop (- i 1)
              (cons (list (if (unnamed? name) #f name)
                      (r6:record-accessor rtd i)
                      (and (r6:record-field-mutable? rtd i) (r6:record-mutator rtd i)))
                acc)))))))

  (define make-record-type-descriptor
    (case-lambda
      [(name fieldspecs) (make-record-type-descriptor name fieldspecs #f)]
      [(name fieldspecs parent)
       (unless (symbol? name)
         (assertion-violation 'make-record-type-descriptor "expected a symbol" name))
       (r6:make-record-type-descriptor name parent #f #f #f
         (list->vector
           (map (lambda (spec)
                  (cond
                    [(symbol? spec) (list 'mutable spec)]
                    [(and (pair? spec) (memq (car spec) '(mutable immutable))
                          (pair? (cdr spec)) (symbol? (cadr spec)) (null? (cddr spec)))
                     spec]
                    [else (assertion-violation 'make-record-type-descriptor
                            "malformed field spec" spec)]))
             fieldspecs)))]))

  (define (make-record rtd field-vector)
    (unless (r6:record-type-descriptor? rtd)
      (assertion-violation 'make-record "expected a record-type descriptor" rtd))
    (unless (and (vector? field-vector) (= (vector-length field-vector) (rtd-field-count rtd)))
      (assertion-violation 'make-record "expected a vector with one element per field"
        field-vector))
    (apply tuple rtd (vector->list field-vector))))
