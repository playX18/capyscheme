;;; SRFI 131: ERR5RS record syntax.
;;;
;;; `define-record-type` expands into R6RS procedural record operations: the type is a record
;;; type descriptor made by `make-record-type-descriptor`, accessors and mutators are
;;; `record-accessor` and `record-mutator`, and the predicate is `record-predicate`. Subtypes
;;; therefore inherit the parent's predicate, and the parent's accessors work on child records.
;;; A constructor takes the fields it names (or all fields, parent's first, for a bare
;;; constructor name) and stores #f in the others.
;;;
;;; Deviations from the specification: none known in the syntax. The record type descriptors are
;;; ordinary R6RS descriptors, so they are not sealed or opaque.
(library (srfi 131)
  (export define-record-type)
  (import (except (rnrs) define-record-type))

  ;; The index of NAME in NAMES, which are the own fields of a type.
  (define (own-index name names)
    (let loop ([l names] [i 0])
      (cond [(null? l) (assertion-violation 'define-record-type "unknown field" name)]
            [(eq? (car l) name) i]
            [else (loop (cdr l) (+ i 1))])))

  ;; The field names of RTD and its ancestors, parent's first.
  (define (all-field-names rtd)
    (if rtd
        (append (all-field-names (record-type-parent rtd))
                (vector->list (record-type-field-names rtd)))
        '()))

  ;; A constructor for RTD. LISTED is #f for a bare constructor name, or the list of field names
  ;; the constructor takes, in order. Other fields are #f.
  (define (make-err5rs-constructor rtd listed)
    (let* ([full (all-field-names rtd)]
           [n (length full)]
           [positions (if listed
                          (map (lambda (f) (own-index f full)) listed)
                          (let loop ([i 0]) (if (= i n) '() (cons i (loop (+ i 1))))))]
           [count (length positions)]
           [mk (record-constructor (make-record-constructor-descriptor rtd #f #f))])
      (lambda args
        (unless (= (length args) count)
          (assertion-violation 'constructor "wrong number of arguments" args))
        (let ([v (make-vector n #f)])
          (let loop ([ps positions] [as args])
            (unless (null? ps)
              (vector-set! v (car ps) (car as))
              (loop (cdr ps) (cdr as))))
          (apply mk (vector->list v))))))

  (define-syntax %field-spec
    (syntax-rules ()
      [(_ (fname aname)) '(immutable fname)]
      [(_ (fname aname mname)) '(mutable fname)]))

  (define-syntax %define-field
    (syntax-rules ()
      [(_ type names (fname aname))
       (define aname (record-accessor type (own-index 'fname names)))]
      [(_ type names (fname aname mname))
       (begin
         (define aname (record-accessor type (own-index 'fname names)))
         (define mname (record-mutator type (own-index 'fname names))))]))

  (define-syntax define-record-type
    (lambda (stx)
      (define (constructor-def ctor tname)
        (syntax-case ctor ()
          [#f #'(begin)]
          [(cname cfield ...)
           (with-syntax ([tname tname])
             #'(define cname (make-err5rs-constructor tname '(cfield ...))))]
          [cname
           (with-syntax ([tname tname])
             #'(define cname (make-err5rs-constructor tname #f)))]))
      (define (predicate-def pred tname)
        (syntax-case pred ()
          [#f #'(begin)]
          [pname
           (with-syntax ([tname tname])
             #'(define pname (record-predicate tname)))]))
      (define (field-name f)
        (syntax-case f () [(fname . rest) #'fname]))
      (define (build tname parent ctor pred fields)
        (let ([fnames (map field-name fields)])
          (with-syntax ([tname tname]
                        [parent parent]
                        [(fspec ...) fields]
                        [(fname ...) fnames]
                        [ctor-def (constructor-def ctor tname)]
                        [pred-def (predicate-def pred tname)])
            (with-syntax ([names #'(quote (fname ...))])
              #'(begin
                  (define tname
                    (make-record-type-descriptor 'tname parent #f #f #f
                                                 (vector (%field-spec fspec) ...)))
                  ctor-def
                  pred-def
                  (%define-field tname names fspec) ...)))))
      (syntax-case stx ()
        [(_ (tname parent) ctor pred field ...)
         (build #'tname #'parent #'ctor #'pred #'(field ...))]
        [(_ tname ctor pred field ...)
         (build #'tname #'#f #'ctor #'pred #'(field ...))])))
  )
