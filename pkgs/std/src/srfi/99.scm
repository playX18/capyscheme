;;; SRFI 99: ERR5RS Records.
;;;
;;; Three layers over Capy's R6RS record core, which is imported as (core records): the
;;; procedural layer (make-rtd and the rtd-* procedures), the inspection layer (record?,
;;; record-rtd and the rtd-name family) and the syntactic define-record-type with single
;;; inheritance and implicit naming. The syntactic layer builds its expansion from the source
;;; datum, because nested syntax-rules helpers in templates are not expanded by Capy.
;;;
;;; Deviations from the specification:
;;; - Errors are raised as (cons (quote srfi-99-error) irritants), not as SRFI 34 conditions.

(define-library (srfi 99)
  (export make-rtd rtd? rtd-constructor rtd-predicate rtd-accessor
          rtd-mutator record? record-rtd rtd-name rtd-parent
          rtd-field-names rtd-all-field-names rtd-field-mutable?
          define-record-type)
  (import (scheme base)
          (rename (core records)
                  (make-record-type-descriptor core:make-rtd)
                  (record-type-descriptor? core:rtd?)
                  (record-constructor core:record-constructor)
                  (make-record-constructor-descriptor core:make-cons-desc)
                  (record-predicate core:record-predicate)
                  (record-accessor core:record-accessor)
                  (record-mutator core:record-mutator)
                  (record? core:record?)
                  (record-rtd core:record-rtd)
                  (record-type-name core:record-type-name)
                  (record-type-parent core:record-type-parent)
                  (record-type-field-names core:record-type-field-names)
                  (record-field-mutable? core:record-field-mutable?)))
  (begin
    (define (%fail . args) (raise (cons 'srfi-99-error args)))

    ;; ---- procedural layer ----
    (define (make-rtd name fieldspecs . rest)
      (if (not (symbol? name))
          (apply %fail 'make-rtd "name must be a symbol" name rest))
      (if (not (vector? fieldspecs))
          (apply %fail 'make-rtd "fieldspecs must be a vector" fieldspecs rest))
      (let ((parent (if (null? rest) #f (car rest))))
        (if (and parent (not (core:rtd? parent)))
            (apply %fail 'make-rtd "parent must be an rtd or #f" parent rest))
        (let ((seen '()))
          (vector-for-each
           (lambda (fs)
             (let ((fname (cond ((symbol? fs) fs)
                                ((and (pair? fs) (memq (car fs) '(mutable immutable))
                                      (pair? (cdr fs)) (symbol? (cadr fs))
                                      (null? (cddr fs))) (cadr fs))
                                (else (%fail 'make-rtd "bad fieldspec" fs)))))
               (if (memq fname seen)
                   (%fail 'make-rtd "duplicate field" fname))
               (set! seen (cons fname seen))))
           fieldspecs))
        (core:make-rtd name parent #f #f #f
                       (list->vector
                        (map (lambda (fs)
                               (cond ((symbol? fs) (list 'mutable fs))
                                     ((eq? (car fs) 'mutable) fs)
                                     (else (list 'immutable (cadr fs)))))
                             (vector->list fieldspecs))))))

    (define (rtd? obj) (core:rtd? obj))

    (define (rtd-all-field-names rtd)
      (if (not (core:rtd? rtd))
          (%fail 'rtd-all-field-names "not an rtd" rtd))
      (let loop ((r rtd) (acc '()))
        (let ((names (append (vector->list (core:record-type-field-names r))
                             acc)))
          (let ((parent (core:record-type-parent r)))
            (if parent (loop parent names) (list->vector names))))))

    (define (%field-index who rtd field)
      (if (not (symbol? field))
          (%fail who "field must be a symbol" field))
      (let ((names (vector->list (rtd-all-field-names rtd))))
        (let loop ((ns names) (i 0) (found #f))
          (if (null? ns)
              (if found
                  found
                  (%fail who "unknown field" field))
              (loop (cdr ns) (+ i 1)
                    (if (eq? (car ns) field) i found))))))

    (define (%count-occurrences all n)
      (let c ((ns all) (k 0))
        (if (null? ns)
            k
            (c (cdr ns) (if (eq? (car ns) n) (+ k 1) k)))))

    (define (%checked-index who rtd all n)
      (if (not (symbol? n))
          (%fail who "fieldspecs must be symbols" n))
      (let ((count (%count-occurrences all n)))
        (if (not (= count 1))
            (%fail who (if (zero? count)
                           "unknown field"
                           "shadowed field")
                     n)))
      (%field-index who rtd n))

    (define (rtd-constructor rtd . rest)
      (if (not (core:rtd? rtd))
          (apply %fail 'rtd-constructor "not an rtd" rtd rest))
      (if (null? rest)
          (core:record-constructor (core:make-cons-desc rtd #f #f))
          (begin
            (if (not (null? (cdr rest)))
                (apply %fail 'rtd-constructor "too many arguments" rest))
            (let ((fieldspecs (car rest)))
              (if (not (vector? fieldspecs))
                  (%fail 'rtd-constructor "fieldspecs must be a vector"
                         fieldspecs))
              (let ((names (vector->list fieldspecs)))
                (let ((all (vector->list (rtd-all-field-names rtd))))
                  (let ((indexes
                         (map (lambda (n)
                                (%checked-index 'rtd-constructor
                                                rtd all n))
                              names)))
                    (let ((maker (core:record-constructor
                                  (core:make-cons-desc rtd #f #f)))
                          (k (length names))
                          (n (length all)))
                      (lambda args
                        (if (not (= (length args) k))
                            (apply %fail 'rtd-constructor
                                   "wrong number of arguments" args))
                        (let ((buf (make-vector n #f)))
                          (for-each (lambda (arg i)
                                      (vector-set! buf i arg))
                                    args indexes)
                          (apply maker
                                 (vector->list buf))))))))))))

    (define (rtd-predicate rtd)
      (if (not (core:rtd? rtd))
          (%fail 'rtd-predicate "not an rtd" rtd))
      (core:record-predicate rtd))

    ;; Finds the nearest rtd (starting from RTD and walking up through
    ;; parents) that declares FIELD itself, returning (owning-rtd . index).
    ;; Shadowed parent fields resolve to the most derived declaration.
    (define (%owning-rtd who rtd field)
      (if (not (symbol? field))
          (%fail who "field must be a symbol" field))
      (let loop ((r rtd))
        (if (not (core:rtd? r))
            (%fail who "unknown field" field))
        (let ((names (vector->list (core:record-type-field-names r))))
          (let scan ((ns names) (i 0))
            (cond ((null? ns)
                   (loop (core:record-type-parent r)))
                  ((eq? (car ns) field)
                   (cons r i))
                  (else (scan (cdr ns) (+ i 1))))))))

    (define (rtd-accessor rtd field)
      (let ((own (%owning-rtd 'rtd-accessor rtd field)))
        (core:record-accessor (car own) (cdr own))))

    (define (rtd-mutator rtd field)
      (let ((own (%owning-rtd 'rtd-mutator rtd field)))
        (if (not (core:record-field-mutable? (car own) (cdr own)))
            (%fail 'rtd-mutator "field is immutable" field))
        (core:record-mutator (car own) (cdr own))))

    ;; ---- inspection layer ----
    (define (record? obj) (core:record? obj))
    (define (record-rtd record) (core:record-rtd record))
    (define (rtd-name rtd) (core:record-type-name rtd))
    (define (rtd-parent rtd) (core:record-type-parent rtd))
    (define (rtd-field-names rtd) (core:record-type-field-names rtd))
    (define (rtd-field-mutable? rtd field)
      (let ((own (%owning-rtd 'rtd-field-mutable? rtd field)))
        (core:record-field-mutable? (car own) (cdr own))))

    ;; ---- syntactic layer ----
    (define (%implicit-name . parts)
      (string->symbol (apply string-append parts)))

    (define (%all-symbols? rest)
      (or (null? rest)
          (and (symbol? (car rest))
               (%all-symbols? (cdr rest)))))

    ;; Parses one field spec into (name accessor-or-#f mutator-or-#f).
    ;; Bare NAME is immutable with an implicit accessor.  (NAME) is
    ;; mutable with implicit accessor and mutator.  Longer specs give
    ;; explicit names; a two-element spec has no mutator.
    (define (%parse-field-spec tname fs bad)
      (cond ((symbol? fs)
             (list fs (%implicit-name tname "-" (symbol->string fs)) #f))
            ((and (pair? fs)
                  (symbol? (car fs))
                  (list? (cdr fs))
                  (<= (length fs) 3)
                  (%all-symbols? (cdr fs)))
             (let ((aname (if (> (length fs) 1)
                              (cadr fs)
                              (%implicit-name tname "-"
                                              (symbol->string (car fs)))))
                   (mname (if (> (length fs) 2)
                              (caddr fs)
                              (if (= (length fs) 2)
                                  #f
                                  (%implicit-name tname "-"
                                                  (symbol->string
                                                   (car fs))
                                                  "-set!")))))
               (list (car fs) aname mname)))
            (else (bad "bad field spec" fs))))

    (define-syntax define-record-type
      (lambda (form)
        (let ((src (syntax->datum form)))
          (define (bad . why)
            (raise (cons 'srfi-99-error (cons 'define-record-type why))))
          (if (or (not (list? src)) (< (length src) 3))
              (bad "bad record-type definition" src))
          (let ((type-spec (list-ref src 1))
                (ctor-spec (list-ref src 2))
                (pred-spec (list-ref src 3))
                (field-specs (list-tail src 4)))
            (let ((type-name
                   (cond ((symbol? type-spec) type-spec)
                         ((and (pair? type-spec) (symbol? (car type-spec))
                               (list? (cdr type-spec))) (car type-spec))
                         (else (bad "bad type spec" type-spec))))
                  (parent-expr
                   (cond ((symbol? type-spec) #f)
                         ((null? (cdr type-spec)) #f)
                         ((null? (cddr type-spec)) (cadr type-spec))
                         (else (bad "bad type spec" type-spec))))
                  (tname (if (symbol? type-spec)
                             (symbol->string type-spec)
                             (symbol->string (car type-spec)))))
              (let ((ctor-names
                     (cond ((eq? ctor-spec #f) '())
                           ((eq? ctor-spec #t)
                            (list (%implicit-name "make-" tname)))
                           ((symbol? ctor-spec) (list ctor-spec))
                           ((and (pair? ctor-spec) (symbol? (car ctor-spec)))
                            (list (car ctor-spec)))
                           (else (bad "bad constructor spec" ctor-spec))))
                    (ctor-fields
                     (cond ((or (eq? ctor-spec #f) (eq? ctor-spec #t)
                                (symbol? ctor-spec)) #f)
                           ((and (pair? ctor-spec) (symbol? (car ctor-spec)))
                            (list->vector (cdr ctor-spec)))
                           (else (bad "bad constructor spec" ctor-spec))))
                    (pred-name
                     (cond ((eq? pred-spec #f) #f)
                           ((eq? pred-spec #t)
                            (%implicit-name tname "?"))
                           ((symbol? pred-spec) pred-spec)
                           (else (bad "bad predicate spec" pred-spec)))))
                (let ((parsed-fields
                       (map (lambda (fs)
                              (%parse-field-spec tname fs bad))
                            field-specs)))
                  (let* ((rtd-fields
                          (list->vector
                           (map (lambda (pf)
                                  (if (caddr pf)
                                      (list 'mutable (car pf))
                                      (list 'immutable (car pf))))
                                parsed-fields)))
                        (mk-rtd-def
                         (list 'define type-name
                               (list 'make-rtd
                                     (list 'quote type-name)
                                     (list 'quote rtd-fields)
                                     (if parent-expr parent-expr #f))))
                        (mk-ctor-defs
                         (if (null? ctor-names)
                             '()
                             (list (list 'define (car ctor-names)
                                         (if ctor-fields
                                             (list 'rtd-constructor
                                                   type-name
                                                   (list 'quote
                                                         ctor-fields))
                                             (list 'rtd-constructor
                                                   type-name))))))
                        (mk-pred-defs
                         (if pred-name
                             (list (list 'define pred-name
                                         (list 'rtd-predicate type-name)))
                             '()))
                        (mk-field-defs
                         (apply
                          append
                          (map (lambda (pf)
                                 (let ((aname (cadr pf))
                                       (mname (caddr pf)))
                                   (append
                                    (if aname
                                        (list
                                         (list 'define aname
                                               (list 'rtd-accessor
                                                     type-name
                                                     (list 'quote
                                                           (car pf)))))
                                        '())
                                    (if mname
                                        (list
                                         (list 'define mname
                                               (list 'rtd-mutator
                                                     type-name
                                                     (list 'quote
                                                           (car pf)))))
                                        '()))))
                               parsed-fields))))
                    (datum->syntax
                     form
                     (append (list 'begin mk-rtd-def)
                             mk-ctor-defs
                             mk-pred-defs
                             mk-field-defs))))))))))))
