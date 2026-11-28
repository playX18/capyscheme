;;; SRFI 123: Generic accessors.
;;;
;;; The getters live in a list of registered types, each with a predicate, a getter, a setter and
;;; a flag saying whether the type is sparse (a getter with a default). `ref` finds the first
;;; entry whose predicate accepts the object and calls its getter. A setter is a procedure of the
;;; object, the field and the new value, and `(setter ref)` returns the setter of `ref`, so
;;; `((setter ref) obj field value)` is the SRFI's `(set! (ref obj field) value)`.
;;;
;;; Non-opaque R6RS records are handled generically: a field named by a symbol is looked up in the
;;; record type and its ancestors, and read or written with `record-accessor` and `record-mutator`.
;;; Boxes are R6RS records with the field `*`, as the specification's examples require.
;;;
;;; Deviations from the specification:
;;; - Capy has no SRFI 17 generalized `set!`, so the setters are called as above rather than
;;;   through `(set! (ref ...) value)`.
;;; - `box`, `box?`, `unbox` and `set-box!` are provided here (SRFI 111 is not in Capy).
;;; - `define-record-type` is not provided: the specification does not define it.
(library (srfi 123)
  (export ref ref* ~ setter getter-with-setter register-getter-with-setter!
          box box? unbox set-box!)
  (import (rnrs))

  (define-record-type (box-rec %make-box box?)
    (fields (mutable * unbox set-box!)))

  (define (box value) (%make-box value))

  ;; Registered types, newest first. Each entry is (predicate getter setter sparse?).
  (define %types '())
  ;; Pairs of a getter and its setter.
  (define %setters '())

  (define (getter-with-setter get set)
    (set! %setters (cons (cons get set) %setters))
    get)

  (define (setter get)
    (let ([e (assq get %setters)])
      (if e (cdr e) (assertion-violation 'setter "no setter registered for" get))))

  (define (register-getter-with-setter! pred get sparse?)
    (set! %types (cons (list pred get (setter get) sparse?) %types)))

  (define (find-type obj)
    (let loop ([ts %types])
      (cond [(null? ts) (assertion-violation 'ref "no accessor for object" obj)]
            [((car (car ts)) obj) (car ts)]
            [else (loop (cdr ts))])))

  (define %absent (list 'absent))

  (define ref
    (case-lambda
      [(obj field)
       (let ([t (find-type obj)])
         (if (cadddr t)
             (let ([v ((cadr t) obj field %absent)])
               (if (eq? v %absent)
                   (assertion-violation 'ref "no such field" obj field)
                   v))
             ((cadr t) obj field)))]
      [(obj field default)
       (let ([t (find-type obj)])
         (if (cadddr t)
             ((cadr t) obj field default)
             (assertion-violation 'ref "default given for a non-sparse object" obj)))]))

  (define (ref* obj field . fields)
    (let loop ([o (ref obj field)] [fs fields])
      (if (null? fs) o (loop (ref o (car fs)) (cdr fs)))))

  (define ~ ref*)

  (define (ref-set! obj field value)
    ((caddr (find-type obj)) obj field value))

  (define (ref*-set! obj . args)
    ;; ARGS are field ... value.
    (let loop ([o obj] [as args])
      (if (null? (cddr as))
          (ref-set! o (car as) (cadr as))
          (loop (ref o (car as)) (cdr as)))))

  (getter-with-setter ref (lambda (obj field value) (ref-set! obj field value)))
  (getter-with-setter ref* ref*-set!)

  ;; Pairs: 'car, 'cdr and list indices.
  (register-getter-with-setter!
    pair?
    (getter-with-setter
      (lambda (obj field)
        (cond [(eq? field 'car) (car obj)]
              [(eq? field 'cdr) (cdr obj)]
              [(and (fixnum? field) (fx>=? field 0)) (list-ref obj field)]
              [else (assertion-violation 'ref "bad pair field" field)]))
      (lambda (obj field value)
        (cond [(eq? field 'car) (set-car! obj value)]
              [(eq? field 'cdr) (set-cdr! obj value)]
              [(and (fixnum? field) (fx>=? field 0)) (set-car! (list-tail obj field) value)]
              [else (assertion-violation 'setter "bad pair field" field)])))
    #f)

  (register-getter-with-setter!
    vector?
    (getter-with-setter
      (lambda (obj field) (vector-ref obj field))
      (lambda (obj field value) (vector-set! obj field value)))
    #f)

  (register-getter-with-setter!
    string?
    (getter-with-setter
      (lambda (obj field) (string-ref obj field))
      (lambda (obj field value) (string-set! obj field value)))
    #f)

  (register-getter-with-setter!
    bytevector?
    (getter-with-setter
      (lambda (obj field) (bytevector-u8-ref obj field))
      (lambda (obj field value) (bytevector-u8-set! obj field value)))
    #f)

  (register-getter-with-setter!
    hashtable?
    (getter-with-setter
      (lambda (obj key . default)
        (cond [(hashtable-contains? obj key) (hashtable-ref obj key #f)]
              [(pair? default) (car default)]
              [else (assertion-violation 'ref "no such key" key)]))
      (lambda (obj key value) (hashtable-set! obj key value)))
    #t)

  ;; The rtd of R6RS record RTD's field NAME, with its index in that type and the type.
  (define (find-record-field rtd name)
    (and rtd
         (let* ([names (vector->list (record-type-field-names rtd))]
                [i (let loop ([l names] [i 0])
                     (cond [(null? l) #f]
                           [(eq? (car l) name) i]
                           [else (loop (cdr l) (+ i 1))]))])
           (if i
               (cons rtd i)
               (find-record-field (record-type-parent rtd) name)))))

  ;; Records are generic: any non-opaque record, with the field named by a symbol.
  (register-getter-with-setter!
    (lambda (obj) (and (record? obj) (not (record-type-opaque? (record-rtd obj)))))
    (getter-with-setter
      (lambda (obj field)
        (let ([found (find-record-field (record-rtd obj) field)])
          (unless found (assertion-violation 'ref "unknown record field" field))
          ((record-accessor (car found) (cdr found)) obj)))
      (lambda (obj field value)
        (let ([found (find-record-field (record-rtd obj) field)])
          (unless (and found (record-field-mutable? (car found) (cdr found)))
            (assertion-violation 'setter "unknown or read-only record field" field))
          ((record-mutator (car found) (cdr found)) obj value))))
    #f)

  ;; Boxes are records, so they have the generic record accessor with the field `*`. The box
  ;; predicate is registered first so that it is checked before the generic record entry.
  )
