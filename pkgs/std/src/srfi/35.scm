;;; SRFI 35: Conditions.
;;;
;;; Condition types form a tree rooted at &condition, and each type records the full list of its
;;; fields, inherited ones included. A condition is a list of (type . field-alist) components, so
;;; a compound condition is just the concatenation of its parts. The `condition` macro fills a
;;; field that a block leaves out from a sibling block that supplies it.
;;;
;;; Deviations from the specification:
;;; - The library is an R7RS define-library over (scheme base), not R6RS. Its names overlap the
;;;   R6RS condition library, so code that imports both needs an `except`.
;;; - Errors from bad arguments are `error` calls with a message beginning "srfi-35:".
(define-library (srfi 35)
  (import (scheme base) (scheme cxr))
  (export make-condition-type condition-type?
          make-condition condition?
          condition-has-type? condition-ref
          make-compound-condition extract-condition
          condition define-condition-type
          &condition
          &message message-condition? condition-message
          &serious serious-condition?
          &error error?)
  (begin
    (define-record-type <condition-type>
      (%make-condition-type name parent own-fields all-fields)
      condition-type?
      (name %ctype-name)
      (parent %ctype-parent)
      (own-fields %ctype-own-fields)
      (all-fields %ctype-all-fields))

    (define (make-condition-type id parent field-names)
      (if (not (symbol? id))
          (error "srfi-35: condition type id must be a symbol" id)
          (if (and parent (not (condition-type? parent)))
              (error "srfi-35: parent must be a condition type" parent)
              (if (not (and (list? field-names)
                            (let loop ((fs field-names))
                              (or (null? fs)
                                  (and (symbol? (car fs))
                                       (loop (cdr fs)))))))
                  (error "srfi-35: field names must be a list of symbols"
                         field-names)
                  (let ((inherited (if parent (%ctype-all-fields parent) '())))
                    (if (let loop ((fs field-names))
                          (and (pair? fs)
                               (or (memq (car fs) inherited)
                                   (let dup ((rest (cdr fs)))
                                     (and (pair? rest)
                                          (or (eq? (car fs) (car rest))
                                               (dup (cdr rest)))))
                                   (loop (cdr fs)))))
                        (error "srfi-35: field names must be disjoint from ancestors"
                               field-names)
                        (%make-condition-type id parent field-names
                                              (append inherited field-names))))))))

    (define (%check-type t who)
      (if (condition-type? t)
          t
          (error "srfi-35: not a condition type" who t)))

    (define (%subtype-or-self? t ancestor)
      (let loop ((x t))
        (cond ((not x) #f)
              ((eq? x ancestor) #t)
              (else (loop (%ctype-parent x))))))

    (define-record-type <condition>
      (%make-raw-condition components)
      %condition-record?
      (components %condition-components))

    (define (%check-condition c who)
      (if (%condition-record? c)
          c
          (error "srfi-35: not a condition" who c)))

    (define (%alist-get alist field)
      (let loop ((a alist))
        (cond ((null? a) #f)
              ((eq? (caar a) field) (car a))
              (else (loop (cdr a))))))

    (define (make-condition type . field-name/values)
      (%check-type type 'make-condition)
      (let ((need (%ctype-all-fields type)))
        (let loop ((rest field-name/values) (seen '()) (alist '()))
          (if (null? rest)
              (if (= (length seen) (length need))
                  (%make-raw-condition (list (cons type alist)))
                  (error "srfi-35: missing fields for condition type"
                         type need seen))
              (if (null? (cdr rest))
                  (error "srfi-35: field name without value" (car rest))
                  (let ((field (car rest)) (value (cadr rest)))
                    (if (not (symbol? field))
                        (error "srfi-35: field name must be a symbol" field)
                        (if (or (not (memq field need)) (memq field seen))
                            (error "srfi-35: bad or duplicate field" field type)
                            (loop (cddr rest)
                                  (cons field seen)
                                  (cons (cons field value) alist))))))))))

    (define (condition-has-type? c t)
      (%check-condition c 'condition-has-type?)
      (%check-type t 'condition-has-type?)
      (let loop ((cs (%condition-components c)))
        (and (pair? cs)
             (or (%subtype-or-self? (caar cs) t)
                 (loop (cdr cs))))))

    (define (condition-ref c field)
      (%check-condition c 'condition-ref)
      (if (not (symbol? field))
          (error "srfi-35: field name must be a symbol" field)
          (let loop ((cs (%condition-components c)))
            (if (null? cs)
                (error "srfi-35: condition has no such field" field)
                (let ((entry (%alist-get (cdar cs) field)))
                  (if entry
                      (cdr entry)
                      (loop (cdr cs))))))))

    (define (make-compound-condition c . rest)
      (%check-condition c 'make-compound-condition)
      (let loop ((cs rest) (acc (%condition-components c)))
        (if (null? cs)
            (%make-raw-condition acc)
            (begin
              (%check-condition (car cs) 'make-compound-condition)
              (loop (cdr cs) (append acc (%condition-components (car cs))))))))

    (define (extract-condition c t)
      (%check-condition c 'extract-condition)
      (%check-type t 'extract-condition)
      (let loop ((cs (%condition-components c)))
        (if (null? cs)
            (error "srfi-35: condition does not belong to type" t)
            (if (%subtype-or-self? (caar cs) t)
                (let ((need (%ctype-all-fields t)))
                  (let fill ((fs need) (pairs '()))
                    (if (null? fs)
                        (%make-raw-condition
                         (list (cons t pairs)))
                        (let ((entry (%alist-get (cdar cs) (car fs))))
                          (if (not entry)
                              (error "srfi-35: field missing for extraction"
                                     (car fs))
                              (fill (cdr fs)
                                    (cons (cons (car fs) (cdr entry))
                                          pairs)))))))
                (loop (cdr cs))))))

    (define (%condition-predicate t)
      (lambda (c) (and (%condition-record? c) (condition-has-type? c t))))

    ;; The `condition' macro: fill a missing field from the first sibling
    ;; block that provides it, then build the compound condition.
    (define (%combine-blocks blocks)
      (let ((filled
             (map (lambda (block)
                    (let ((type (car block)) (alist (cadr block)))
                      (%check-type type 'condition)
                      (let ((need (%ctype-all-fields type)))
                        (let loop ((fs need) (acc alist))
                          (if (null? fs)
                              (list type acc)
                              (if (%alist-get acc (car fs))
                                  (loop (cdr fs) acc)
                                  (let find ((others blocks))
                                    (if (null? others)
                                        (error "srfi-35: missing field value"
                                               (car fs))
                                        (let ((e (%alist-get (cadar others)
                                                             (car fs))))
                                          (if e
                                              (loop (cdr fs)
                                                    (cons (cons (car fs) (cdr e))
                                                          acc))
                                              (find (cdr others))))))))))))
                  blocks)))
        (apply make-compound-condition
               (map (lambda (fb)
                      (let loop ((fs (%ctype-all-fields (car fb))) (args '()))
                        (if (null? fs)
                            (apply make-condition (car fb) args)
                            (let ((e (%alist-get (cadr fb) (car fs))))
                              (loop (cdr fs)
                                    (append args (list (car fs) (cdr e))))))))
                    filled))))

    (define-syntax condition
      (syntax-rules ()
        ((_ (type (field val) ...) ...)
         (%combine-blocks
          (list (list type (list (cons 'field val) ...)) ...)))))

    (define-syntax %dct-scan
      (syntax-rules ()
        ((_ ct super pred (f ...) (a ...) ())
         (begin
           (define ct (make-condition-type 'ct super (list (quote f) ...)))
           (define pred (%condition-predicate ct))
           (define (a c) (condition-ref c 'f)) ...))
        ((_ ct super pred (f ...) (a ...) ((field accessor) . rest))
         (%dct-scan ct super pred (f ... field) (a ... accessor) rest))))

    (define-syntax define-condition-type
      (syntax-rules ()
        ((_ ct super pred field-spec ...)
         (%dct-scan ct super pred () () (field-spec ...)))))

    ;; Standard conditions.
    (define-condition-type &condition #f
      condition?)
    (define-condition-type &message &condition
      message-condition?
      (message condition-message))
    (define-condition-type &serious &condition
      serious-condition?)
    (define-condition-type &error &serious
      error?))
)
