;;; SRFI 136 tests: inheritance, constructor forms, abstract types, unnamed fields, the type
;;; name keyword and the procedural layer.
(import (except (rnrs) define-record-type record? record-type-descriptor?
          record-type-descriptor record-type-name record-type-parent
          make-record-type-descriptor)
  (prefix (only (rnrs) record-type-descriptor record-rtd) r6:)
  (srfi 64)
  (srfi 136))

(test-begin "srfi 136")

(define-record-type <point> (make-point x y) point?
  (x point-x set-point-x!)
  (y point-y))

(define-record-type (<color-point> <point>) (make-color-point x y color) color-point?
  (color point-color))

(define-record-type (<point3> <color-point>) make-point3 point3?
  (z point-z))

(test-group "basic"
  (let ([p (make-point 1 2)])
    (test-assert (point? p))
    (test-equal 1 (point-x p))
    (test-equal 2 (point-y p))
    (set-point-x! p 10)
    (test-equal 10 (point-x p))
    (test-assert (not (point? 'x)))
    (test-assert (not (color-point? p)))))

(test-group "inheritance"
  (let ([c (make-color-point 3 4 'red)])
    (test-assert (point? c))
    (test-assert (color-point? c))
    (test-equal 3 (point-x c))
    (test-equal 'red (point-color c)))
  (let ([p (make-point3 1 2 'blue 9)])
    (test-assert (point? p))
    (test-assert (color-point? p))
    (test-assert (point3? p))
    (test-equal '(1 2 blue 9) (list (point-x p) (point-y p) (point-color p) (point-z p)))))

(test-group "constructor forms"
  ;; Constructor arguments may name the field or its accessor, in any order, or skip a field.
  (define-record-type <pair> (make-pair second-of first) pair? (first first-of) (second second-of))
  (let ([p (make-pair 2 1)])
    (test-equal 1 (first-of p))
    (test-equal 2 (second-of p)))
  (define-record-type <partial> (make-partial a) partial? (a partial-a) (b partial-b partial-b-set!))
  (let ([p (make-partial 1)])
    (partial-b-set! p 2)
    (test-equal '(1 2) (list (partial-a p) (partial-b p))))
  ;; The parent's arguments are positional; their names do not matter.
  (define-record-type (<child> <pair>) (make-child u v c) child? (c child-c))
  (let ([c (make-child 'second 'first 'c)])
    (test-equal 'first (first-of c))
    (test-equal 'second (second-of c))
    (test-equal 'c (child-c c)))
  ;; A bare constructor name takes the parent constructor's arguments, then the new fields.
  (define-record-type (<child2> <pair>) make-child2 child2? (d child2-d))
  (let ([c (make-child2 2 1 'd)])
    (test-equal '(1 2 d) (list (first-of c) (second-of c) (child2-d c)))))

(test-group "abstract and unnamed"
  (define-record-type <base> #f base? (#f base-tag base-tag-set!))
  (define-record-type (<derived> <base>) (make-derived v) derived? (v derived-v))
  (let ([d (make-derived 5)])
    (test-assert (base? d))
    (test-equal 5 (derived-v d))
    (base-tag-set! d 'tagged)
    (test-equal 'tagged (base-tag d)))
  (test-equal '(#f) (map car (record-type-fields (<base>))))
  (define-record-type <no-pred> (make-no-pred a) #f (a no-pred-a))
  (test-equal 3 (no-pred-a (make-no-pred 3))))

(test-group "type name keyword"
  (test-assert (record-type-descriptor? (<point>)))
  (test-equal '<point> (record-type-name (<point>)))
  (test-assert (eq? (<point>) (record-type-parent (<color-point>))))
  (test-assert (not (record-type-parent (<point>))))
  (define-syntax quote-spec
    (syntax-rules () [(_ tag parent field ...) '(tag parent field ...)]))
  (test-equal '(info <point> (color point-color)) (<color-point> (quote-spec info)))
  (test-equal '(info #f (x point-x set-point-x!) (y point-y)) (<point> (quote-spec info)))
  ;; Used as a variable, the name is the R6RS record type.
  (test-assert (eq? (<point>) (r6:record-type-descriptor <point>)))
  (test-assert (eq? (<point>) (r6:record-rtd (make-point 1 2)))))

(test-group "procedural layer"
  (let ([p (make-point 1 2)])
    (test-assert (record? p))
    (test-assert (eq? (<point>) (record-type-descriptor p)))
    (test-assert ((record-type-predicate (<point>)) (make-color-point 1 2 'c)))
    (let ([fields (record-type-fields (<point>))])
      (test-equal '(x y) (map car fields))
      (test-equal 1 ((cadr (car fields)) p))
      (test-assert (procedure? (caddr (car fields))))
      (test-assert (not (caddr (cadr fields))))))
  (test-equal '(color) (map car (record-type-fields (<color-point>))))
  (let* ([rtd (make-record-type-descriptor 'thing '(a (immutable b) (mutable c)))]
         [r (make-record rtd (vector 1 2 3))]
         [fields (record-type-fields rtd)])
    (test-equal 'thing (record-type-name rtd))
    (test-assert ((record-type-predicate rtd) r))
    (test-equal '(a b c) (map car fields))
    (test-equal '(1 2 3) (map (lambda (f) ((cadr f) r)) fields))
    (test-equal '(#t #f #t) (map (lambda (f) (and (caddr f) #t)) fields))
    (test-error (make-record rtd (vector 1 2))))
  (let* ([sub (make-record-type-descriptor 'sub '(d) (<point>))]
         [r (make-record sub (vector 1 2 3))])
    (test-assert (point? r))
    (test-equal 1 (point-x r))
    (test-assert (eq? (<point>) (record-type-parent sub)))))

(test-end "srfi 136")
