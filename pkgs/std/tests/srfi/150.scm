;;; SRFI 150 tests: define-record-type with inheritance and omitted parts.
(import (rnrs) (srfi 64) (srfi 150))

(test-begin "srfi 150")

(define-record-type <point> (make-point x y) point? (x point-x) (y point-y point-y-set!))

(test-group "basic record"
  (let ((p (make-point 1 2)))
    (test-equal #t (point? p))
    (test-equal #f (point? '(1 2)))
    (test-equal 1 (point-x p))
    (point-y-set! p 20)
    (test-equal 20 (point-y p))))

(define-record-type <pair2> (make-pair2 b a) #f (a car2) (b cdr2))

(test-group "constructor with explicit field order"
  (test-equal '(2 1) (let ((p (make-pair2 1 2))) (list (car2 p) (cdr2 p)))))

(define-record-type (<child> <point>) (make-child x y z) child? (z child-z))

(test-group "inheritance"
  (let ((c (make-child 1 2 3)))
    (test-equal 3 (child-z c))
    (test-equal 1 (point-x c))
    (test-equal #t (point? c))
    (test-equal #t (child? c))
    (test-equal #f (child? (make-point 4 5)))))

(define-record-type <nocons> #f nocon? (a nocon-a))

(test-group "omitted constructor"
  (test-equal #f (nocon? 7)))

(define-record-type <constf> (make-constf "slot") constf? ("slot" constf-ref))

(test-group "constant field name"
  (test-equal 99 (constf-ref (make-constf 99))))

(define-record-type <rec> (make-rec field1 field2) rec? (field1 rec-field1) (field2 rec-field2))

(test-group "specification example"
  (let ((r (make-rec 'a 'b)))
    (test-equal 'a (rec-field1 r))
    (test-equal 'b (rec-field2 r))))

(test-end "srfi 150")
