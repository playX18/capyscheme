;;; SRFI 160 tests: the core operations of the homogeneous vector libraries (u8 to f64).
(import (rnrs) (srfi 64) (srfi 160) (prefix (srfi 4) srfi4:))

(test-begin "srfi 160")

(test-group "constructors and accessors"
  (test-equal '(1 2 3) (u8vector->list (u8vector 1 2 3)))
  (test-equal 3 (s16vector-length (make-s16vector 3 -1)))
  (test-equal -1 (s16vector-ref (make-s16vector 3 -1) 2))
  (test-equal '(1.5 2.5) (f64vector->list (f64vector 1.5 2.5)))
  (test-equal '(7 8) (u32vector->list (list->u32vector '(7 8))))
  (test-equal #t (u16vector? (make-u16vector 0)))
  (test-equal #f (u16vector? (make-s16vector 0))))

(test-group "same objects as SRFI 4"
  (let ([v (srfi4:s16vector 4 -4)])
    (test-equal #t (s16vector? v))
    (test-equal -4 (s16vector-ref v 1))
    (s16vector-set! v 0 9)
    (test-equal 9 (srfi4:s16vector-ref v 0))))

(test-group "ranges"
  (test-equal '(2 3) (u8vector->list (u8vector 1 2 3 4) 1 3))
  (test-equal '(3 4) (u8vector->list (u8vector 1 2 3 4) 2))
  (test-equal '(2 3) (u8vector->list (u8vector 1 2 3 4) 1 3)))

(test-group "copy and append"
  (let ([v (u8vector 1 2 3 4)])
    (test-equal '(2 3) (u8vector->list (u8vector-copy v 1 3)))
    (test-equal '(1 2 3 4) (u8vector->list (u8vector-copy v)))
    (test-equal #f (eq? v (u8vector-copy v)))
    (test-equal '(1 2 3 4 5) (u8vector->list (u8vector-append (u8vector 1 2) (u8vector 3 4 5))))
    (test-equal '(1 2 3) (u8vector->list (u8vector-append (u8vector) (u8vector 1 2 3))))))

(test-group "copy! with overlap"
  (let ([v (u8vector 1 2 3 4 5)])
    (u8vector-copy! v 1 v 0 3)
    (test-equal '(1 1 2 3 5) (u8vector->list v)))
  (let ([dst (f32vector 0. 0. 0.)])
    (f32vector-copy! dst 1 (f32vector 7. 8.))
    (test-equal '(0. 7. 8.) (f32vector->list dst))))

(test-group "fill and empty"
  (let ([v (s32vector 1 2 3 4)])
    (s32vector-fill! v 0 1 3)
    (test-equal '(1 0 0 4) (s32vector->list v)))
  (test-equal #t (u8vector-empty? (u8vector)))
  (test-equal #f (u8vector-empty? (u8vector 0))))

(test-group "comparison"
  (test-equal #t (u8vector= (u8vector 1 2) (u8vector 1 2)))
  (test-equal #f (u8vector= (u8vector 1 2) (u8vector 1 3)))
  (test-equal #f (u8vector= (u8vector 1) (u8vector 1 2)))
  (test-equal #t (u8vector=)))

(test-group "map, for-each, fold"
  (test-equal '(2 4 6) (u8vector->list (u8vector-map (lambda (x) (* 2 x)) (u8vector 1 2 3))))
  (test-equal '(5 7) (u16vector->list (u16vector-map + (u16vector 1 2) (u16vector 4 5))))
  (test-equal 10 (let ([s 0]) (u8vector-for-each (lambda (x) (set! s (+ s x))) (u8vector 1 2 3 4)) s))
  (test-equal 10 (u8vector-fold + 0 (u8vector 1 2 3 4)))
  (test-equal '(4 3 2 1) (u8vector-fold (lambda (x a) (cons x a)) '() (u8vector 1 2 3 4)))
  (test-equal '(1 2 3 4) (u8vector-fold-right (lambda (x a) (cons x a)) '() (u8vector 1 2 3 4)))
  (test-equal '(5 7 9) (u8vector->list (u8vector-map + (u8vector 1 2 3) (u8vector 4 5 6 7)))))

(test-group "in-place map and reverse"
  (let ([v (u8vector 1 2 3)])
    (u8vector-map! (lambda (x) (+ x 10)) v)
    (test-equal '(11 12 13) (u8vector->list v)))
  (test-equal '(3 2 1) (u8vector->list (u8vector-reverse-copy (u8vector 1 2 3)))))

(test-group "vector conversion"
  (test-equal #(1 2 3) (u8vector->vector (u8vector 1 2 3)))
  (test-equal '(4 5) (u8vector->list (vector->u8vector #(0 4 5) 1))))

(test-end "srfi 160")
