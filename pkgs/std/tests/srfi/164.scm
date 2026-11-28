;;; SRFI 164 tests: the specification's examples, every exported procedure, uniform-vector and
;;; string storage, index ranges and errors.
(import (except (scheme base) set!)
        (only (rnrs conditions) message-condition? condition-message irritants-condition?
              condition-irritants)
        (srfi 4)
        (srfi 17)
        (srfi 64)
        (srfi 164))

(test-begin "srfi 164")

(define (check name got want)
  (test-equal name want got))

;; ---- shapes ----
(check "shape-rank" (array-rank (make-array (shape 1 2 3 4) 0)) 2)
(check "start" (array-start (make-array (shape 4 7 1 2) 0) 0) 4)
(check "end" (array-end (make-array (shape 4 7 1 2) 0) 1) 2)
(check "size" (array-size (make-array (shape 4 7 1 2) 0)) 3)
(check "shape-roundtrip"
       (let ((s (array-shape (make-array (shape 4 7 1 2) 0))))
         (list (array-ref s 0 0) (array-ref s 0 1)
               (array-ref s 1 0) (array-ref s 1 1)))
       '(4 7 1 2))
(check "shape-spec-list"
       (array-size (make-array '#((1 3) (0 3)) 0))
       6)
(check "shape-spec-mixed"
       (array-size (make-array '#(2 (0 3)) 0))
       6)
(check "shape-from-shape"
       (array-size (make-array (array-shape (make-array (shape 1 4 0 4) 0))
                               0))
       12)

;; ---- construction ----
(check "make-array-cycle"
       (array-flatten (make-array '#(2 4) 1 2 3 4 5))
       '#(1 2 3 4 5 1 2 3))
(check "array-ctor"
       (let ((a (array (shape 0 2 0 3) 'uno 'dos 'tres 'cuatro 'cinco 'seis)))
         (list (array-ref a 1 0) (array-ref a (vector 1 1))))
       '(cuatro cinco))
(check "index-array"
       (array-flatten (index-array (shape 1 3 2 6)))
       '#(0 1 2 3 4 5 6 7))
(check "array?-vec" (array? '#(1 2)) #t)
(check "array?-arr" (array? (make-array '#(2 2) 0)) #t)
(check "array?-no" (array? 42) #f)
(check "rank0-rank" (array-rank 7) 0)
(check "rank0-size" (array-size 7) 1)

;; ---- the spec's 3x4 example array ----
(define arr
  (array (shape 1 4 0 4) 10 11 12 13 20 21 22 23 30 31 32 33))
(check "ref" (array-ref arr 2 3) 23)
(check "ref-vec" (array-ref arr (vector 2 3)) 23)
(check "index-ref-scalar" (array-index-ref arr 2 3) 23)
(check "index-ref-rowvec"
       (array-flatten (array-index-ref arr 2 '#(3 1)))
       '#(23 21))
(check "index-ref-submatrix"
       (array-flatten (array-index-ref arr '#(2 1) '#(3 1 3)))
       '#(23 21 23 13 11 13))
(check "index-ref-row"
       (array-flatten (array-index-ref arr 2 '#(0 1 2 3)))
       '#(20 21 22 23))
(check "index-ref-col"
       (array-flatten (array-index-ref arr '#(1 2 3) 3))
       '#(13 23 33))
;; rank 1 + rank 2 indexes give a rank-3 result of 2*2*2 elements,
;; exactly the spec's #3a example flattened in row-major order.
(check "index-ref-rank2"
       (array-flatten (array-index-ref arr '#(2 1) (array (shape 0 2 0 2) 3 1 3 2)))
       '#(23 21 23 22 13 11 13 12))

;; ---- modification ----
(define m (make-array (shape 0 2 0 2) 0))
(array-set! m 0 0 7)
(array-set! m (vector 1 1) 8)
(check "set!" (array-flatten m) '#(7 0 0 8))
(array-fill! m 5)
(check "fill!" (array-flatten m) '#(5 5 5 5))
(define m2 (make-array (shape 0 2 0 2) 0))
(array-copy! m2 m)
(check "copy!" (array-flatten m2) '#(5 5 5 5))

;; vectors are rank-1 arrays
(check "vec-ref" (array-ref '#(a b c) 1) 'b)
(define vv (vector 1 2 3))
(array-set! vv 0 9)
(check "vec-set" vv '#(9 2 3))

;; ---- build-array (sparse example from the spec) ----
(define (make-sparse-array shp default-value)
  (let ((vals '()))
    (build-array shp
                 (lambda (I)
                   (let ((v (assoc I vals)))
                     (if v (cdr v) default-value)))
                 (lambda (I newval)
                   (let ((v (assoc I vals)))
                     (if v
                         (set-cdr! v newval)
                         (set! vals (cons (cons (vector-copy I) newval)
                                          vals))))))))
(define sp (make-sparse-array (shape 0 2 0 2) 0))
(check "sparse-default" (array-ref sp 1 1) 0)
(array-set! sp 0 1 42)
(check "sparse-set" (array-ref sp 0 1) 42)
(check "sparse-other" (array-ref sp 1 1) 0)

;; ---- array-transform (spec example) ----
(define t3 (array-transform arr (shape 0 3 1 3 0 2)
                             (lambda (ix)
                               (let ((i (vector-ref ix 0))
                                     (j (vector-ref ix 1))
                                     (k (vector-ref ix 2)))
                                 (vector (+ i 1) (+ (* 2 (- j 1)) k))))))
(check "transform" (array-flatten t3) '#(10 11 12 13 20 21 22 23 30 31 32 33))
(check "transform-rank" (array-rank t3) 3)
(check "transform-ref" (array-ref t3 2 2 1) 33)

;; ---- array-index-share views ----
(define sh (array-index-share arr 2 '#(0 1 2 3)))
(check "share-rank" (array-rank sh) 1)
(check "share-vals" (array-flatten sh) '#(20 21 22 23))
(array-set! sh 0 99)
(check "share-write-through" (array-ref arr 2 0) 99)
(check "share-bounds" (list (array-start sh 0) (array-end sh 0)) '(0 4))
(define r0 (array-index-share arr 1 1))
(check "share-rank0" (array-rank r0) 0)
(check "share-rank0-ref" (array-ref r0) 11)
(array-set! r0 77)
(check "share-rank0-write" (array-ref arr 1 1) 77)

;; ---- array-reshape ----
;; NOTE arr was mutated above (arr[2,0]=99, arr[1,1]=77), so ordinal
;; 6 is arr[2,2]=22, not the spec's pristine 30.
(define rsh (array-reshape arr (shape 0 2 0 6)))
(check "reshape" (array-flatten rsh) (array-flatten arr))
(check "reshape-ref" (array-ref rsh 1 0) 22)
(define v6 '#(1 2 3 4 5 6))
(check "reshape-vec-eq" (eq? v6 (array->vector (array-reshape v6 (shape 0 2 0 3)))) #t)
(check "reshape-bounds"
       (list (array-start rsh 0) (array-end rsh 0)
             (array-start rsh 1) (array-end rsh 1))
       '(0 2 0 6))
(array-set! rsh 0 0 -1)
(check "reshape-write-through" (array-ref arr 1 0) -1)
(check "reshape-bad-size"
       (guard (ex (else 'ok)) (array-reshape arr (shape 0 5)) 'bad)
       'ok)

;; ---- share-array ----
(define di (make-array (shape 0 4 0 4) 0))
(define dd (share-array di (shape 0 4) (lambda (k) (values k k))))
(let loop ((k 0)) (if (< k 4) (begin (array-set! dd k 1) (loop (+ k 1)))))
(check "share-diag" (array-ref di 2 2) 1)
(check "share-offdiag" (array-ref di 1 2) 0)
;; NOTE the spec prints (+ (* 2 i) j) here, but that maps (1,0)->2
;; (i.e. ((1 2 3)(3 4 5))); the advertised ((1 2 3)(4 5 6)) result
;; needs a row stride of 3. The implementation follows the given proc
;; faithfully; the test uses the corrected stride.
(check "share-vec"
       (array-flatten (share-array '#(1 2 3 4 5 6) (shape 0 2 0 3)
                                   (lambda (i j) (+ (* 3 i) j))))
       '#(1 2 3 4 5 6))
(check "share-vec-ref"
       (array-ref (share-array '#(1 2 3 4 5 6) (shape 0 2 0 3)
                               (lambda (i j) (+ (* 3 i) j)))
                  1 2)
       6)

;; ---- flatten / ->vector ----
(check "flatten" (array-flatten arr) (array->vector arr))
;; array->vector of a non-simple (view) array is a fresh copy:
;; writing through the view leaves the copy unchanged.
(define t3base (array (shape 0 2 0 2) 1 2 3 4))
(define t3v (array-transform t3base (shape 0 2 0 2)
                             (lambda (ix)
                               (vector (vector-ref ix 1)
                                       (vector-ref ix 0)))))
(check "->vector-copy"
       (let ((w (array->vector t3v)))
         (array-set! t3v 0 0 -5)
         (vector-ref w 0))
       1)

(set! arr (array (shape 1 4 0 4) 10 11 12 13 20 21 22 23 30 31 32 33))

;; ---- errors carry irritants ----
(define (raises? thunk)
  (guard (e (#t #t)) (thunk) #f))
(test-assert "err-oob" (raises? (lambda () (array-ref (make-array '#(2 2) 0) 2 0))))
(test-assert "err-arity" (raises? (lambda () (array-ref (make-array '#(2 2) 0) 1))))
(test-assert "err-shape" (raises? (lambda () (shape 1))))
(test-assert "err-shape-order" (raises? (lambda () (shape 3 1))))
(test-assert "err-bad-spec" (raises? (lambda () (make-array 'x))))
(test-assert "err-immutable" (raises? (lambda () (array-set! (index-array '#(2)) 0 9))))
(test-assert "err-copy-shape"
             (raises? (lambda () (array-copy! (make-array '#(2) 0) (make-array '#(3) 0)))))
(test-assert "err-dim" (raises? (lambda () (array-start (make-array '#(2) 0) 1))))
(test-assert "err-irritants"
             (guard (e ((and (message-condition? e) (irritants-condition? e))
                        (and (string? (condition-message e))
                             (pair? (condition-irritants e)))))
               (array-ref (make-array '#(2) 0) 5)
               #f))

;; ---- ->shape, shape ----
(check "->shape-vec" (array->vector (->shape '#(2 3))) '#(0 2 0 3))
(check "->shape-lists" (array->vector (->shape '#((1 3) (0 3)))) '#(1 3 0 3))
(check "->shape-shape" (array->vector (->shape (shape 4 7 1 2))) '#(4 7 1 2))
(check "->shape-rank" (array-rank (->shape '#(2 3))) 2)
(check "->shape-range"
       (array->vector (->shape (vector (index-range< 1 3) (make-index-range 1 1 4))))
       '#(1 3 1 5))
(check "shape-empty" (array-size (make-array (shape) 7)) 1)
(check "shape-eq-array"
       (array->vector (array (vector 2 2) 1 2 3 4))
       '#(1 2 3 4))
(check "shape-imm" (raises? (lambda () (array-set! (shape 0 2) 0 0 5))) #t)
(check "rank0-array"
       (let ((a (make-array (shape) 'x)))
         (list (array-rank a) (array-ref a) (array-size a)))
       '(0 x 1))

;; ---- build-array, spec examples ----
(check "build-array-spec"
       (array->vector
        (build-array (shape 10 12 0 3) (lambda (ind) 0)))
       '#(0 0 0 0 0 0))
(check "build-array-getter"
       (let ((a (build-array (array (vector 2 2) 10 12 0 3)
                             (lambda (ind)
                               (- (vector-ref ind 0) (vector-ref ind 1))))))
         (array-flatten a))
       '#(10 9 8 11 10 9))
(check "build-array-no-setter"
       (raises? (lambda () (array-set! (build-array '#(2) (lambda (i) 0)) 0 1)))
       #t)
(check "array-set!-huuhkaja"
       (let ((a (make-array (shape 4 5 4 5 4 5))))
         (array-set! a 4 4 4 "huuhkaja")
         (array-ref a 4 4 4))
       "huuhkaja")
(check "array-ref-index-array"
       (let ((a (array (shape 4 7 1 2) 3 1 4)))
         (list (array-ref a 4 1)
               (array-ref a (vector 5 1))
               (array-ref a (array (shape 0 2) 6 1))))
       '(3 1 4))
(check "array-set!-index"
       (let ((a (make-array '#(2 2) 0)))
         (array-set! a (vector 1 0) 'z)
         (array-ref a 1 0))
       'z)
(check "array-ref-uno"
       (array-ref (array '#(2 3) 'uno 'dos 'tres 'cuatro 'cinco 'seis) 1 0)
       'cuatro)

;; ---- the spec's transform example ----
(check "array-transform-spec"
       (array-flatten
        (array-transform arr (array (vector 3 2) 0 3 1 3 0 2)
                         (lambda (ix)
                           (let ((i (vector-ref ix 0)) (j (vector-ref ix 1))
                                 (k (vector-ref ix 2)))
                             (vector (+ i 1) (+ (* 2 (- j 1)) k))))))
       '#(10 11 12 13 20 21 22 23 30 31 32 33))

;; ---- index ranges ----
(define (rv r) (index-range->vector r))
(check "range-size" (index-range-size (make-index-range 1 1 3)) 3)
(check "range-accessors"
       (list (index-range-start (make-index-range 3 2 5))
             (index-range-step (make-index-range 3 2 5))
             (index-range-size (make-index-range 3 2 5)))
       '(3 2 5))
(check "range-pred" (list (index-range? (index-range< 1 3)) (index-range? '#(1))) '(#t #f))
(check "range<" (rv (index-range< 1 4)) '#(1 2 3))
(check "range<-empty" (rv (index-range< 4 1)) '#())
(check "range<-step" (rv (index-range< 0 7 3)) '#(0 3 6))
(check "range<=" (rv (index-range<= 1 4)) '#(1 2 3 4))
(check "range<=-step" (rv (index-range<= 0 6 3)) '#(0 3 6))
(check "range>" (rv (index-range> 4 1)) '#(4 3 2))
(check "range>-step" (rv (index-range> 6 0 -3)) '#(6 3))
(check "range>=" (rv (index-range>= 4 1)) '#(4 3 2 1))
(check "range>=-empty" (rv (index-range>= 1 4)) '#())
(check "range-by-size" (rv (make-index-range 3 0 5)) '#(3 3 3 3 3))
(check "range-ref" (index-range-ref (make-index-range 10 -2 4) 3) 4)
(check "range-from-size" (index-range-size (index-range-from 3 2)) #f)
(check "range-pseudo-size" (index-range-size index-range-all) #f)
(check "range-bad-step" (raises? (lambda () (index-range< 0 3 -1))) #t)
(check "range-bad-step0" (raises? (lambda () (index-range< 0 3 0))) #t)
(check "range-unbounded-vec" (raises? (lambda () (rv (index-range-from 1)))) #t)
(check "range-oob" (raises? (lambda () (index-range-ref (make-index-range 0 1 2) 2))) #t)
(check "range-is-array" (list (array? (index-range< 1 4)) (array-rank (index-range< 1 4))
                              (array-size (index-range< 1 4)) (array-ref (index-range< 1 4) 2))
       '(#t 1 3 3))
(check "range-unbounded-not-array" (array? (index-range-from 1)) #f)

;; the specification's slicing examples (arr is the 3x4 array at 1:3, 0:4)
(check "slice-submatrix"
       (let ((r (array-index-ref arr (index-range< 1 3) (index-range< 1 4))))
         (list (array-rank r) (array->vector r)))
       '(2 #(11 12 13 21 22 23)))
(check "slice-row-all"
       (array->vector (array-index-ref arr 2 index-range-all))
       '#(20 21 22 23))
(check "slice-row-reverse"
       (array->vector (array-index-ref arr 2 index-range-all-reverse))
       '#(23 22 21 20))
(check "slice-column"
       (let ((r (array-index-ref arr index-range-all (make-index-range 3 1 1))))
         (list (array-rank r) (array-end r 0) (array-end r 1) (array->vector r)))
       '(2 3 1 #(13 23 33)))
(check "slice-column-vec"
       (array->vector (array-index-ref arr index-range-all '#(3)))
       '#(13 23 33))
(check "slice-repeat-column"
       (let ((r (array-index-ref arr index-range-all (make-index-range 3 0 5))))
         (list (array-end r 1) (array->vector r)))
       '(5 #(13 13 13 13 13 23 23 23 23 23 33 33 33 33 33)))
(check "slice-all-both"
       (array->vector (array-index-ref arr index-range-all index-range-all))
       '#(10 11 12 13 20 21 22 23 30 31 32 33))
(check "slice-all-rev-both"
       (array->vector (array-index-ref arr index-range-all-reverse index-range-all-reverse))
       '#(33 32 31 30 23 22 21 20 13 12 11 10))
(check "slice-unbounded-truncated"
       (array->vector (array-index-ref arr 2 (index-range-from 1)))
       '#(21 22 23))
(check "slice-unbounded-step"
       (array->vector (array-index-ref arr 2 (index-range-from 0 2)))
       '#(20 22))
(check "slice-unbounded-down"
       (array->vector (array-index-ref arr 2 (index-range-from 2 -1)))
       '#(22 21 20))
(check "slice-unbounded-outside"
       (array-size (array-index-ref arr 2 (index-range-from 9)))
       0)
(check "slice-bounded-oob"
       (raises? (lambda () (array-index-ref arr 2 (index-range< 2 9)))) #t)
(check "slice-new-dims"
       (let ((r (array-index-ref arr '#(2 1) (array (shape 0 2 0 2) 3 1 3 2))))
         (list (array-rank r) (array->vector r)))
       '(3 #(23 21 23 22 13 11 13 12)))
(check "slice-range-as-index-vector"
       (array-ref (array '#(5) 5 6 7 8 9) (index-range< 1 2))
       6)
(check "slice-immutable"
       (raises? (lambda () (array-set! (array-index-ref arr '#(1) '#(1)) 0 0 0))) #t)
(check "slice-fresh"
       (let ((r (array-index-ref arr index-range-all index-range-all)))
         (array-set! arr 1 0 -1)
         (array-ref r 0 0))
       10)
(array-set! arr 1 0 10)

;; array-index-share: writable views
(check "share-slice-write"
       (let ((a (array (shape 0 2 0 3) 1 2 3 4 5 6)))
         (array-fill! (array-index-share a 1 index-range-all) 0)
         (array->vector a))
       '#(1 2 3 0 0 0))
(check "share-slice-copy"
       (let ((a (make-array (shape 0 2 0 2) 0)))
         (array-copy! (array-index-share a index-range-all 0) (array '#(2) 8 9))
         (array->vector a))
       '#(8 0 9 0))
(check "share-slice-reverse"
       (let ((a (vector 1 2 3)))
         (array-copy! (array-index-share a index-range-all-reverse) (array '#(3) 'x 'y 'z))
         a)
       '#(z y x))
(check "share-index-rank0"
       (let* ((a (array '#(2) 1 2))
              (v (array-index-share a 1)))
         (array-set! v 77)
         (list (array-rank v) (array-ref v) (array-ref a 1)))
       '(0 77 77))
(check "share-index-imm"
       (raises? (lambda () (array-set! (array-index-share (index-array '#(3)) '#(0)) 0 5)))
       #t)

;; ---- uniform vector storage ----
(define-syntax test-storage
  (syntax-rules ()
    ((_ name make-vec pred ref val1 val2 bad)
     (test-group name
       (let ((v (make-vec 6)))
         (check "array?" (array? v) #t)
         (check "rank" (array-rank v) 1)
         (check "size" (array-size v) 6)
         (array-set! v 2 val1)
         (check "set-ref" (array-ref v 2) val1)
         (check "set-index" (begin (array-set! v (vector 3) val2) (array-ref v (vector 3))) val2)
         (check "make-array/storage"
                (let ((a (make-array/storage v '#(2 3) val1)))
                  (list (array-rank a) (pred (array->vector a))
                        (array-ref a 1 2) (array-size a)))
                (list 2 #t val1 6))
         (check "make-array/storage-cyclic"
                (let ((a (make-array/storage v '#(2 2) val1 val2)))
                  (list (array-ref a 0 0) (array-ref a 0 1) (array-ref a 1 0) (array-ref a 1 1)))
                (list val1 val2 val1 val2))
         (check "array/storage"
                (let ((a (array/storage v (shape 1 3) val2 val1)))
                  (list (pred (array->vector a)) (array-ref a 1) (array-ref a 2)))
                (list #t val2 val1))
         (if bad
             (check "bad-element"
                    (raises? (lambda () (array-set! (make-array/storage v '#(2)) 0 bad))) #t))
         (check "reshape-shares"
                (let* ((w (make-vec 6))
                       (m (array-reshape w '#(2 3))))
                  (array-set! m 1 2 val1)
                  (list (eq? w (array->vector m)) (ref w 5)))
                (list #t val1))
         (check "share-array-on-vector"
                (let* ((w (make-vec 6))
                       (t (share-array w (shape 0 3 0 2) (lambda (i j) (+ (* 2 i) j)))))
                  (array-set! t 1 1 val2)
                  (list (array-rank t) (ref w 3)))
                (list 2 val2))
         (check "flatten-keeps-kind"
                (let ((a (make-array/storage v '#(2 2) val1)))
                  (let ((f (array-flatten a)))
                    (list (pred f) (eq? f (array->vector a)))))
                '(#t #f))
         (check "flatten-view-keeps-kind"
                (let* ((a (make-array/storage v '#(2 3) val1))
                       (col (share-array a (shape 0 2) (lambda (i) (values i 1)))))
                  (list (pred (array-flatten col)) (array-size col)))
                '(#t 2))
         (check "array->vector-sub-view-copies"
                (let* ((a (make-array/storage v '#(2 3) val1))
                       (col (share-array a (shape 0 2) (lambda (i) (values i 1))))
                       (f (array->vector col)))
                  (list (pred f) (eq? f (array->vector a))))
                '(#t #f))
         (check "array-copy!-into"
                (let ((dst (make-array/storage v '#(2 2) val1))
                      (src (array '#(2 2) val2 val2 val2 val2)))
                  (array-copy! dst src)
                  (array-ref dst 1 1))
                val2)
         (check "array-copy!-from"
                (let ((src (make-array/storage v '#(2 2) val1))
                      (dst (make-array '#(2 2) 0)))
                  (array-copy! dst src)
                  (array->vector dst))
                (vector val1 val1 val1 val1))
         (check "array-copy!-typed-both"
                (let ((src (make-array/storage v '#(2 2) val2))
                      (dst (make-array/storage v '#(2 2) val1)))
                  (array-copy! dst src)
                  (list (array-ref dst 0 1) (array-ref dst 1 0)))
                (list val2 val2))
         (check "array-fill!" (let ((a (make-array/storage v '#(3) val1)))
                                (array-fill! a val2)
                                (array-ref a 2)) val2)
         (check "index-ref-slice"
                (let* ((a (make-array/storage v '#(2 3) val1)))
                  (array-set! a 1 1 val2)
                  (let ((r (array-index-ref a 1 index-range-all)))
                    (list (array-size r) (array-ref r 1))))
                (list 3 val2))
         (check "transform-view"
                (let* ((a (make-array/storage v '#(2 2) val1))
                       (t (array-transform a '#(2 2)
                                           (lambda (ix) (vector (vector-ref ix 1)
                                                                (vector-ref ix 0))))))
                  (array-set! t 0 1 val2)
                  (array-ref a 1 0))
                val2))))))

(test-storage "u8vector" make-u8vector u8vector? u8vector-ref 7 250 256)
(test-storage "s8vector" make-s8vector s8vector? s8vector-ref -7 100 128)
(test-storage "u16vector" make-u16vector u16vector? u16vector-ref 7 65000 65536)
(test-storage "s16vector" make-s16vector s16vector? s16vector-ref -7 30000 40000)
(test-storage "u32vector" make-u32vector u32vector? u32vector-ref 7 4000000000 -1)
(test-storage "s32vector" make-s32vector s32vector? s32vector-ref -7 2000000000 4000000000)
(test-storage "u64vector" make-u64vector u64vector? u64vector-ref 7 18000000000000000000 -1)
(test-storage "s64vector" make-s64vector s64vector? s64vector-ref -7 9000000000000000000
              10000000000000000000)
(test-storage "f32vector" make-f32vector f32vector? f32vector-ref 1.5 -2.25 'x)
(test-storage "f64vector" make-f64vector f64vector? f64vector-ref 1.5 -2.25 'x)
(test-storage "vector" make-vector vector? vector-ref 'a "b" #f)

(check "bytevector-is-u8"
       (let ((b (bytevector 1 2 3)))
         (list (array? b) (array-ref b 1) (eq? b (array->vector b))))
       '(#t 2 #t))
(check "spec-f64-share"
       (let ((a (share-array (f64vector 1.0 2.0 3.0 4.0 5.0 6.0) (shape 0 2 0 3)
                             (lambda (i j) (+ (* 2 i) j)))))
         (list (array-rank a) (array-ref a 1 0) (array-ref a 0 2)))
       '(2 3.0 3.0))
(check "typed-array-vector-eq"
       (let* ((v (f64vector 1.0 2.0 3.0 4.0))
              (a (array-reshape v '#(2 2))))
         (eq? v (array->vector a)))
       #t)
(check "typed-vector-as-index"
       (array-ref (array '#(3) 'a 'b 'c) (u8vector 2))
       'c)
(check "string-storage"
       (let ((a (make-array/storage "xxxx" '#(2 2) #\a #\b)))
         (array-set! a 1 1 #\z)
         (list (string? (array->vector a)) (array->vector a)
               (array-ref a 0 1) (array-ref a 1 1)
               (string? (array-flatten a))))
       '(#t "abaz" #\b #\z #t))
(check "string-storage-bad" (raises? (lambda () (array-set! (make-array/storage "ab" '#(2)) 0 1)))
       #t)
(check "string-not-array" (array? "abc") #f)
(check "storage-proto-bad" (raises? (lambda () (make-array/storage 5 '#(2)))) #t)
(check "dense-vs-view-array->vector"
       (let* ((v (f64vector 1.0 2.0 3.0 4.0))
              (short (share-array v (shape 0 2) (lambda (i) i))))
         (list (eq? v (array->vector short)) (f64vector? (array->vector short))
               (f64vector-length (array->vector short))))
       '(#f #t 2))

;; ---- array as procedure ----
(check "array->procedure-ref"
       (let ((p (array->procedure arr)))
         (list (p 2 3) (array->vector (p 2 '#(3 1)))))
       '(23 #(23 21)))
(check "array->procedure-set"
       (let* ((a (make-array '#(2 2) 0))
              (p (array->procedure a)))
         (set! (p 1 1) 5)
         (array->vector a))
       '#(0 0 0 5))
(check "array->procedure-set-slice"
       (let* ((a (make-array '#(2 2) 0))
              (p (array->procedure a)))
         (set! (p 0 index-range-all) (array '#(2) 8 9))
         (array->vector a))
       '#(8 9 0 0))

(test-end "srfi 164")
