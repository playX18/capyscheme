;;; SRFI 164: Enhanced multi-dimensional arrays.
;;;
;;; An array is a record of a rank, lower and upper bound vectors, and a payload. A simple
;;; array shares a backing store through an affine map from indexes to positions; a general
;;; array holds a getter (and optional setter) procedure, used for build-array and for
;;; transformed views. Dense arrays are row-major.
;;;
;;; Storage. The backing store of a simple array is a vector, a string, a bytevector (which is
;;; a u8vector) or any SRFI 4 homogeneous vector (s8 through f64). The accessors of the storage
;;; kind are looked up once, when the array is created, and kept in the array, so element
;;; access never re-dispatches on the kind. Vectors and SRFI 4 vectors are arrays of rank 1
;;; (array? is true, array-ref works, share-array and array-reshape make views over them,
;;; array->vector returns them again). Strings can back an array but are not themselves
;;; arrays, since a string is a perfectly good rank-0 element. `array-flatten` of a simple
;;; array keeps the storage kind of its source. Arrays with a given storage kind are made by
;;; `make-array/storage` and `array/storage`, whose first argument is a prototype (any
;;; vector, string or SRFI 4 vector, only its kind is used). Storing a value that does not
;;; fit the storage kind is an error raised by the underlying accessor.
;;;
;;; Ranges. The specification uses Kawa's bracket syntax for ranges. Capy has no such
;;; reader syntax, so the procedural equivalents are exported:
;;;
;;;   [start by: step size: n]    (make-index-range start step n)
;;;   [start by: step <: end]     (index-range< start end [step])      step defaults to 1
;;;   [start by: step <=: end]    (index-range<= start end [step])     step defaults to 1
;;;   [start by: step >: end]     (index-range> start end [step])      step defaults to -1
;;;   [start by: step >=: end]    (index-range>= start end [step])     step defaults to -1
;;;   [start by: step]            (index-range-from start [step])      unbounded, step 1
;;;   [<:]                        index-range-all            pseudo-range, ascending
;;;   [>:]                        index-range-all-reverse    pseudo-range, descending
;;;
;;; Start, step and size are exact integers. A range is a gvector: it is an array, accepted as
;;; an index vector by array-ref, array-set!, array-index-ref and array-index-share, and, when
;;; bounded with step 1, as an element of a shape specifier. Unbounded ranges and the pseudo-
;;; ranges are truncated, by array-index-ref and array-index-share, to the indexes valid in the
;;; dimension they index. Other range operations: index-range?, index-range-start,
;;; index-range-step, index-range-size (#f when unbounded or pseudo), index-range-ref,
;;; index-range->vector. SRFI 196 ranges are separate objects and are not accepted.
;;;
;;; Array as procedure. `(array->procedure array)` returns the optional extension of the
;;; specification as an explicit conversion: a procedure P where (P index ...) is
;;; (array-index-ref array index ...), and, through SRFI 17, (set! (P index ...) value) is
;;; (array-set! array index ... value) for integer indexes and
;;; (array-copy! (array-index-share array index ...) value) otherwise.
;;;
;;; Deviations from the specification:
;;; - Arrays themselves are not applicable (a record cannot be applied, and the SRFI 17
;;;   setter table keeps its keys alive, so wrapping every array would leak); use
;;;   `array->procedure` where the extension is wanted.
;;; - Ranges are built with procedures, there is no bracket syntax, and they are never
;;;   non-integer.
(define-library (srfi 164)
  (import (scheme base)
          (only (rnrs base) assertion-violation)
          (only (srfi 17) getter-with-setter)
          (srfi 4))
  (export ->shape shape
          array-shape array-rank array-start array-end array-size
          array? array make-array build-array index-array
          array-ref array-index-ref
          array-set! array-copy! array-fill!
          array-transform array-index-share
          array-reshape share-array
          array-flatten array->vector
          ;; storage kinds
          make-array/storage array/storage
          ;; array as procedure
          array->procedure
          ;; ranges
          index-range? make-index-range index-range< index-range<= index-range>
          index-range>= index-range-from index-range-all index-range-all-reverse
          index-range-start index-range-step index-range-size index-range-ref
          index-range->vector)
  (begin

    (define-record-type <array>
      (%make-array rank los his kind payload mutable?)
      array-record?
      (rank %array-rank)
      (los %array-los)
      (his %array-his)
      (kind %array-kind)
      (payload %array-payload)
      (mutable? %array-mutable?))

    ;; A range: START, STEP, SIZE (#f when unbounded) and PSEUDO (#f, 'all or 'reverse).
    (define-record-type <index-range>
      (%make-range start step size pseudo)
      index-range?
      (start index-range-start)
      (step index-range-step)
      (size %range-size)
      (pseudo %range-pseudo))

    ;; ---- storage kinds ----
    ;; An entry is #(predicate ref set! length make), where MAKE takes a length.

    (define %storage-table
      (list
       (vector vector? vector-ref vector-set! vector-length (lambda (n) (make-vector n 0)))
       (vector u8vector? u8vector-ref u8vector-set! u8vector-length make-u8vector)
       (vector s8vector? s8vector-ref s8vector-set! s8vector-length make-s8vector)
       (vector u16vector? u16vector-ref u16vector-set! u16vector-length make-u16vector)
       (vector s16vector? s16vector-ref s16vector-set! s16vector-length make-s16vector)
       (vector u32vector? u32vector-ref u32vector-set! u32vector-length make-u32vector)
       (vector s32vector? s32vector-ref s32vector-set! s32vector-length make-s32vector)
       (vector u64vector? u64vector-ref u64vector-set! u64vector-length make-u64vector)
       (vector s64vector? s64vector-ref s64vector-set! s64vector-length make-s64vector)
       (vector f32vector? f32vector-ref f32vector-set! f32vector-length make-f32vector)
       (vector f64vector? f64vector-ref f64vector-set! f64vector-length make-f64vector)
       (vector string? string-ref string-set! string-length
               (lambda (n) (make-string n #\space)))))

    (define (%storage-entry obj)
      (let loop ((t %storage-table))
        (cond ((null? t) #f)
              (((vector-ref (car t) 0) obj) (car t))
              (else (loop (cdr t))))))

    (define %vector-entry (car %storage-table))

    (define (%gvector-entry obj)
      ;; Storage entry of OBJ when OBJ is a vector or SRFI 4 vector (strings excluded).
      (let ((e (%storage-entry obj)))
        (and e (not (string? obj)) e)))

    (define (%entry-of-proto who proto)
      (or (%storage-entry proto)
          (assertion-violation who "expected a vector, string or SRFI 4 vector" proto)))

    ;; ---- errors ----

    (define (%check-int who what x)
      (if (not (exact-integer? x))
          (assertion-violation who (string-append what " must be an exact integer") x)))

    ;; ---- small utilities ----

    (define (%row-strides lens)
      ;; Row-major strides for absolute indexes into a dense layout:
      ;; element ordinal = sum(strides[i] * idx[i]).
      (let ((n (vector-length lens)))
        (let ((out (make-vector n 1)))
          (let loop ((i (- n 2)) (s 1))
            (if (< i 0)
                out
                (begin (vector-set! out i (* s (vector-ref lens (+ i 1))))
                       (loop (- i 1) (* s (vector-ref lens (+ i 1))))))))))

    (define (%lens los his)
      (let ((n (vector-length los)))
        (let ((out (make-vector n)))
          (let loop ((i 0))
            (if (= i n)
                out
                (begin (vector-set! out i (- (vector-ref his i)
                                             (vector-ref los i)))
                       (loop (+ i 1))))))))

    (define (%size-from-los-his los his)
      (let ((n (vector-length los)))
        (let loop ((i 0) (acc 1))
          (if (= i n)
              acc
              (loop (+ i 1) (* acc (- (vector-ref his i)
                                      (vector-ref los i))))))))

    (define (%odometer los his proc)
      ;; Call proc with a fresh index vector for every valid index in
      ;; row-major order; exactly once with #() for rank 0.
      (let ((n (vector-length los)))
        (if (= n 0)
            (proc (make-vector 0))
            (let ((idx (make-vector n)))
              (let loop ((d 0))
                (if (= d n)
                    (proc (vector-copy idx))
                    (let ((lo (vector-ref los d))
                          (hi (vector-ref his d)))
                      (let iloop ((k lo))
                        (if (>= k hi)
                            (if #f #f)
                            (begin (vector-set! idx d k)
                                   (loop (+ d 1))
                                   (iloop (+ k 1))))))))))))

    (define (%same-shape? a b)
      (and (= (%array-rank a) (%array-rank b))
           (equal? (%array-los a) (%array-los b))
           (equal? (%array-his a) (%array-his b))))

    (define (%check-index who arr idx)
      (let ((los (%array-los arr))
            (his (%array-his arr)))
        (if (not (= (vector-length idx) (%array-rank arr)))
            (assertion-violation who "wrong number of indexes" idx (%array-rank arr)))
        (let ((n (vector-length idx)))
          (let loop ((d 0))
            (if (< d n)
                (let ((k (vector-ref idx d)))
                  (if (not (and (exact-integer? k)
                                (<= (vector-ref los d) k)
                                (< k (vector-ref his d))))
                      (assertion-violation who "index out of bounds" idx))
                  (loop (+ d 1))))))))

    (define (%position p idx)
      ;; Position in the backing store of the simple array payload P at IDX.
      (let ((n (vector-length idx))
            (strides (vector-ref p 2)))
        (let loop ((d 0) (acc (vector-ref p 1)))
          (if (= d n)
              acc
              (loop (+ d 1) (+ acc (* (vector-ref strides d) (vector-ref idx d))))))))

    (define (%ref who arr idx)
      (%check-index who arr idx)
      (if (eq? (%array-kind arr) 'simple)
          (let ((p (%array-payload arr)))
            ((vector-ref (vector-ref p 3) 1) (vector-ref p 0) (%position p idx)))
          ((vector-ref (%array-payload arr) 0) idx)))

    (define (%set who arr idx value)
      (if (not (%array-mutable? arr))
          (assertion-violation who "array is immutable" arr)
          (begin (%check-index who arr idx)
                 (if (eq? (%array-kind arr) 'simple)
                     (let ((p (%array-payload arr)))
                       ((vector-ref (vector-ref p 3) 2) (vector-ref p 0) (%position p idx)
                        value))
                     ((vector-ref (%array-payload arr) 1) idx value)))))

    (define (%make-simple rank los his backing offset strides ent mutable?)
      (%make-array rank los his 'simple (vector backing offset strides ent) mutable?))

    (define (%make-general rank los his getter setter)
      (%make-array rank los his 'general
                   (vector getter setter) (if setter #t #f)))

    (define (%dense-fill! arr proc)
      ;; Fill dense ARR with (proc index-vector), bypassing the
      ;; mutability check: for constructing immutable results.
      (let* ((p (%array-payload arr))
             (backing (vector-ref p 0))
             (set (vector-ref (vector-ref p 3) 2)))
        (%odometer (%array-los arr) (%array-his arr)
                   (lambda (J) (set backing (%position p J) (proc J))))))

    (define (%dense-simple rank los his mutable? ent)
      ;; Dense row-major layout with absolute indexes: subtract the
      ;; lower bounds into the offset so valid indexes map to
      ;; 0 .. size-1.
      (let ((strides (%row-strides (%lens los his))))
        (let ((n (vector-length los)))
          (let loop ((i 0) (off 0))
            (if (= i n)
                (%make-simple rank los his
                              ((vector-ref ent 4) (%size-from-los-his los his))
                              off strides ent mutable?)
                (loop (+ i 1) (- off (* (vector-ref strides i)
                                        (vector-ref los i)))))))))

    (define (%fresh-shape-array los his)
      ;; Canonical (r 2) shape array; always immutable.
      (let ((r (vector-length los)))
        (let ((backing (make-vector (* r 2))))
          (let loop ((k 0))
            (if (= k r)
                (%make-simple 2 (vector 0 0) (vector r 2)
                              backing 0 (vector 2 1) %vector-entry #f)
                (begin (vector-set! backing (* k 2) (vector-ref los k))
                       (vector-set! backing (+ (* k 2) 1) (vector-ref his k))
                       (loop (+ k 1))))))))

    (define (%dense? arr)
      ;; A simple array is dense when its strides are the row-major strides of its lengths,
      ;; its offset is the one that maps the lower bounds to 0, and its backing store holds
      ;; exactly the elements: the store then is the elements in row-major order.
      (and (eq? (%array-kind arr) 'simple)
           (let* ((p (%array-payload arr))
                  (los (%array-los arr))
                  (strides (vector-ref p 2))
                  (n (vector-length los)))
             (and (equal? strides (%row-strides (%lens los (%array-his arr))))
                  (= (vector-ref p 1)
                     (let loop ((i 0) (off 0))
                       (if (= i n)
                           off
                           (loop (+ i 1) (- off (* (vector-ref strides i)
                                                   (vector-ref los i)))))))
                  (= ((vector-ref (vector-ref p 3) 3) (vector-ref p 0))
                     (%size-from-los-his los (%array-his arr)))))))

    ;; ---- ranges ----

    (define (%ceil-div a b) (quotient (+ a b -1) b))

    (define (make-index-range start step size)
      (%check-int 'make-index-range "start" start)
      (%check-int 'make-index-range "step" step)
      (if (not (and (exact-integer? size) (>= size 0)))
          (assertion-violation 'make-index-range "size must be a non-negative exact integer"
                               size))
      (%make-range start step size #f))

    (define (%check-step who step ascending?)
      (%check-int who "step" step)
      (if (not (if ascending? (> step 0) (< step 0)))
          (assertion-violation who
                               (if ascending? "step must be positive" "step must be negative")
                               step)))

    (define (index-range< start end . opt)
      (let ((step (if (null? opt) 1 (car opt))))
        (%check-int 'index-range< "start" start)
        (%check-int 'index-range< "end" end)
        (%check-step 'index-range< step #t)
        (%make-range start step (if (<= end start) 0 (%ceil-div (- end start) step)) #f)))

    (define (index-range<= start end . opt)
      (let ((step (if (null? opt) 1 (car opt))))
        (%check-int 'index-range<= "start" start)
        (%check-int 'index-range<= "end" end)
        (%check-step 'index-range<= step #t)
        (%make-range start step (if (< end start) 0 (+ 1 (quotient (- end start) step))) #f)))

    (define (index-range> start end . opt)
      (let ((step (if (null? opt) -1 (car opt))))
        (%check-int 'index-range> "start" start)
        (%check-int 'index-range> "end" end)
        (%check-step 'index-range> step #f)
        (%make-range start step (if (<= start end) 0 (%ceil-div (- start end) (- step))) #f)))

    (define (index-range>= start end . opt)
      (let ((step (if (null? opt) -1 (car opt))))
        (%check-int 'index-range>= "start" start)
        (%check-int 'index-range>= "end" end)
        (%check-step 'index-range>= step #f)
        (%make-range start step (if (< start end) 0 (+ 1 (quotient (- start end) (- step)))) #f)))

    (define (index-range-from start . opt)
      (let ((step (if (null? opt) 1 (car opt))))
        (%check-int 'index-range-from "start" start)
        (%check-int 'index-range-from "step" step)
        (%make-range start step #f #f)))

    (define index-range-all (%make-range #f 1 #f 'all))
    (define index-range-all-reverse (%make-range #f -1 #f 'reverse))

    (define (index-range-size r) (%range-size r))

    (define (%range-bounded? r) (and (%range-size r) #t))

    (define (index-range-ref r i)
      (if (not (%range-bounded? r))
          (assertion-violation 'index-range-ref "range is not bounded" r))
      (if (not (and (exact-integer? i) (<= 0 i) (< i (%range-size r))))
          (assertion-violation 'index-range-ref "index out of bounds" r i))
      (+ (index-range-start r) (* i (index-range-step r))))

    (define (index-range->vector r)
      (if (not (%range-bounded? r))
          (assertion-violation 'index-range->vector "range is not bounded" r))
      (let ((v (make-vector (%range-size r))))
        (let loop ((i 0))
          (if (= i (vector-length v))
              v
              (begin (vector-set! v i (+ (index-range-start r) (* i (index-range-step r))))
                     (loop (+ i 1)))))))

    (define (%truncate-range who r lo hi)
      ;; Resolve R against a dimension with valid indexes LO .. HI-1.
      (let ((len (- hi lo)))
        (case (%range-pseudo r)
          ((all) (%make-range lo 1 len #f))
          ((reverse) (%make-range (- hi 1) -1 len #f))
          (else
           (if (%range-size r)
               r
               (let ((s (index-range-start r))
                     (st (index-range-step r)))
                 (%make-range
                  s st
                  (cond ((not (and (<= lo s) (< s hi))) 0)
                        ((= st 0) len)
                        ((> st 0) (+ 1 (quotient (- hi 1 s) st)))
                        (else (+ 1 (quotient (- s lo) (- st)))))
                  #f)))))))

    ;; ---- arrays from other objects ----

    (define (%range-array who r)
      (if (or (%range-pseudo r) (not (%range-size r)))
          (assertion-violation who "range must be bounded here" r))
      (%make-general 1 (vector 0) (vector (%range-size r))
                     (lambda (idx) (index-range-ref r (vector-ref idx 0)))
                     #f))

    (define (%->array who obj)
      ;; Vectors and SRFI 4 vectors are rank-1 zero-based arrays, bounded ranges are
      ;; immutable ones; anything else that is not an array counts as an immutable rank-0
      ;; array.
      (cond ((array-record? obj) obj)
            ((%gvector-entry obj)
             => (lambda (e)
                  (%make-simple 1 (vector 0) (vector ((vector-ref e 3) obj)) obj 0
                                (vector 1) e #t)))
            ((index-range? obj) (%range-array who obj))
            (else (%make-general 0 (make-vector 0) (make-vector 0)
                                 (lambda (idx) obj) #f))))

    (define (%index-object? k)
      (or (array-record? k) (%gvector-entry k) (index-range? k)))

    (define (%index-elements who idx-obj)
      ;; Row-major elements of a rank-1 index vector/array/range, as a vector.
      (if (vector? idx-obj)
          idx-obj
          (let ((a (%->array who idx-obj)))
            (if (not (= (%array-rank a) 1))
                (assertion-violation who "index array must have rank 1" idx-obj))
            (let ((lo (vector-ref (%array-los a) 0))
                  (hi (vector-ref (%array-his a) 0)))
              (let ((out (make-vector (- hi lo))))
                (let loop ((k lo))
                  (if (>= k hi)
                      out
                      (begin (vector-set! out (- k lo) (%ref who a (vector k)))
                             (loop (+ k 1))))))))))

    ;; ---- shapes ----

    (define (%bounds who spec)
      ;; Shape specifier -> (values los his).
      (let ((v (cond ((array-record? spec)
                      (if (not (= (%array-rank spec) 2))
                          (assertion-violation who "shape array must have rank 2" spec))
                      (let ((k0 (vector-ref (%array-los spec) 0))
                            (j0 (vector-ref (%array-los spec) 1))
                            (n (- (vector-ref (%array-his spec) 0)
                                  (vector-ref (%array-los spec) 0))))
                        (if (not (= (- (vector-ref (%array-his spec) 1) j0) 2))
                            (assertion-violation who "shape array must have two columns" spec))
                        (let ((out (make-vector n)))
                          (let loop ((k 0))
                            (if (= k n)
                                out
                                (begin
                                  (vector-set! out k
                                               (list (%ref who spec (vector (+ k0 k) j0))
                                                     (%ref who spec (vector (+ k0 k) (+ j0 1)))))
                                  (loop (+ k 1))))))))
                     ((vector? spec) spec)
                     (else (assertion-violation who "shape specifier must be a vector or array"
                                                spec)))))
        (let ((n (vector-length v)))
          (let ((los (make-vector n)) (his (make-vector n)))
            (let loop ((k 0))
              (if (= k n)
                  (values los his)
                  (let ((e (vector-ref v k)))
                    (cond ((exact-integer? e)
                           (vector-set! los k 0)
                           (vector-set! his k e))
                          ((and (pair? e) (exact-integer? (car e))
                                (pair? (cdr e)) (exact-integer? (cadr e))
                                (null? (cddr e)))
                           (vector-set! los k (car e))
                           (vector-set! his k (cadr e)))
                          ((and (index-range? e) (not (%range-pseudo e)) (%range-size e)
                                (= (index-range-step e) 1))
                           (vector-set! los k (index-range-start e))
                           (vector-set! his k (+ (index-range-start e) (%range-size e))))
                          (else (assertion-violation who "bad shape element" e)))
                    (if (> (vector-ref los k) (vector-ref his k))
                        (assertion-violation who "lower bound exceeds upper bound" e))
                    (loop (+ k 1)))))))))

    (define (->shape spec)
      (call-with-values (lambda () (%bounds '->shape spec)) %fresh-shape-array))

    (define (shape . bounds)
      (if (not (even? (length bounds)))
          (assertion-violation 'shape "an even number of bounds is required" bounds))
      (let ((r (quotient (length bounds) 2)))
        (let ((los (make-vector r)) (his (make-vector r)))
          (let loop ((bs bounds) (k 0))
            (if (null? bs)
                (%fresh-shape-array los his)
                (let ((b (car bs)) (e (cadr bs)))
                  (if (not (and (exact-integer? b) (exact-integer? e)
                                (<= b e)))
                      (assertion-violation 'shape "bounds must be non-decreasing integers"
                                           b e))
                  (vector-set! los k b)
                  (vector-set! his k e)
                  (loop (cddr bs) (+ k 1))))))))

    (define (array-shape arr)
      (let ((a (%->array 'array-shape arr)))
        (%fresh-shape-array (%array-los a) (%array-his a))))

    (define (array-rank arr) (%array-rank (%->array 'array-rank arr)))

    (define (%dimension who arr k)
      (let ((a (%->array who arr)))
        (if (not (and (exact-integer? k) (<= 0 k) (< k (%array-rank a))))
            (assertion-violation who "dimension out of range" k (%array-rank a)))
        a))

    (define (array-start arr k)
      (vector-ref (%array-los (%dimension 'array-start arr k)) k))

    (define (array-end arr k)
      (vector-ref (%array-his (%dimension 'array-end arr k)) k))

    (define (array-size arr)
      (let ((a (%->array 'array-size arr)))
        (%size-from-los-his (%array-los a) (%array-his a))))

    (define (array? obj)
      (or (array-record? obj)
          (and (%gvector-entry obj) #t)
          (and (index-range? obj) (not (%range-pseudo obj)) (%range-bounded? obj))))

    ;; ---- construction ----

    (define (%fill-cyclic! who a vals)
      (if (not (null? vals))
          (let ((i 0) (nv (length vals)) (vv (list->vector vals)))
            (%odometer (%array-los a) (%array-his a)
                       (lambda (idx)
                         (%set who a idx (vector-ref vv (modulo i nv)))
                         (set! i (+ i 1)))))))

    (define (%array/storage who ent shp objs)
      (let-values (((los his) (%bounds who shp)))
        (let ((a (%dense-simple (vector-length los) los his #t ent)))
          (if (not (= (length objs) (array-size a)))
              (assertion-violation who "wrong number of elements" (length objs)
                                   (array-size a)))
          (let ((vv (list->vector objs)) (i 0))
            (%odometer los his
                       (lambda (idx)
                         (%set who a idx (vector-ref vv i))
                         (set! i (+ i 1)))))
          a)))

    (define (%make-array/storage who ent shp vals)
      (let-values (((los his) (%bounds who shp)))
        (let ((a (%dense-simple (vector-length los) los his #t ent)))
          (%fill-cyclic! who a vals)
          a)))

    (define (array shp . objs) (%array/storage 'array %vector-entry shp objs))

    (define (array/storage proto shp . objs)
      (%array/storage 'array/storage (%entry-of-proto 'array/storage proto) shp objs))

    (define (make-array shp . vals) (%make-array/storage 'make-array %vector-entry shp vals))

    (define (make-array/storage proto shp . vals)
      (%make-array/storage 'make-array/storage (%entry-of-proto 'make-array/storage proto)
                           shp vals))

    (define (build-array shp getter . setter)
      (if (not (procedure? getter))
          (assertion-violation 'build-array "getter must be a procedure" getter))
      (if (and (pair? setter) (not (procedure? (car setter))))
          (assertion-violation 'build-array "setter must be a procedure" (car setter)))
      (let-values (((los his) (%bounds 'build-array shp)))
        (%make-general (vector-length los) los his getter
                       (if (null? setter) #f (car setter)))))

    (define (index-array shp)
      (let-values (((los his) (%bounds 'index-array shp)))
        (let ((a (%dense-simple (vector-length los) los his #f %vector-entry)))
          (let ((backing (vector-ref (%array-payload a) 0)))
            (let loop ((o 0))
              (if (< o (vector-length backing))
                  (begin (vector-set! backing o o) (loop (+ o 1))))))
          a)))

    ;; ---- indexing ----

    (define (array-ref arr . ks)
      (let ((a (%->array 'array-ref arr)))
        (if (and (= (length ks) 1) (%index-object? (car ks)))
            (%ref 'array-ref a (%index-elements 'array-ref (car ks)))
            (%ref 'array-ref a (list->vector ks)))))

    (define (array-set! arr . ks-obj)
      ;; (array-set! array k ... obj) or (array-set! array index obj).
      (let ((a (%->array 'array-set! arr)))
        (cond ((null? ks-obj)
               (assertion-violation 'array-set! "missing value"))
              ((and (= (length ks-obj) 2) (%index-object? (car ks-obj)))
               (%set 'array-set! a (%index-elements 'array-set! (car ks-obj)) (cadr ks-obj)))
              (else
               (let ((r (reverse ks-obj)))
                 (%set 'array-set! a (list->vector (reverse (cdr r))) (car r)))))))

    (define (array-copy! dst src)
      (let ((d (%->array 'array-copy! dst))
            (s (%->array 'array-copy! src)))
        (if (not (%same-shape? d s))
            (assertion-violation 'array-copy! "arrays must have the same shape" dst src))
        (%odometer (%array-los d) (%array-his d)
                   (lambda (idx) (%set 'array-copy! d idx (%ref 'array-copy! s idx))))))

    (define (array-fill! arr value)
      (let ((a (%->array 'array-fill! arr)))
        (%odometer (%array-los a) (%array-his a)
                   (lambda (idx) (%set 'array-fill! a idx value)))))

    ;; ---- APL-style indexing ----

    (define (%index-spec who idx lo hi)
      ;; The index IDX of a dimension with valid indexes LO .. HI-1 -> a list
      ;; (rank los his getter), where the getter takes a subscript vector over los/his and
      ;; returns the selected index value.
      (cond ((exact-integer? idx)
             (list 0 (make-vector 0) (make-vector 0) (lambda (sub) idx)))
            ((index-range? idx)
             (let ((r (%truncate-range who idx lo hi)))
               (list 1 (vector 0) (vector (%range-size r))
                     (lambda (sub) (index-range-ref r (vector-ref sub 0))))))
            ((or (array-record? idx) (%gvector-entry idx))
             (let ((a (%->array who idx)))
               (list (%array-rank a) (%array-los a) (%array-his a)
                     (lambda (sub) (%ref who a sub)))))
            (else (assertion-violation who "index must be an integer, vector, array or range"
                                       idx))))

    (define (%spec-list who a idxs)
      (if (not (= (length idxs) (%array-rank a)))
          (assertion-violation who "wrong number of indexes" idxs (%array-rank a)))
      (let loop ((is idxs) (d 0) (out '()))
        (if (null? is)
            (reverse out)
            (loop (cdr is) (+ d 1)
                  (cons (%index-spec who (car is)
                                     (vector-ref (%array-los a) d)
                                     (vector-ref (%array-his a) d))
                        out)))))

    (define (%split-vals specs J)
      ;; For a result position J (over concatenated index bounds), read the selected base
      ;; index value from each spec. Returns the list of base indexes in order.
      (let loop ((ss specs) (pos 0) (out '()))
        (if (null? ss)
            (reverse out)
            (let ((r (car (car ss)))
                  (get (list-ref (car ss) 3)))
              (let ((seg (make-vector r)))
                (let sloop ((i 0))
                  (if (< i r)
                      (begin (vector-set! seg i (vector-ref J (+ pos i)))
                             (sloop (+ i 1)))))
                (loop (cdr ss) (+ pos r) (cons (get seg) out)))))))

    (define (%concat-bounds specs which)
      (list->vector (apply append (map (lambda (s) (vector->list (which s))) specs))))

    (define (array-index-ref arr . idxs)
      (let ((a (%->array 'array-index-ref arr)))
        (if (let all-int? ((ls idxs))
              (or (null? ls)
                  (and (exact-integer? (car ls)) (all-int? (cdr ls)))))
            (%ref 'array-index-ref a (list->vector idxs))
            (let* ((specs (%spec-list 'array-index-ref a idxs))
                   (rlos (%concat-bounds specs cadr))
                   (rhis (%concat-bounds specs caddr))
                   (out (%dense-simple (vector-length rlos) rlos rhis #f
                                       (vector-ref (%array-payload* a) 3))))
              (%dense-fill! out
                            (lambda (J)
                              (%ref 'array-index-ref a (list->vector (%split-vals specs J)))))
              out))))

    (define (%array-payload* a)
      ;; Payload whose slot 3 is a storage entry: that of simple arrays, else the vector one.
      (if (eq? (%array-kind a) 'simple)
          (%array-payload a)
          (vector #f 0 #f %vector-entry)))

    (define (array-index-share arr . idxs)
      (let* ((a (%->array 'array-index-share arr))
             (specs (%spec-list 'array-index-share a idxs))
             (rlos (%concat-bounds specs cadr))
             (rhis (%concat-bounds specs caddr)))
        (let ((lookups (lambda (J) (list->vector (%split-vals specs J)))))
          (%make-general (vector-length rlos) rlos rhis
                         (lambda (J) (%ref 'array-index-share a (lookups J)))
                         (if (%array-mutable? a)
                             (lambda (J value) (%set 'array-index-share a (lookups J) value))
                             #f)))))

    ;; ---- views and transformations ----

    (define (array-transform arr shp transform)
      (if (not (procedure? transform))
          (assertion-violation 'array-transform "transform must be a procedure" transform))
      (let-values (((los his) (%bounds 'array-transform shp)))
        (let ((a (%->array 'array-transform arr)))
          (%make-general (vector-length los) los his
                         (lambda (J) (%ref 'array-transform a (transform J)))
                         (if (%array-mutable? a)
                             (lambda (J value) (%set 'array-transform a (transform J) value))
                             #f)))))

    (define (%row-ordinal los his idx)
      ;; Row-major ordinal of absolute index IDX.
      (let ((strides (%row-strides (%lens los his))))
        (let ((n (vector-length idx)))
          (let loop ((d 0) (acc 0))
            (if (= d n)
                acc
                (loop (+ d 1) (+ acc (* (vector-ref strides d)
                                        (- (vector-ref idx d)
                                           (vector-ref los d))))))))))

    (define (%ordinal-index los his ord)
      ;; Inverse of %row-ordinal: absolute index vector of ORD.
      (let ((lens (%lens los his)))
        (let ((n (vector-length los)))
          (let ((idx (make-vector n)))
            (let loop ((d (- n 1)) (o ord))
              (if (< d 0)
                  idx
                  (let ((len (vector-ref lens d)))
                    (vector-set! idx d (+ (vector-ref los d)
                                          (modulo o len)))
                    (loop (- d 1) (quotient o len)))))))))

    (define (array-reshape arr shp)
      (let-values (((los his) (%bounds 'array-reshape shp)))
        (let ((a (%->array 'array-reshape arr))
              (rank (vector-length los)))
          (if (not (= (%size-from-los-his los his) (array-size a)))
              (assertion-violation 'array-reshape "sizes must match"
                                   (%size-from-los-his los his) (array-size a)))
          ;; A dense simple array reshapes to a simple array over the same backing store; the
          ;; offset is recomputed purely from the new bounds (dense backing starts at 0).
          (if (%dense? a)
              (let ((new-strides (%row-strides (%lens los his)))
                    (p (%array-payload a)))
                (let loop ((i 0) (off 0))
                  (if (= i rank)
                      (%make-simple rank los his (vector-ref p 0) off new-strides
                                    (vector-ref p 3) (%array-mutable? a))
                      (loop (+ i 1) (- off (* (vector-ref new-strides i)
                                              (vector-ref los i)))))))
              (let ((src (lambda (J)
                           (%ordinal-index (%array-los a) (%array-his a)
                                           (%row-ordinal los his J)))))
                (%make-general
                 rank los his
                 (lambda (J) (%ref 'array-reshape a (src J)))
                 (if (%array-mutable? a)
                     (lambda (J value) (%set 'array-reshape a (src J) value))
                     #f)))))))

    (define (share-array arr shp proc)
      ;; Probe the affine PROC as the specification's implementation note describes: the
      ;; constant term plus one unit vector per result dimension. A simple base stays simple;
      ;; a general base gets a general view that calls PROC on every access.
      (let-values (((los his) (%bounds 'share-array shp)))
        (let ((a (%->array 'share-array arr))
              (rank (vector-length los)))
          (if (not (procedure? proc))
              (assertion-violation 'share-array "proc must be a procedure" proc))
          (if (not (eq? (%array-kind a) 'simple))
              (let ((src (lambda (J) (call-with-values (lambda () (apply proc (vector->list J)))
                                       vector))))
                (%make-general rank los his
                               (lambda (J) (%ref 'share-array a (src J)))
                               (if (%array-mutable? a)
                                   (lambda (J value) (%set 'share-array a (src J) value))
                                   #f)))
              (let ((base-rank (%array-rank a))
                    (p (%array-payload a)))
                (let ((const (call-with-values
                                 (lambda () (apply proc (make-list rank 0)))
                               list)))
                  (if (not (= (length const) base-rank))
                      (assertion-violation 'share-array "proc returned the wrong number of values"
                                           (length const) base-rank))
                  (let ((coeff (make-vector rank)))
                    (let iloop ((i 0))
                      (if (< i rank)
                          (begin
                            (vector-set! coeff i
                                         (let ((u (make-vector rank 0)))
                                           (vector-set! u i 1)
                                           (call-with-values
                                               (lambda () (apply proc (vector->list u)))
                                             (lambda vals
                                               (if (not (= (length vals) base-rank))
                                                   (assertion-violation
                                                    'share-array
                                                    "proc returned the wrong number of values"
                                                    (length vals) base-rank))
                                               (map - vals const)))))
                            (iloop (+ i 1)))))
                    (let ((base-strides (vector-ref p 2))
                          (new-strides (make-vector rank 0))
                          (new-off (vector-ref p 1)))
                      (let jloop ((j 0))
                        (if (< j base-rank)
                            (begin
                              (set! new-off (+ new-off (* (list-ref const j)
                                                          (vector-ref base-strides j))))
                              (let kloop ((i 0))
                                (if (< i rank)
                                    (begin
                                      (vector-set! new-strides i
                                                   (+ (vector-ref new-strides i)
                                                      (* (list-ref (vector-ref coeff i) j)
                                                         (vector-ref base-strides j))))
                                      (kloop (+ i 1)))))
                              (jloop (+ j 1)))))
                      (%make-simple rank los his (vector-ref p 0) new-off new-strides
                                    (vector-ref p 3) (%array-mutable? a))))))))))

    (define (array-flatten arr)
      ;; A fresh simple copy, with the storage kind of ARR when ARR is simple.
      (let* ((a (%->array 'array-flatten arr))
             (ent (vector-ref (%array-payload* a) 3))
             (los (%array-los a))
             (his (%array-his a))
             (out ((vector-ref ent 4) (%size-from-los-his los his)))
             (set (vector-ref ent 2))
             (o 0))
        (%odometer los his
                   (lambda (idx)
                     (set out o (%ref 'array-flatten a idx))
                     (set! o (+ o 1))))
        out))

    (define (array->vector arr)
      (let ((a (%->array 'array->vector arr)))
        (if (%dense? a)
            (vector-ref (%array-payload a) 0)
            (array-flatten a))))

    ;; ---- array as procedure ----

    (define (array->procedure arr)
      (let ((a (%->array 'array->procedure arr)))
        (getter-with-setter
         (lambda idxs (apply array-index-ref a idxs))
         (lambda args
           (if (null? args)
               (assertion-violation 'array->procedure "missing value"))
           (let* ((r (reverse args))
                  (value (car r))
                  (idxs (reverse (cdr r))))
             (if (let all-int? ((ls idxs))
                   (or (null? ls)
                       (and (exact-integer? (car ls)) (all-int? (cdr ls)))))
                 (%set 'array-set! a (list->vector idxs) value)
                 (array-copy! (apply array-index-share a idxs) value)))))))))
