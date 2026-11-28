;;; SRFI 25: Multi-dimensional Array Primitives.
;;;
;;; A plain array is a record holding its bounds, its row-major strides and one backing vector.
;;; `array-ref` and `array-set!` are case-lambdas with rank-1 and rank-2 clauses that do the
;;; offset arithmetic with fixnum operations and no rest list; other ranks take a general path.
;;; A shared view (`share-array`) keeps its parent and a mapper from view indices to parent
;;; indices, so reads through a view go to the parent.
;;;
;;; Deviations from the specification:
;;; - `shape` is a procedure rather than a macro. It takes the bounds flattened, as in
;;;   (shape 0 2 0 3), which gives the same value.
;;; - Errors are R6RS conditions raised with `error` or `assertion-violation`.
(library (srfi 25)
  (export array? make-array make-initialized-array shape
          array-rank array-start array-end array-shape array-in-bounds?
          array-ref array-set! share-array
          array-copy array-map array-for-each array-fill!)
  (import (rnrs) (only (rnrs arithmetic fixnums) fx+ fx- fx* fx<? fx<=? fx=?))

  (define-record-type (<array> %make-array array?)
    (fields (immutable rank %rank)
            (immutable lows %lows)
            (immutable highs %highs)
            (immutable strides %strides)
            (immutable data %data)
            (immutable base %base)
            (immutable mapper %mapper)))

  (define (%bounds? b)
    (or (null? b)
        (and (exact-integer? (car b))
             (exact-integer? (cadr b))
             (<= (car b) (cadr b))
             (%bounds? (cddr b)))))

  (define (shape . bounds)
    (if (and (even? (length bounds)) (%bounds? bounds))
        (list->vector bounds)
        (error 'shape "shape needs (lower upper) integer pairs" bounds)))

  (define (%check-shape sh who)
    (unless (and (vector? sh) (even? (vector-length sh)) (%bounds? (vector->list sh)))
      (assertion-violation who "bad shape" sh)))

  (define (%check-array a who)
    (unless (array? a) (assertion-violation who "not an array" a)))

  ;; Builds a record from a shape vector. Lows and highs are vectors of bounds, and strides are
  ;; row-major. The backing data is a fresh vector filled with INIT.
  (define (%new-plain sh init)
    (let* ((r (quotient (vector-length sh) 2))
           (lows (make-vector r 0))
           (highs (make-vector r 0))
           (strides (make-vector r 1)))
      (do ((d 0 (+ d 1))) ((= d r))
        (vector-set! lows d (vector-ref sh (* d 2)))
        (vector-set! highs d (vector-ref sh (+ (* d 2) 1))))
      (let loop ((d (- r 1)) (acc 1))
        (when (>= d 0)
          (vector-set! strides d acc)
          (loop (- d 1) (* acc (- (vector-ref highs d) (vector-ref lows d))))))
      (let ((size (let loop ((d 0) (acc 1))
                    (if (= d r) acc
                        (loop (+ d 1) (* acc (- (vector-ref highs d) (vector-ref lows d))))))))
        (%make-array r lows highs strides (make-vector size init) #f #f))))

  (define (%index-error who indices)
    (error who "index out of bounds or wrong number of indices" indices))

  ;; Storage offset of an index list in a plain array, or an error.
  (define (%offset a indices who)
    (let ((r (%rank a)) (lows (%lows a)) (highs (%highs a)) (strides (%strides a)))
      (let loop ((d 0) (idx indices) (acc 0))
        (cond ((and (null? idx) (= d r)) acc)
              ((or (null? idx) (= d r)) (%index-error who indices))
              (else
               (let ((i (car idx)))
                 (if (and (exact-integer? i)
                          (<= (vector-ref lows d) i)
                          (< i (vector-ref highs d)))
                     (loop (+ d 1) (cdr idx)
                           (+ acc (* (- i (vector-ref lows d)) (vector-ref strides d))))
                     (%index-error who indices))))))))

  (define (%each-index a proc)
    (let ((r (%rank a)) (lows (%lows a)) (highs (%highs a)))
      (let walk ((d 0) (acc '()))
        (if (= d r)
            (proc (reverse acc))
            (do ((i (vector-ref lows d) (+ i 1)))
                ((= i (vector-ref highs d)))
              (walk (+ d 1) (cons i acc)))))))

  (define (make-array sh . args)
    (%check-shape sh 'make-array)
    (%new-plain sh (if (pair? args) (car args) #f)))

  (define (make-initialized-array sh init)
    (%check-shape sh 'make-initialized-array)
    (let ((a (%new-plain sh #f)))
      (%each-index a (lambda (indices)
                       (vector-set! (%data a) (%offset a indices 'make-initialized-array)
                                    (apply init indices))))
      a))

  (define (array-rank a)
    (%check-array a 'array-rank)
    (%rank a))

  (define (array-start a dim)
    (%check-array a 'array-start)
    (if (and (exact-integer? dim) (<= 0 dim) (< dim (%rank a)))
        (vector-ref (%lows a) dim)
        (error 'array-start "bad dimension" dim)))

  (define (array-end a dim)
    (%check-array a 'array-end)
    (if (and (exact-integer? dim) (<= 0 dim) (< dim (%rank a)))
        (vector-ref (%highs a) dim)
        (error 'array-end "bad dimension" dim)))

  (define (array-shape a)
    (%check-array a 'array-shape)
    (let ((v (make-vector (* 2 (%rank a)))))
      (do ((d 0 (+ d 1))) ((= d (%rank a)) v)
        (vector-set! v (* d 2) (vector-ref (%lows a) d))
        (vector-set! v (+ (* d 2) 1) (vector-ref (%highs a) d)))))

  (define (array-in-bounds? a . indices)
    (%check-array a 'array-in-bounds?)
    (and (= (length indices) (%rank a))
         (let loop ((d 0) (idx indices))
           (or (null? idx)
               (and (exact-integer? (car idx))
                    (<= (vector-ref (%lows a) d) (car idx))
                    (< (car idx) (vector-ref (%highs a) d))
                    (loop (+ d 1) (cdr idx)))))))

  ;; Reads and writes. A view (base set) goes through the mapper to its parent.
  (define (%ref a indices)
    (if (%base a)
        (%ref (%base a) ((%mapper a) indices))
        (vector-ref (%data a) (%offset a indices 'array-ref))))

  (define (%set! a indices value)
    (if (%base a)
        (%set! (%base a) ((%mapper a) indices) value)
        (vector-set! (%data a) (%offset a indices 'array-set!) value)))

  (define array-ref
    (case-lambda
      ((a i)
       (if (and (array? a) (not (%base a)) (= (%rank a) 1)
                (fixnum? i)
                (fx<=? (vector-ref (%lows a) 0) i)
                (fx<? i (vector-ref (%highs a) 0)))
           (vector-ref (%data a) (fx- i (vector-ref (%lows a) 0)))
           (general-array-ref a (list i))))
      ((a i j)
       (if (and (array? a) (not (%base a)) (= (%rank a) 2)
                (fixnum? i) (fixnum? j)
                (fx<=? (vector-ref (%lows a) 0) i)
                (fx<? i (vector-ref (%highs a) 0))
                (fx<=? (vector-ref (%lows a) 1) j)
                (fx<? j (vector-ref (%highs a) 1)))
           (vector-ref (%data a)
                       (fx+ (fx* (fx- i (vector-ref (%lows a) 0))
                                 (vector-ref (%strides a) 0))
                            (fx- j (vector-ref (%lows a) 1))))
           (general-array-ref a (list i j))))
      ((a . indices) (general-array-ref a indices))))

  (define array-set!
    (case-lambda
      ((a value i)
       (if (and (array? a) (not (%base a)) (= (%rank a) 1)
                (fixnum? i)
                (fx<=? (vector-ref (%lows a) 0) i)
                (fx<? i (vector-ref (%highs a) 0)))
           (vector-set! (%data a) (fx- i (vector-ref (%lows a) 0)) value)
           (general-array-set! a value (list i))))
      ((a value i j)
       (if (and (array? a) (not (%base a)) (= (%rank a) 2)
                (fixnum? i) (fixnum? j)
                (fx<=? (vector-ref (%lows a) 0) i)
                (fx<? i (vector-ref (%highs a) 0))
                (fx<=? (vector-ref (%lows a) 1) j)
                (fx<? j (vector-ref (%highs a) 1)))
           (vector-set! (%data a)
                        (fx+ (fx* (fx- i (vector-ref (%lows a) 0))
                                  (vector-ref (%strides a) 0))
                             (fx- j (vector-ref (%lows a) 1)))
                        value)
           (general-array-set! a value (list i j))))
      ((a value . indices) (general-array-set! a value indices))))

  (define (general-array-ref a indices)
    (%check-array a 'array-ref)
    (%ref a indices))

  (define (general-array-set! a value indices)
    (%check-array a 'array-set!)
    (%set! a indices value))

  ;; A view of A with the new shape SH; index list I in the view maps to (PROC I) in A.
  (define (share-array a sh proc)
    (%check-array a 'share-array)
    (%check-shape sh 'share-array)
    (unless (procedure? proc)
      (assertion-violation 'share-array "mapper must be a procedure" proc))
    (let ((v (%new-plain sh #f)))
      (%make-array (%rank v) (%lows v) (%highs v) (%strides v) #f a proc)))

  (define (array-copy a)
    (%check-array a 'array-copy)
    (let ((c (make-initialized-array (array-shape a)
                                     (lambda indices (general-array-ref a indices)))))
      c))

  (define (array-map proc a . rest)
    (%check-array a 'array-map)
    (for-each (lambda (b) (%check-array b 'array-map)) rest)
    (make-initialized-array
     (array-shape a)
     (lambda indices
       (apply proc (general-array-ref a indices)
              (map (lambda (b) (general-array-ref b indices)) rest)))))

  (define (array-for-each proc a . rest)
    (%check-array a 'array-for-each)
    (for-each (lambda (b) (%check-array b 'array-for-each)) rest)
    (%each-index a
                 (lambda (indices)
                   (apply proc (general-array-ref a indices)
                          (map (lambda (b) (general-array-ref b indices)) rest)))))

  (define (array-fill! a value)
    (%check-array a 'array-fill!)
    (%each-index a (lambda (indices) (general-array-set! a value indices))))
)
