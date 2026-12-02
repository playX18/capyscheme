;;; SRFI 63: Homogeneous and heterogeneous arrays, zero-based and row-major. An array is
;;; #(tag rank dims payload), payload a data vector or (base-array . mapper) if shared. Strings
;;; and vectors are rank-1 arrays too.
;;; Deviations: all arrays are heterogeneous (prototypes do not coerce), there is no equal?
;;; extension, and errors are lists headed by srfi-63-error.
(library (srfi 63)
  (export array? array-rank array-dimensions
          make-array make-shared-array
          list->array array->list vector->array array->vector
          array-in-bounds? array-ref array-set! create-array
          A:bool
          A:fixN8b A:fixN16b A:fixN32b A:fixN64b
          A:fixZ8b A:fixZ16b A:fixZ32b A:fixZ64b
          A:floR16b A:floR32b A:floR64b A:floR128b
          A:floQ32d A:floQ64d A:floQ128d
          A:floC16b A:floC32b A:floC64b A:floC128b)
  (import (rnrs))

    (define (%fail . args) (raise (cons 'srfi-63-error args)))

    (define %tag (list 'srfi-63-array))

    (define (%strict-array? obj)
      (and (vector? obj)
           (= (vector-length obj) 4)
           (eq? (vector-ref obj 0) %tag)))

    (define (array? obj)
      (or (%strict-array? obj) (vector? obj) (string? obj)))

    (define (%check-array who obj)
      (if (array? obj)
          obj
          (%fail who 'not-an-array obj)))

    (define (array-rank obj)
      (%check-array 'array-rank obj)
      (cond ((%strict-array? obj) (vector-ref obj 1))
            ((vector? obj) 1)
            (else 1)))

    (define (array-dimensions obj)
      (%check-array 'array-dimensions obj)
      (cond ((%strict-array? obj) (vector-ref obj 2))
            ((vector? obj) (list (vector-length obj)))
            (else (list (string-length obj)))))

    (define (%payload obj)
      (cond ((%strict-array? obj) (vector-ref obj 3))
            ((vector? obj) obj)
            (else obj)))

    (define (%offset dims idxs)
      (let loop ((ds dims) (is idxs) (acc 0))
        (cond ((null? ds) acc)
              ((null? is) (%fail 'array-ref 'too-few-indices idxs))
              (else (loop (cdr ds) (cdr is)
                          (+ (* acc (car ds)) (car is)))))))

    (define (%check-indices who obj idxs)
      (let ((dims (array-dimensions obj)))
        (if (not (= (length dims) (length idxs)))
            (%fail who 'wrong-rank idxs dims))
        (let loop ((ds dims) (is idxs))
          (cond ((null? ds) #t)
                ((and (integer? (car is)) (exact? (car is))
                      (<= 0 (car is)) (< (car is) (car ds)))
                 (loop (cdr ds) (cdr is)))
                (else (%fail who 'out-of-bounds (car is) dims))))))

    (define (array-in-bounds? array . idxs)
      (%check-array 'array-in-bounds? array)
      (let ((dims (array-dimensions array)))
        (and (= (length dims) (length idxs))
             (let loop ((ds dims) (is idxs))
               (or (null? ds)
                   (and (integer? (car is)) (exact? (car is))
                        (<= 0 (car is)) (< (car is) (car ds))
                        (loop (cdr ds) (cdr is))))))))

    (define (array-ref array . idxs)
      (%check-array 'array-ref array)
      (%check-indices 'array-ref array idxs)
      (let ((p (%payload array)))
        (cond ((pair? p)
               (apply array-ref (car p) (apply (cdr p) idxs)))
              ((vector? p) (vector-ref p (%offset (array-dimensions array) idxs)))
              (else (string-ref p (car idxs))))))

    (define (array-set! array obj . idxs)
      (%check-array 'array-set! array)
      (%check-indices 'array-set! array idxs)
      (let ((p (%payload array)))
        (cond ((pair? p)
               (apply array-set! (car p) obj (apply (cdr p) idxs)))
              ((vector? p)
               (vector-set! p (%offset (array-dimensions array) idxs) obj))
              (else (string-set! p (car idxs) obj)))))

    (define (%fill-value proto)
      (cond ((%strict-array? proto)
             (apply array-ref proto (map (lambda (d) 0)
                                          (array-dimensions proto))))
            ((and (vector? proto) (> (vector-length proto) 0))
             (vector-ref proto 0))
            ((vector? proto) #f)
            (else proto)))

    (define (make-array prototype . dims)
      (for-each (lambda (d)
                  (if (not (and (integer? d) (exact? d) (>= d 0)))
                      (%fail 'make-array 'bad-dimension d)))
                dims)
      (let* ((size (if (null? dims) 1 (apply * dims)))
             (fill (%fill-value prototype))
             (data (make-vector size fill)))
        (vector %tag (length dims) dims data)))

    (define (make-shared-array array mapper . dims)
      (%check-array 'make-shared-array array)
      (for-each (lambda (d)
                  (if (not (and (integer? d) (exact? d) (>= d 0)))
                      (%fail 'make-shared-array 'bad-dimension d)))
                dims)
      (if (not (procedure? mapper))
          (%fail 'make-shared-array 'not-a-procedure mapper))
      (vector %tag (length dims) dims (cons array mapper)))

    (define (%nest dims flat)
      (if (null? dims)
          (if (and (pair? flat) (null? (cdr flat)))
              (car flat)
              (%fail 'list->array 'bad-nesting flat))
          (let ((chunk (apply * (cdr dims))))
            (let loop ((n (car dims)) (rest flat) (acc '()))
              (if (= n 0)
                  (reverse acc)
                  (let ((sub (take-n rest chunk)))
                    (loop (- n 1)
                          (drop-n rest chunk)
                          (cons (%nest (cdr dims) sub) acc))))))))

    (define (take-n xs n)
      (if (or (= n 0) (null? xs))
          '()
          (cons (car xs) (take-n (cdr xs) (- n 1)))))

    (define (drop-n xs n)
      (if (or (= n 0) (null? xs))
          xs
          (drop-n (cdr xs) (- n 1))))

    (define (%dims-of rank x)
      (if (= rank 0)
          '()
          (if (not (pair? x))
              (%fail 'list->array 'not-nested x)
              (cons (length x)
                    (%dims-of (- rank 1) (car x))))))

    (define (%flatten rank x)
      (if (or (= rank 0) (not (pair? x)))
          (list x)
          (apply append (map (lambda (e) (%flatten (- rank 1) e)) x))))

    (define (list->array rank proto list)
      (if (not (and (integer? rank) (exact? rank) (>= rank 0)))
          (%fail 'list->array 'bad-rank rank))
      (let ((dims (%dims-of rank list))
            (flat (%flatten rank list)))
        (if (not (= (length flat) (if (null? dims) 1 (apply * dims))))
            (%fail 'list->array 'ragged list))
        (let ((arr (apply make-array proto dims)))
          (let loop ((is (offsets dims)) (vs flat))
            (if (null? vs)
                arr
                (begin (apply array-set! arr (car vs) (car is))
                       (loop (cdr is) (cdr vs))))))))

    (define (offsets dims)
      (if (null? dims)
          (list '())
          (let ((rest (offsets (cdr dims))))
            (let loop ((i 0) (acc '()))
              (if (= i (car dims))
                  acc
                  (loop (+ i 1)
                        (append acc
                                (map (lambda (r) (cons i r)) rest))))))))

    (define (array->list array)
      (%check-array 'array->list array)
      (let ((dims (array-dimensions array)))
        (if (null? dims)
            (apply array-ref array '())
            (%nest dims (map (lambda (is) (apply array-ref array is))
                             (offsets dims))))))

    (define (vector->array vect proto . dims)
      (if (not (vector? vect))
          (%fail 'vector->array 'not-a-vector vect))
      (let ((size (if (null? dims) 1 (apply * dims))))
        (if (not (= (vector-length vect) size))
            (%fail 'vector->array 'bad-length vect dims))
        (let ((arr (apply make-array proto dims)))
          (do ((i 0 (+ i 1)))
              ((= i size) arr)
            (apply array-set! arr (vector-ref vect i)
                   (list-ref (offsets dims) i))))))

    (define (array->vector array)
      (%check-array 'array->vector array)
      (list->vector
       (map (lambda (is) (apply array-ref array is))
            (offsets (array-dimensions array)))))

    (define create-array make-array)

    ;; Prototypes accept every type: with no argument they yield the default fill, with one they
    ;; validate it and return it as the fill.

    (define (%proto name pred default)
      (lambda args
        (cond ((null? args) default)
              ((and (null? (cdr args)) (pred (car args))) (car args))
              (else (%fail name 'bad-prototype-value args)))))

    (define A:bool (%proto 'A:bool boolean? #f))
    (define A:fixN8b (%proto 'A:fixN8b %fixN? 0))
    (define A:fixN16b (%proto 'A:fixN16b %fixN? 0))
    (define A:fixN32b (%proto 'A:fixN32b %fixN? 0))
    (define A:fixN64b (%proto 'A:fixN64b %fixN? 0))
    (define A:fixZ8b (%proto 'A:fixZ8b %fixZ? 0))
    (define A:fixZ16b (%proto 'A:fixZ16b %fixZ? 0))
    (define A:fixZ32b (%proto 'A:fixZ32b %fixZ? 0))
    (define A:fixZ64b (%proto 'A:fixZ64b %fixZ? 0))
    (define A:floR16b (%proto 'A:floR16b real? 0.0))
    (define A:floR32b (%proto 'A:floR32b real? 0.0))
    (define A:floR64b (%proto 'A:floR64b real? 0.0))
    (define A:floR128b (%proto 'A:floR128b real? 0.0))
    (define A:floQ32d (%proto 'A:floQ32d rational? 0))
    (define A:floQ64d (%proto 'A:floQ64d rational? 0))
    (define A:floQ128d (%proto 'A:floQ128d rational? 0))
    (define A:floC16b (%proto 'A:floC16b complex? 0.0+0.0i))
    (define A:floC32b (%proto 'A:floC32b complex? 0.0+0.0i))
    (define A:floC64b (%proto 'A:floC64b complex? 0.0+0.0i))
    (define A:floC128b (%proto 'A:floC128b complex? 0.0+0.0i))

    (define (%fixN? x) (and (integer? x) (exact? x) (>= x 0)))
    (define (%fixZ? x) (and (integer? x) (exact? x))))
