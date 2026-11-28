;;; SRFI 171: Transducers.
;;;
;;; A transducer is a procedure from a reducing function to a reducing function. Each reducer
;;; is a case-lambda of arities 0 (init), 1 (completion) and 2 (step). Early termination uses a
;;; `reduced` record, which the drivers unwrap. The drivers walk lists, vectors, strings,
;;; bytevectors, ports and generators with fixnum-indexed loops, and the per-element transducer
;;; steps take no rest arguments.
;;;
;;; Deviations from the specification:
;;; - port-transduce takes the reader and port (4 or 5 arguments, as the SRFI's forms); the
;;;   reference's 3-argument shorthand is not provided.
;;; - tdelete-duplicates uses an R6RS equal hashtable for the default equality and a list
;;;   search for a custom equality predicate, since a hash cannot be derived from an arbitrary
;;;   predicate.
(library (srfi 171)
  (export rcons reverse-rcons rcount rany revery
          list-transduce vector-transduce string-transduce bytevector-u8-transduce
          port-transduce generator-transduce
          tmap tfilter tremove treplace tfilter-map tdrop tdrop-while ttake ttake-while
          tconcatenate tappend-map tdelete-neighbor-duplicates tdelete-duplicates tflatten
          tsegment tpartition tadd-between tenumerate tlog)
  (import (scheme base)
          (scheme case-lambda)
          (scheme write)
          (only (rnrs arithmetic fixnums) fx+ fx<?)
          (only (rnrs hashtables) make-hashtable hashtable-contains? hashtable-set! equal-hash)
          (only (srfi 69) hash-table? hash-table-ref/default))

  ;;; Reduced values

  (define-record-type <reduced>
    (reduced value)
    reduced?
    (value unreduce))

  (define (ensure-reduced x) (if (reduced? x) x (reduced x)))

  ;;; Reducing functions

  (define rcons
    (case-lambda
      (() '())
      ((lst) (reverse lst))
      ((lst x) (cons x lst))))

  (define reverse-rcons
    (case-lambda
      (() '())
      ((lst) lst)
      ((lst x) (cons x lst))))

  (define rcount
    (case-lambda
      (() 0)
      ((result) result)
      ((result input) (fx+ result 1))))

  (define (rany pred)
    (case-lambda
      (() #f)
      ((result) result)
      ((result input)
       (let ((test (pred input)))
         (if test (reduced test) #f)))))

  (define (revery pred)
    (case-lambda
      (() #t)
      ((result) result)
      ((result input)
       (let ((test (pred input)))
         (if (and result test) test (reduced #f))))))

  ;;; Drivers

  ;; Each reduce loop stops at a reduced value and returns its contents.
  (define (list-reduce f init lst)
    (let loop ((acc init) (l lst))
      (if (null? l)
          acc
          (let ((v (f acc (car l))))
            (if (reduced? v) (unreduce v) (loop v (cdr l)))))))

  (define (vector-reduce f init vec)
    (let ((len (vector-length vec)))
      (let loop ((i 0) (acc init))
        (if (fx<? i len)
            (let ((v (f acc (vector-ref vec i))))
              (if (reduced? v) (unreduce v) (loop (fx+ i 1) v)))
            acc))))

  (define (string-reduce f init str)
    (let ((len (string-length str)))
      (let loop ((i 0) (acc init))
        (if (fx<? i len)
            (let ((v (f acc (string-ref str i))))
              (if (reduced? v) (unreduce v) (loop (fx+ i 1) v)))
            acc))))

  (define (bytevector-u8-reduce f init bv)
    (let ((len (bytevector-length bv)))
      (let loop ((i 0) (acc init))
        (if (fx<? i len)
            (let ((v (f acc (bytevector-u8-ref bv i))))
              (if (reduced? v) (unreduce v) (loop (fx+ i 1) v)))
            acc))))

  (define (reader-reduce f init reader port)
    (let loop ((acc init))
      (let ((val (reader port)))
        (if (eof-object? val)
            acc
            (let ((v (f acc val)))
              (if (reduced? v) (unreduce v) (loop v)))))))

  (define (generator-reduce f init gen)
    (let loop ((acc init))
      (let ((val (gen)))
        (if (eof-object? val)
            acc
            (let ((v (f acc val)))
              (if (reduced? v) (unreduce v) (loop v)))))))

  (define (drive reduce xform f init coll)
    (let* ((xf (xform f))
           (result (reduce xf init coll)))
      (xf result)))

  (define list-transduce
    (case-lambda
      ((xform f coll) (drive list-reduce xform f (f) coll))
      ((xform f init coll) (drive list-reduce xform f init coll))))

  (define vector-transduce
    (case-lambda
      ((xform f coll) (drive vector-reduce xform f (f) coll))
      ((xform f init coll) (drive vector-reduce xform f init coll))))

  (define string-transduce
    (case-lambda
      ((xform f coll) (drive string-reduce xform f (f) coll))
      ((xform f init coll) (drive string-reduce xform f init coll))))

  (define bytevector-u8-transduce
    (case-lambda
      ((xform f coll) (drive bytevector-u8-reduce xform f (f) coll))
      ((xform f init coll) (drive bytevector-u8-reduce xform f init coll))))

  (define (port-transduce-with xform f init reader port)
    (let* ((xf (xform f))
           (result (reader-reduce xf init reader port)))
      (xf result)))

  (define port-transduce
    (case-lambda
      ((xform f reader port) (port-transduce-with xform f (f) reader port))
      ((xform f init reader port) (port-transduce-with xform f init reader port))))

  (define generator-transduce
    (case-lambda
      ((xform f gen) (drive generator-reduce xform f (f) gen))
      ((xform f init gen) (drive generator-reduce xform f init gen))))

  ;;; Transducers

  (define (tmap f)
    (lambda (reducer)
      (case-lambda
        (() (reducer))
        ((result) (reducer result))
        ((result input) (reducer result (f input))))))

  (define (tfilter pred)
    (lambda (reducer)
      (case-lambda
        (() (reducer))
        ((result) (reducer result))
        ((result input) (if (pred input) (reducer result input) result)))))

  (define (tremove pred)
    (tfilter (lambda (x) (not (pred x)))))

  (define (make-replacer mapping)
    (cond
     ((list? mapping)
      (lambda (x)
        (let ((entry (assoc x mapping)))
          (if entry (cdr entry) x))))
     ((hash-table? mapping)
      (lambda (x) (hash-table-ref/default mapping x x)))
     ((procedure? mapping) mapping)
     (else (error "Unsupported mapping in treplace" mapping))))

  (define (treplace mapping)
    (tmap (make-replacer mapping)))

  (define (tfilter-map f)
    (lambda (reducer)
      ((tmap f) ((tfilter values) reducer))))

  (define (tdrop n)
    (lambda (reducer)
      (let ((remaining (+ n 1)))
        (case-lambda
          (() (reducer))
          ((result) (reducer result))
          ((result input)
           (set! remaining (- remaining 1))
           (if (> remaining 0)
               result
               (reducer result input)))))))

  (define (tdrop-while pred)
    (lambda (reducer)
      (let ((dropping? #t))
        (case-lambda
          (() (reducer))
          ((result) (reducer result))
          ((result input)
           (if (and dropping? (pred input))
               result
               (begin
                 (set! dropping? #f)
                 (reducer result input))))))))

  (define (ttake n)
    (lambda (reducer)
      (let ((remaining n))
        (case-lambda
          (() (reducer))
          ((result) (reducer result))
          ((result input)
           (let ((result (if (> remaining 0) (reducer result input) result)))
             (set! remaining (- remaining 1))
             (if (> remaining 0) result (ensure-reduced result))))))))

  (define (ttake-while pred . maybe-retf)
    (let ((retf (if (null? maybe-retf) (lambda (result input) result) (car maybe-retf))))
      (lambda (reducer)
        (let ((taking? #t))
          (case-lambda
            (() (reducer))
            ((result) (reducer result))
            ((result input)
             (if (and taking? (pred input))
                 (reducer result input)
                 (begin
                   (set! taking? #f)
                   (ensure-reduced (retf result input))))))))))

  ;; Passes each element of a list input to the reducer, stopping at a reduced value.
  (define (tconcatenate reducer)
    (case-lambda
      (() (reducer))
      ((result) (reducer result))
      ((result input)
       (let loop ((result result) (l input))
         (cond ((reduced? result) result)
               ((null? l) result)
               (else (loop (reducer result (car l)) (cdr l))))))))

  (define (tappend-map f)
    (lambda (reducer)
      ((tmap f) (tconcatenate reducer))))

  (define (tflatten reducer)
    (letrec ((step
              (lambda (result input)
                (if (list? input)
                    (let loop ((result result) (l input))
                      (cond ((reduced? result) result)
                            ((null? l) result)
                            (else (loop (step result (car l)) (cdr l)))))
                    (reducer result input)))))
      (case-lambda
        (() (reducer))
        ((result) (reducer result))
        ((result input) (step result input)))))

  (define tdelete-neighbor-duplicates
    (case-lambda
      (() (tdelete-neighbor-duplicates equal?))
      ((same?)
       (lambda (reducer)
         (let ((first? #t) (prev #f))
           (case-lambda
             (() (reducer))
             ((result) (reducer result))
             ((result input)
              (if (and (not first?) (same? prev input))
                  result
                  (begin
                    (set! first? #f)
                    (set! prev input)
                    (reducer result input))))))))))

  (define tdelete-duplicates
    (case-lambda
      (() (tdelete-duplicates equal?))
      ((same?)
       (lambda (reducer)
         (if (eq? same? equal?)
             (let ((seen (make-hashtable equal-hash equal?)))
               (case-lambda
                 (() (reducer))
                 ((result) (reducer result))
                 ((result input)
                  (if (hashtable-contains? seen input)
                      result
                      (begin
                        (hashtable-set! seen input #t)
                        (reducer result input))))))
             (let ((seen '()))
               (case-lambda
                 (() (reducer))
                 ((result) (reducer result))
                 ((result input)
                  (if (let loop ((s seen))
                        (and (pair? s) (or (same? (car s) input) (loop (cdr s)))))
                      result
                      (begin
                        (set! seen (cons input seen))
                        (reducer result input)))))))))))

  (define (tsegment n)
    (if (not (and (integer? n) (exact? n) (> n 0)))
        (error "argument to tsegment must be a positive integer" n))
    (lambda (reducer)
      (let ((i 0)
            (collect (make-vector n)))
        (case-lambda
          (() (reducer))
          ((result)
           (let ((result (if (= i 0)
                             result
                             (reducer result (vector->list collect 0 i)))))
             (set! i 0)
             (if (reduced? result)
                 (reducer (unreduce result))
                 (reducer result))))
          ((result input)
           (vector-set! collect i input)
           (set! i (+ i 1))
           (if (< i n)
               result
               (let ((segment (vector->list collect 0 i)))
                 (set! i 0)
                 (reducer result segment))))))))

  (define (tpartition f)
    (lambda (reducer)
      (let ((first? #t) (prev #f) (collect '()))
        (case-lambda
          (() (reducer))
          ((result)
           (let ((result (if (null? collect)
                             result
                             (reducer result (reverse collect)))))
             (set! collect '())
             (if (reduced? result)
                 (reducer (unreduce result))
                 (reducer result))))
          ((result input)
           (let ((key (f input)))
             (cond
              ((or first? (equal? key prev))
               (set! first? #f)
               (set! prev key)
               (set! collect (cons input collect))
               result)
              (else
               (let ((segment (reverse collect)))
                 (set! prev key)
                 (set! collect (list input))
                 (reducer result segment))))))))))

  (define (tadd-between elem)
    (lambda (reducer)
      (let ((send-elem? #f))
        (case-lambda
          (() (reducer))
          ((result) (reducer result))
          ((result input)
           (if send-elem?
               (let ((result (reducer result elem)))
                 (if (reduced? result) result (reducer result input)))
               (begin
                 (set! send-elem? #t)
                 (reducer result input))))))))

  (define tenumerate
    (case-lambda
      (() (tenumerate 0))
      ((start)
       (lambda (reducer)
         (let ((k start))
           (case-lambda
             (() (reducer))
             ((result) (reducer result))
             ((result input)
              (let ((indexed (cons k input)))
                (set! k (+ k 1))
                (reducer result indexed)))))))))

  (define tlog
    (case-lambda
      (() (tlog (lambda (result input) (write input) (newline))))
      ((log-function)
       (lambda (reducer)
         (case-lambda
           (() (reducer))
           ((result) (reducer result))
           ((result input)
            (log-function result input)
            (reducer result input)))))))
  )
