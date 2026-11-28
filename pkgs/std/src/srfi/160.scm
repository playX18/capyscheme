;;; SRFI 160: Homogeneous numeric vector libraries (u8 to f64).
;;;
;;; The ten real types share the storage of (srfi 4 internal), so `(srfi 160)` and `(srfi 4)`
;;; vectors are the same objects. The SRFI 4 constructors, predicates and element accessors are
;;; re-exported unchanged. The other operations are written once over an accessor record and
;;; instantiated for each type by `define-type`. Single-vector loops use fixnum indices.
;;;
;;; Deviations from the specification:
;;; - c64 and c128 vectors are not provided.
;;; - The per-type sub-libraries (srfi 160 u8) and so on are not provided; everything is
;;;   exported from (srfi 160).
;;; - Only the core operations are provided: the list, copy, append, fill, comparison, map,
;;;   for-each, fold, reverse-copy and vector conversion procedures. Unfold, take, drop,
;;;   segment, search, partition, filter, generator, comparator, write and the rest of the
;;;   SRFI 160 base list are not provided.
;;; - Index and range arguments are not checked.
(library (srfi 160)
  (export make-u8vector u8vector? u8vector u8vector-length u8vector-ref u8vector-set!
          list->u8vector u8vector->list u8vector-copy u8vector-copy! u8vector-append
          u8vector-fill! u8vector-empty? u8vector= u8vector-map u8vector-map!
          u8vector-for-each u8vector-fold u8vector-fold-right u8vector-reverse-copy
          u8vector->vector vector->u8vector make-s8vector s8vector? s8vector
          s8vector-length s8vector-ref s8vector-set! list->s8vector s8vector->list
          s8vector-copy s8vector-copy! s8vector-append s8vector-fill! s8vector-empty?
          s8vector= s8vector-map s8vector-map! s8vector-for-each s8vector-fold
          s8vector-fold-right s8vector-reverse-copy s8vector->vector vector->s8vector
          make-u16vector u16vector? u16vector u16vector-length u16vector-ref
          u16vector-set! list->u16vector u16vector->list u16vector-copy
          u16vector-copy! u16vector-append u16vector-fill! u16vector-empty? u16vector=
          u16vector-map u16vector-map! u16vector-for-each u16vector-fold
          u16vector-fold-right u16vector-reverse-copy u16vector->vector
          vector->u16vector make-s16vector s16vector? s16vector s16vector-length
          s16vector-ref s16vector-set! list->s16vector s16vector->list s16vector-copy
          s16vector-copy! s16vector-append s16vector-fill! s16vector-empty? s16vector=
          s16vector-map s16vector-map! s16vector-for-each s16vector-fold
          s16vector-fold-right s16vector-reverse-copy s16vector->vector
          vector->s16vector make-u32vector u32vector? u32vector u32vector-length
          u32vector-ref u32vector-set! list->u32vector u32vector->list u32vector-copy
          u32vector-copy! u32vector-append u32vector-fill! u32vector-empty? u32vector=
          u32vector-map u32vector-map! u32vector-for-each u32vector-fold
          u32vector-fold-right u32vector-reverse-copy u32vector->vector
          vector->u32vector make-s32vector s32vector? s32vector s32vector-length
          s32vector-ref s32vector-set! list->s32vector s32vector->list s32vector-copy
          s32vector-copy! s32vector-append s32vector-fill! s32vector-empty? s32vector=
          s32vector-map s32vector-map! s32vector-for-each s32vector-fold
          s32vector-fold-right s32vector-reverse-copy s32vector->vector
          vector->s32vector make-u64vector u64vector? u64vector u64vector-length
          u64vector-ref u64vector-set! list->u64vector u64vector->list u64vector-copy
          u64vector-copy! u64vector-append u64vector-fill! u64vector-empty? u64vector=
          u64vector-map u64vector-map! u64vector-for-each u64vector-fold
          u64vector-fold-right u64vector-reverse-copy u64vector->vector
          vector->u64vector make-s64vector s64vector? s64vector s64vector-length
          s64vector-ref s64vector-set! list->s64vector s64vector->list s64vector-copy
          s64vector-copy! s64vector-append s64vector-fill! s64vector-empty? s64vector=
          s64vector-map s64vector-map! s64vector-for-each s64vector-fold
          s64vector-fold-right s64vector-reverse-copy s64vector->vector
          vector->s64vector make-f32vector f32vector? f32vector f32vector-length
          f32vector-ref f32vector-set! list->f32vector f32vector->list f32vector-copy
          f32vector-copy! f32vector-append f32vector-fill! f32vector-empty? f32vector=
          f32vector-map f32vector-map! f32vector-for-each f32vector-fold
          f32vector-fold-right f32vector-reverse-copy f32vector->vector
          vector->f32vector make-f64vector f64vector? f64vector f64vector-length
          f64vector-ref f64vector-set! list->f64vector f64vector->list f64vector-copy
          f64vector-copy! f64vector-append f64vector-fill! f64vector-empty? f64vector=
          f64vector-map f64vector-map! f64vector-for-each f64vector-fold
          f64vector-fold-right f64vector-reverse-copy f64vector->vector
          vector->f64vector)
  (import (rnrs) (rnrs arithmetic fixnums)
          (except (srfi 4 internal) u8vector->list s8vector->list u16vector->list s16vector->list u32vector->list s32vector->list u64vector->list s64vector->list f32vector->list f64vector->list))

  (define-record-type (vops make-vops vops?)
    (fields len ref set make)
    (sealed #t))

  ;; The start and end of a range argument list R (zero, one or two indices) within a vector of
  ;; length LEN.
  (define (range-of len r)
    (let* ([s (if (pair? r) (car r) 0)]
           [e (if (and (pair? r) (pair? (cdr r))) (cadr r) len)])
      (values s e)))

  (define (vops->list o v r)
    (let-values ([(s e) (range-of ((vops-len o) v) r)])
      (let ([ref (vops-ref o)])
        (let loop ([i (fx- e 1)] [acc '()])
          (if (fx<? i s) acc (loop (fx- i 1) (cons (ref v i) acc)))))))

  (define (vcopy o v r)
    (let-values ([(s e) (range-of ((vops-len o) v) r)])
      (let* ([n (fx- e s)] [res ((vops-make o) n)] [ref (vops-ref o)] [set (vops-set o)])
        (let loop ([i 0])
          (when (fx<? i n) (set res i (ref v (fx+ s i))) (loop (fx+ i 1))))
        res)))

  (define (vcopy! o to at from r)
    (let-values ([(s e) (range-of ((vops-len o) from) r)])
      (let ([ref (vops-ref o)] [set (vops-set o)] [n (fx- e s)])
        (if (and (eq? to from) (fx>? at s))
            (let loop ([i (fx- n 1)])
              (when (fx>=? i 0) (set to (fx+ at i) (ref from (fx+ s i))) (loop (fx- i 1))))
            (let loop ([i 0])
              (when (fx<? i n) (set to (fx+ at i) (ref from (fx+ s i))) (loop (fx+ i 1))))))))

  (define (vappend o vs)
    (let* ([len (vops-len o)]
           [total (let sum ([vs vs] [n 0]) (if (null? vs) n (sum (cdr vs) (fx+ n (len (car vs))))))]
           [res ((vops-make o) total)]
           [ref (vops-ref o)] [set (vops-set o)])
      (let outer ([vs vs] [at 0])
        (unless (null? vs)
          (let* ([v (car vs)] [n (len v)])
            (let loop ([i 0])
              (when (fx<? i n) (set res (fx+ at i) (ref v i)) (loop (fx+ i 1))))
            (outer (cdr vs) (fx+ at n)))))
      res))

  (define (vfill! o v x r)
    (let-values ([(s e) (range-of ((vops-len o) v) r)])
      (let ([set (vops-set o)])
        (let loop ([i s])
          (when (fx<? i e) (set v i x) (loop (fx+ i 1)))))))

  (define (vmin-length o vs)
    (let ([len (vops-len o)])
      (let loop ([vs vs] [n (greatest-fixnum)])
        (if (null? vs) n (loop (cdr vs) (fxmin n (len (car vs))))))))

  (define (vequal o vs)
    (or (null? vs) (null? (cdr vs))
        (let* ([len (vops-len o)] [ref (vops-ref o)] [v0 (car vs)] [n (len v0)])
          (let check ([vs (cdr vs)])
            (or (null? vs)
                (and (fx=? (len (car vs)) n)
                     (let loop ([i 0])
                       (or (fx=? i n)
                           (and (= (ref v0 i) (ref (car vs) i)) (loop (fx+ i 1)))))
                     (check (cdr vs))))))))

  (define (vmap o f vs)
    (let* ([n (vmin-length o vs)] [res ((vops-make o) n)] [ref (vops-ref o)] [set (vops-set o)])
      (if (null? (cdr vs))
          (let ([v (car vs)])
            (let loop ([i 0])
              (when (fx<? i n) (set res i (f (ref v i))) (loop (fx+ i 1)))))
          (let loop ([i 0])
            (when (fx<? i n)
              (set res i (apply f (map (lambda (v) (ref v i)) vs)))
              (loop (fx+ i 1)))))
      res))

  (define (vmap! o f vs)
    (let* ([n (vmin-length o vs)] [ref (vops-ref o)] [set (vops-set o)] [dst (car vs)])
      (let loop ([i 0])
        (when (fx<? i n)
          (set dst i (apply f (map (lambda (v) (ref v i)) vs)))
          (loop (fx+ i 1))))
      dst))

  (define (vfor-each o f vs)
    (let* ([n (vmin-length o vs)] [ref (vops-ref o)])
      (if (null? (cdr vs))
          (let ([v (car vs)])
            (let loop ([i 0])
              (when (fx<? i n) (f (ref v i)) (loop (fx+ i 1)))))
          (let loop ([i 0])
            (when (fx<? i n)
              (apply f (map (lambda (v) (ref v i)) vs))
              (loop (fx+ i 1)))))))

  (define (vfold o kons knil vs)
    (let* ([n (vmin-length o vs)] [ref (vops-ref o)])
      (if (null? (cdr vs))
          (let ([v (car vs)])
            (let loop ([i 0] [acc knil])
              (if (fx<? i n) (loop (fx+ i 1) (kons (ref v i) acc)) acc)))
          (let loop ([i 0] [acc knil])
            (if (fx<? i n)
                (loop (fx+ i 1) (apply kons (append (map (lambda (v) (ref v i)) vs) (list acc))))
                acc)))))

  (define (vfold-right o kons knil vs)
    (let* ([n (vmin-length o vs)] [ref (vops-ref o)])
      (if (null? (cdr vs))
          (let ([v (car vs)])
            (let loop ([i (fx- n 1)] [acc knil])
              (if (fx>=? i 0) (loop (fx- i 1) (kons (ref v i) acc)) acc)))
          (let loop ([i (fx- n 1)] [acc knil])
            (if (fx>=? i 0)
                (loop (fx- i 1) (apply kons (append (map (lambda (v) (ref v i)) vs) (list acc))))
                acc)))))

  (define (vreverse-copy o v r)
    (let-values ([(s e) (range-of ((vops-len o) v) r)])
      (let* ([n (fx- e s)] [res ((vops-make o) n)] [ref (vops-ref o)] [set (vops-set o)])
        (let loop ([i 0])
          (when (fx<? i n) (set res i (ref v (fx- (fx- e 1) i))) (loop (fx+ i 1))))
        res)))

  (define (vec->vector o vec r)
    (let-values ([(s e) (range-of (vector-length vec) r)])
      (let* ([n (fx- e s)] [res ((vops-make o) n)] [set (vops-set o)])
        (let loop ([i 0])
          (when (fx<? i n) (set res i (vector-ref vec (fx+ s i))) (loop (fx+ i 1))))
        res)))

  (define (vector-of o v r)
    (list->vector (vops->list o v r)))

  (define-syntax define-type
    (syntax-rules ()
      ((_ ops len ref set make tolist copy copy! append fill! empty? eq map map! for-each
          fold fold-right reverse-copy ->vec vec->)
       (begin
         (define ops (make-vops len ref set make))
         (define (tolist v . r) (vops->list ops v r))
         (define (copy v . r) (vcopy ops v r))
         (define (copy! to at from . r) (vcopy! ops to at from r))
         (define (append . vs) (vappend ops vs))
         (define (fill! v x . r) (vfill! ops v x r))
         (define (empty? v) (fx=? (len v) 0))
         (define (eq . vs) (vequal ops vs))
         (define (map f v . vs) (vmap ops f (cons v vs)))
         (define (map! f v . vs) (vmap! ops f (cons v vs)))
         (define (for-each f v . vs) (vfor-each ops f (cons v vs)))
         (define (fold kons knil v . vs) (vfold ops kons knil (cons v vs)))
         (define (fold-right kons knil v . vs) (vfold-right ops kons knil (cons v vs)))
         (define (reverse-copy v . r) (vreverse-copy ops v r))
         (define (->vec v . r) (vector-of ops v r))
         (define (vec-> vec . r) (vec->vector ops vec r))))))


  (define-type u8-ops u8vector-length u8vector-ref u8vector-set! make-u8vector u8vector->list u8vector-copy u8vector-copy! u8vector-append u8vector-fill! u8vector-empty? u8vector= u8vector-map u8vector-map! u8vector-for-each u8vector-fold u8vector-fold-right u8vector-reverse-copy u8vector->vector vector->u8vector)

  (define-type s8-ops s8vector-length s8vector-ref s8vector-set! make-s8vector s8vector->list s8vector-copy s8vector-copy! s8vector-append s8vector-fill! s8vector-empty? s8vector= s8vector-map s8vector-map! s8vector-for-each s8vector-fold s8vector-fold-right s8vector-reverse-copy s8vector->vector vector->s8vector)

  (define-type u16-ops u16vector-length u16vector-ref u16vector-set! make-u16vector u16vector->list u16vector-copy u16vector-copy! u16vector-append u16vector-fill! u16vector-empty? u16vector= u16vector-map u16vector-map! u16vector-for-each u16vector-fold u16vector-fold-right u16vector-reverse-copy u16vector->vector vector->u16vector)

  (define-type s16-ops s16vector-length s16vector-ref s16vector-set! make-s16vector s16vector->list s16vector-copy s16vector-copy! s16vector-append s16vector-fill! s16vector-empty? s16vector= s16vector-map s16vector-map! s16vector-for-each s16vector-fold s16vector-fold-right s16vector-reverse-copy s16vector->vector vector->s16vector)

  (define-type u32-ops u32vector-length u32vector-ref u32vector-set! make-u32vector u32vector->list u32vector-copy u32vector-copy! u32vector-append u32vector-fill! u32vector-empty? u32vector= u32vector-map u32vector-map! u32vector-for-each u32vector-fold u32vector-fold-right u32vector-reverse-copy u32vector->vector vector->u32vector)

  (define-type s32-ops s32vector-length s32vector-ref s32vector-set! make-s32vector s32vector->list s32vector-copy s32vector-copy! s32vector-append s32vector-fill! s32vector-empty? s32vector= s32vector-map s32vector-map! s32vector-for-each s32vector-fold s32vector-fold-right s32vector-reverse-copy s32vector->vector vector->s32vector)

  (define-type u64-ops u64vector-length u64vector-ref u64vector-set! make-u64vector u64vector->list u64vector-copy u64vector-copy! u64vector-append u64vector-fill! u64vector-empty? u64vector= u64vector-map u64vector-map! u64vector-for-each u64vector-fold u64vector-fold-right u64vector-reverse-copy u64vector->vector vector->u64vector)

  (define-type s64-ops s64vector-length s64vector-ref s64vector-set! make-s64vector s64vector->list s64vector-copy s64vector-copy! s64vector-append s64vector-fill! s64vector-empty? s64vector= s64vector-map s64vector-map! s64vector-for-each s64vector-fold s64vector-fold-right s64vector-reverse-copy s64vector->vector vector->s64vector)

  (define-type f32-ops f32vector-length f32vector-ref f32vector-set! make-f32vector f32vector->list f32vector-copy f32vector-copy! f32vector-append f32vector-fill! f32vector-empty? f32vector= f32vector-map f32vector-map! f32vector-for-each f32vector-fold f32vector-fold-right f32vector-reverse-copy f32vector->vector vector->f32vector)

  (define-type f64-ops f64vector-length f64vector-ref f64vector-set! make-f64vector f64vector->list f64vector-copy f64vector-copy! f64vector-append f64vector-fill! f64vector-empty? f64vector= f64vector-map f64vector-map! f64vector-for-each f64vector-fold f64vector-fold-right f64vector-reverse-copy f64vector->vector vector->f64vector)

)
