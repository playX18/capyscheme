;;; The representation behind `(srfi 4)`, shared with libraries that build on it (SRFI 160).
;;;
;;; Every type except u8 is a sealed record whose one field is a bytevector of
;;; `length * element-size` bytes in native byte order. u8vectors are bytevectors.
(library (srfi 4 internal)
  (export
    u8vector? make-u8vector u8vector u8vector-length u8vector-ref u8vector-set!
    u8vector->list list->u8vector
    s8vector? make-s8vector s8vector s8vector-length s8vector-ref s8vector-set!
    s8vector->list list->s8vector
    u16vector? make-u16vector u16vector u16vector-length u16vector-ref u16vector-set!
    u16vector->list list->u16vector
    s16vector? make-s16vector s16vector s16vector-length s16vector-ref s16vector-set!
    s16vector->list list->s16vector
    u32vector? make-u32vector u32vector u32vector-length u32vector-ref u32vector-set!
    u32vector->list list->u32vector
    s32vector? make-s32vector s32vector s32vector-length s32vector-ref s32vector-set!
    s32vector->list list->s32vector
    u64vector? make-u64vector u64vector u64vector-length u64vector-ref u64vector-set!
    u64vector->list list->u64vector
    s64vector? make-s64vector s64vector s64vector-length s64vector-ref s64vector-set!
    s64vector->list list->s64vector
    f32vector? make-f32vector f32vector f32vector-length f32vector-ref f32vector-set!
    f32vector->list list->f32vector
    f64vector? make-f64vector f64vector f64vector-length f64vector-ref f64vector-set!
    f64vector->list list->f64vector
    ;; Storage access for other libraries.
    hvector-bytevector bytevector->s8vector bytevector->u16vector bytevector->s16vector
    bytevector->u32vector bytevector->s32vector bytevector->u64vector bytevector->s64vector
    bytevector->f32vector bytevector->f64vector)
  (import (rnrs) (only (capy) set-rtd-printer!))

  (define (check-length who n)
    (unless (and (fixnum? n) (fx>=? n 0))
      (assertion-violation who "expected a non-negative length" n)))

  (define (check-index who v i len)
    (unless (and (fixnum? i) (fx>=? i 0) (fx<? i len))
      (assertion-violation who "index out of range" v i)))

  ;; The error path of every element check. It takes a rest argument only so that the CPS
  ;; inliner, which leaves variadic procedures alone, keeps it out of line: the checks that
  ;; call it stay a few compares and one branch.
  (define (bad-element who type x . _)
    (assertion-violation who
      (string-append "value does not fit in a " type " element") x))

  ;; (element-fits? kind lo hi x): does X fit in an element of range [LO, HI]? X must be an
  ;; identifier. LO and HI are literals, so each test is constant compares the JIT inlines.
  ;;   fixnum   LO and HI are fixnums (s8 to s32; fixnums are at least 32 bits wide).
  ;;   unsigned LO is 0 and HI is at least (greatest-fixnum) (u32, u64): a fixnum fits when it
  ;;            is not negative, and only a bignum needs the generic compare.
  ;;   signed   [LO, HI] contains every fixnum (s64): a fixnum always fits.
  ;;   real     a float element: any real number, converted with `inexact`.
  (define-syntax element-fits?
    (syntax-rules (fixnum unsigned signed real)
      [(_ fixnum lo hi x) (and (fixnum? x) (fx<=? lo x) (fx<=? x hi))]
      [(_ unsigned lo hi x)
       (if (fixnum? x) (fx>=? x 0) (and (exact-integer? x) (<= lo x) (<= x hi)))]
      [(_ signed lo hi x)
       (or (fixnum? x) (and (exact-integer? x) (<= lo x) (<= x hi)))]
      [(_ real lo hi x) (real? x)]))

  (define (print-hvector tag ->list)
    (lambda (v port quote?)
      (put-string port tag)
      (put-char port #\()
      (let loop ([xs (->list v)] [first? #t])
        (unless (null? xs)
          (unless first? (put-char port #\space))
          (if quote? (write (car xs) port) (display (car xs) port))
          (loop (cdr xs) #f)))
      (put-char port #\))))

  ;; One element type of SIZE = 2^SHIFT bytes. `kind`, `lo` and `hi` are the element check
  ;; (see `element-fits?`), `convert` turns a value that fits into what the bytevector setter
  ;; takes.
  ;;
  ;; The exported predicate is a wrapper around the record's own, `is?`: exported definitions
  ;; are mutable variables to the compiler, so the procedures here test with `is?`, which it
  ;; inlines to the tuple and type compare.
  (define-syntax define-hvector
    (syntax-rules ()
      [(_ type-name tag size shift (kind lo hi) convert getter setter
          rtd wrap data
          pred maker ctor len ref set ->list list-> from-bv)
       (begin
         (define-record-type (rtd wrap is?)
           (fields (immutable data data))
           (sealed #t))

         (define (pred x) (is? x))

         (define (from-bv bv)
           (unless (and (bytevector? bv) (fxzero? (fxand (bytevector-length bv) (fx- size 1))))
             (assertion-violation 'from-bv
               "expected a bytevector whose length is a multiple of the element size" bv))
           (wrap bv))

         (define (check-element who x)
           (unless (element-fits? kind lo hi x) (bad-element who type-name x)))

         (define (maker n . fill)
           (check-length 'maker n)
           (let ([bv (make-bytevector (fx* n size) 0)])
             (when (pair? fill)
               (let ([x (car fill)])
                 (check-element 'maker x)
                 (let ([x (convert x)])
                   (let loop ([i 0])
                     (when (fx<? i n)
                       (setter bv (fx* i size) x)
                       (loop (fx+ i 1)))))))
             (wrap bv)))

         (define (list-> xs)
           (let* ([n (length xs)]
                  [bv (make-bytevector (fx* n size))])
             (let loop ([xs xs] [i 0])
               (unless (null? xs)
                 (check-element 'list-> (car xs))
                 (setter bv (fx* i size) (convert (car xs)))
                 (loop (cdr xs) (fx+ i 1))))
             (wrap bv)))

         (define (ctor . xs) (list-> xs))

         (define (len v)
           (unless (is? v) (assertion-violation 'len "wrong vector type" v))
           (fxarithmetic-shift-right (bytevector-length (data v)) shift))

         (define (ref v i)
           (unless (is? v) (assertion-violation 'ref "wrong vector type" v))
           (let ([bv (data v)])
             (check-index 'ref v i (fxarithmetic-shift-right (bytevector-length bv) shift))
             (getter bv (fx* i size))))

         (define (set v i x)
           (unless (is? v) (assertion-violation 'set "wrong vector type" v))
           (let ([bv (data v)])
             (check-index 'set v i (fxarithmetic-shift-right (bytevector-length bv) shift))
             (check-element 'set x)
             (setter bv (fx* i size) (convert x))))

         (define (->list v)
           (unless (is? v) (assertion-violation '->list "wrong vector type" v))
           (let ([bv (data v)])
             (let loop ([i (fx- (bytevector-length bv) size)] [acc '()])
               (if (fx<? i 0)
                 acc
                 (loop (fx- i size) (cons (getter bv i) acc))))))

         (set-rtd-printer! (record-type-descriptor rtd) (print-hvector tag ->list)))]))

  (define (ident x) x)

  (define (s8-ref bv i) (bytevector-s8-ref bv i))
  (define (s8-set! bv i x) (bytevector-s8-set! bv i x))

  (define-hvector "s8" "#s8" 1 0 (fixnum -128 127) ident s8-ref s8-set!
    <s8vector> wrap-s8 s8-data
    s8vector? make-s8vector s8vector s8vector-length s8vector-ref s8vector-set!
    s8vector->list list->s8vector bytevector->s8vector)
  (define-hvector "u16" "#u16" 2 1 (fixnum 0 65535) ident
    bytevector-u16-native-ref bytevector-u16-native-set!
    <u16vector> wrap-u16 u16-data
    u16vector? make-u16vector u16vector u16vector-length u16vector-ref u16vector-set!
    u16vector->list list->u16vector bytevector->u16vector)
  (define-hvector "s16" "#s16" 2 1 (fixnum -32768 32767) ident
    bytevector-s16-native-ref bytevector-s16-native-set!
    <s16vector> wrap-s16 s16-data
    s16vector? make-s16vector s16vector s16vector-length s16vector-ref s16vector-set!
    s16vector->list list->s16vector bytevector->s16vector)
  (define-hvector "u32" "#u32" 4 2 (unsigned 0 4294967295) ident
    bytevector-u32-native-ref bytevector-u32-native-set!
    <u32vector> wrap-u32 u32-data
    u32vector? make-u32vector u32vector u32vector-length u32vector-ref u32vector-set!
    u32vector->list list->u32vector bytevector->u32vector)
  (define-hvector "s32" "#s32" 4 2 (fixnum -2147483648 2147483647) ident
    bytevector-s32-native-ref bytevector-s32-native-set!
    <s32vector> wrap-s32 s32-data
    s32vector? make-s32vector s32vector s32vector-length s32vector-ref s32vector-set!
    s32vector->list list->s32vector bytevector->s32vector)
  (define-hvector "u64" "#u64" 8 3 (unsigned 0 18446744073709551615) ident
    bytevector-u64-native-ref bytevector-u64-native-set!
    <u64vector> wrap-u64 u64-data
    u64vector? make-u64vector u64vector u64vector-length u64vector-ref u64vector-set!
    u64vector->list list->u64vector bytevector->u64vector)
  (define-hvector "s64" "#s64" 8 3 (signed -9223372036854775808 9223372036854775807) ident
    bytevector-s64-native-ref bytevector-s64-native-set!
    <s64vector> wrap-s64 s64-data
    s64vector? make-s64vector s64vector s64vector-length s64vector-ref s64vector-set!
    s64vector->list list->s64vector bytevector->s64vector)
  (define-hvector "f32" "#f32" 4 2 (real 0 0) inexact
    bytevector-ieee-single-native-ref bytevector-ieee-single-native-set!
    <f32vector> wrap-f32 f32-data
    f32vector? make-f32vector f32vector f32vector-length f32vector-ref f32vector-set!
    f32vector->list list->f32vector bytevector->f32vector)
  (define-hvector "f64" "#f64" 8 3 (real 0 0) inexact
    bytevector-ieee-double-native-ref bytevector-ieee-double-native-set!
    <f64vector> wrap-f64 f64-data
    f64vector? make-f64vector f64vector f64vector-length f64vector-ref f64vector-set!
    f64vector->list list->f64vector bytevector->f64vector)

  ;; The storage of any SRFI 4 vector (for u8vectors, the vector itself).
  (define (hvector-bytevector v)
    (cond
      [(bytevector? v) v]
      [(s8vector? v) (s8-data v)]
      [(u16vector? v) (u16-data v)]
      [(s16vector? v) (s16-data v)]
      [(u32vector? v) (u32-data v)]
      [(s32vector? v) (s32-data v)]
      [(u64vector? v) (u64-data v)]
      [(s64vector? v) (s64-data v)]
      [(f32vector? v) (f32-data v)]
      [(f64vector? v) (f64-data v)]
      [else (assertion-violation 'hvector-bytevector "not a homogeneous vector" v)]))

  ;; u8vectors are bytevectors.
  (define (u8vector? x) (bytevector? x))

  (define (make-u8vector n . fill)
    (check-length 'make-u8vector n)
    (if (null? fill)
      (make-bytevector n 0)
      (let ([x (car fill)])
        (unless (and (fixnum? x) (fx<=? 0 x 255)) (bad-element 'make-u8vector "u8" x))
        (make-bytevector n x))))

  (define (u8vector . xs) (list->u8vector xs))

  (define (u8vector-length v) (bytevector-length v))

  (define (u8vector-ref v i)
    (unless (bytevector? v) (assertion-violation 'u8vector-ref "wrong vector type" v))
    (check-index 'u8vector-ref v i (bytevector-length v))
    (bytevector-u8-ref v i))

  (define (u8vector-set! v i x)
    (unless (bytevector? v) (assertion-violation 'u8vector-set! "wrong vector type" v))
    (check-index 'u8vector-set! v i (bytevector-length v))
    (unless (and (fixnum? x) (fx<=? 0 x 255)) (bad-element 'u8vector-set! "u8" x))
    (bytevector-u8-set! v i x))

  (define (u8vector->list v) (bytevector->u8-list v))

  (define (list->u8vector xs)
    (for-each
      (lambda (x)
        (unless (and (fixnum? x) (fx<=? 0 x 255)) (bad-element 'list->u8vector "u8" x)))
      xs)
    (u8-list->bytevector xs)))
