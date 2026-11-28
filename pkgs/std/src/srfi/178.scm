;;; SRFI 178: Bitvectors.
;;;
;;; A bitvector is a record around a bytevector with one byte per bit, each byte 0 or 1. The
;;; element-wise boolean operations are fixnum loops over those bytes, and `fxand`, `fxior`,
;;; `fxxor` act on single bits directly, so `not` is `fxxor` with 1 and the two-argument
;;; operations are one expression each, expanded inline by `define-binary`. Bit arguments are
;;; normalised to 0 or 1 once at the entry of each procedure.
;;;
;;; Deviations from the specification:
;;; - Bitvector literals (#*0101) are not read by the reader; `string->bitvector` and
;;;   `bitvector->string` provide the same format.
;;; - Generators and accumulators are plain procedures returning the end-of-file object at
;;;   the end, not SRFI 158 objects, so they are compatible with SRFI 158 use but not with its
;;;   generator record type.
(library (srfi 178)
  (export
    bit->integer bit->boolean
    make-bitvector bitvector bitvector-unfold bitvector-unfold-right bitvector-copy
    bitvector-reverse-copy bitvector-append bitvector-concatenate
    bitvector-append-subbitvectors
    bitvector? bitvector-empty? bitvector=?
    bitvector-ref/int bitvector-ref/bool bitvector-length
    bitvector-take bitvector-take-right bitvector-drop bitvector-drop-right bitvector-segment
    bitvector-fold/int bitvector-fold/bool bitvector-fold-right/int bitvector-fold-right/bool
    bitvector-map/int bitvector-map/bool bitvector-map!/int bitvector-map!/bool
    bitvector-map->list/int bitvector-map->list/bool
    bitvector-for-each/int bitvector-for-each/bool
    bitvector-prefix-length bitvector-suffix-length bitvector-prefix? bitvector-suffix?
    bitvector-pad bitvector-pad-right bitvector-trim bitvector-trim-right bitvector-trim-both
    bitvector-set! bitvector-swap! bitvector-reverse! bitvector-copy! bitvector-reverse-copy!
    bitvector->list/int bitvector->list/bool reverse-bitvector->list/int
    reverse-bitvector->list/bool list->bitvector reverse-list->bitvector
    bitvector->vector/int bitvector->vector/bool reverse-bitvector->vector/int
    reverse-bitvector->vector/bool vector->bitvector reverse-vector->bitvector
    bitvector->string string->bitvector bitvector->integer integer->bitvector
    make-bitvector/int-generator make-bitvector/bool-generator make-bitvector-accumulator
    bitvector-not bitvector-not!
    bitvector-and bitvector-and! bitvector-ior bitvector-ior! bitvector-xor bitvector-xor!
    bitvector-eqv bitvector-eqv!
    bitvector-nand bitvector-nand! bitvector-nor bitvector-nor!
    bitvector-andc1 bitvector-andc1! bitvector-andc2 bitvector-andc2!
    bitvector-orc1 bitvector-orc1! bitvector-orc2 bitvector-orc2!
    bitvector-logical-shift bitvector-count bitvector-count-run bitvector-if
    bitvector-first-bit
    bitvector-field-any? bitvector-field-every?
    bitvector-field-clear bitvector-field-clear!
    bitvector-field-set bitvector-field-set!
    bitvector-field-replace bitvector-field-replace!
    bitvector-field-replace-same bitvector-field-replace-same!
    bitvector-field-rotate bitvector-field-flip bitvector-field-flip!)
  (import (rnrs))

  (define-record-type (%bitvector %wrap bitvector?)
    (fields (immutable bytes %bytes)))

  (define (bv-len bv) (bytevector-length (%bytes bv)))

  (define (check-bv who x)
    (unless (bitvector? x)
      (assertion-violation who "not a bitvector" x)))

  ;; Normalises a bit argument (0, 1, #f or #t) to the fixnum 0 or 1.
  (define (->bit who x)
    (cond ((or (eqv? x 0) (eqv? x #f)) 0)
          ((or (eqv? x 1) (eqv? x #t)) 1)
          (else (assertion-violation who "not a bit" x))))

  (define (bit->integer b) (->bit 'bit->integer b))
  (define (bit->boolean b) (fx=? (->bit 'bit->boolean b) 1))

  ;; The optional [start [end]] arguments of a sequence of length LEN, checked.
  (define (range-of who len opt)
    (let ((start (if (pair? opt) (car opt) 0))
          (end (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) len)))
      (unless (and (fixnum? start) (fixnum? end) (<= 0 start) (<= start end) (<= end len))
        (assertion-violation who "invalid range" start end))
      (values start end)))

  ;; A new bytevector holding bytes START..END-1 of SRC.
  (define (sub-bytes src start end)
    (let* ((n (fx- end start)) (dst (make-bytevector n)))
      (let loop ((i 0))
        (if (fx=? i n)
            dst
            (begin (bytevector-u8-set! dst i (bytevector-u8-ref src (fx+ start i)))
                   (loop (fx+ i 1)))))))

  (define (reverse-sub-bytes src start end)
    (let* ((n (fx- end start)) (dst (make-bytevector n)))
      (let loop ((i 0))
        (if (fx=? i n)
            dst
            (begin (bytevector-u8-set! dst i (bytevector-u8-ref src (fx- (fx- end 1) i)))
                   (loop (fx+ i 1)))))))

  ;; Copies SRC bytes START..END-1 into DST from index AT. Handles overlap of the same bytevector.
  (define (copy-bytes! dst at src start end)
    (let ((n (fx- end start)))
      (if (and (eq? dst src) (fx>? at start))
          (let loop ((i (fx- n 1)))
            (when (fx>=? i 0)
              (bytevector-u8-set! dst (fx+ at i) (bytevector-u8-ref src (fx+ start i)))
              (loop (fx- i 1))))
          (let loop ((i 0))
            (when (fx<? i n)
              (bytevector-u8-set! dst (fx+ at i) (bytevector-u8-ref src (fx+ start i)))
              (loop (fx+ i 1)))))))

  (define (concat-bytes bvs)
    (let* ((total (let sum ((bvs bvs) (n 0))
                    (if (null? bvs) n (sum (cdr bvs) (fx+ n (bytevector-length (car bvs)))))))
           (dst (make-bytevector total)))
      (let fill ((bvs bvs) (at 0))
        (unless (null? bvs)
          (copy-bytes! dst at (car bvs) 0 (bytevector-length (car bvs)))
          (fill (cdr bvs) (fx+ at (bytevector-length (car bvs))))))
      dst))

  (define (fill-range! bytes start end value)
    (let loop ((i start))
      (when (fx<? i end)
        (bytevector-u8-set! bytes i value)
        (loop (fx+ i 1)))))

  (define (check-field who bv start end)
    (unless (and (fixnum? start) (fixnum? end) (<= 0 start) (<= start end) (<= end (bv-len bv)))
      (assertion-violation who "invalid field" start end)))

  ;;; Bit conversion and constructors

  (define make-bitvector
    (case-lambda
      ((size) (%wrap (make-bytevector size 0)))
      ((size bit) (%wrap (make-bytevector size (->bit 'make-bitvector bit))))))

  (define (list->bitvector lst)
    (let* ((n (length lst)) (dst (make-bytevector n)))
      (let loop ((l lst) (i 0))
        (unless (null? l)
          (bytevector-u8-set! dst i (->bit 'list->bitvector (car l)))
          (loop (cdr l) (fx+ i 1))))
      (%wrap dst)))

  (define (reverse-list->bitvector lst)
    (list->bitvector (reverse lst)))

  (define (bitvector . bits) (list->bitvector bits))

  (define (bitvector-unfold f len . seeds)
    (let ((dst (make-bytevector len 0)))
      (let loop ((i 0) (seeds seeds))
        (if (fx=? i len)
            (%wrap dst)
            (call-with-values
             (lambda () (apply f i seeds))
             (lambda (bit . new-seeds)
               (bytevector-u8-set! dst i (->bit 'bitvector-unfold bit))
               (loop (fx+ i 1) new-seeds)))))))

  (define (bitvector-unfold-right f len . seeds)
    (let ((dst (make-bytevector len 0)))
      (let loop ((i (fx- len 1)) (seeds seeds))
        (if (fx<? i 0)
            (%wrap dst)
            (call-with-values
             (lambda () (apply f i seeds))
             (lambda (bit . new-seeds)
               (bytevector-u8-set! dst i (->bit 'bitvector-unfold-right bit))
               (loop (fx- i 1) new-seeds)))))))

  (define (bitvector-copy bv . opt)
    (check-bv 'bitvector-copy bv)
    (let-values (((start end) (range-of 'bitvector-copy (bv-len bv) opt)))
      (%wrap (sub-bytes (%bytes bv) start end))))

  (define (bitvector-reverse-copy bv . opt)
    (check-bv 'bitvector-reverse-copy bv)
    (let-values (((start end) (range-of 'bitvector-reverse-copy (bv-len bv) opt)))
      (%wrap (reverse-sub-bytes (%bytes bv) start end))))

  (define (bitvector-append . bvs)
    (for-each (lambda (bv) (check-bv 'bitvector-append bv)) bvs)
    (%wrap (concat-bytes (map %bytes bvs))))

  (define (bitvector-concatenate bvs)
    (apply bitvector-append bvs))

  (define (bitvector-append-subbitvectors . args)
    (let loop ((args args) (parts '()))
      (if (null? args)
          (%wrap (concat-bytes (reverse parts)))
          (let ((bv (car args)) (start (cadr args)) (end (caddr args)))
            (check-bv 'bitvector-append-subbitvectors bv)
            (let-values (((s e) (range-of 'bitvector-append-subbitvectors (bv-len bv)
                                          (list start end))))
              (loop (cdddr args) (cons (sub-bytes (%bytes bv) s e) parts)))))))

  ;;; Predicates and selectors

  (define (bitvector-empty? bv)
    (check-bv 'bitvector-empty? bv)
    (fx=? (bv-len bv) 0))

  (define (bitvector=? . bvs)
    (for-each (lambda (bv) (check-bv 'bitvector=? bv)) bvs)
    (or (null? bvs) (null? (cdr bvs))
        (let loop ((a (car bvs)) (rest (cdr bvs)))
          (or (null? rest)
              (and (bytevector=? (%bytes a) (%bytes (car rest)))
                   (loop (car rest) (cdr rest)))))))

  (define (bitvector-ref/int bv i)
    (check-bv 'bitvector-ref/int bv)
    (bytevector-u8-ref (%bytes bv) i))

  (define (bitvector-ref/bool bv i)
    (check-bv 'bitvector-ref/bool bv)
    (fx=? (bytevector-u8-ref (%bytes bv) i) 1))

  (define (bitvector-length bv)
    (check-bv 'bitvector-length bv)
    (bv-len bv))

  (define (bitvector-take bv n)
    (check-bv 'bitvector-take bv)
    (%wrap (sub-bytes (%bytes bv) 0 n)))

  (define (bitvector-take-right bv n)
    (check-bv 'bitvector-take-right bv)
    (%wrap (sub-bytes (%bytes bv) (fx- (bv-len bv) n) (bv-len bv))))

  (define (bitvector-drop bv n)
    (check-bv 'bitvector-drop bv)
    (%wrap (sub-bytes (%bytes bv) n (bv-len bv))))

  (define (bitvector-drop-right bv n)
    (check-bv 'bitvector-drop-right bv)
    (%wrap (sub-bytes (%bytes bv) 0 (fx- (bv-len bv) n))))

  (define (bitvector-segment bv n)
    (check-bv 'bitvector-segment bv)
    (unless (and (fixnum? n) (fx>? n 0))
      (assertion-violation 'bitvector-segment "segment size must be a positive integer" n))
    (let ((len (bv-len bv)))
      (let loop ((start 0) (acc '()))
        (if (fx>=? start len)
            (reverse acc)
            (loop (fx+ start n)
                  (cons (%wrap (sub-bytes (%bytes bv) start (fxmin len (fx+ start n))))
                        acc))))))

  ;;; Folds, maps and iteration

  ;; Applies KONS to the states and the k-th element of each bitvector in BVS, in index order
  ;; (or reverse order when RIGHT?), converting each element with CONVERT.
  (define (fold-core who kons knil bvs convert right?)
    (for-each (lambda (bv) (check-bv who bv)) bvs)
    (let ((len (bv-len (car bvs))))
      (for-each (lambda (bv)
                  (unless (fx=? (bv-len bv) len)
                    (assertion-violation who "bitvectors must have equal lengths")))
                bvs)
      (if (null? (cdr bvs))
          (let ((bytes (%bytes (car bvs))))
            (let loop ((i (if right? (fx- len 1) 0)) (acc knil))
              (if (if right? (fx<? i 0) (fx=? i len))
                  acc
                  (loop (if right? (fx- i 1) (fx+ i 1))
                        (kons acc (convert (bytevector-u8-ref bytes i)))))))
          (let loop ((i (if right? (fx- len 1) 0)) (acc knil))
            (if (if right? (fx<? i 0) (fx=? i len))
                acc
                (loop (if right? (fx- i 1) (fx+ i 1))
                      (apply kons acc
                             (map (lambda (bv)
                                    (convert (bytevector-u8-ref (%bytes bv) i)))
                                  bvs))))))))

  (define (int-value b) b)
  (define (bool-value b) (fx=? b 1))

  (define (bitvector-fold/int kons knil bv . bvs)
    (fold-core 'bitvector-fold/int kons knil (cons bv bvs) int-value #f))
  (define (bitvector-fold/bool kons knil bv . bvs)
    (fold-core 'bitvector-fold/bool kons knil (cons bv bvs) bool-value #f))
  (define (bitvector-fold-right/int kons knil bv . bvs)
    (fold-core 'bitvector-fold-right/int kons knil (cons bv bvs) int-value #t))
  (define (bitvector-fold-right/bool kons knil bv . bvs)
    (fold-core 'bitvector-fold-right/bool kons knil (cons bv bvs) bool-value #t))

  ;; Builds the bitvector of F applied to corresponding elements, converted with CONVERT.
  (define (map-core who f convert bvs)
    (for-each (lambda (bv) (check-bv who bv)) bvs)
    (let ((len (bv-len (car bvs))))
      (for-each (lambda (bv)
                  (unless (fx=? (bv-len bv) len)
                    (assertion-violation who "bitvectors must have equal lengths")))
                bvs)
      (let ((dst (make-bytevector len)))
        (let loop ((i 0))
          (when (fx<? i len)
            (bytevector-u8-set!
             dst i
             (->bit who (apply f (map (lambda (bv)
                                        (convert (bytevector-u8-ref (%bytes bv) i)))
                                      bvs))))
            (loop (fx+ i 1))))
        (%wrap dst))))

  (define (bitvector-map/int f bv . bvs)
    (map-core 'bitvector-map/int f int-value (cons bv bvs)))
  (define (bitvector-map/bool f bv . bvs)
    (map-core 'bitvector-map/bool f bool-value (cons bv bvs)))

  (define (map!-core who f convert bvs)
    (for-each (lambda (bv) (check-bv who bv)) bvs)
    (let* ((target (car bvs)) (len (bv-len target)))
      (for-each (lambda (bv)
                  (unless (fx=? (bv-len bv) len)
                    (assertion-violation who "bitvectors must have equal lengths")))
                bvs)
      (let loop ((i 0))
        (when (fx<? i len)
          (bytevector-u8-set!
           (%bytes target) i
           (->bit who (apply f (map (lambda (bv)
                                      (convert (bytevector-u8-ref (%bytes bv) i)))
                                    bvs))))
          (loop (fx+ i 1))))))

  (define (bitvector-map!/int f bv . bvs)
    (map!-core 'bitvector-map!/int f int-value (cons bv bvs)))
  (define (bitvector-map!/bool f bv . bvs)
    (map!-core 'bitvector-map!/bool f bool-value (cons bv bvs)))

  (define (map->list-core who f convert bvs)
    (for-each (lambda (bv) (check-bv who bv)) bvs)
    (let ((len (bv-len (car bvs))))
      (let loop ((i (fx- len 1)) (acc '()))
        (if (fx<? i 0)
            acc
            (loop (fx- i 1)
                  (cons (apply f (map (lambda (bv)
                                        (convert (bytevector-u8-ref (%bytes bv) i)))
                                      bvs))
                        acc))))))

  (define (bitvector-map->list/int f bv . bvs)
    (map->list-core 'bitvector-map->list/int f int-value (cons bv bvs)))
  (define (bitvector-map->list/bool f bv . bvs)
    (map->list-core 'bitvector-map->list/bool f bool-value (cons bv bvs)))

  (define (for-each-core who f convert bvs)
    (for-each (lambda (bv) (check-bv who bv)) bvs)
    (let ((len (bv-len (car bvs))))
      (let loop ((i 0))
        (when (fx<? i len)
          (apply f (map (lambda (bv) (convert (bytevector-u8-ref (%bytes bv) i))) bvs))
          (loop (fx+ i 1))))))

  (define (bitvector-for-each/int f bv . bvs)
    (for-each-core 'bitvector-for-each/int f int-value (cons bv bvs)))
  (define (bitvector-for-each/bool f bv . bvs)
    (for-each-core 'bitvector-for-each/bool f bool-value (cons bv bvs)))

  ;;; Prefixes, suffixes, padding and trimming

  (define (bitvector-prefix-length bv1 bv2)
    (check-bv 'bitvector-prefix-length bv1)
    (check-bv 'bitvector-prefix-length bv2)
    (let ((n (fxmin (bv-len bv1) (bv-len bv2)))
          (a (%bytes bv1)) (b (%bytes bv2)))
      (let loop ((i 0))
        (if (and (fx<? i n) (fx=? (bytevector-u8-ref a i) (bytevector-u8-ref b i)))
            (loop (fx+ i 1))
            i))))

  (define (bitvector-suffix-length bv1 bv2)
    (check-bv 'bitvector-suffix-length bv1)
    (check-bv 'bitvector-suffix-length bv2)
    (let* ((l1 (bv-len bv1)) (l2 (bv-len bv2))
           (n (fxmin l1 l2)) (a (%bytes bv1)) (b (%bytes bv2)))
      (let loop ((i 0))
        (if (and (fx<? i n)
                 (fx=? (bytevector-u8-ref a (fx- (fx- l1 1) i))
                       (bytevector-u8-ref b (fx- (fx- l2 1) i))))
            (loop (fx+ i 1))
            i))))

  (define (bitvector-prefix? bv1 bv2)
    (fx=? (bitvector-prefix-length bv1 bv2) (bv-len bv1)))

  (define (bitvector-suffix? bv1 bv2)
    (fx=? (bitvector-suffix-length bv1 bv2) (bv-len bv1)))

  (define (bitvector-pad bit bv len)
    (check-bv 'bitvector-pad bv)
    (let ((old (bv-len bv)) (b (->bit 'bitvector-pad bit)))
      (if (fx<=? len old)
          bv
          (let ((dst (make-bytevector len b)))
            (copy-bytes! dst (fx- len old) (%bytes bv) 0 old)
            (%wrap dst)))))

  (define (bitvector-pad-right bit bv len)
    (check-bv 'bitvector-pad-right bv)
    (let ((old (bv-len bv)) (b (->bit 'bitvector-pad-right bit)))
      (if (fx<=? len old)
          bv
          (let ((dst (make-bytevector len b)))
            (copy-bytes! dst 0 (%bytes bv) 0 old)
            (%wrap dst)))))

  ;; Index of the first element not equal to B, scanning forward from 0 or backward from the
  ;; end; #f if every element equals B.
  (define (skip-forward bytes b)
    (let ((n (bytevector-length bytes)))
      (let loop ((i 0))
        (cond ((fx=? i n) #f)
              ((fx=? (bytevector-u8-ref bytes i) b) (loop (fx+ i 1)))
              (else i)))))

  (define (skip-backward bytes b)
    (let loop ((i (fx- (bytevector-length bytes) 1)))
      (cond ((fx<? i 0) #f)
            ((fx=? (bytevector-u8-ref bytes i) b) (loop (fx- i 1)))
            (else i))))

  (define (bitvector-trim bit bv)
    (check-bv 'bitvector-trim bv)
    (let* ((b (->bit 'bitvector-trim bit)) (bytes (%bytes bv)) (s (skip-forward bytes b)))
      (if s (%wrap (sub-bytes bytes s (bytevector-length bytes))) (%wrap (make-bytevector 0)))))

  (define (bitvector-trim-right bit bv)
    (check-bv 'bitvector-trim-right bv)
    (let* ((b (->bit 'bitvector-trim-right bit)) (bytes (%bytes bv)) (e (skip-backward bytes b)))
      (if e (%wrap (sub-bytes bytes 0 (fx+ e 1))) (%wrap (make-bytevector 0)))))

  (define (bitvector-trim-both bit bv)
    (check-bv 'bitvector-trim-both bv)
    (let* ((b (->bit 'bitvector-trim-both bit)) (bytes (%bytes bv))
           (s (skip-forward bytes b)))
      (if s
          (%wrap (sub-bytes bytes s (fx+ (skip-backward bytes b) 1)))
          (%wrap (make-bytevector 0)))))

  ;;; Mutators

  (define (bitvector-set! bv i bit)
    (check-bv 'bitvector-set! bv)
    (bytevector-u8-set! (%bytes bv) i (->bit 'bitvector-set! bit)))

  (define (bitvector-swap! bv i j)
    (check-bv 'bitvector-swap! bv)
    (let* ((bytes (%bytes bv)) (a (bytevector-u8-ref bytes i)))
      (bytevector-u8-set! bytes i (bytevector-u8-ref bytes j))
      (bytevector-u8-set! bytes j a)))

  (define (bitvector-reverse! bv . opt)
    (check-bv 'bitvector-reverse! bv)
    (let-values (((start end) (range-of 'bitvector-reverse! (bv-len bv) opt)))
      (let ((bytes (%bytes bv)))
        (let loop ((i start) (j (fx- end 1)))
          (when (fx<? i j)
            (let ((a (bytevector-u8-ref bytes i)))
              (bytevector-u8-set! bytes i (bytevector-u8-ref bytes j))
              (bytevector-u8-set! bytes j a))
            (loop (fx+ i 1) (fx- j 1)))))))

  (define (bitvector-copy! to at from . opt)
    (check-bv 'bitvector-copy! to)
    (check-bv 'bitvector-copy! from)
    (let-values (((start end) (range-of 'bitvector-copy! (bv-len from) opt)))
      (unless (and (fixnum? at) (<= 0 at) (<= (+ at (- end start)) (bv-len to)))
        (assertion-violation 'bitvector-copy! "destination range out of bounds" at))
      (copy-bytes! (%bytes to) at (%bytes from) start end)))

  (define (bitvector-reverse-copy! to at from . opt)
    (check-bv 'bitvector-reverse-copy! to)
    (check-bv 'bitvector-reverse-copy! from)
    (let-values (((start end) (range-of 'bitvector-reverse-copy! (bv-len from) opt)))
      (unless (and (fixnum? at) (<= 0 at) (<= (+ at (- end start)) (bv-len to)))
        (assertion-violation 'bitvector-reverse-copy! "destination range out of bounds" at))
      (let ((src (reverse-sub-bytes (%bytes from) start end)))
        (copy-bytes! (%bytes to) at src 0 (bytevector-length src)))))

  ;;; Conversion

  (define (bitvector->list-core who bv opt convert reverse?)
    (check-bv who bv)
    (let-values (((start end) (range-of who (bv-len bv) opt)))
      (let ((bytes (%bytes bv)))
        (if reverse?
            (let loop ((i start) (acc '()))
              (if (fx=? i end) acc (loop (fx+ i 1) (cons (convert (bytevector-u8-ref bytes i)) acc))))
            (let loop ((i (fx- end 1)) (acc '()))
              (if (fx<? i start) acc (loop (fx- i 1) (cons (convert (bytevector-u8-ref bytes i)) acc))))))))

  (define (bitvector->list/int bv . opt)
    (bitvector->list-core 'bitvector->list/int bv opt int-value #f))
  (define (bitvector->list/bool bv . opt)
    (bitvector->list-core 'bitvector->list/bool bv opt bool-value #f))
  (define (reverse-bitvector->list/int bv . opt)
    (bitvector->list-core 'reverse-bitvector->list/int bv opt int-value #t))
  (define (reverse-bitvector->list/bool bv . opt)
    (bitvector->list-core 'reverse-bitvector->list/bool bv opt bool-value #t))

  (define (bitvector->vector/int bv . opt)
    (list->vector (apply bitvector->list/int bv opt)))
  (define (bitvector->vector/bool bv . opt)
    (list->vector (apply bitvector->list/bool bv opt)))
  (define (reverse-bitvector->vector/int bv . opt)
    (list->vector (apply reverse-bitvector->list/int bv opt)))
  (define (reverse-bitvector->vector/bool bv . opt)
    (list->vector (apply reverse-bitvector->list/bool bv opt)))

  (define (vector->bitvector vec . opt)
    (let-values (((start end) (range-of 'vector->bitvector (vector-length vec) opt)))
      (let ((dst (make-bytevector (fx- end start))))
        (let loop ((i start))
          (when (fx<? i end)
            (bytevector-u8-set! dst (fx- i start) (->bit 'vector->bitvector (vector-ref vec i)))
            (loop (fx+ i 1))))
        (%wrap dst))))

  (define (reverse-vector->bitvector vec . opt)
    (let-values (((start end) (range-of 'reverse-vector->bitvector (vector-length vec) opt)))
      (let ((dst (make-bytevector (fx- end start))))
        (let loop ((i start))
          (when (fx<? i end)
            (bytevector-u8-set! dst (fx- (fx- end 1) (fx- i start))
                                (->bit 'reverse-vector->bitvector (vector-ref vec i)))
            (loop (fx+ i 1))))
        (%wrap dst))))

  (define (bitvector->string bv)
    (check-bv 'bitvector->string bv)
    (let ((bytes (%bytes bv)))
      (let loop ((i (fx- (bv-len bv) 1)) (acc '()))
        (if (fx<? i 0)
            (list->string (cons #\# (cons #\* acc)))
            (loop (fx- i 1)
                  (cons (if (fx=? (bytevector-u8-ref bytes i) 1) #\1 #\0) acc))))))

  (define (string->bitvector str)
    (let ((n (string-length str)))
      (and (fx>=? n 2)
           (char=? (string-ref str 0) #\#)
           (char=? (string-ref str 1) #\*)
           (let ((dst (make-bytevector (fx- n 2))))
             (let loop ((i 2))
               (cond ((fx=? i n) (%wrap dst))
                     ((char=? (string-ref str i) #\0)
                      (bytevector-u8-set! dst (fx- i 2) 0) (loop (fx+ i 1)))
                     ((char=? (string-ref str i) #\1)
                      (bytevector-u8-set! dst (fx- i 2) 1) (loop (fx+ i 1)))
                     (else #f)))))))

  (define (bitvector->integer bv)
    (check-bv 'bitvector->integer bv)
    (let ((bytes (%bytes bv)))
      (let loop ((i (fx- (bv-len bv) 1)) (acc 0))
        (if (fx<? i 0)
            acc
            (loop (fx- i 1)
                  (bitwise-ior (bitwise-arithmetic-shift acc 1) (bytevector-u8-ref bytes i)))))))

  (define (integer->bitvector n . opt)
    (unless (and (integer? n) (exact? n) (>= n 0))
      (assertion-violation 'integer->bitvector "not a non-negative exact integer" n))
    (let* ((len (if (pair? opt) (car opt) (bitwise-length n)))
           (dst (make-bytevector len)))
      (let loop ((i 0))
        (when (fx<? i len)
          (bytevector-u8-set! dst i (bitwise-and (bitwise-arithmetic-shift n (- i)) 1))
          (loop (fx+ i 1))))
      (%wrap dst)))

  ;;; Generators and accumulators

  (define (make-bitvector-generator who convert bv)
    (check-bv who bv)
    (let ((i 0) (bytes (%bytes bv)))
      (lambda ()
        (if (fx<? i (bytevector-length bytes))
            (let ((v (convert (bytevector-u8-ref bytes i))))
              (set! i (fx+ i 1))
              v)
            (eof-object)))))

  (define (make-bitvector/int-generator bv)
    (make-bitvector-generator 'make-bitvector/int-generator int-value bv))
  (define (make-bitvector/bool-generator bv)
    (make-bitvector-generator 'make-bitvector/bool-generator bool-value bv))

  (define (make-bitvector-accumulator)
    (let ((bits '()))
      (lambda (x)
        (if (eof-object? x)
            (list->bitvector (reverse bits))
            (begin (set! bits (cons (->bit 'make-bitvector-accumulator x) bits))
                   (if #f #f))))))

  ;;; Basic operations

  (define (bitvector-not bv)
    (check-bv 'bitvector-not bv)
    (let* ((n (bv-len bv)) (dst (make-bytevector n)) (bytes (%bytes bv)))
      (let loop ((i 0))
        (when (fx<? i n)
          (bytevector-u8-set! dst i (fxxor (bytevector-u8-ref bytes i) 1))
          (loop (fx+ i 1))))
      (%wrap dst)))

  (define (bitvector-not! bv)
    (check-bv 'bitvector-not! bv)
    (let* ((n (bv-len bv)) (bytes (%bytes bv)))
      (let loop ((i 0))
        (when (fx<? i n)
          (bytevector-u8-set! bytes i (fxxor (bytevector-u8-ref bytes i) 1))
          (loop (fx+ i 1))))))

  ;; Defines NAME (a new bitvector) and NAME! (mutates its first argument) for the element
  ;; expression EXPR over the fixnum elements A and B.
  (define-syntax define-binary
    (syntax-rules ()
      ((_ name name! who (a b) expr)
       (begin
         (define (name bv1 bv2)
           (check-bv 'who bv1)
           (check-bv 'who bv2)
           (let ((n (bv-len bv1)) (x (%bytes bv1)) (y (%bytes bv2)) (dst #f))
             (unless (fx=? n (bv-len bv2))
               (assertion-violation 'who "bitvectors must have equal lengths"))
             (set! dst (make-bytevector n))
             (let loop ((i 0))
               (when (fx<? i n)
                 (let ((a (bytevector-u8-ref x i)) (b (bytevector-u8-ref y i)))
                   (bytevector-u8-set! dst i expr))
                 (loop (fx+ i 1))))
             (%wrap dst)))
         (define (name! bv1 bv2)
           (check-bv 'who bv1)
           (check-bv 'who bv2)
           (let ((n (bv-len bv1)) (x (%bytes bv1)) (y (%bytes bv2)))
             (unless (fx=? n (bv-len bv2))
               (assertion-violation 'who "bitvectors must have equal lengths"))
             (let loop ((i 0))
               (when (fx<? i n)
                 (let ((a (bytevector-u8-ref x i)) (b (bytevector-u8-ref y i)))
                   (bytevector-u8-set! x i expr))
                 (loop (fx+ i 1))))))))))

  (define-binary bitvector-nand bitvector-nand! bitvector-nand (a b) (fxxor (fxand a b) 1))
  (define-binary bitvector-nor bitvector-nor! bitvector-nor (a b) (fxxor (fxior a b) 1))
  (define-binary bitvector-andc1 bitvector-andc1! bitvector-andc1 (a b) (fxand (fxxor a 1) b))
  (define-binary bitvector-andc2 bitvector-andc2! bitvector-andc2 (a b) (fxand a (fxxor b 1)))
  (define-binary bitvector-orc1 bitvector-orc1! bitvector-orc1 (a b) (fxior (fxxor a 1) b))
  (define-binary bitvector-orc2 bitvector-orc2! bitvector-orc2 (a b) (fxior a (fxxor b 1)))
  (define-binary bitvector-and-2 bitvector-and!-2 bitvector-and (a b) (fxand a b))
  (define-binary bitvector-ior-2 bitvector-ior!-2 bitvector-ior (a b) (fxior a b))
  (define-binary bitvector-xor-2 bitvector-xor!-2 bitvector-xor (a b) (fxxor a b))
  (define-binary bitvector-eqv-2 bitvector-eqv!-2 bitvector-eqv (a b) (fxxor (fxxor a b) 1))

  ;; Folds a binary operation over two or more bitvectors (the `!` form mutates the first).
  (define (fold-op op first rest)
    (if (null? rest) first (fold-op op (op first (car rest)) (cdr rest))))

  (define (fold-op! op! first rest)
    (unless (null? rest)
      (op! first (car rest))
      (fold-op! op! first (cdr rest))))

  (define (bitvector-and bv1 bv2 . bvs) (fold-op bitvector-and-2 bv1 (cons bv2 bvs)))
  (define (bitvector-and! bv1 bv2 . bvs) (fold-op! bitvector-and!-2 bv1 (cons bv2 bvs)))
  (define (bitvector-ior bv1 bv2 . bvs) (fold-op bitvector-ior-2 bv1 (cons bv2 bvs)))
  (define (bitvector-ior! bv1 bv2 . bvs) (fold-op! bitvector-ior!-2 bv1 (cons bv2 bvs)))
  (define (bitvector-xor bv1 bv2 . bvs) (fold-op bitvector-xor-2 bv1 (cons bv2 bvs)))
  (define (bitvector-xor! bv1 bv2 . bvs) (fold-op! bitvector-xor!-2 bv1 (cons bv2 bvs)))
  (define (bitvector-eqv bv1 bv2 . bvs) (fold-op bitvector-eqv-2 bv1 (cons bv2 bvs)))
  (define (bitvector-eqv! bv1 bv2 . bvs) (fold-op! bitvector-eqv!-2 bv1 (cons bv2 bvs)))

  ;;; Quasi-integer operations

  (define (bitvector-logical-shift bv count bit)
    (check-bv 'bitvector-logical-shift bv)
    (let* ((n (bv-len bv)) (b (->bit 'bitvector-logical-shift bit))
           (dst (make-bytevector n)) (bytes (%bytes bv)))
      (let loop ((i 0))
        (when (fx<? i n)
          (bytevector-u8-set! dst i
                              (if (>= count 0)
                                  (if (< (+ i count) n) (bytevector-u8-ref bytes (+ i count)) b)
                                  (if (< i (- count)) b (bytevector-u8-ref bytes (+ i count)))))
          (loop (fx+ i 1))))
      (%wrap dst)))

  (define (bitvector-count bit bv)
    (check-bv 'bitvector-count bv)
    (let ((b (->bit 'bitvector-count bit)) (bytes (%bytes bv)))
      (let loop ((i 0) (n 0))
        (if (fx=? i (bytevector-length bytes))
            n
            (loop (fx+ i 1) (if (fx=? (bytevector-u8-ref bytes i) b) (fx+ n 1) n))))))

  (define (bitvector-count-run bit bv i)
    (check-bv 'bitvector-count-run bv)
    (let ((b (->bit 'bitvector-count-run bit)) (bytes (%bytes bv)))
      (let loop ((j i))
        (if (and (fx<? j (bytevector-length bytes)) (fx=? (bytevector-u8-ref bytes j) b))
            (loop (fx+ j 1))
            (fx- j i)))))

  (define (bitvector-if if-bv then-bv else-bv)
    (check-bv 'bitvector-if if-bv)
    (check-bv 'bitvector-if then-bv)
    (check-bv 'bitvector-if else-bv)
    (let ((n (bv-len if-bv)))
      (unless (and (fx=? n (bv-len then-bv)) (fx=? n (bv-len else-bv)))
        (assertion-violation 'bitvector-if "bitvectors must have equal lengths"))
      (let ((dst (make-bytevector n))
            (c (%bytes if-bv)) (t (%bytes then-bv)) (e (%bytes else-bv)))
        (let loop ((i 0))
          (when (fx<? i n)
            (let ((k (bytevector-u8-ref c i)))
              (bytevector-u8-set! dst i
                                  (fxior (fxand k (bytevector-u8-ref t i))
                                         (fxand (fxxor k 1) (bytevector-u8-ref e i)))))
            (loop (fx+ i 1))))
        (%wrap dst))))

  (define (bitvector-first-bit bit bv)
    (check-bv 'bitvector-first-bit bv)
    (let ((b (->bit 'bitvector-first-bit bit)) (bytes (%bytes bv)))
      (let loop ((i 0))
        (cond ((fx=? i (bytevector-length bytes)) -1)
              ((fx=? (bytevector-u8-ref bytes i) b) i)
              (else (loop (fx+ i 1)))))))

  ;;; Bit field operations

  (define (bitvector-field-any? bv start end)
    (check-bv 'bitvector-field-any? bv)
    (check-field 'bitvector-field-any? bv start end)
    (let ((bytes (%bytes bv)))
      (let loop ((i start))
        (and (fx<? i end)
             (or (fx=? (bytevector-u8-ref bytes i) 1) (loop (fx+ i 1)))))))

  (define (bitvector-field-every? bv start end)
    (check-bv 'bitvector-field-every? bv)
    (check-field 'bitvector-field-every? bv start end)
    (let ((bytes (%bytes bv)))
      (let loop ((i start))
        (or (fx=? i end)
            (and (fx=? (bytevector-u8-ref bytes i) 1) (loop (fx+ i 1)))))))

  (define (field-copy who bv start end value)
    (check-bv who bv)
    (check-field who bv start end)
    (let ((dst (sub-bytes (%bytes bv) 0 (bv-len bv))))
      (fill-range! dst start end value)
      (%wrap dst)))

  (define (field-copy! who bv start end value)
    (check-bv who bv)
    (check-field who bv start end)
    (fill-range! (%bytes bv) start end value))

  (define (bitvector-field-clear bv start end)
    (field-copy 'bitvector-field-clear bv start end 0))
  (define (bitvector-field-clear! bv start end)
    (field-copy! 'bitvector-field-clear! bv start end 0))
  (define (bitvector-field-set bv start end)
    (field-copy 'bitvector-field-set bv start end 1))
  (define (bitvector-field-set! bv start end)
    (field-copy! 'bitvector-field-set! bv start end 1))

  ;; Writes SOURCE's first (END - START) bits into DST at START..END-1.
  (define (replace-into! dst start end source)
    (let ((src (%bytes source)))
      (let loop ((i start))
        (when (fx<? i end)
          (bytevector-u8-set! dst i (bytevector-u8-ref src (fx- i start)))
          (loop (fx+ i 1))))))

  (define (bitvector-field-replace dest source start end)
    (check-bv 'bitvector-field-replace dest)
    (check-bv 'bitvector-field-replace source)
    (check-field 'bitvector-field-replace dest start end)
    (unless (fx<=? (fx- end start) (bv-len source))
      (assertion-violation 'bitvector-field-replace "source is too short" source))
    (let ((dst (sub-bytes (%bytes dest) 0 (bv-len dest))))
      (replace-into! dst start end source)
      (%wrap dst)))

  (define (bitvector-field-replace! dest source start end)
    (check-bv 'bitvector-field-replace! dest)
    (check-bv 'bitvector-field-replace! source)
    (check-field 'bitvector-field-replace! dest start end)
    (unless (fx<=? (fx- end start) (bv-len source))
      (assertion-violation 'bitvector-field-replace! "source is too short" source))
    (replace-into! (%bytes dest) start end source))

  (define (replace-same-into! dst start end source)
    (let ((src (%bytes source)))
      (let loop ((i start))
        (when (fx<? i end)
          (bytevector-u8-set! dst i (bytevector-u8-ref src i))
          (loop (fx+ i 1))))))

  (define (bitvector-field-replace-same dest source start end)
    (check-bv 'bitvector-field-replace-same dest)
    (check-bv 'bitvector-field-replace-same source)
    (check-field 'bitvector-field-replace-same dest start end)
    (check-field 'bitvector-field-replace-same source start end)
    (let ((dst (sub-bytes (%bytes dest) 0 (bv-len dest))))
      (replace-same-into! dst start end source)
      (%wrap dst)))

  (define (bitvector-field-replace-same! dest source start end)
    (check-bv 'bitvector-field-replace-same! dest)
    (check-bv 'bitvector-field-replace-same! source)
    (check-field 'bitvector-field-replace-same! dest start end)
    (check-field 'bitvector-field-replace-same! source start end)
    (replace-same-into! (%bytes dest) start end source))

  (define (bitvector-field-rotate bv count start end)
    (check-bv 'bitvector-field-rotate bv)
    (check-field 'bitvector-field-rotate bv start end)
    (let* ((len (fx- end start))
           (src (%bytes bv))
           (dst (sub-bytes src 0 (bv-len bv))))
      (unless (or (fx=? len 0) (eqv? count 0))
        (let loop ((i start))
          (when (fx<? i end)
            (bytevector-u8-set! dst i
                                (bytevector-u8-ref
                                 src (fx+ start (mod (+ (- i start) count) len))))
            (loop (fx+ i 1)))))
      (%wrap dst)))

  (define (flip-range! bytes start end)
    (let loop ((i start))
      (when (fx<? i end)
        (bytevector-u8-set! bytes i (fxxor (bytevector-u8-ref bytes i) 1))
        (loop (fx+ i 1)))))

  (define (bitvector-field-flip bv start end)
    (check-bv 'bitvector-field-flip bv)
    (check-field 'bitvector-field-flip bv start end)
    (let ((dst (sub-bytes (%bytes bv) 0 (bv-len bv))))
      (flip-range! dst start end)
      (%wrap dst)))

  (define (bitvector-field-flip! bv start end)
    (check-bv 'bitvector-field-flip! bv)
    (check-field 'bitvector-field-flip! bv start end)
    (flip-range! (%bytes bv) start end)))
