;;; SRFI 167: Ordered Key Value Store.
;;;
;;; The engine is a record of procedures, and the default engine is a memory store: a
;;; mapping over an association list kept sorted by lexicographic order on bytevectors, with
;;; transactions that copy the mapping and commit by replacing it. The pack and unpack
;;; procedures implement the SRFI's tuple encoding, which keeps the integer order.
;;;
;;; Deviations from the specification:
;;; - The memory store is a sorted association list, so reads and writes are linear.
;;; - Bitwise operations come from R6RS (bitwise-arithmetic-shift, bitwise-length); the
;;;   generator and accumulator used by the SRFI are local helpers, not (srfi 158).
;;; - The non-transaction branch of okvs-delete! updates the store (the reference called the
;;;   three-argument okvs-set! with two arguments there).
(define-library (srfi 167)
  (export make-engine engine? engine-open engine-close engine-in-transaction
          engine-ref engine-set! engine-delete! engine-range-remove!
          engine-range engine-prefix-range engine-hook-on-transaction-begin
          engine-hook-on-transaction-commit engine-pack engine-unpack
          okvs? okvs-open okvs-close make-default-state okvs-transaction?
          okvs-transaction-state okvs-in-transaction okvs-ref okvs-set!
          okvs-delete! okvs-range-remove! okvs-range okvs-prefix-range
          okvs-hook-on-transaction-begin okvs-hook-on-transaction-commit
          make-default-engine pack unpack)
  (import (scheme base) (scheme case-lambda) (scheme cxr) (scheme inexact)
          (srfi 128) (srfi 145) (srfi 173)
          (rename (only (rnrs arithmetic bitwise) bitwise-and bitwise-xor
                        bitwise-arithmetic-shift bitwise-length)
                  (bitwise-arithmetic-shift arithmetic-shift)
                  (bitwise-length integer-length))
          (only (rnrs bytevectors) bytevector=? bytevector-u8-ref)
          (only (core primitives) u8-list->bytevector last-pair))
  (begin

    ;; Generator over LST, and the byte accumulator the packer writes into: the accumulator
    ;; takes one byte at a time, and (accumulator (eof-object)) returns the bytevector.
    (define (list->generator lst)
      (lambda ()
        (if (null? lst)
            (eof-object)
            (let ((x (car lst))) (set! lst (cdr lst)) x))))

    (define (bytevector-accumulator)
      (let ((bytes '()))
        (lambda (x)
          (if (eof-object? x)
              (u8-list->bytevector (reverse bytes))
              (set! bytes (cons x bytes))))))

    ;; SRFI-1 subset: iota.
    (define (iota n . args)
      (let ((start (if (null? args) 0 (car args)))
            (step (if (or (null? args) (null? (cdr args))) 1 (cadr args))))
        (let loop ((i 0) (x start) (r '()))
          (if (= i n) (reverse r)
              (loop (+ i 1) (+ x step) (cons x r))))))

    ;; SRFI-146 mappings subset over sorted association lists.
    ;; A mapping is a record holding a comparator and an alist kept
    ;; sorted by the comparator's ordering predicate.
    (define-record-type %mapping
      (%make-mapping comparator alist)
      %mapping?
      (comparator %mapping-comparator)
      (alist %mapping-alist))
    (define (mapping comparator)
      (%make-mapping comparator '()))
    (define (%mapping-order mp)
      (comparator-ordering-predicate (%mapping-comparator mp)))
    (define (mapping-ref/default mp key default)
      (let ((eq? (comparator-equality-predicate (%mapping-comparator mp))))
        (let loop ((al (%mapping-alist mp)))
          (cond ((null? al) default)
                ((eq? (caar al) key) (cdar al))
                (else (loop (cdr al)))))))
    (define (mapping-set mp key value)
      (let ((less? (%mapping-order mp))
            (eq? (comparator-equality-predicate (%mapping-comparator mp))))
        (let loop ((al (%mapping-alist mp)))
          (cond ((null? al) (%make-mapping (%mapping-comparator mp)
                                           (list (cons key value))))
                ((eq? (caar al) key)
                 (%make-mapping (%mapping-comparator mp)
                                (cons (cons key value) (cdr al))))
                ((less? key (caar al))
                 (%make-mapping (%mapping-comparator mp)
                                (cons (cons key value) al)))
                (else
                 (let ((rest (mapping-set (%make-mapping (%mapping-comparator mp)
                                                         (cdr al))
                                          key value)))
                   (%make-mapping (%mapping-comparator mp)
                                  (cons (car al) (%mapping-alist rest)))))))))
    (define (mapping-delete mp key)
      (let ((eq? (comparator-equality-predicate (%mapping-comparator mp))))
        (%make-mapping (%mapping-comparator mp)
                       (let loop ((al (%mapping-alist mp)))
                         (cond ((null? al) '())
                               ((eq? (caar al) key) (cdr al))
                               (else (cons (car al) (loop (cdr al)))))))))
    (define (mapping-min-key mp)
      (if (null? (%mapping-alist mp))
          (assertion-violation 'mapping-min-key "empty mapping")
          (caar (%mapping-alist mp))))
    (define (mapping-max-key mp)
      (if (null? (%mapping-alist mp))
          (assertion-violation 'mapping-max-key "empty mapping")
          (caar (last-pair (%mapping-alist mp)))))
    (define (mapping-key-successor mp key failure)
      (let ((less? (%mapping-order mp)))
        (let loop ((al (%mapping-alist mp)))
          (cond ((null? al) (failure))
                ((less? key (caar al)) (caar al))
                (else (loop (cdr al)))))))

    ;; SRFI-125 subset: construction only (the memory engine never
    ;; reads the transaction state table itself).
    (define-record-type %hash-table
      (%make-hash-table comparator)
      hash-table?
      (comparator %hash-comparator))
    (define (make-hash-table comparator)
      (%make-hash-table comparator))
(define-record-type <engine>
  (make-engine open
               close
               in-transaction
               ref
               set
               delete
               range-remove
               range
               prefix-range
               hook-on-transaction-begin
               hook-on-transaction-commit
               pack
               unpack)
  engine?
  (open %engine-open)
  (close %engine-close)
  (in-transaction %engine-in-transaction)
  (ref %engine-ref)
  (set %engine-set)
  (delete %engine-delete)
  (range-remove %engine-range-remove)
  (range %engine-range)
  (prefix-range %engine-prefix-range)
  (hook-on-transaction-begin %engine-hook-on-transaction-begin)
  (hook-on-transaction-commit %engine-hook-on-transaction-commit)
  (pack %engine-pack)
  (unpack %engine-unpack))

(define (make-invoker accessor)
  (lambda (engine . args)
    (apply (accessor engine) args)))

(define engine-open (make-invoker %engine-open))
(define engine-close (make-invoker %engine-close))
(define engine-in-transaction (make-invoker %engine-in-transaction))
(define engine-ref (make-invoker %engine-ref))
(define engine-set! (make-invoker %engine-set))
(define engine-delete! (make-invoker %engine-delete))
(define engine-range-remove! (make-invoker %engine-range-remove))
(define engine-range (make-invoker %engine-range))
(define engine-prefix-range (make-invoker %engine-prefix-range))
(define engine-hook-on-transaction-begin (make-invoker %engine-hook-on-transaction-begin))
(define engine-hook-on-transaction-commit (make-invoker %engine-hook-on-transaction-commit))
(define engine-pack (make-invoker %engine-pack))
(define engine-unpack (make-invoker %engine-unpack))
;; helpers

(define (const v)
  (lambda ()
    v))

(define (void) #f)

(define (bytevector->u8-list bv)
  (let loop ((index 0)
             (out '()))
    (if (= index (bytevector-length bv))
        (reverse out)
        (loop (+ index 1)
              (cons (bytevector-u8-ref bv index) out)))))

(define (take-upto items limit)
  (let loop ((items items)
             (i 0)
             (acc '()))
    (cond
     ((null? items) (reverse acc))
     ((< i limit) (loop (cdr items) (+ i 1) (cons (car items) acc)))
     (else (reverse acc)))))

(define (drop-upto items limit)
  (let loop ((items items)
             (i 0))
    (cond
     ((null? items) items)
     ((< i limit) (loop (cdr items) (+ i 1)))
     (else items))))

;;
;; This a memory based okvs implementation backed by the r7rs
;; library (scheme mapping). Roll-back operation is supported.
;;

(define-record-type <okvs>
  (make-okvs store hook-on-transaction-begin hook-on-transaction-commit)
  okvs?
  (store okvs-store okvs-store!)
  (hook-on-transaction-begin okvs-hook-on-transaction-begin)
  (hook-on-transaction-commit okvs-hook-on-transaction-commit))

(define (lexicographic-compare bytevector other)
  ;; Return -1 if BYTEVECTOR is before OTHER, 0 if equal
  ;; and otherwise 1
  (let ((end (min (bytevector-length bytevector)
                  (bytevector-length other))))
    (let loop ((index 0))
      (if (zero? (- end index))
          (if (= (bytevector-length bytevector)
                 (bytevector-length other))
              0
              (if (< (bytevector-length bytevector)
                     (bytevector-length other))
                  -1
                  1))
          (let ((delta (- (bytevector-u8-ref bytevector index)
                          (bytevector-u8-ref other index))))
            (if (zero? delta)
                (loop (+ 1 index))
                (if (negative? delta)
                    -1
                    1)))))))

(define (lexicographic<? bytevector other)
  (negative? (lexicographic-compare bytevector other)))

(define vector-hash
  (comparator-hash-function
   (make-vector-comparator (make-default-comparator)
                           bytevector?
                           bytevector-length
                           bytevector-u8-ref)))

(define (make-lexicographic-comparator)
  (make-comparator bytevector? bytevector=? lexicographic<? vector-hash))

(define (okvs-open home . args)
  (assume (null? args))
  (assume (not home))
  (make-okvs (mapping (make-lexicographic-comparator))
             (make-hook 1)
             (make-hook 1)))

(define (okvs-close okvs . args)
  (assume (null? args))
  (void))

(define-record-type <okvs-transaction>
  (make-okvs-transaction database store state)
  okvs-transaction?
  (database okvs-transaction-database okvs-transaction-database!)
  (store okvs-transaction-store okvs-transaction-store!)
  (state okvs-transaction-state))

(define (okvs-transaction-begin database make-state . args)
  (let ((transaction (make-okvs-transaction database
                                            (okvs-store database)
                                            (make-state))))
    (hook-run (okvs-hook-on-transaction-begin database) transaction)
    transaction))

(define (okvs-transaction-commit transaction . args)
  (hook-run (okvs-hook-on-transaction-commit (okvs-transaction-database transaction))
            transaction)
  (okvs-store! (okvs-transaction-database transaction)
               (okvs-transaction-store transaction)))

(define (okvs-transaction-roll-back transaction . args)
  (void))

(define (%okvs-in-transaction okvs proc failure success make-state config)
  (assume (null? config))
  (let ((transaction (okvs-transaction-begin okvs make-state config)))
    (guard (ex
            (else
             (okvs-transaction-roll-back transaction)
             (failure ex)))
           (call-with-values (lambda () (proc transaction))
             (lambda out
               (okvs-transaction-commit transaction)
               (apply success out))))))

(define (make-default-state)
  (make-hash-table (make-default-comparator)))

(define okvs-in-transaction
  (case-lambda
   ((okvs proc) (okvs-in-transaction okvs proc raise values make-default-state '()))
   ((okvs proc failure)
    (okvs-in-transaction okvs proc failure values make-default-state '()))
   ((okvs proc failure success)
    (%okvs-in-transaction okvs proc failure success make-default-state '()))
   ((okvs proc failure success make-state)
    (%okvs-in-transaction okvs proc failure success make-state '()))
   ((okvs proc failure success make-state config)
    (%okvs-in-transaction okvs proc failure success make-state config))))

(define (okvs-ref okvs-or-transaction key)
  (if (okvs-transaction? okvs-or-transaction)
      (mapping-ref/default (okvs-transaction-store okvs-or-transaction) key #f)
      (mapping-ref/default (okvs-store okvs-or-transaction) key #f)))

(define (okvs-set! okvs-or-transaction key value)
  (if (okvs-transaction? okvs-or-transaction)
      (okvs-transaction-store! okvs-or-transaction (mapping-set (okvs-transaction-store okvs-or-transaction) key value))
      (okvs-store! okvs-or-transaction
                   (mapping-set (okvs-store okvs-or-transaction) key value))))

(define (okvs-delete! okvs-or-transaction key)
  (if (okvs-transaction? okvs-or-transaction)
      (okvs-transaction-store! okvs-or-transaction (mapping-delete (okvs-transaction-store okvs-or-transaction) key))
      (okvs-store! okvs-or-transaction
                  (mapping-delete (okvs-store okvs-or-transaction) key))))

(define (okvs-range-remove! okvs-or-transaction start-key start-include? end-key end-include?)
  (let ((generator (okvs-range okvs-or-transaction start-key start-include? end-key end-include?)))
    (let loop ((pair (generator)))
      (unless (eof-object? pair)
        (let ((key (car pair)))
          (okvs-delete! okvs-or-transaction key)
          (loop (generator)))))))

(define (okvs-range-init store key)
  (let ((value (mapping-ref/default store key #f)))
    (if value
        (list (cons key value))
        '())))

(define (explode config)
  (if (null? config)
      (values #f #f #f)
      (let ((limit #f)
            (reverse? #f)
            (offset #f))
        (let loop ((config (car config)))
          (if (null? config)
              (values limit reverse? offset)
              (case (caar config)
                ((limit)
                 (set! limit (cdar config))
                 (loop (cdr config)))
                ((reverse?)
                 (set! reverse? (cdar config))
                 (loop (cdr config)))
                ((offset)
                 (set! offset (cdar config))
                 (loop (cdr config)))
                (else (assertion-violation 'okvs "Unkown configuration key" (caar config)))))))))

(define (massage config lst)
  (call-with-values (lambda () (explode config))
    (lambda (limit reverse? offset)
      (unless reverse?
        (set! lst (reverse lst)))
      (when offset
        (set! lst (drop-upto lst offset)))
      (when limit
        (set! lst (take-upto lst limit)))
      lst)))

(define (okvs-range okvs-or-transaction start-key start-include? end-key end-include? . config)
  (let* ((store (okvs-transaction-store okvs-or-transaction)))
    (let loop ((key (mapping-key-successor store start-key (const #f)))
               (out (if start-include?
                        (okvs-range-init store start-key)
                        '())))
      (if (not key)
          (list->generator (massage config out))
          (case (lexicographic-compare key end-key)
            ((-1)
             (loop (mapping-key-successor store key (const #f))
                   (cons (cons key (mapping-ref/default store key #f)) out)))
            ((0)
             (if end-include?
                 (loop #f (cons (cons key (mapping-ref/default store key #f)) out))
                 (loop #f out)))
            ((1) (loop #f out)))))))

(define (strinc bytevector)
  "Return the first bytevector that is not prefix of BYTEVECTOR"
  ;; See https://git.io/fj34F. This loop is not optimized.
  (let ((bytes (reverse (bytevector->u8-list bytevector))))
    ;; strip #xFF
    (let loop ((out bytes))
      (when (null? out)
        (assertion-violation 'okvs "Key must contain at least one byte not equal to #xFF." bytevector))
      (if (= (car out) #xFF)
          (loop (cdr out))
          (set! bytes out)))
    ;; increment first byte, reverse and return the bytevector
    (u8-list->bytevector (reverse (cons (+ 1 (car bytes)) (cdr bytes))))))

(define (okvs-prefix-range okvs-or-transaction prefix . config)
  (if (zero? (bytevector-length prefix))
      (let* ((store (okvs-transaction-store okvs-or-transaction))
             (min-key (mapping-min-key store))
             (max-key (mapping-max-key store)))
        (apply okvs-range okvs-or-transaction min-key #t max-key #t config))
      (apply okvs-range okvs-or-transaction prefix #t (strinc prefix) #f config)))

(define (make-default-engine)
  (make-engine okvs-open
               okvs-close
               okvs-in-transaction
               okvs-ref
               okvs-set!
               okvs-delete!
               okvs-range-remove!
               okvs-range
               okvs-prefix-range
               okvs-hook-on-transaction-begin
               okvs-hook-on-transaction-commit
               pack
               unpack))
(define *null* '(null))

(define *null-code* #x00)
;; variable length
(define *bytes-code* #x01)
(define *string-code* #x02)
(define *symbol-code* #x03)
(define *nested-code* #x05)
;; integers
(define *neg-int-start* #x0B)
(define *int-zero-code* #x14)
(define *pos-int-end* #x1D)
;; double
(define *double-code* #x21)
;; true and false
(define *false-code* #x26)
(define *true-code* #x27)
(define *escape-code* #xFF)

;; pack

(define (struct:pack>Q integer)
  (let ((bytevector (make-bytevector 8 0)))
    (let loop ((index 0))
      (unless (= index 8)
        (bytevector-u8-set! bytevector
                            index (bitwise-and
                                   (arithmetic-shift integer (- (* (- 7 index) 8)))
                                   #xFF))
        (loop (+ index 1))))
    bytevector))

(define (struct:unpack>Q bytevector)
  (let loop ((index 0)
             (out 0))
    (if (= index 8)
        out
        (loop (+ index 1)
              (+ out
                 (arithmetic-shift
                  (bytevector-u8-ref bytevector index)
                  (* (- 7 index) 8)))))))

(define (%%pack-bytes bv accumulator)
  (let loop ((index 0))
    (unless (= index (bytevector-length bv))
      (let ((byte (bytevector-u8-ref bv index)))
        (if (zero? byte)
            (begin ;; escape null byte
              (accumulator #x00)
              (accumulator *escape-code*))
            (accumulator byte))
        (loop (+ index 1)))))
  (accumulator #x00))

(define *bigish* (arithmetic-shift 1 (* 8 8)))

(define *limits*
  (let ((limits (make-vector 9)))
    (let loop ((index 0))
      (unless (= index 9)
        (vector-set! limits index (- (arithmetic-shift 1 (* index 8)) 1))
        (loop (+ index 1))))
    limits))

(define (bisect vector value)
  (let loop ((low 0)
             (high (vector-length vector)))
    (if (>= low high)
        low
        (let ((middle (quotient (+ low high) 2)))
          (if (< (vector-ref vector middle) value)
              (loop (+ middle 1) high)
              (loop low middle))))))

(define (%%pack-positive-integer integer accumulator)
  (if (< integer *bigish*)
      ;; small integer
      (let* ((length (integer-length integer))
             (n (exact (ceiling (/ length 8))))
             (bv (struct:pack>Q integer)))
        (accumulator (+ *int-zero-code* n))
        (let loop ((index (- (bytevector-length bv) n)))
          (unless (= index (bytevector-length bv))
            (accumulator (bytevector-u8-ref bv index))
            (loop (+ index 1)))))
      ;; big integer
      (let ((length (exact (floor (/ (+ (integer-length integer) 7) 8)))))
        (accumulator *pos-int-end*)
        (accumulator length)
        (let loop ((index (- length 1)))
          (unless (= index -1)
            (accumulator (bitwise-and (arithmetic-shift integer (- (* 8 index)))
                                      #xFF))
            (loop (- index 1)))))))

(define (%%pack-negative-integer integer accumulator)
  (if (< (- integer) *bigish*)
      ;; small negative integer
      (let* ((n (bisect *limits* (- integer)))
             (maxv (vector-ref *limits* n))
             (bv (struct:pack>Q (+ maxv integer))))
        (accumulator (- *int-zero-code* n))
        (let loop ((index (- (bytevector-length bv) n)))
          (unless (= index (bytevector-length bv))
            (accumulator (bytevector-u8-ref bv index))
            (loop (+ index 1)))))
      ;; big negative integer
      (let* ((length (exact (ceiling (/ (+ (integer-length integer) 7) 8))))
             (integer (+ integer (- (arithmetic-shift 1 (* length 8)) 1))))
        (accumulator *neg-int-start*)
        (accumulator (bitwise-xor length #xFF))
        (let loop ((index (- length 1)))
          (unless (= index -1)
            (accumulator (bitwise-and (arithmetic-shift integer (- (* 8 index)))
                                      #xFF))
            (loop (- index 1)))))))

(define (%%pack accumulator)
  (lambda (value)
    (cond
     ((eq? value *null*) (accumulator *null-code*))
     ((eq? value #t) (accumulator *true-code*))
     ((eq? value #f) (accumulator *false-code*))
     ((bytevector? value) (accumulator *bytes-code*) (%%pack-bytes value accumulator))
     ((string? value) (accumulator *string-code*) (%%pack-bytes (string->utf8 value) accumulator))
     ((symbol? value)
      (accumulator *symbol-code*)
      (%%pack-bytes (string->utf8 (symbol->string value)) accumulator))
     ;; integer
     ((and (number? value) (exact? value) (< value 0)) (%%pack-negative-integer value accumulator))
     ((and (number? value) (exact? value) (= value 0)) (accumulator *int-zero-code*))
     ((and (number? value) (exact? value) (> value 0)) (%%pack-positive-integer value accumulator))
     ;;
     (else (assertion-violation 'pack "unsupported data type" value)))))

(define (%pack args accumulator)
  (for-each (%%pack accumulator) args))

(define (pack . args)
  (let ((accumulator (bytevector-accumulator)))
    (%pack args accumulator)
    (accumulator (eof-object))))

;; unpack

(define (unpack-bytes bv position)
  (let loop ((position position)
             (out '()))
    (if (zero? (bytevector-u8-ref bv position))
        (cond
         ;; end of bv
         ((= (+ position 1) (bytevector-length bv))
          (values (u8-list->bytevector (reverse out)) (+ position 1)))
         ;; escaped null bytes
         ((= (bytevector-u8-ref bv (+ position 1)) *escape-code*)
          (loop (+ position 2) (cons #x00 out)))
         ;; end of string
         (else (values (u8-list->bytevector (reverse out)) (+ position 1))))
        ;; just a byte
        (loop (+ position 1) (cons (bytevector-u8-ref bv position) out)))))

(define (unpack-positive-integer bv code position)
  (let* ((n (- code 20))
         (sub (make-bytevector 8 0)))
    (let loop ((index 0))
      (unless (= index n)
        (bytevector-u8-set! sub (+ (- 8 n) index) (bytevector-u8-ref bv (+ position 1 index)))
        (loop (+ index 1))))
    (values (struct:unpack>Q sub) (+ position 1 n))))

(define (unpack-negative-integer bv code position)
  (let* ((n (- 20 code))
         (maxv (vector-ref *limits* n))
         (sub (make-bytevector 8 0)))
    (let loop ((index 0))
      (unless (= index n)
        (bytevector-u8-set! sub (+ (- 8 n) index) (bytevector-u8-ref bv (+ position 1 index)))
        (loop (+ index 1))))
    (values (- (struct:unpack>Q sub) maxv) (+ position 1 n))))

(define (unpack-bigish-positive-integer bv code position)
  (let ((length (bytevector-u8-ref bv (+ position 1))))
    (values (let loop ((range (iota length))
                       (out 0))
              (if (null? range)
                  out
                  (loop (cdr range) (+ (arithmetic-shift out 8)
                                       (bytevector-u8-ref bv (+ position 2 (car range)))))))
            (+ position 2 length))))

(define (unpack-bigish-negative-integer bv code position)
  (let ((length (bitwise-xor (bytevector-u8-ref bv (+ position 1)) #xFF)))
    (values (let loop ((range (iota length))
                       (out 0))
              (if (null? range)
                  (+ (- out (arithmetic-shift 1 (* length 8))) 1)
                  (loop (cdr range) (+ (arithmetic-shift out 8)
                                       (bytevector-u8-ref bv (+ position 2 (car range)))))))
            (+ position 2 length))))

(define (unpack bv)
  (let loop ((position 0)
             (out '()))
    (if (= position (bytevector-length bv))
        (reverse out)
        (let ((code (bytevector-u8-ref bv position)))
          (cond
           ;; null, true, false and zero
           ((= code *null-code*) (loop (+ position 1) (cons *null* out)))
           ((= code *true-code*) (loop (+ position 1) (cons #t out)))
           ((= code *false-code*) (loop (+ position 1) (cons #f out)))
           ((= code *int-zero-code*) (loop (+ position 1) (cons 0 out)))
           ;; variable length
           ((= code *bytes-code*)
            (call-with-values (lambda () (unpack-bytes bv (+ position 1)))
              (lambda (value position) (loop position (cons value out)))))
           ((= code *string-code*)
            (call-with-values (lambda () (unpack-bytes bv (+ position 1)))
              (lambda (value position) (loop position (cons (utf8->string value) out)))))
           ((= code *symbol-code*)
            (call-with-values (lambda () (unpack-bytes bv (+ position 1)))
              (lambda (value position) (loop position (cons (string->symbol (utf8->string value)) out)))))
           ;; integers
           ((and (> code *int-zero-code*) (< code *pos-int-end*))
            (call-with-values (lambda () (unpack-positive-integer bv code position))
              (lambda (value position) (loop position (cons value out)))))
           ((and (> code *neg-int-start*) (< code *int-zero-code*))
            (call-with-values (lambda () (unpack-negative-integer bv code position))
              (lambda (value position) (loop position (cons value out)))))
           ((= code *pos-int-end*)
            (call-with-values (lambda () (unpack-bigish-positive-integer bv code position))
              (lambda (value position) (loop position (cons value out)))))
           ((= code *neg-int-start*)
            (call-with-values (lambda () (unpack-bigish-negative-integer bv code position))
              (lambda (value position) (loop position (cons value out)))))
           ;; oops
           (else (assertion-violation 'unpack "unsupported code" code)))))))
))
