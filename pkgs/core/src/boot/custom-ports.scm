;;; R6RS custom-port constructors (rnrs io ports, 8.2.7, 8.2.10, 8.2.13). Binary ports use
;;; the user's procedures directly; textual ports adapt them to the byte-oriented handler
;;; protocol with a UTF-8 transcoder.
(|#%require| (boot prim) (boot control) (boot records) (boot conditions) (boot violations) (boot raise) (boot exceptions) (boot expand) (boot interpreter) (boot enums) (boot sys) (boot osdep) (boot ports-core) (boot transcoder) (boot binary-ports) (boot textual-ports))
(|#%provide| all-defined)

(define (%custom-port/binary-read-method read!)
  (lambda (buffer start count)
    (let ([n (read! buffer start count)])
      (cond ((not (fixnum? n)) 0)
        ((> n 0) n)
        (else 0)))))

(define (%custom-port/binary-write-method write!)
  (lambda (buffer start count)
    (let loop ([i 0] [n count])
      (if (= n 0)
        count
        (let ([k (write! buffer (+ start i) n)])
          (cond ((not (fixnum? k)) 0)
            ((= k 0) 0) ; no progress
            ((<= k n) (loop (+ i k) (- n k)))
            (else 0)))))))

(define (%custom-port/binary-handler read! write! get-position set-position! close)
  (%make-handler
    (and read! (%custom-port/binary-read-method read!))
    (and write! (%custom-port/binary-write-method write!))
    (if close (lambda () (close)) #f)
    (lambda () #t)
    get-position
    set-position!
    #f))

(define (make-custom-binary-input-port id read! get-position set-position! close)
  (if (and (string? id)
       (procedure? read!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'input
      #f
      'block
      (%custom-port/binary-handler read! #f get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-binary-input-port
      "illegal argument(s)" id read! get-position set-position! close)))

(define (make-custom-binary-output-port id write! get-position set-position! close)
  (if (and (string? id)
       (procedure? write!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'output
      #f
      'block
      (%custom-port/binary-handler #f write! get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-binary-output-port
      "illegal argument(s)" id write! get-position set-position! close)))

(define (make-custom-binary-input/output-port id read! write! get-position set-position! close)
  (if (and (string? id)
       (procedure? read!)
       (procedure? write!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'input-output
      #f
      'block
      (%custom-port/binary-handler read! write! get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-binary-input/output-port
      "illegal argument(s)" id read! write! get-position set-position! close)))


;;; Asks for up to count/4 characters (UTF-8 needs at most 4 bytes each), but at least one;
;;; bytes that do not fit are carried over to the next call.
(define (%custom-port/textual-read-method read!)
  (define carry #f)
  (define carry-pos 0)
  (define (deliver! buffer start count)
    (let* ([avail (- (bytevector-length carry) carry-pos)]
           [k (if (< count avail) count avail)])
      (r6rs:bytevector-copy! carry carry-pos buffer start k)
      (if (= k avail)
        (set! carry #f)
        (set! carry-pos (+ carry-pos k)))
      k))
  (lambda (buffer start count)
    (if carry
      (deliver! buffer start count)
      (let* ([nchars (let ([q (quotient count 4)]) (if (< q 1) 1 q))]
             [s (make-string nchars #\space)]
             [n (read! s 0 nchars)])
        (cond ((not (fixnum? n)) 0)
          ((> n 0)
            (set! carry (string->utf8 (if (= n nchars) s (substring s 0 n))))
            (set! carry-pos 0)
            (deliver! buffer start count))
          (else 0))))))

;;; Number of bytes ending buffer[start, end) that begin an incomplete UTF-8 sequence.
(define (%custom-port/incomplete-tail buffer start end)
  (let loop ([back 1])
    (if (or (> back 3) (> back (- end start)))
      0
      (let ([b (bytevector-u8-ref buffer (- end back))])
        (cond ((< b #x80) 0)
          ((< b #xc0) (loop (+ back 1)))
          (else
            (let ([need (cond ((< b #xe0) 2) ((< b #xf0) 3) (else 4))])
              (if (< back need) back 0))))))))

;;; A character split by the buffer boundary is held back for the next write.
(define (%custom-port/textual-write-method write!)
  (define held #f)
  (lambda (buffer start count)
    (let* ([data (if held
                  (let ([bv (make-bytevector (+ (bytevector-length held) count) 0)])
                    (r6rs:bytevector-copy! held 0 bv 0 (bytevector-length held))
                    (r6rs:bytevector-copy! buffer start bv (bytevector-length held) count)
                    bv)
                  buffer)]
           [dstart (if held 0 start)]
           [dend (if held (bytevector-length data) (+ start count))]
           [tail (%custom-port/incomplete-tail data dstart dend)]
           [dend2 (- dend tail)])
      (set! held (if (> tail 0) (bytevector-copy data dend2 dend) #f))
      (let* ([s (%utf8->string data dstart dend2)]
             [n (string-length s)])
        (let loop ([i 0] [m n])
          (if (= m 0)
            count
            (let ([k (write! s i m)])
              (cond ((not (fixnum? k)) 0)
                ((= k 0) 0)
                ((<= k m) (loop (+ i k) (- m k)))
                (else 0)))))))))

(define (%custom-port/textual-handler read! write! get-position set-position! close)
  (%make-handler
    (and read! (%custom-port/textual-read-method read!))
    (and write! (%custom-port/textual-write-method write!))
    (if close (lambda () (close)) #f)
    (lambda () #t)
    get-position
    set-position!
    #f))

(define (make-custom-textual-input-port id read! get-position set-position! close)
  (if (and (string? id)
       (procedure? read!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'input
      (make-transcoder (utf-8-codec) 'none 'ignore)
      'block
      (%custom-port/textual-handler read! #f get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-textual-input-port
      "illegal argument(s)" id read! get-position set-position! close)))

(define (make-custom-textual-output-port id write! get-position set-position! close)
  (if (and (string? id)
       (procedure? write!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'output
      (make-transcoder (utf-8-codec) 'none 'replace)
      'block
      (%custom-port/textual-handler #f write! get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-textual-output-port
      "illegal argument(s)" id write! get-position set-position! close)))

(define (make-custom-textual-input/output-port id read! write! get-position set-position! close)
  (if (and (string? id)
       (procedure? read!)
       (procedure? write!)
       (or (procedure? get-position) (eq? get-position #f))
       (or (procedure? set-position!) (eq? set-position! #f))
       (or (procedure? close) (eq? close #f)))
    (%ports/make-port
      id
      'input-output
      (make-transcoder (utf-8-codec) 'none 'ignore)
      'block
      (%custom-port/textual-handler read! write! get-position set-position! close)
      'custom)
    (assertion-violation 'make-custom-textual-input/output-port
      "illegal argument(s)" id read! write! get-position set-position! close)))
