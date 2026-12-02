;; The bytecode encoder (narrow / wide16 / wide32), driven by (core compiler bytecode isa); see
;; "Encoding (for the Scheme assembler)" in docs/BYTECODE.md. `encode-procedure!` reads the
;; insns of a compiled procedure, `(label L)` or `(opcode operand ...)` with labels as jump
;; operands, and sets its code, atom offsets and metadata counts (see bytecode types).
;; Pool words are untouched: lower.scm patches switch displacements afterwards.

(library (core compiler bytecode encode)
  (export encode-procedure!)
  (import (core) (capy)
    (only (core compiler bytecode isa)
      isa-opcode-ref isa-opcodes isa-num-metadata-kinds isa-wide16-prefix isa-wide32-prefix
      isa-operand-signed?)
    (core compiler bytecode types))

  ;; Per opcode, #(number signed-flags nargs label-index metadata-kind), read only by key;
  ;; label-index (of the `relative-start' operand) and metadata-kind may be #f.
  (define infos (make-eq-hashtable))

  (define (opcode-info name)
    (or (hashtable-ref infos name #f)
      (let ([entry (isa-opcode-ref name)])
        (unless entry
          (assertion-violation 'encode-procedure! "unknown opcode" name))
        (let* ([operands (caddr entry)]
               [metadata (cadddr entry)]
               [info (vector (cadr entry)
                      (list->vector (map (lambda (o) (isa-operand-signed? (cadr o))) operands))
                      (length operands)
                      (let loop ([os operands] [i 0])
                        (cond [(null? os) #f]
                              [(and (pair? (cddr (car os)))
                                    (eq? (caddr (car os)) 'relative-start))
                               i]
                              [else (loop (cdr os) (+ i 1))]))
                      (and metadata (car metadata)))])
          (hashtable-set! infos name info)
          info))))

  ;; Filled once, so that threads compiling procedures (see `compile-program`) only read it.
  (define infos-filled
    (begin
      (for-each (lambda (entry) (opcode-info (car entry))) isa-opcodes)
      #t))

  (define (bits w) (* 8 w))

  ;; Does the value V fit an operand of byte width W (signed or unsigned)?
  (define (fits? v w signed?)
    (if signed?
      (let ([lim (expt 2 (- (bits w) 1))]) (and (>= v (- lim)) (< v lim)))
      (and (>= v 0) (< v (expt 2 (bits w))))))

  (define (header-len w) (case w [(1) 1] [(2) 3] [else 5]))

  ;; The smallest width in {1,2,4} for which the opcode and every operand (and
  ;; the metadata id) fit.  ARGS: the operand list, with the label operand
  ;; already replaced by its displacement (0 for the seed).
  (define (fit-width info args mid)
    (let ([opnum (vector-ref info 0)] [signed (vector-ref info 1)])
      (define (ok? w)
        (and (or (> w 1) (and (>= opnum 2) (<= opnum 255)))
             (let loop ([as args] [i 0])
               (cond
                 [(null? as) #t]
                 [(fits? (car as) w (vector-ref signed i)) (loop (cdr as) (+ i 1))]
                 [else #f]))
             (or (not mid) (fits? mid w #f))))
      (cond [(ok? 1) 1] [(ok? 2) 2] [(ok? 4) 4]
            [else (assertion-violation 'encode-procedure! "operand does not fit 32 bits" args)])))

  (define (put! bv pos w v)
    (let ([u (bitwise-and v (- (expt 2 (bits w)) 1))])
      (case w
        [(1) (bytevector-u8-set! bv pos u)]
        [(2) (bytevector-u16-set! bv pos u 'little)]
        [else (bytevector-u32-set! bv pos u 'little)])))

  (define (encode-procedure! cp)
    (let* ([insns (list->vector (compiled-procedure-insns cp))]
           [n (vector-length insns)]
           [entry-infos (make-vector n #f)]
           [widths (make-vector n 0)]
           [mids (make-vector n #f)]
           [counts (make-vector isa-num-metadata-kinds 0)]
           [per-opcode (make-eq-hashtable)]     ; opcode -> instructions so far
           [offsets (make-vector (+ n 1) 0)]
           [labels (make-eqv-hashtable)])        ; label -> offset (lookup only)
      ;; Operands of instruction I with the label operand replaced by DISP.
      (define (operands-of i disp)
        (let* ([entry (vector-ref insns i)] [info (vector-ref entry-infos i)]
               [li (vector-ref info 3)])
          (if li
            (let loop ([as (cdr entry)] [k 0])
              (cond [(null? as) '()]
                    [(= k li) (cons disp (loop (cdr as) (+ k 1)))]
                    [else (cons (car as) (loop (cdr as) (+ k 1)))]))
            (cdr entry))))
      ;; Infos, metadata ids, counts, seed widths.
      (define (seed!)
       (let loop ([i 0])
        (when (< i n)
          (let ([entry (vector-ref insns i)])
            (unless (eq? (car entry) 'label)
              (let* ([info (opcode-info (car entry))]
                     [kind (vector-ref info 4)]
                     [mid (and kind (hashtable-ref per-opcode (car entry) 0))])
                (unless (= (length (cdr entry)) (vector-ref info 2))
                  (assertion-violation 'encode-procedure! "wrong operand count" entry))
                (vector-set! entry-infos i info)
                (when kind
                  (hashtable-set! per-opcode (car entry) (+ mid 1))
                  (vector-set! counts kind (+ (vector-ref counts kind) 1))
                  (vector-set! mids i mid))
                (vector-set! widths i (fit-width info (operands-of i 0) mid)))))
          (loop (+ i 1)))))
      (define (layout!)
        (let loop ([i 0] [off 0])
          (vector-set! offsets i off)
          (if (= i n)
            off
            (let ([entry (vector-ref insns i)])
              (cond
                [(eq? (car entry) 'label)
                 (hashtable-set! labels (cadr entry) off)
                 (loop (+ i 1) off)]
                [else
                 (let* ([info (vector-ref entry-infos i)] [w (vector-ref widths i)]
                        [nops (+ (vector-ref info 2) (if (vector-ref info 4) 1 0))])
                   (loop (+ i 1) (+ off (header-len w) (* w nops))))])))))
      (define (label-offset l)
        (or (hashtable-ref labels l #f)
          (assertion-violation 'encode-procedure! "unbound label" l)))
      (define (displacement i)
        (let ([info (vector-ref entry-infos i)])
          (- (label-offset (list-ref (cdr (vector-ref insns i)) (vector-ref info 3)))
             (vector-ref offsets i))))
      (seed!)
      ;; Relaxation: widths only grow, the whole walk uses the layout of its pass.
      (let relax ()
        (layout!)
        (let ([changed #f])
          (let loop ([i 0])
            (when (< i n)
              (let ([info (vector-ref entry-infos i)])
                (when (and info (vector-ref info 3))
                  (let ([w (fit-width info (operands-of i (displacement i)) (vector-ref mids i))])
                    (when (> w (vector-ref widths i))
                      (vector-set! widths i w)
                      (set! changed #t)))))
              (loop (+ i 1))))
          (when changed (relax))))
      (let* ([size (vector-ref offsets n)]
             [bv (make-bytevector size 0)])
        (let loop ([i 0])
          (when (< i n)
            (let ([info (vector-ref entry-infos i)])
              (when info
                (let* ([w (vector-ref widths i)] [pos (vector-ref offsets i)]
                       [opnum (vector-ref info 0)]
                       [pos (case w
                              [(1) (bytevector-u8-set! bv pos opnum) (+ pos 1)]
                              [(2) (bytevector-u8-set! bv pos isa-wide16-prefix)
                                   (bytevector-u16-set! bv (+ pos 1) opnum 'little) (+ pos 3)]
                              [else (bytevector-u8-set! bv pos isa-wide32-prefix)
                                    (bytevector-u32-set! bv (+ pos 1) opnum 'little) (+ pos 5)])]
                       [args (operands-of i (if (vector-ref info 3) (displacement i) 0))]
                       [end (let emit ([as args] [p pos])
                              (if (null? as)
                                p
                                (begin (put! bv p w (car as)) (emit (cdr as) (+ p w)))))])
                  (when (vector-ref info 4)
                    (put! bv end w (vector-ref mids i))))))
            (loop (+ i 1))))
        (compiled-procedure-code-set! cp bv)
        (compiled-procedure-atom-offsets-set! cp offsets)
        (compiled-procedure-metadata-counts-set! cp counts))))
)
