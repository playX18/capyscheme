;; The bytecode listing of a program datum (`program->datum`), row for row the text the
;; `disassembly` builtin gives for the loaded procedure. Instructions are decoded with the
;; tables of (core compiler bytecode isa).

(library (core compiler bytecode pretty)
  (export procedure-rows program-sections)
  (import (core) 
    (core compiler listing)
    (core compiler bytecode isa)
    (core compiler bytecode prims))

  (define dense-flag #x80000000)

  (define (read-unsigned code pos width)
    (case width
      [(1) (bytevector-u8-ref code pos)]
      [(2) (bytevector-u16-ref code pos 'little)]
      [else (bytevector-u32-ref code pos 'little)]))

  (define (read-signed code pos width)
    (case width
      [(1) (bytevector-s8-ref code pos)]
      [(2) (bytevector-s16-ref code pos 'little)]
      [else (bytevector-s32-ref code pos 'little)]))

  (define (signed32 word) (if (>= word #x80000000) (- word #x100000000) word))

  ;; The instruction at PC of CODE as (name width operands metadata-id length), with the
  ;; operands as (kind . value) in the order of the opcode, or #f when the bytes are none.
  (define (decode code pc)
    (let* ([size (bytevector-length code)]
           [lead (bytevector-u8-ref code pc)]
           [width (cond [(= lead isa-wide16-prefix) 2] [(= lead isa-wide32-prefix) 4] [else 1])]
           [header (case width [(1) 1] [(2) 3] [else 5])])
      (and (<= (+ pc header) size)
        (let* ([number (if (= width 1) lead (read-unsigned code (+ pc 1) width))]
               [name (and (>= number isa-first-opcode) (isa-opcode-name number))])
          (and name
            (let* ([operands (isa-opcode-operands name)]
                   [metadata (isa-opcode-metadata name)]
                   [count (+ (length operands) (if metadata 1 0))]
                   [total (+ header (* width count))])
              (and (<= (+ pc total) size)
                (list name width
                  (let loop ([operands operands] [pos (+ pc header)])
                    (if (null? operands)
                      '()
                      (let ([kind (cadr (car operands))])
                        (cons (list (car (car operands)) kind (pair? (cddr (car operands)))
                                (if (isa-operand-signed? kind)
                                  (read-signed code pos width)
                                  (read-unsigned code pos width)))
                          (loop (cdr operands) (+ pos width))))))
                  (and metadata (read-unsigned code (+ pc header (* width (length operands))) width))
                  total))))))))

  (define (pool-size pool) (quotient (bytevector-length pool) 4))
  (define (pool-word pool i) (bytevector-u32-ref pool (* 4 i) 'little))

  (define (hex n) (string-append "0x" (number->string n 16)))

  (define (pad-left text width)
    (string-append (make-string (max 0 (- width (string-length text))) #\space) text))

  (define (join strings separator)
    (if (null? strings)
      ""
      (fold-left (lambda (acc s) (string-append acc separator s)) (car strings) (cdr strings))))

  (define (operand-text operand pc)
    (let ([kind (cadr operand)] [relative? (caddr operand)] [value (cadddr operand)])
      (string-append " #:" (symbol->string (car operand)) " "
        (cond
          [relative? (string-append "->" (number->string (+ pc value)))]
          [else
            (case kind
              [(register) (string-append "r" (number->string value))]
              [(constant) (string-append "c" (number->string value))]
              [(pool-reference) (string-append "@" (number->string value))]
              [(primitive-id) (string-append "p" (number->string value))]
              [else (number->string value)])]))))

  (define (mnemonic name)
    (if (memq name '(call-primitive0 call-primitive1 call-primitive2 call-primitive3))
      (let ([text (symbol->string name)])
        (string-append (substring text 0 14) "-" (substring text 14 15)))
      (symbol->string name)))

  (define (suffix width)
    (case width [(1) ""] [(2) ".w16"] [else ".w32"]))

  (define (operand-value operands key)
    (cadddr (assq key operands)))

  (define unreadable-table '("(table @?)"))

  (define (target pc displacement) (number->string (+ pc (signed32 displacement))))

  (define (integer-table pool pc at)
    (if (>= (+ at 1) (pool-size pool))
      unreadable-table
      (let ([count-word (pool-word pool (+ at 1))]
            [default (string-append "(default -> " (target pc (pool-word pool at)) ")")])
        (if (>= count-word dense-flag)
          (let ([span (- count-word dense-flag)])
            (if (or (> (+ at 3 span) (pool-size pool)) (>= (+ at 2) (pool-size pool)))
              unreadable-table
              (let ([minimum (signed32 (pool-word pool (+ at 2)))])
                (let loop ([i 0] [holes 0] [entries '()])
                  (cond
                    [(= i span)
                      (append (list default (string-append "(dense #:min " (number->string minimum) ")"))
                        (reverse entries)
                        (if (zero? holes)
                          '()
                          (list (string-append "(holes " (number->string holes) " -> default)"))))]
                    [(= (pool-word pool (+ at 3 i)) (pool-word pool at)) (loop (+ i 1) (+ holes 1) entries)]
                    [else
                      (loop (+ i 1) holes
                        (cons (string-append "(" (number->string (+ minimum i)) " -> "
                                (target pc (pool-word pool (+ at 3 i))) ")")
                          entries))])))))
          (if (> (+ at 2 (* 2 count-word)) (pool-size pool))
            unreadable-table
            (cons default
              (let loop ([i 0])
                (if (= i count-word)
                  '()
                  (cons (string-append "(" (number->string (signed32 (pool-word pool (+ at 2 (* 2 i))))) " -> "
                          (target pc (pool-word pool (+ at 3 (* 2 i)))) ")")
                    (loop (+ i 1)))))))))))

  (define (symbol-table pool pc at)
    (if (>= (+ at 1) (pool-size pool))
      unreadable-table
      (let ([count (pool-word pool (+ at 1))])
        (if (> (+ at 4 (* 3 count)) (pool-size pool))
          unreadable-table
          (cons (string-append "(default -> " (target pc (pool-word pool at)) ")")
            (let loop ([i 0])
              (if (= i count)
                '()
                (let ([base (+ at 4 (* 3 i))])
                  (cons (string-append "(" (hex (+ (pool-word pool base) (* (pool-word pool (+ base 1)) #x100000000)))
                          " -> " (target pc (pool-word pool (+ base 2))) ")")
                    (loop (+ i 1)))))))))))

  (define (switch-entries name operands pc pool)
    (case name
      [(switch-fixnum switch-char) (integer-table pool pc (operand-value operands 'table))]
      [(switch-symbol) (symbol-table pool pc (operand-value operands 'table))]
      [else '()]))

  (define (mask-text pool at)
    (let ([unreadable "  ; mask @?"])
      (if (>= at (pool-size pool))
        unreadable
        (let ([words (pool-word pool at)])
          (if (> (+ at 1 words) (pool-size pool))
            unreadable
            (string-append "  ; mask ["
              (join (let loop ([i 0])
                      (if (= i words) '() (cons (hex (pool-word pool (+ at 1 i))) (loop (+ i 1)))))
                " ")
              "]"))))))

  (define (extra-text name operands pool)
    (case name
      [(call-primitive0 call-primitive1 call-primitive2 call-primitive3 call-primitive-n)
        (let ([id (operand-value operands 'primitive)])
          (string-append "  ; " (let ([prim (and (< id 65536) (id->prim id))])
                                  (if prim (symbol->string prim) "?"))))]
      [(return-point return-point-forward loop-hint) (mask-text pool (operand-value operands 'mask))]
      [else ""]))

  (define (instruction-text decoded pc pool)
    (let ([name (car decoded)] [width (cadr decoded)] [operands (caddr decoded)] [metadata (cadddr decoded)])
      (string-append (pad-left (number->string pc) 6) "  ("
        (mnemonic name) (suffix width)
        (apply string-append (map (lambda (o) (operand-text o pc)) operands))
        (if metadata (string-append " #:metadata-id " (number->string metadata)) "")
        (apply string-append
          (map (lambda (entry) (string-append "\n          " entry)) (switch-entries name operands pc pool)))
        ")"
        (extra-text name operands pool))))

  ;; The span and flags of the run that covers PC, or #f.
  (define (run-at spans runs pc)
    (let loop ([low 0] [high (vector-length runs)])
      (if (< low high)
        (let ([middle (quotient (+ low high) 2)])
          (if (<= (vector-ref (vector-ref runs middle) 0) pc)
            (loop (+ middle 1) high)
            (loop low middle)))
        (and (> low 0)
          (let* ([run (vector-ref runs (- low 1))]
                 [start (vector-ref run 0)] [size (vector-ref run 1)] [id (vector-ref run 3)])
            (and (>= start 0) (> size 0) (< pc (+ start size))
              (cond
                [(= id 0) (cons #f (vector-ref run 2))]
                [(<= 1 id (vector-length spans)) (cons (vector-ref spans (- id 1)) (vector-ref run 2))]
                [else #f])))))))

  (define synthetic-flag 1)

  (define (short-span span)
    (and (vector? span) (>= (vector-length span) 3)
      (string? (vector-ref span 0)) (fixnum? (vector-ref span 1)) (fixnum? (vector-ref span 2))
      (string-append (vector-ref span 0) ":" (number->string (vector-ref span 1)) ":"
        (number->string (vector-ref span 2)))))

  (define (span-comment hit)
    (cond
      [(not hit) ""]
      [(short-span (car hit)) => (lambda (short) (string-append " ; " short))]
      [(odd? (cdr hit)) " ; <generated>"]
      [else ""]))

  ;; The rows of the procedure datum PROCEDURE, the vector of the arity, frame size, metadata,
  ;; code, pool, metadata counts, constants, spans and source runs `program->datum` makes. A row
  ;; has as source the span of the run that covers its instruction.
  (define (procedure-rows procedure)
    (let ([code (vector-ref procedure 3)]
          [pool (vector-ref procedure 4)]
          [spans (vector-ref procedure 7)]
          [runs (vector-ref procedure 8)])
      (let loop ([pc 0] [rows '()])
        (if (>= pc (bytevector-length code))
          (reverse rows)
          (let ([decoded (decode code pc)])
            (if decoded
              (let ([hit (run-at spans runs pc)])
                (loop (+ pc (list-ref decoded 4))
                  (cons (make-row (string-append (instruction-text decoded pc pool) (span-comment hit))
                          (and hit (car hit)))
                    rows)))
              (loop (+ pc 1)
                (cons (make-row (string-append (pad-left (number->string pc) 6) "  .byte "
                                  (let ([byte (bytevector-u8-ref code pc)])
                                    (string-append "0x" (if (< byte 16) "0" "") (number->string byte 16))))
                        #f)
                  rows))))))))

  (define (metadata-entry metadata key)
    (and (list? metadata)
      (find (lambda (entry) (and (pair? entry) (eq? (car entry) key))) metadata)))

  (define (procedure-header index procedure)
    (let* ([metadata (vector-ref procedure 2)]
           [name (metadata-entry metadata 'name)]
           [source (metadata-entry metadata 'source)])
      (make-row
        (string-append ";; procedure " (number->string index)
          (if (and name (cdr name)) (string-append " " (call-with-string-output-port (lambda (p) (display (cdr name) p)))) "")
          " arity " (number->string (vector-ref procedure 0))
          " frame " (number->string (vector-ref procedure 1)))
        (and source (cdr source)))))

  ;; A section per procedure of the program datum: a header row, the listing and a blank row.
  (define (program-sections datum)
    (let ([procedures (vector->list (vector-ref datum 2))])
      (let loop ([procedures procedures] [index 0])
        (if (null? procedures)
          '()
          (let* ([procedure (car procedures)]
                 [header (procedure-header index procedure)])
            (cons (make-section (row-source header)
                    (append (list header) (procedure-rows procedure) (list (make-row "" #f))))
              (loop (cdr procedures) (+ index 1))))))))
)
