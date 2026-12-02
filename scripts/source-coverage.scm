;;; How much of the bytecode of some source files has a source location.
;;;
;;;   [SHOW=OP] stage-2/capy scripts/source-coverage.scm FILE...
;;;
;;; Compiles each file without writing anything and counts instructions by class:
;;; those that call, those that can raise, and the rest. An instruction is covered
;;; when the source map gives its offset a span. With SHOW set to an instruction
;;; name, the uncovered instructions of that name are listed with their procedures.

(import (rnrs)
  (only (scheme process-context) get-environment-variable)
  (only (capy) current-namespace read-syntax format
    current-library-registry library-instance instance-ref)
  (core compiler pipeline)
  (core compiler bytecode types)
  (core compiler tree-il primitives)
  (core compiler tree-il fix-letrec)
  (core compiler tree-il assignment-elimination))

(define compile-tree-il
  (instance-ref (library-instance (current-library-registry) '(boot eval)) 'compile-tree-il))

(define call-ops
  '(call tail-call call-self tail-call-self apply tail-apply))

(define raising-ops
  '(car cdr set-car set-cdr add sub mul div quotient remainder modulo negate abs sqrt
    less less-equal number-equal greater-equal greater vector-ref vector-length vector-set
    variable-ref variable-set add-immediate add-immediate-move vector-ref-mul raise
    call-primitive0 call-primitive1 call-primitive2 call-primitive3 call-primitive-n
    jump-if-less jump-if-less-equal jump-if-number-equal jump-if-greater-equal
    jump-if-greater jump-if-not-less jump-if-not-less-equal jump-if-not-number-equal
    jump-if-not-greater-equal jump-if-not-greater switch-fixnum switch-char get-slot
    put-slot))

;; Instructions that are not code of the program.
(define skipped-ops '(label nop enter enter-rest enter-case))

(define (class-of op)
  (cond
    [(memq op call-ops) 0]
    [(memq op raising-ops) 1]
    [else 2]))

(define total (make-vector 3 0))
(define covered (make-vector 3 0))
;; Instructions of procedures that have no source themselves, which a macro or
;; the compiler built. They are not counted above.
(define synthesized 0)
(define show
  (let ([op (get-environment-variable "SHOW")])
    (and op (string->symbol op))))

(define (bump! counts class)
  (vector-set! counts class (+ 1 (vector-ref counts class))))

(define (covered-at? runs offset)
  (exists
    (lambda (run)
      (and (<= (src-run-start run) offset)
        (< offset (+ (src-run-start run) (src-run-len run)))
        (> (src-run-span run) 0)))
    runs))

(define (count-procedure! file procedure)
  (let ([offsets (compiled-procedure-atom-offsets procedure)]
        [runs (compiled-procedure-srcmap procedure)])
    (let loop ([atoms (compiled-procedure-insns procedure)] [index 0])
      (unless (null? atoms)
        (let ([op (car (car atoms))])
          (unless (memq op skipped-ops)
            (let ([class (class-of op)]
                  [source (compiled-procedure-source procedure)])
              (cond
                [(not source) (set! synthesized (+ synthesized 1))]
                [else
                  (bump! total class)
                  (cond
                    [(covered-at? runs (vector-ref offsets index)) (bump! covered class)]
                    [(eq? op show)
                      (format #t "~a: ~a ~a at ~a~%" file (compiled-procedure-name procedure)
                        (car atoms) source)])]))))
        (loop (cdr atoms) (+ index 1))))))

(define (read-forms file)
  (call-with-input-file file
    (lambda (port)
      (let loop ([forms '()])
        (let ([form (read-syntax port)])
          (if (eof-object? form)
            (reverse forms)
            (loop (cons form forms))))))))

(define (count-file! file)
  (let* ([code (compile-tree-il (read-forms file) (current-namespace) file)]
         [code (resolve-primitives code #f)]
         [code (expand-primitives code)]
         [code (fix-letrec code)]
         [code (eliminate-assignments code)]
         [program (compile-il-to-program code)])
    (for-each (lambda (p) (count-procedure! file p))
      (vector->list (list->vector (compiled-program-procedures program))))))

(define (report name class)
  (let ([n (vector-ref total class)] [c (vector-ref covered class)])
    (format #t "~a: ~a of ~a covered (~a.~a%)~%" name c n
      (if (= n 0) 100 (div (* 100 c) n))
      (if (= n 0) 0 (mod (div (* 1000 c) n) 10)))))

(define (main files)
  (for-each count-file! files)
  (report "calls  " 0)
  (report "raising" 1)
  (report "other  " 2)
  (format #t "in procedures without a source: ~a instructions~%" synthesized))

(main (cdr (command-line)))
