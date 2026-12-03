;; The bytecode listing of a program datum is the text of `disassembly` for the same procedure
;; loaded in the process, at the debug levels that keep source information and at none.
(import (scheme base) (scheme process-context) (only (rnrs) find)
  (srfi 64)
  (core compiler pipeline)
  (core compiler object)
  (core compiler listing)
  (core compiler bytecode pretty)
  (only (capy) compile-debug-level disassembly current-namespace read-syntax
    current-library-registry library-instance instance-ref))

(define (boot-ref library name)
  (instance-ref (library-instance (current-library-registry) library) name))
(define compile-tree-il (boot-ref '(boot eval) 'compile-tree-il))
(define linker-run-thunk (boot-ref '(boot linker) 'linker-run-thunk))

(test-begin "core compiler bytecode pretty")

(define (many n make) (let loop ([i 0]) (if (= i n) '() (cons (make i) (loop (+ i 1))))))

(define big-constants
  (string-append "(define (wide) (list "
    (apply string-append (many 300 (lambda (i) (string-append (number->string (+ i 0.5)) " "))))
    "))"))

(define program
  (string-append
    "(define (dot a b n)
       (let loop ([i 0] [acc 0.0])
         (if (< i n)
           (loop (+ i 1) (+ acc (* (vector-ref a i) (vector-ref b i))))
           acc)))
     (define (by-symbol x)
       (case x [(a) 1] [(b) 2] [(c) 3] [(d) 4] [(e) 5] [else 0]))
     (define (by-number n)
       (case n [(1) 'one] [(2) 'two] [(3) 'three] [(40) 'forty] [(100) 'hundred] [else 'many]))
     (define (by-char c)
       (case c [(#\\a) 1] [(#\\b) 2] [(#\\c) 3] [(#\\z) 26] [else 0]))
     (define (variadic first . rest) (cons first (length rest)))
     (define (counter)
       (let ([n 0]) (lambda () (set! n (+ n 1)) n)))
     (define (calls f x) (list (f x) (f (f x)) (vector x x x x x x)))
     (define (applies f xs) (apply f 1 xs))
     (define (mixed a b) (list (quotient a b) (remainder a b) (modulo a b) (abs a) (- a) (sqrt b)))
     (define (opposite p) (set-car! p (cdr p)) (eq? p (car p)))
     "
    big-constants
    "\n(list dot by-symbol by-number by-char variadic counter calls applies mixed opposite wide)"))

(define names
  '(dot by-symbol by-number by-char variadic counter calls applies mixed opposite wide))

(define (read-program)
  (let ([port (open-input-string program)])
    (let loop ([forms '()])
      (let ([form (read-syntax port)])
        (if (eof-object? form) (reverse forms) (loop (cons form forms)))))))

;; The datum of the program compiled at LEVEL, and the procedures its loaded code gives.
(define (compiled level)
  (parameterize ([compile-debug-level level])
    (let* ([il (preprocess-il (compile-tree-il (read-program) (current-namespace) "listing.scm"))]
           [program (compile-il-to-program il)]
           [datum (program->datum program)]
           [loaded (linker-run-thunk (load-compiled-program program il) (current-namespace))])
      (values datum loaded))))

(define (procedure-named datum name)
  (let loop ([procedures (vector->list (vector-ref datum 2))])
    (cond
      [(null? procedures) #f]
      [(let* ([metadata (vector-ref (car procedures) 2)]
              [entry (and (list? metadata)
                       (find (lambda (e) (and (pair? e) (eq? (car e) 'name))) metadata))])
         (and entry (eq? (cdr entry) name)))
        (car procedures)]
      [else (loop (cdr procedures))])))

(for-each
  (lambda (level)
    (let-values ([(datum loaded) (compiled level)])
      (for-each
        (lambda (name procedure)
          (test-equal
            (string-append (symbol->string name) " at level " (if level (number->string level) "none"))
            (disassembly procedure)
            (rows->string (procedure-rows (procedure-named datum name)))))
        names loaded)))
  '(#f 2))

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
