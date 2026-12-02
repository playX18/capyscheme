;; Debug builds report the procedures the compiler would inline.
(import (scheme base)
  (scheme cxr) (scheme process-context)
  (srfi 64)
  (scheme file)
  (only (rnrs) exists filter)
  (core compiler pipeline)
  (core compiler bytecode types)
  (core compiler tree-il primitives)
  (core compiler tree-il fix-letrec)
  (core compiler tree-il assignment-elimination)
  (only (capy) compile-debug-level shadow-stack current-namespace read-syntax
    current-library-registry library-instance instance-ref))

(define (boot-ref library name)
  (instance-ref (library-instance (current-library-registry) library) name))
(define compile-tree-il (boot-ref '(boot eval) 'compile-tree-il))
(define compile-forms-to-thunk (boot-ref '(boot compiler) 'compile-forms-to-thunk))
(define linker-run-thunk (boot-ref '(boot linker) 'linker-run-thunk))

(test-begin "boot debug-levels")

;; Each procedure is called from one place, so a lean build inlines it. The
;; stack leaves the program as the object of a raise.
(define program
  "(let ()
     (define (inner x)
       (let ([s (shadow-stack)])
         (raise (cons x s))))
     (define (middle x)
       (let ([s (inner x)])
         (cons x s)))
     (define (outer x)
       (let ([s (middle x)])
         (cons x s)))
     (outer 1))")

;; The program as syntax, with its source locations.
(define (read-program)
  (list (read-syntax (open-input-string program))))

;; The frames of the program compiled at the debug level `level'.
(define (frames-at level)
  (parameterize ([compile-debug-level level])
    (let ([thunk (compile-forms-to-thunk (read-program)
                   (current-namespace) "levels.scm")])
      (guard (c [(pair? c) (cdr c)])
        (linker-run-thunk thunk (current-namespace))
        '()))))

(define (program-frames level)
  (let loop ([l (frames-at level)])
    (cond
      [(null? l) '()]
      [(memq (vector-ref (car l) 3) '(inner middle outer))
       (cons (car l) (loop (cdr l)))]
      [else (loop (cdr l))])))

(define (names level)
  (map (lambda (f) (vector-ref f 3)) (program-frames level)))

;; Whether some frame of the program is of an inlined procedure.
(define (inlines? level)
  (exists (lambda (f) (not (vector-ref f 1))) (program-frames level)))

(for-each
  (lambda (level)
    (test-equal (string-append "frames at level " (number->string level))
      '(inner middle outer)
      (names level)))
  '(0 1 2 3))

(test-equal "level 0 keeps every procedure" #f (inlines? 0))
(test-equal "level 1 keeps every procedure" #f (inlines? 1))
(test-equal "level 2 inlines" #t (inlines? 2))
(test-equal "level 3 inlines" #t (inlines? 3))

;; The line of each frame, counted from the first line of its procedure.
(define (offsets level)
  (map (lambda (f)
         (- (vector-ref (vector-ref f 0) 1)
           (vector-ref (vector-ref f 4) 1)))
    (program-frames level)))

(for-each
  (lambda (level)
    (test-equal (string-append "lines at level " (number->string level))
      '(1 1 1)
      (offsets level)))
  '(0 1 2 3))

;; Levels 2 and 3 emit the instructions of a lean build: only sources differ.
(define (instructions-at file level)
  (parameterize ([compile-debug-level level])
    (let* ([forms (call-with-input-file file
                    (lambda (port)
                      (let loop ([acc '()])
                        (let ([form (read-syntax port)])
                          (if (eof-object? form)
                            (reverse acc)
                            (loop (cons form acc)))))))]
           [code (compile-tree-il forms (current-namespace) file)]
           [code (eliminate-assignments
                   (fix-letrec (expand-primitives (resolve-primitives code #f))))])
      (map compiled-procedure-code
        (compiled-program-procedures (compile-il-to-program code))))))

(for-each
  (lambda (file)
    (let ([lean (instructions-at file #f)])
      (for-each
        (lambda (level)
          (test-assert (string-append file " at level " (number->string level)
                         " is the lean code")
            (equal? lean (instructions-at file level))))
        '(2 3))))
  ;; the tests run from the package or from the repository
  (filter file-exists?
    '("src/core/pretty-print.scm" "pkgs/core/src/core/pretty-print.scm")))

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
