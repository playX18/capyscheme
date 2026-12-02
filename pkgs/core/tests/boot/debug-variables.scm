;; With -g, the frames of a backtrace give the variables in scope.
(import (scheme base) (scheme process-context)
  (srfi 64)
  (only (rnrs) exists filter)
  (only (capy) compile-debug-level shadow-stack current-namespace read-syntax
    current-library-registry library-instance instance-ref))

(define (boot-ref library name)
  (instance-ref (library-instance (current-library-registry) library) name))
(define compile-forms-to-thunk (boot-ref '(boot compiler) 'compile-forms-to-thunk))
(define linker-run-thunk (boot-ref '(boot linker) 'linker-run-thunk))

(test-begin "boot debug-variables")

;; The program raises its stack once the variables hold their values.
(define program
  "(let ()
     (define (inner a b . more)
       (define sum (+ a b))
       (define pair (cons sum more))
       (define counter 0)
       (set! counter (+ counter 10))
       (let ([s (shadow-stack)])
         (raise (cons pair s))))
     (define (middle x)
       (define unused 'u)
       (define doubled (* x 2))
       (let ([r (inner x doubled 'e)])
         (cons r doubled)))
     (define (outer n)
       (let loop ([i 0] [acc '()])
         (if (< i n)
           (loop (+ i 1) (cons i acc))
           (let* ([first (car acc)]
                  [r (middle first)])
             (list r first)))))
     (outer 4))")

(define (frames-at level)
  (parameterize ([compile-debug-level level])
    (let ([thunk (compile-forms-to-thunk
                   (list (read-syntax (open-input-string program)))
                   (current-namespace) "variables.scm")])
      (guard (c [(pair? c) (cdr c)])
        (linker-run-thunk thunk (current-namespace))
        '()))))

(define (frame-of frames name)
  (let loop ([l frames])
    (cond
      [(null? l) #f]
      [(eq? name (vector-ref (car l) 3)) (car l)]
      [else (loop (cdr l))])))

;; The value of the variable `name' of the frame of `procedure', or `missing'.
(define (value-of frames procedure name)
  (let* ([frame (frame-of frames procedure)]
         [variables (and frame (vector-ref frame 5))])
    (let loop ([l (or variables '())] [found 'missing])
      (cond
        [(null? l) found]
        [(eq? name (vector-ref (car l) 0)) (loop (cdr l) (vector-ref (car l) 1))]
        [else (loop (cdr l) found)]))))

(for-each
  (lambda (level)
    (let ([frames (frames-at level)])
      (define (check procedure name expected)
        (test-equal
          (string-append "level " (number->string level) ": "
            (symbol->string procedure) " " (symbol->string name))
          expected
          (value-of frames procedure name)))
      (check 'inner 'a 3)
      (check 'inner 'b 6)
      (check 'inner 'more '(e))
      (check 'inner 'sum 9)
      (check 'inner 'pair '(9 e))
      (check 'inner 'counter 10)
      (check 'middle 'x 3)
      ;; the expander's letrec pass drops a binding that nothing reads
      (check 'middle 'unused 'missing)
      (check 'middle 'doubled 6)
      ;; `outer' and its loop are left by a tail call, except for the loop's own
      ;; frame, which waits for the result of `middle'
      (check 'loop 'i 4)
      (check 'loop 'first 3)
      (check 'loop 'acc '(3 2 1 0))
      (check 'loop 'n 4)))
  '(0 1))

;; An optimized level shows what is still live, and never a wrong value.
(for-each
  (lambda (level)
    (let ([frames (frames-at level)])
      (test-assert (string-append "level " (number->string level) " reports live variables")
        (memv (value-of frames 'middle 'doubled) '(6 missing)))))
  '(2 3))

(test-assert "a lean build has no variables"
  (let ([frames (frames-at #f)])
    (not (exists (lambda (f) (and (vector-ref f 5) #t))
           (filter (lambda (f) (memq (vector-ref f 3) '(inner middle outer))) frames)))))

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
