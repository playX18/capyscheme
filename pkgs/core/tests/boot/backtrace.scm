;; Backtraces name every procedure on the stack and never report a wrong line.
(import (scheme base)
  (scheme process-context) (scheme cxr) (scheme write)
  (srfi 64)
  (only (capy) shadow-stack print-backtrace %raise-frames))

(test-begin "boot backtrace")

;; A frame is #(source procedure arguments name definition-source). A procedure
;; inlined into its caller has a frame with no procedure object.
;; The first frame of `frames' running the procedure called `name', or #f.
(define (frame-of frames name)
  (let loop ([l frames])
    (cond
      [(null? l) #f]
      [(eq? name (vector-ref (car l) 3)) (car l)]
      [else (loop (cdr l))])))

;; The line of that frame, counted from the first line of its procedure, or #f
;; when there is no such frame.
(define (offset-of frames name)
  (let ([frame (frame-of frames name)])
    (and frame
      (- (vector-ref (vector-ref frame 0) 1)
        (vector-ref (vector-ref frame 4) 1)))))

(define (keep x) x)

(define (leaf)
  (let ([s (shadow-stack)])
    (keep s)))

(define (mid)
  (let ([s (leaf)])
    (keep s)))

(define (outer)
  (let ([s (mid)])
    (keep s)))

(define (branches flag)
  (if flag
    (let ([s (leaf)])
      (keep s))
    (let ([s (leaf)])
      (keep (cdr (cons 0 s))))))

(define (under-capture)
  (let ([s (call/cc
             (lambda (k)
               (let ([s (leaf)])
                 (keep s))))])
    (keep s)))

(define (capture-caller)
  (let ([s (under-capture)])
    (keep s)))

(define (recur n)
  (if (= n 0)
    (leaf)
    (let ([s (recur (- n 1))])
      (keep s))))

(define (raiser)
  (let ([v (raise-continuable 'boom)])
    (keep v)))

(define (handled)
  (with-exception-handler
    (lambda (e) (shadow-stack))
    (lambda () (raiser))))

;; Keep the calls out of line.
(set! keep keep)
(set! leaf leaf)
(set! mid mid)
(set! outer outer)
(set! branches branches)
(set! under-capture under-capture)
(set! capture-caller capture-caller)
(set! recur recur)
(set! raiser raiser)
(set! handled handled)

;; Under eager compilation even the first call may run optimized code.
(define eager? (and (get-environment-variable "CAPY_JIT_OPT_THRESHOLD") #t))

(unless eager?
  (let ([s (outer)])
    (test-equal "innermost line" 1 (offset-of s 'leaf))
    (test-equal "caller line" 1 (offset-of s 'mid))
    (test-equal "outer caller line" 1 (offset-of s 'outer)))
  (test-equal "first branch" 2 (offset-of (branches #t) 'branches))
  (test-equal "second branch" 4 (offset-of (branches #f) 'branches)))

(test-assert "frames below a captured continuation"
  (let ([s (capture-caller)])
    (and (frame-of s 'leaf)
      (frame-of s 'under-capture)
      (frame-of s 'capture-caller))))

(test-assert "the stack under a raise"
  (let ([s (handled)])
    (frame-of s 'raiser)))

(test-equal "the default limit is above sixty-four frames" #t
  (> (length (recur 200)) 200))

(test-equal "an explicit limit" 5
  (let ([s (shadow-stack 5)])
    (length (keep s))))

;; The printed backtrace lists program frames only.
(define (printer)
  (let ([out (open-output-string)])
    (print-backtrace out)
    (keep (get-output-string out))))

(define (print-caller)
  (let ([s (printer)])
    (keep s)))

(set! printer printer)
(set! print-caller print-caller)

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) #f]
        [(string=? (substring text i (+ i m)) part) #t]
        [else (loop (+ i 1))]))))

(let ([text (print-caller)])
  (test-assert "a printed backtrace has a header"
    (contains? text "Backtrace (innermost first):"))
  (test-assert "a printed backtrace names the program's frames"
    (contains? text "print-caller at "))
  (test-assert "a printed backtrace hides the runtime's frames"
    (not (or (contains? text "core/src/boot/") (contains? text ".rs:")))))

;; Hot code, which may be optimized and inlined, reports the same frames and lines.
(test-equal "hot frames are exact" '()
  (let loop ([k 0] [bad '()])
    (if (or (= k 20000) (pair? bad))
      bad
      (let* ([flag (even? (quotient k 1000))]
             [s (branches flag)]
             [t (outer)]
             [found (list (list 'branches (offset-of s 'branches) (if flag 2 4))
                      (list 'leaf (offset-of s 'leaf) 1)
                      (list 'leaf (offset-of t 'leaf) 1)
                      (list 'mid (offset-of t 'mid) 1)
                      (list 'outer (offset-of t 'outer) 1))])
        (loop (+ k 1)
          (let check ([l found])
            (cond
              [(null? l) bad]
              [(eqv? (cadr (car l)) (caddr (car l))) (check (cdr l))]
              [else (cons (cons k (car l)) bad)])))))))

;; Small procedures that the optimizing JIT inlines into their hot callers. The
;; assignments keep the compiler from inlining them first.
(define (inner-most x)
  (let ([s (shadow-stack)])
    (keep s)))

(define (middle x)
  (let ([s (inner-most x)])
    (keep s)))

(define (inlining x)
  (let ([s (middle x)])
    (keep s)))

(define (inlining-caller x)
  (let ([s (inlining x)])
    (keep s)))

(set! inner-most inner-most)
(set! middle middle)
(set! inlining inlining)
(set! inlining-caller inlining-caller)

(test-equal "inlined procedures keep their frames and lines" '()
  (let loop ([k 0])
    (if (= k 20000)
      '()
      (let* ([s (inlining-caller k)]
             [found (map (lambda (name) (offset-of s name))
                      '(inner-most middle inlining inlining-caller))])
        (if (equal? found '(1 1 1 1))
          (loop (+ k 1))
          (cons k found))))))

;; An instruction's error calls the handler in place of the frame that raised, which is kept
;; for the backtrace.
(define (bad-car x)
  (let ([r (car x)])
    (keep r)))

(define (bad-vector-ref x)
  (let ([r (vector-ref x 10)])
    (keep r)))

(define (bad-add x)
  (let ([r (+ x 1)])
    (keep r)))

(define (bad-primitive x)
  (let ([r (string->symbol x)])
    (keep r)))

(set! bad-car bad-car)
(set! bad-vector-ref bad-vector-ref)
(set! bad-add bad-add)
(set! bad-primitive bad-primitive)

;; The line of the frame `name' in the backtrace of the error (thunk) raises.
(define (error-offset name thunk)
  (call/cc
    (lambda (k)
      (with-exception-handler
        (lambda (c)
          (k (offset-of (append (%raise-frames c) (shadow-stack)) name)))
        thunk))))

(define (error-offsets)
  (list
    (error-offset 'bad-car (lambda () (bad-car 5)))
    (error-offset 'bad-vector-ref (lambda () (bad-vector-ref (vector 1))))
    (error-offset 'bad-add (lambda () (bad-add "one")))
    (error-offset 'bad-primitive (lambda () (bad-primitive 5)))))

;; Optimized code has no position for an error unwinding out of a primitive it calls: the
;; frame then has the line of its procedure.
(define (exact? found) (equal? found '(1 1 1 1)))
(define (exact-or-definition? found) (or (exact? found) (equal? found '(1 1 1 0))))

(unless eager?
  (test-equal "the frame an error was raised in" '(1 1 1 1) (error-offsets)))

(test-equal "and in hot code" '()
  (let loop ([k 0] [bad '()])
    (if (or (= k 5000) (pair? bad))
      bad
      (let ([found (error-offsets)])
        (loop (+ k 1) (if (exact-or-definition? found) bad (list k found)))))))

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
