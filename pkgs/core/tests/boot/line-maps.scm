;; The source map attributes each instruction to the line of its expression.
(import (scheme base)
  (scheme process-context)
  (srfi 64)
  (only (capy) disassembly procedure-sourcev))

(test-begin "boot line maps")

(define (index-of text part start)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i start])
      (cond
        [(> (+ i m) n) #f]
        [(string=? (substring text i (+ i m)) part) i]
        [else (loop (+ i 1))]))))

(define (lines-of text)
  (let ([in (open-input-string text)])
    (let loop ([lines '()])
      (let ([line (read-line in)])
        (if (eof-object? line)
          (reverse lines)
          (loop (cons line lines)))))))

;; The line number at the end of a listing line, which ends in ":line:column".
(define (source-line text)
  (let* ([column (let loop ([i (- (string-length text) 1)])
                   (if (char=? (string-ref text i) #\:) i (loop (- i 1))))]
         [line (let loop ([i (- column 1)])
                 (if (char=? (string-ref text i) #\:) i (loop (- i 1))))])
    (string->number (substring text (+ line 1) column))))

;; The lines, counted from the first line of `procedure', of its instructions
;; whose name starts with `op'.
(define (lines procedure op)
  (let ([base (vector-ref (procedure-sourcev procedure) 1)]
        [prefix (string-append "(" op)])
    (let loop ([listing (lines-of (disassembly procedure))] [found '()])
      (cond
        [(null? listing) (reverse found)]
        [(index-of (car listing) prefix 0)
          (loop (cdr listing) (cons (- (source-line (car listing)) base) found))]
        [else (loop (cdr listing) found)]))))

(define (keep x) x)
(set! keep keep)

;; A comparison that is the test of a branch.
(define (compare x)
  (keep x)
  (if (< x 1)
    (keep 1)
    (keep 2)))

;; A mutated variable.
(define (mutated x)
  (define v x)
  (keep v)
  (set! v
    (keep x))
  (keep
    (car v)))

;; Bindings of a body.
(define (bound x)
  (define a (keep x))
  (define b
    (vector-ref a 0))
  (keep b))

;; An expression after others in a body.
(define (sequenced x)
  (keep x)
  (keep x)
  (cdr x))

(test-equal "a branch on a comparison" '(2) (lines compare "jump-if-not-less"))
(test-equal "a reference to a mutated variable" '(6) (lines mutated "car "))
(test-equal "an assignment" '(3) (lines mutated "variable-set"))
(test-equal "a body binding" '(3) (lines bound "vector-ref"))
(test-equal "the last expression of a body" '(3) (lines sequenced "cdr "))

(define runner (test-runner-current))
(test-end)
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
