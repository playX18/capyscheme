(import (rnrs)
        (srfi 64)
        (only (capy) %jit-bailouts))
;; A frame ends after the last register the code names, so values a caller receives and
;; ignores can fall past it. Tier 2 must still compile such callers.
(test-begin "opt unused returned values")

(define (four x) (values x 2 3 4))
(define (pair-up a b) (list a b))

(define (first-only x)
  (let-values ([(a b c d) (four x)]) a))
(define (first-then-call x)
  (pair-up (let-values ([(a b c d) (four x)]) a) x))
(define (second-then-call x)
  (pair-up (let-values ([(a b c d) (four x)]) b) x))
(define (last-used x)
  (pair-up (let-values ([(a b c d) (four x)]) d) x))
(define (rest-unused x)
  (pair-up (let-values ([(a . more) (four x)]) a) x))
(define (rest-used x)
  (pair-up (let-values ([(a . more) (four x)]) more) x))
(define (none-used x)
  (pair-up (let-values ([(a b c d) (four x)]) 'none) x))
;; The callee is known at the call and returns one value.
(define (one x) (values x))
(define (one-unused x)
  (pair-up (let-values ([(a) (one x)]) 'none) x))

;; Keep the calls out of line.
(set! four four)
(set! pair-up pair-up)
(set! first-only first-only)
(set! first-then-call first-then-call)
(set! second-then-call second-then-call)
(set! last-used last-used)
(set! rest-unused rest-unused)
(set! rest-used rest-used)
(set! none-used none-used)
(set! one-unused one-unused)

(define (all k)
  (list (first-only k) (first-then-call k) (second-then-call k) (last-used k)
        (rest-unused k) (rest-used k) (none-used k) (one-unused k)))
(define (expected k)
  (list k (list k k) (list 2 k) (list 4 k) (list k k) (list '(2 3 4) k)
        (list 'none k) (list 'none k)))

(test-assert "every call returns the values it used"
  (let loop ([k 0])
    (or (= k 20000)
        (and (equal? (all k) (expected k))
             (loop (+ k 1))))))

;; A wrong number of values still raises once the callers are compiled.
(set! four (lambda (x) (values x 2)))
(test-error "too few values" (first-only 1))
(test-error "too few values before a call" (first-then-call 1))

(test-equal "no caller was refused for its frame size" '()
  (filter (lambda (entry)
            (let* ([reason (car entry)]
                   [suffix "returned values"]
                   [n (string-length reason)]
                   [m (string-length suffix)])
              (and (>= n m) (string=? (substring reason (- n m) n) suffix))))
          (%jit-bailouts)))

(test-end "opt unused returned values")
