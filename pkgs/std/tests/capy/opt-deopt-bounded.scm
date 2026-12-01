(import (rnrs)
        (srfi 64)
        (capy process)
        (only (capy) executable-path microsecond))
;; A guard that Tier 2 places at a loop entry fails before the loop does any work. Calls that
;; keep failing it must stop deoptimizing after a few recompiles, however many follow.
(test-begin "opt deopt bounded")

;; `bad` runs `times` times after both procedures were compiled for small fixnums.
(define (child-program times bad)
  `((import (rnrs))
    (define (find bv byte to)
      (let loop ([i 0])
        (cond [(not (< i to)) #f]
              [(= (bytevector-u8-ref bv i) byte) i]
              [else (loop (+ i 1))])))
    (define (count-from i n)
      (let loop ([i i] [acc 0])
        (if (< i n) (loop (+ i 1) (+ acc 1)) (cons i acc))))
    ;; Keep both from being inlined into the driver.
    (set! find find)
    (set! count-from count-from)
    (define hay
      (let ([bv (make-bytevector 256 0)])
        (bytevector-u8-set! bv 40 9)
        bv))
    (define sink #f)
    (define (drive times thunk)
      (do ([k 0 (+ k 1)]) ((= k times)) (set! sink (thunk))))
    (drive 5000 (lambda () (find hay 9 256)))
    (drive 5000 (lambda () (count-from 0 8)))
    (drive ,times (lambda () ,bad))
    (write sink)
    (newline)))

(define (digits-before text end)
  (let loop ([start end])
    (if (and (> start 0) (char-numeric? (string-ref text (- start 1))))
        (loop (- start 1))
        (string->number (substring text start end)))))

(define (deopt-exits output)
  (let* ([marker " deopt exits"]
         [width (string-length marker)])
    (let search ([i 0])
      (cond [(> (+ i width) (string-length output)) #f]
            [(string=? (substring output i (+ i width)) marker) (digits-before output i)]
            [else (search (+ i 1))]))))

(define (run-child times bad)
  (let ([path (string-append "/tmp/capy-opt-deopt-" (number->string (microsecond)) ".scm")])
    (call-with-output-file path
      (lambda (port)
        (for-each (lambda (form) (write form port) (newline port))
                  (child-program times bad))))
    (let ([output
            (run/string (executable-path) (list path)
              #:stderr 'stdout
              #:env '(("CAPY_JIT_STATS" . "1")
                      ("CAPY_JIT_WORKERS" . "0")
                      ("CAPY_JIT_THRESHOLD" . #f)
                      ("CAPY_JIT_OPT_THRESHOLD" . "1000")
                      ("CAPY_OPT_STRESS_DEOPT" . #f)
                      ("CAPY_OPT_STRESS_LAZY_DEOPT" . #f)
                      ("CAPY_GC_STRESS" . #f)))])
      (delete-file path)
      output)))

;; Each case allows far fewer exits than it makes bad calls.
(define (check name bad)
  (let ([few (deopt-exits (run-child 100 bad))]
        [many (deopt-exits (run-child 50000 bad))])
    (test-assert name
      (or (not few) ; a build without the optimizing tier prints no count
          (< (- many few) 1000)))))

(check "bound past the end of the bytevector" '(find hay 9 100000))
(check "empty loop entered with an int64 bignum" '(count-from (expt 2 40) 10))
(check "empty loop entered with a wider bignum" '(count-from (expt 2 80) 10))

(test-end "opt deopt bounded")
