(import (rnrs)
        (srfi 64)
        (capy process)
        (only (capy) executable-path microsecond))
(test-begin "gc trigger env")

(define child-program
  '((import (rnrs) (only (capy runtime) gc-statistics))
    (define keep (make-vector 500000 0))
    (define sink #f)
    (let loop ([i 0])
      (when (< i 12000000)
        (set! sink (cons i i))
        (loop (+ i 1))))
    (display "collections=")
    (display (vector-ref (gc-statistics) 0))
    (newline)))

(define (digits-after text marker)
  (let ([width (string-length marker)])
    (let search ([i 0])
      (cond [(> (+ i width) (string-length text)) #f]
            [(string=? (substring text i (+ i width)) marker)
             (let loop ([end (+ i width)])
               (if (and (< end (string-length text)) (char-numeric? (string-ref text end)))
                   (loop (+ end 1))
                   (string->number (substring text (+ i width) end))))]
            [else (search (+ i 1))]))))

(define (contains? text part)
  (let ([n (string-length part)])
    (let search ([i 0])
      (cond [(> (+ i n) (string-length text)) #f]
            [(string=? (substring text i (+ i n)) part) #t]
            [else (search (+ i 1))]))))

(define (run-child trigger)
  (let ([path (string-append "/tmp/capy-gc-trigger-" (number->string (microsecond)) ".scm")])
    (call-with-output-file path
      (lambda (port)
        (for-each (lambda (form) (write form port) (newline port)) child-program)))
    (let ([output
            (run/string (executable-path) (list path)
              #:stderr 'stdout
              #:env `(("MMTK_PLAN" . "Immix")
                      ("MMTK_GC_TRIGGER" . ,trigger)
                      ("CAPY_GC_TUNE_LOG" . "1")
                      ("CAPY_GC_TRIGGER" . #f)
                      ("CAPY_GC_MAX_HEAP" . #f)
                      ("CAPY_GC_STRESS" . #f)))])
      (delete-file path)
      output)))

(define (check name trigger report)
  (let ([output (run-child trigger)])
    (test-assert (string-append name " report") (contains? output report))
    (test-assert (string-append name " collects")
      (let ([n (digits-after output "collections=")])
        (and n (> n 0))))))

(check "fixed" "FixedHeapSize:64M"
       "trigger=FixedHeapSize(67108864) [MMTK_GC_TRIGGER=")
(check "dynamic" "DynamicHeapSize:32M,128M" "trigger=DynamicHeapSize(")
(check "unset" #f "trigger=Delegated [auto")

(test-end "gc trigger env")
