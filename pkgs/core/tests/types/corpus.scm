;; The corpus: the programs of _corpus/ say on each line which diagnostic
;; the compiler reports there: those of the declarations themselves and those of the checker.
(import (scheme base)
  (scheme file)
  (only (scheme cxr) caddr cadddr)
  (srfi 64)
  (only (rnrs) list-sort filter)
  (only (capy) directory-list)
  (only (rnrs io ports) get-string-all)
  (core analysis)
  (core diagnostics))

(test-begin "types corpus")

(define corpus-directory "tests/types/_corpus")

(define (read-file path)
  (call-with-input-file path get-string-all))

(define (split-lines text)
  (let loop ([chars (string->list text)] [line '()] [lines '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse line)) lines))]
      [(char=? (car chars) #\newline)
        (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
      [else (loop (cdr chars) (cons (car chars) line) lines)])))

(define (string-prefix? prefix s)
  (and (<= (string-length prefix) (string-length s))
    (string=? prefix (substring s 0 (string-length prefix)))))

(define (string-suffix? suffix s)
  (and (<= (string-length suffix) (string-length s))
    (string=? suffix (substring s (- (string-length s) (string-length suffix)) (string-length s)))))

(define (string-contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) #f]
        [(string=? part (substring s i (+ i m))) #t]
        [else (loop (+ i 1))]))))

(define (trim s)
  (let loop ([start 0])
    (cond
      [(= start (string-length s)) ""]
      [(char=? (string-ref s start) #\space) (loop (+ start 1))]
      [else (substring s start (string-length s))])))

(define (comment-of line)
  (let loop ([i 0])
    (cond
      [(>= (+ i 1) (string-length line)) #f]
      [(and (char=? (string-ref line i) #\;) (char=? (string-ref line (+ i 1)) #\;))
        (substring line (+ i 2) (string-length line))]
      [else (loop (+ i 1))])))

(define (code-line? line)
  (let loop ([i 0])
    (cond
      [(= i (string-length line)) #f]
      [(char=? (string-ref line i) #\space) (loop (+ i 1))]
      [else (not (char=? (string-ref line i) #\;))])))

(define (join words)
  (let loop ([words (cdr words)] [out (car words)])
    (if (null? words) out (loop (cdr words) (string-append out " " (car words))))))

(define (words s)
  (let loop ([chars (string->list s)] [word '()] [out '()])
    (define (flush) (if (null? word) out (cons (list->string (reverse word)) out)))
    (cond
      [(null? chars) (reverse (flush))]
      [(char=? (car chars) #\space) (loop (cdr chars) '() (flush))]
      [else (loop (cdr chars) (cons (car chars) word) out)])))

;; The expectations of a program as (line severity code text), `ok` for the lines that report
;; nothing, and its mode.
(define (parse-expectation text)
  (cond
    [(string=? text "ok") (list 'ok #f #f)]
    [(string-prefix? "error: " text)
      (let ([w (words (substring text 7 (string-length text)))])
        (list 'error (car w) (and (pair? (cdr w)) (join (cdr w)))))]
    [(string-prefix? "warning: " text)
      (let ([w (words (substring text 9 (string-length text)))])
        (list 'warning (car w) (and (pair? (cdr w)) (join (cdr w)))))]
    [else #f]))

(define (collect lines)
  (let loop ([lines lines] [number 1] [previous #f] [forward '()] [found '()] [mode 'check])
    (if (null? lines)
      (values (reverse found) mode)
      (let* ([line (car lines)]
             [comment (comment-of line)]
             [text (and comment (trim comment))]
             [code? (code-line? line)]
             [found (if code?
                      (append (map (lambda (e) (cons number e)) forward) found)
                      found)]
             [forward (if code? '() forward)])
        (cond
          [(and text (string-prefix? "types: " text))
            (loop (cdr lines) (+ number 1) previous forward found
              (string->symbol (trim (substring text 7 (string-length text)))))]
          [(and text (string-prefix? "^" text))
            (let ([e (parse-expectation (trim (substring text 1 (string-length text))))])
              (loop (cdr lines) (+ number 1) previous forward
                (if (and e previous) (cons (cons previous e) found) found) mode))]
          [(and text (string-prefix? "<" text))
            (let ([e (parse-expectation (trim (substring text 1 (string-length text))))])
              (loop (cdr lines) (+ number 1) previous (if e (cons e forward) forward) found mode))]
          [(and text code? (parse-expectation text))
            => (lambda (e)
                (loop (cdr lines) (+ number 1) number forward (cons (cons number e) found) mode))]
          [else (loop (cdr lines) (+ number 1) (if code? number previous) forward found mode)])))))

(define (diagnostic-line d)
  (let ([span (diagnostic-primary d)])
    (and span (span-line span))))

(define (describe-diagnostic d)
  (list (diagnostic-line d) (symbol->string (diagnostic-code d)) (diagnostic-message d)))

(define (check-file name)
  (let*-values ([(text) (read-file (string-append corpus-directory "/" name))]
                [(expected mode) (collect (split-lines text))])
    (let* ([analysis (expand-for-analysis name text)]
           [diagnostics (analysis-diagnostics analysis)]
           [problems '()]
           [matched '()])
      (define (problem! . items) (set! problems (cons items problems)))
      (for-each
        (lambda (entry)
          (let* ([line (car entry)] [severity (cadr entry)] [code (caddr entry)] [text (cadddr entry)]
                 [here (filter (lambda (d) (eqv? (diagnostic-line d) line)) diagnostics)])
            (cond
              [(eq? severity 'ok)
                (for-each (lambda (d) (problem! 'unexpected (describe-diagnostic d))) here)
                (set! matched (append here matched))]
              [else
                (let ([hits (filter (lambda (d)
                                      (and (string=? (symbol->string (diagnostic-code d)) code)
                                        (eq? (diagnostic-severity d) severity)))
                              here)])
                  (cond
                    [(null? hits) (problem! 'missing line code (map describe-diagnostic here))]
                    [(pair? (cdr hits)) (problem! 'more-than-one line code)]
                    [(and text (not (string-contains? (diagnostic-message (car hits)) text)))
                      (problem! 'message line text (diagnostic-message (car hits)))])
                  (set! matched (append hits matched)))])))
        expected)
      (for-each
        (lambda (d) (unless (memq d matched) (problem! 'unexpected (describe-diagnostic d))))
        diagnostics)
      (test-equal (string-append name " (" (symbol->string mode) ")") '() (reverse problems)))))

(for-each check-file
  (list-sort string<?
    (filter (lambda (f) (string-suffix? ".scm" f)) (directory-list corpus-directory))))

(test-end "types corpus")
