;;; SRFI 49: Indentation-sensitive syntax. `indented-read' consumes a port and returns the list of
;;; its top-level forms. Deeper-indented lines are appended to a line's datums; `group' lists them.
;;; Deviations: written from a summary of the SRFI, so corner cases may differ. Indentation counts
;;; whitespace characters (mixed tabs are not checked), strings and block comments cannot span
;;; lines, and it is a procedure over a port because Capy's reader has no read tables.
(library (srfi 49)
  (export indented-read)
  (import (rnrs))

  ;; Number of leading white space characters, or #f if the line is blank or a comment.
  (define (%line-indent s)
    (let loop ([i 0])
      (cond ((= i (string-length s)) #f)
            ((char-whitespace? (string-ref s i)) (loop (+ i 1)))
            ((char=? (string-ref s i) #\;) #f)
            (else i))))

  (define (%line-datums s)
    (let ([p (open-string-input-port s)])
      (let loop ([acc '()])
        (let ([d (get-datum p)])
          (if (eof-object? d)
              (reverse acc)
              (loop (cons d acc)))))))

  ;; All the lines of PORT as (indent . datums), skipping blank and comment lines.
  (define (%read-lines port)
    (let loop ([acc '()])
      (let ([line (get-line port)])
        (cond ((eof-object? line) (reverse acc))
              ((%line-indent line)
               => (lambda (ind)
                    (loop (cons (cons ind (%line-datums line)) acc))))
              (else (loop acc))))))

  ;; The forms of a block of lines at the same level (the first line sets the level).
  (define (%forms lines)
    (if (null? lines)
        '()
        (let* ([ind (caar lines)]
               [items (cdar lines)])
          (let-values ([(body rest) (%split-deeper (cdr lines) ind)])
            (cons (%make-form items (%forms body))
                  (%forms rest))))))

  (define (%split-deeper lines ind)
    (let loop ([ls lines] [body '()])
      (if (and (pair? ls) (> (caar ls) ind))
          (loop (cdr ls) (cons (car ls) body))
          (values (reverse body) ls))))

  (define (%make-form items body)
    (cond ((and (equal? items '(group)) (pair? body)) body)
          ((equal? items '(group)) '())
          ((null? body) (if (null? (cdr items)) (car items) items))
          (else (append items body))))

  (define (indented-read . maybe-port)
    (let ([port (if (pair? maybe-port) (car maybe-port) (current-input-port))])
      (%forms (%read-lines port))))
)
