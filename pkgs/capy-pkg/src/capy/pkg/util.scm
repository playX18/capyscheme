;;; Small helpers shared by the package manager.
(library (capy pkg util)
  (export unique-suffix
    write-file-atomically!
    directory?
    walk-files
    string-suffix?
    string-join
    string-trim-left
    string-trim
    split-lines
    written
    read-datums)
  (import (rnrs)
    (only (capy) file-exists? file-directory? directory-list rename-file microsecond random string-split)
    (capy path))

  (define (unique-suffix)
    (string-append (number->string (microsecond)) "-" (number->string (random 1000000000))))

    ;; Writes through a temporary file and a rename: readers never see a partial file, and PATH
    ;; is untouched on failure.
  (define (write-file-atomically! path writer)
    (let ([tmp (string-append path ".tmp-" (unique-suffix))])
      (guard (e [#t
                 (when (file-exists? tmp) (guard (e2 [#t #f]) (delete-file tmp)))
                 (raise e)])
        (call-with-output-file tmp writer)
        (rename-file tmp path))))

  (define (directory? path) (and (file-exists? path) (file-directory? path)))

    ;; Files below ROOT, relative to it, depth first in name order. SKIP? takes an entry name,
    ;; DESCEND? a path.
  (define (walk-files root skip? descend?)
    (let walk ([rel ""])
      (apply append
        (map (lambda (name)
              (if (skip? name)
                '()
                (let ([r (if (string=? rel "") name (path-join rel name))])
                  (if (descend? (path-join root r)) (walk r) (list r)))))
          (list-sort string<? (directory-list (if (string=? rel "") root (path-join root rel))))))))

  (define (string-suffix? s suffix)
    (let ([n (string-length s)] [m (string-length suffix)])
      (and (>= n m) (string=? (substring s (- n m) n) suffix))))

  (define (string-join strings separator)
    (if (null? strings)
      ""
      (fold-left (lambda (out s) (string-append out separator s)) (car strings) (cdr strings))))

  (define (string-trim-left s)
    (let loop ([i 0])
      (if (and (< i (string-length s)) (char-whitespace? (string-ref s i)))
        (loop (+ i 1))
        (substring s i (string-length s)))))

  (define (string-trim s)
    (let loop ([end (string-length s)])
      (if (and (> end 0) (char-whitespace? (string-ref s (- end 1))))
        (loop (- end 1))
        (string-trim-left (substring s 0 end)))))

    ;; A final newline ends the last line; it does not start an empty one.
  (define (split-lines text)
    (let ([reversed (reverse (string-split text #\newline))])
      (reverse (if (string=? (car reversed) "") (cdr reversed) reversed))))

  (define (written datum)
    (call-with-string-output-port (lambda (port) (write datum port))))

  (define (read-datums path)
    (call-with-input-file path
      (lambda (port)
        (let loop ([out '()])
          (let ([x (read port)])
            (if (eof-object? x) (reverse out) (loop (cons x out)))))))))
