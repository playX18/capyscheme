;;; SRFI 118: Simple adjustable-size strings.
;;;
;;; Capy strings have a fixed size, so a variable-size string is a separate record type that
;;; holds a vector of characters and a length. `make-string` returns one of these. The record is
;;; disjoint from R7RS strings, so the standard string procedures do not accept it; use
;;; `adjustable-string->string` to get a fixed-size copy. Each update rebuilds the vector, so
;;; appending n characters one at a time costs O(n^2) overall.
;;;
;;; Deviations from the specification:
;;; - `make-string` is the only constructor. `string-copy` and the other string constructors still
;;;   return fixed-size strings.
;;; - R7RS string procedures (`string-length`, `string-ref`, `string=?`, ...) do not accept
;;;   variable-size strings.
;;; - `string-append!` and `string-replace!` also accept variable-size strings as sources.
;;; - `adjustable-string?` and `adjustable-string->string` are extensions.
(library (srfi 118)
  (export make-string string-append! string-replace!
          adjustable-string? adjustable-string->string)
  (import (except (rnrs) make-string))

  (define-record-type (adjstr make-adjstr adjustable-string?)
    (fields (mutable buf adj-buf adj-buf-set!)
            (mutable len adj-len adj-len-set!)))

  (define (make-string k . maybe-char)
    (let ([ch (if (null? maybe-char) #\space (car maybe-char))])
      (make-adjstr (make-vector k ch) k)))

  ;; The first N elements of vector V, as a list.
  (define (buf->list v n)
    (let loop ([i (- n 1)] [acc '()])
      (if (< i 0) acc (loop (- i 1) (cons (vector-ref v i) acc)))))

  ;; Copies the elements of SRC from START (inclusive) to END (exclusive) into DST at AT.
  (define (copy-vector! src start dst at count)
    (let loop ([i 0])
      (when (< i count)
        (vector-set! dst (+ at i) (vector-ref src (+ start i)))
        (loop (+ i 1)))))

  (define (check-adjustable who x)
    (unless (adjustable-string? x)
      (assertion-violation who "not a variable-size string" x)))

  ;; The characters of a value (char, string or variable-size string) as a list.
  (define (value->chars who v)
    (cond [(char? v) (list v)]
          [(string? v) (string->list v)]
          [(adjustable-string? v) (buf->list (adj-buf v) (adj-len v))]
          [else (assertion-violation who "expected a character, string or variable-size string" v)]))

  ;; Replaces the characters from START to END of DST by CHARS (a list).
  (define (replace-range! dst start end chars)
    (let* ([buf (adj-buf dst)]
           [n (adj-len dst)]
           [added (length chars)]
           [new-len (+ (- n (- end start)) added)]
           [nb (make-vector new-len #\space)])
      (copy-vector! buf 0 nb 0 start)
      (let loop ([cs chars] [i start])
        (unless (null? cs)
          (vector-set! nb i (car cs))
          (loop (cdr cs) (+ i 1))))
      (copy-vector! buf end nb (+ start added) (- n end))
      (adj-buf-set! dst nb)
      (adj-len-set! dst new-len)))

  (define (string-append! dst . vals)
    (check-adjustable 'string-append! dst)
    (for-each
      (lambda (v)
        (let ([chars (value->chars 'string-append! v)])
          (replace-range! dst (adj-len dst) (adj-len dst) chars)))
      vals))

  (define string-replace!
    (case-lambda
      [(dst dst-start dst-end src)
       (string-replace!* dst dst-start dst-end src 0 #f)]
      [(dst dst-start dst-end src src-start)
       (string-replace!* dst dst-start dst-end src src-start #f)]
      [(dst dst-start dst-end src src-start src-end)
       (string-replace!* dst dst-start dst-end src src-start src-end)]))

  (define (string-replace!* dst dst-start dst-end src src-start src-end)
    (check-adjustable 'string-replace! dst)
    (let* ([chars (value->chars 'string-replace! src)]
           [src-end (or src-end (length chars))]
           [picked (list-head-range chars src-start src-end)])
      (unless (and (<= 0 dst-start dst-end (adj-len dst)))
        (assertion-violation 'string-replace! "destination range out of bounds" dst-start dst-end))
      (replace-range! dst dst-start dst-end picked)))

  ;; Elements from START (inclusive) to END (exclusive) of LST.
  (define (list-head-range lst start end)
    (let loop ([l (list-tail lst start)] [i start] [acc '()])
      (if (>= i end)
          (reverse acc)
          (loop (cdr l) (+ i 1) (cons (car l) acc)))))

  (define (adjustable-string->string a)
    (check-adjustable 'adjustable-string->string a)
    (list->string (buf->list (adj-buf a) (adj-len a)))))
