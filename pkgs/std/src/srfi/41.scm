;;; SRFI 41: Streams.
;;;
;;; A stream is a promise holding either the null marker or a pair of a head and a stream. Forcing
;;; a stream collapses delay layers and memoizes, so each element is computed at most once.
;;; `stream-cons` delays its head as well as its tail, so taking the tail never evaluates the head.
;;;
;;; Deviations from the specification:
;;; - define-stream matches proper formals only, not dotted (name . formal) patterns.
;;; - stream-let binds its tag with letrec and calls it, rather than applying a letrec form.
;;; - stream-match is a simple recursive matcher with no fenders; it evaluates its input once.
;;; - `_` is not exported; macro hygiene covers it.
(define-library (srfi 41)
  (import (scheme base) (scheme lazy))
  (export stream-null stream-cons stream? stream-null? stream-pair?
          stream-car stream-cdr stream-delay stream-lambda stream-lazy
          define-stream
          stream list->stream port->stream stream->list
          stream-append stream-concat stream-constant stream-drop
          stream-drop-while stream-filter stream-fold stream-for-each
          stream-from stream-iterate stream-length stream-let stream-map
          stream-match stream-range stream-ref stream-reverse stream-scan
          stream-take stream-take-while stream-unfold stream-unfolds
          stream-zip stream-of)
  (begin
    ;; -- primitive streams (after the SRFI-41 reference) -------------------
    (define-record-type <stream>
      (%wrap-stream cell)
      stream?
      (cell %stream-cell))

    (define-syntax stream-lazy
      (syntax-rules ()
        ((_ expr) (%wrap-stream (cons 'lazy (lambda () expr))))))

    (define (%stream-eager value)
      (%wrap-stream (cons 'eager value)))

    (define-syntax stream-delay
      (syntax-rules ()
        ((_ expr) (stream-lazy (%stream-eager expr)))))

    (define (%stream-force s)
      (let ((content (%stream-cell s)))
        (cond ((eqv? (car content) 'eager)
               (cdr content))
              (else
               (let ((s* ((cdr content))))
                 (if (not (eqv? (car (%stream-cell s)) 'eager))
                     (let ((c* (%stream-cell s*)))
                       (set-car! content (car c*))
                       (set-cdr! content (cdr c*))
                       (set-car! c* (car content))
                       (set-cdr! c* (cdr content))))
                 (%stream-force s))))))

    (define stream-null (stream-delay (cons 'stream 'null)))

    (define-record-type <stream-pare>
      (%make-stream-pare kar kdr)
      stream-pare?
      (kar %stream-kar)
      (kdr %stream-kdr))

    (define (stream-null? obj)
      (and (stream? obj)
           (eqv? (%stream-force obj) (%stream-force stream-null))))

    (define (stream-pair? obj)
      (and (stream? obj) (stream-pare? (%stream-force obj))))

    (define-syntax stream-cons
      (syntax-rules ()
        ((_ obj strm)
         (%stream-eager
          (%make-stream-pare (stream-delay obj) (stream-lazy strm))))))

    (define (stream-car s)
      (if (not (stream? s))
          (error "stream-car: non-stream argument" s)
          (let ((v (%stream-force s)))
            (if (stream-pare? v)
                (%stream-force (%stream-kar v))
                (error "stream-car: null stream")))))

    (define (stream-cdr s)
      (if (not (stream? s))
          (error "stream-cdr: non-stream argument" s)
          (let ((v (%stream-force s)))
            (if (stream-pare? v)
                (%stream-kdr v)
                (error "stream-cdr: null stream")))))

    (define-syntax stream-lambda
      (syntax-rules ()
        ((_ formals b1 b2 ...)
         (lambda formals (stream-lazy (begin b1 b2 ...))))))

    (define-syntax define-stream
      (syntax-rules ()
        ((_ (name formal ...) b1 b2 ...)
         (define name (stream-lambda (formal ...) b1 b2 ...)))
        ((_ name b1 b2 ...)
         (define name (stream-lazy (begin b1 b2 ...))))))

    ;; -- derived streams ---------------------------------------------------
    (define (%any pred? lst)
      (and (pair? lst) (or (pred? (car lst)) (%any pred? (cdr lst)))))

    ;; NOTE: `error' in a syntax-rules template silently miscompiles here,
    ;; so template-raised errors go through this procedure instead.
    (define (%stream-error who v)
      (error who v))

    (define (list->stream objs)
      (define build (stream-lambda (objs)
                      (if (null? objs)
                          stream-null
                          (stream-cons (car objs)
                                       (build (cdr objs))))))
      (if (not (list? objs))
          (error "list->stream: non-list argument" objs)
          (build objs)))

    (define (port->stream . args)
      (let ((port (if (pair? args) (car args) (current-input-port))))
        (if (not (input-port? port))
            (error "port->stream: non-input-port argument" port)
            (stream-lazy
             (let ((c (read-char port)))
               (if (eof-object? c)
                   stream-null
                   (stream-cons c (port->stream port))))))))

    (define-syntax stream
      (syntax-rules ()
        ((_) stream-null)
        ((_ x y ...) (stream-cons x (stream y ...)))))

    (define (stream->list . args)
      (let ((n (if (= (length args) 1) #f (car args)))
            (s (if (= (length args) 1) (car args) (cadr args))))
        (cond ((not (stream? s))
               (error "stream->list: non-stream argument" s))
              ((and n (not (integer? n)))
               (error "stream->list: non-integer count" n))
              ((and n (negative? n))
               (error "stream->list: negative count" n))
              (else
               (let loop ((n (if n n -1)) (s s))
                 (if (or (zero? n) (stream-null? s))
                     '()
                     (cons (stream-car s) (loop (- n 1) (stream-cdr s)))))))))

    (define (stream-append . strms)
      (define append-loop
        (stream-lambda (ss)
          (cond ((null? (cdr ss)) (car ss))
                ((stream-null? (car ss)) (append-loop (cdr ss)))
                (else (stream-cons (stream-car (car ss))
                                   (append-loop
                                    (cons (stream-cdr (car ss))
                                          (cdr ss))))))))
      (cond ((null? strms) stream-null)
            ((%any (lambda (x) (not (stream? x))) strms)
             (error "stream-append: non-stream argument"))
            (else (append-loop strms))))

    (define (stream-concat ss)
      (define concat-loop
        (stream-lambda (ss)
          (cond ((stream-null? ss) stream-null)
                ((not (stream? (stream-car ss)))
                 (error "stream-concat: non-stream object in input stream"))
                ((stream-null? (stream-car ss))
                 (concat-loop (stream-cdr ss)))
                (else (stream-cons (stream-car (stream-car ss))
                                   (concat-loop
                                    (stream-cons (stream-cdr (stream-car ss))
                                                 (stream-cdr ss))))))))
      (if (not (stream? ss))
          (error "stream-concat: non-stream argument" ss)
          (concat-loop ss)))

    (define stream-constant
      (stream-lambda objs
        (cond ((null? objs) stream-null)
              ((null? (cdr objs))
               (stream-cons (car objs) (stream-constant (car objs))))
              (else (stream-cons (car objs)
                                 (apply stream-constant
                                        (append (cdr objs)
                                                (list (car objs)))))))))

    (define (stream-drop n s)
      (define drop-loop
        (stream-lambda (n s)
          (if (or (zero? n) (stream-null? s))
              s
              (drop-loop (- n 1) (stream-cdr s)))))
      (cond ((not (integer? n))
             (error "stream-drop: non-integer argument" n))
            ((negative? n)
             (error "stream-drop: negative argument" n))
            ((not (stream? s))
             (error "stream-drop: non-stream argument" s))
            (else (drop-loop n s))))

    (define (stream-drop-while pred? s)
      (define drop-loop
        (stream-lambda (s)
          (if (and (stream-pair? s) (pred? (stream-car s)))
              (drop-loop (stream-cdr s))
              s)))
      (cond ((not (procedure? pred?))
             (error "stream-drop-while: non-procedural argument" pred?))
            ((not (stream? s))
             (error "stream-drop-while: non-stream argument" s))
            (else (drop-loop s))))

    (define (stream-filter pred? s)
      (define filter-loop
        (stream-lambda (s)
          (cond ((stream-null? s) stream-null)
                ((pred? (stream-car s))
                 (stream-cons (stream-car s)
                              (filter-loop (stream-cdr s))))
                (else (filter-loop (stream-cdr s))))))
      (cond ((not (procedure? pred?))
             (error "stream-filter: non-procedural argument" pred?))
            ((not (stream? s))
             (error "stream-filter: non-stream argument" s))
            (else (filter-loop s))))

    (define (stream-fold proc base s)
      (cond ((not (procedure? proc))
             (error "stream-fold: non-procedural argument" proc))
            ((not (stream? s))
             (error "stream-fold: non-stream argument" s))
            (else (let loop ((base base) (s s))
                    (if (stream-null? s)
                        base
                        (loop (proc base (stream-car s))
                              (stream-cdr s)))))))

    (define (stream-for-each proc . strms)
      (define (for-each-loop ss)
        (if (not (%any stream-null? ss))
            (begin (apply proc (map stream-car ss))
                   (for-each-loop (map stream-cdr ss)))))
      (cond ((not (procedure? proc))
             (error "stream-for-each: non-procedural argument" proc))
            ((null? strms)
             (error "stream-for-each: no stream arguments"))
            ((%any (lambda (x) (not (stream? x))) strms)
             (error "stream-for-each: non-stream argument"))
            (else (for-each-loop strms))))

    (define (stream-from first . step)
      (define from-loop
        (stream-lambda (first delta)
          (stream-cons first (from-loop (+ first delta) delta))))
      (let ((delta (if (null? step) 1 (car step))))
        (cond ((not (number? first))
               (error "stream-from: non-numeric starting number" first))
              ((not (number? delta))
               (error "stream-from: non-numeric step size" delta))
              (else (from-loop first delta)))))

    (define (stream-iterate proc base)
      (define iter-loop
        (stream-lambda (base)
          (stream-cons base (iter-loop (proc base)))))
      (if (not (procedure? proc))
          (error "stream-iterate: non-procedural argument" proc)
          (iter-loop base)))

    (define (stream-length s)
      (if (not (stream? s))
          (error "stream-length: non-stream argument" s)
          (let loop ((len 0) (s s))
            (if (stream-null? s)
                len
                (loop (+ len 1) (stream-cdr s))))))

    (define-syntax stream-let
      (syntax-rules ()
        ((_ tag ((var expr) ...) b1 b2 ...)
         (letrec ((tag (stream-lambda (var ...) b1 b2 ...)))
           (tag expr ...)))))

    (define (stream-map proc . strms)
      (define map-loop
        (stream-lambda (ss)
          (if (%any stream-null? ss)
              stream-null
              (stream-cons (apply proc (map stream-car ss))
                           (map-loop (map stream-cdr ss))))))
      (cond ((not (procedure? proc))
             (error "stream-map: non-procedural argument" proc))
            ((null? strms)
             (error "stream-map: no stream arguments"))
            ((%any (lambda (x) (not (stream? x))) strms)
             (error "stream-map: non-stream argument"))
            (else (map-loop strms))))

    (define-syntax %stream-match-next
      (syntax-rules (_ else)
        ((_ v)
         (%stream-error "stream-match: pattern failure" v))
        ((_ v (else expr ...))
         (begin expr ...))
        ((_ v (() expr ...) clause ...)
         (if (stream-null? v)
             (begin expr ...)
             (%stream-match-next v clause ...)))
        ((_ v (_ expr ...) clause ...)
         (begin expr ...))
        ((_ v ((a . d) expr ...) clause ...)
         (if (stream-pair? v)
             (let ((a (stream-car v)) (d (stream-cdr v)))
               expr ...)
             (%stream-match-next v clause ...)))
        ((_ v (name expr ...) clause ...)
         (if (or (stream-pair? v) (stream-null? v))
             (let ((name v))
               expr ...)
             (%stream-match-next v clause ...)))))

    (define-syntax stream-match
      (syntax-rules ()
        ((_ s clause ...)
         (let ((v s))
           (if (stream? v)
               (%stream-match-next v clause ...)
               (%stream-error "stream-match: non-stream argument" v))))))

    (define (stream-range first past . step)
      (define range-loop
        (stream-lambda (first past delta lt?)
          (if (lt? first past)
              (stream-cons first
                           (range-loop (+ first delta) past delta lt?))
              stream-null)))
      (cond ((not (number? first))
             (error "stream-range: non-numeric starting number" first))
            ((not (number? past))
             (error "stream-range: non-numeric ending number" past))
            (else
             (let ((delta (cond ((pair? step) (car step))
                                ((< first past) 1)
                                (else -1))))
               (if (not (number? delta))
                   (error "stream-range: non-numeric step size" delta)
                   (range-loop first past delta (if (< 0 delta) < >)))))))

    (define (stream-ref s n)
      (cond ((not (stream? s))
             (error "stream-ref: non-stream argument" s))
            ((not (integer? n))
             (error "stream-ref: non-integer argument" n))
            ((negative? n)
             (error "stream-ref: negative argument" n))
            (else (let loop ((s s) (n n))
                    (cond ((stream-null? s)
                           (error "stream-ref: beyond end of stream"))
                          ((zero? n) (stream-car s))
                          (else (loop (stream-cdr s) (- n 1))))))))

    (define (stream-reverse s)
      (define rev-loop
        (stream-lambda (s rev)
          (if (stream-null? s)
              rev
              (rev-loop (stream-cdr s)
                        (stream-cons (stream-car s) rev)))))
      (if (not (stream? s))
          (error "stream-reverse: non-stream argument" s)
          (rev-loop s stream-null)))

    (define (stream-scan proc base s)
      (define scan-loop
        (stream-lambda (base s)
          (if (stream-null? s)
              (stream-cons base stream-null)
              (stream-cons base
                           (scan-loop (proc base (stream-car s))
                                      (stream-cdr s))))))
      (cond ((not (procedure? proc))
             (error "stream-scan: non-procedural argument" proc))
            ((not (stream? s))
             (error "stream-scan: non-stream argument" s))
            (else (scan-loop base s))))

    (define (stream-take n s)
      (define take-loop
        (stream-lambda (n s)
          (if (or (stream-null? s) (zero? n))
              stream-null
              (stream-cons (stream-car s)
                           (take-loop (- n 1) (stream-cdr s))))))
      (cond ((not (stream? s))
             (error "stream-take: non-stream argument" s))
            ((not (integer? n))
             (error "stream-take: non-integer argument" n))
            ((negative? n)
             (error "stream-take: negative argument" n))
            (else (take-loop n s))))

    (define (stream-take-while pred? s)
      (define take-loop
        (stream-lambda (s)
          (cond ((stream-null? s) stream-null)
                ((pred? (stream-car s))
                 (stream-cons (stream-car s)
                              (take-loop (stream-cdr s))))
                (else stream-null))))
      (cond ((not (stream? s))
             (error "stream-take-while: non-stream argument" s))
            ((not (procedure? pred?))
             (error "stream-take-while: non-procedural argument" pred?))
            (else (take-loop s))))

    (define (stream-unfold mapper pred? gen base)
      (define unfold-loop
        (stream-lambda (base)
          (if (pred? base)
              (stream-cons (mapper base)
                           (unfold-loop (gen base)))
              stream-null)))
      (cond ((not (procedure? mapper))
             (error "stream-unfold: non-procedural mapper" mapper))
            ((not (procedure? pred?))
             (error "stream-unfold: non-procedural pred?" pred?))
            ((not (procedure? gen))
             (error "stream-unfold: non-procedural generator" gen))
            (else (unfold-loop base))))

    (define (stream-unfolds gen seed)
      (define (num-values g s)
        (call-with-values
         (lambda () (g s))
         (lambda vs (- (length vs) 1))))
      (define unfold-results
        (stream-lambda (g s)
          (call-with-values
           (lambda () (g s))
           (lambda (next . results)
             (stream-cons results (unfold-results g next))))))
      (define result-output
        (stream-lambda (rs i)
          (let ((result (list-ref (stream-car rs) (- i 1))))
            (cond ((pair? result)
                   (stream-cons (car result)
                                (result-output (stream-cdr rs) i)))
                  ((not result)
                   (result-output (stream-cdr rs) i))
                  ((null? result) stream-null)
                  (else (error "stream-unfolds: invalid result"))))))
      (define (outputs rs)
        (let loop ((i (num-values gen seed)) (outs '()))
          (if (zero? i)
              (apply values outs)
              (loop (- i 1) (cons (result-output rs i) outs)))))
      (if (not (procedure? gen))
          (error "stream-unfolds: non-procedural argument" gen)
          (outputs (unfold-results gen seed))))

    (define (stream-zip . strms)
      (define zip-loop
        (stream-lambda (ss)
          (if (%any stream-null? ss)
              stream-null
              (stream-cons (map stream-car ss)
                           (zip-loop (map stream-cdr ss))))))
      (cond ((null? strms)
             (error "stream-zip: no stream arguments"))
            ((%any (lambda (x) (not (stream? x))) strms)
             (error "stream-zip: non-stream argument"))
            (else (zip-loop strms))))

    (define-syntax stream-of
      (syntax-rules ()
        ((_ expr rest ...)
         (%stream-of-aux expr stream-null rest ...))))

    (define-syntax %stream-of-aux
      (syntax-rules (in is)
        ((_ expr base)
         (stream-cons expr base))
        ((_ expr base (var in strm) rest ...)
         (stream-let loop ((s strm))
           (if (stream-null? s)
               base
               (let ((var (stream-car s)))
                 (%stream-of-aux expr (loop (stream-cdr s)) rest ...)))))
        ((_ expr base (var is exp) rest ...)
         (let ((var exp)) (%stream-of-aux expr base rest ...)))
        ((_ expr base pred? rest ...)
         (if pred? (%stream-of-aux expr base rest ...) base))))))
