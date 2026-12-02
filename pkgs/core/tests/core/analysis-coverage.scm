;; The coverage check: every identifier token of the source is a binding or reference of the
;; record, or lies in a region consumed as data. Tokens are the symbols the reader read.
;; Known gaps: `after-open` (a token right after an opening bracket) may only shrink; `other`
;; and tokens with two events must be zero. The sample of pkgs/std is reported, not asserted.
(import (scheme base)
  (scheme write)
  (scheme file)
  (only (scheme cxr) caddr)
  (srfi 64)
  (only (rnrs io ports) get-string-all)
  (only (capy) read-syntax syntax? syntax-expression syntax-sourcev)
  (core analysis))

(test-begin "analysis coverage")

(define (start span) (vector-ref span 5))
(define (end span) (vector-ref span 6))

;; The identifier tokens of TEXT as spans.
(define (tokens text)
  (define port (open-input-string text))
  (define out '())
  (define (walk x)
    (cond
      [(syntax? x)
        (let ([e (syntax-expression x)])
          (cond
            [(symbol? e) (set! out (cons (syntax-sourcev x) out))]
            [else (walk e)]))]
      [(pair? x) (walk (car x)) (walk (cdr x))]
      [(vector? x) (for-each walk (vector->list x))]))
  (let loop ()
    (let ([form (read-syntax port)])
      (unless (eof-object? form) (walk form) (loop))))
  (reverse out))

;; How many events of the record each token has: non-introduced bindings and references,
;; introduced ones, and regions it lies in.
(define (account text)
  (define bytes (string->utf8 text))
  (define record (analysis-record (expand-for-analysis "fixture.scm" text)))
  (define (in-file? span) (and span (start span) (equal? (vector-ref span 0) "fixture.scm")))
  (define own '())
  (define introduced '())
  (for-each
    (lambda (b)
      (when (in-file? (binding-binder b))
        (if (binding-introduced? b)
          (set! introduced (cons (start (binding-binder b)) introduced))
          (set! own (cons (start (binding-binder b)) own)))))
    (vector->list (expansion-record-bindings record)))
  (for-each
    (lambda (r)
      (when (in-file? (reference-span r))
        (if (reference-introduced? r)
          (set! introduced (cons (start (reference-span r)) introduced))
          (set! own (cons (start (reference-span r)) own)))))
    (vector->list (expansion-record-references record)))
  (define regions
    (map (lambda (r) (region-span r))
      (filter (lambda (r) (in-file? (region-span r))) (vector->list (expansion-record-regions record)))))
  (define (count x items) (length (filter (lambda (i) (= i x)) items)))
  (define (in-region? span)
    (exists-in regions (lambda (r) (and (<= (start r) (start span)) (<= (end span) (end r))))))
  (define (kind span)
    (let ([n (start span)])
      (if (and (> n 0) (memv (bytevector-u8-ref bytes (- n 1)) '(40 91))) 'after-open 'other)))
  ;; (accounted-count after-open-count other-count duplicated-count other-tokens)
  (let loop ([tokens (tokens text)] [accounted 0] [gaps '()] [duplicated 0])
    (cond
      [(null? tokens) (list accounted (reverse gaps) duplicated)]
      [else
        (let* ([span (car tokens)] [n (count (start span) own)])
          (cond
            [(> n 1) (loop (cdr tokens) accounted gaps (+ duplicated 1))]
            [(or (= n 1) (in-region? span) (> (count (start span) introduced) 0))
              (loop (cdr tokens) (+ accounted 1) gaps duplicated)]
            [else (loop (cdr tokens) accounted (cons (cons (kind span) span) gaps) duplicated)]))])))

(define (exists-in items pred)
  (and (pair? items) (or (pred (car items)) (exists-in (cdr items) pred))))

(define (filter pred items)
  (cond [(null? items) '()]
        [(pred (car items)) (cons (car items) (filter pred (cdr items)))]
        [else (filter pred (cdr items))]))

(define (gap-count gaps kind) (length (filter (lambda (g) (eq? (car g) kind)) gaps)))

(define fixtures
  ;; text, the most `after-open` gaps it may have: the `_` of a pattern
  '(("(define (f a) (g a))\n(define (g b) b)" 0)
    ("(define (f if) (if 1 2))" 0)
    ("(define (g) (let ((define 1)) define))" 0)
    ("(define x 1)\n(define (f y) (set! x y) (set! y 2))" 0)
    ("(define (k) (car undefined-thing))" 0)
    ("(define (m n) (define a 1) (let lp ((i 0)) (if (< i n) (lp (+ i a)) i)))" 0)
    ("(define (r) (letrec ((ev? (lambda (n) (od? n))) (od? (lambda (n) (ev? n)))) ev?))" 0)
    ("(define (e) '(a b) (quote c))" 0)
    ("(define (f x) (cond ((= x 1) 1) (else 2)))" 0)
    ("(define-syntax lit (syntax-rules (to) ((_ a to b) (list a b))))\n(define x (lit 1 to 2))" 1)
    ("(define-syntax swap! (syntax-rules () ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))\n(define (f x y) (swap! x y))" 1)
    ("(define (g) (define-syntax k (syntax-rules () ((_) 1))) (let-syntax ((m (syntax-rules () ((_) 2)))) (letrec-syntax ((n (syntax-rules () ((_) (m))))) (+ (k) (n)))))" 3)))

(for-each
  (lambda (fixture)
    (let ([result (account (car fixture))])
      (test-equal (string-append "no token has two events: " (car fixture)) 0 (caddr result))
      (test-equal (string-append "no unexplained token: " (car fixture)) 0
        (gap-count (cadr result) 'other))
      (test-assert (string-append "gaps only shrink: " (car fixture))
        (<= (gap-count (cadr result) 'after-open) (cadr fixture)))))
  fixtures)

(define (read-file path)
  (call-with-port (open-input-file path) get-string-all))

(define sample '("../std/src/capy/deque.scm" "../std/src/capy/binary-heap.scm" "../std/src/capy/generator.scm" "../std/src/capy/graph.scm" "../std/src/srfi/1.scm"))

(for-each
  (lambda (path)
    (let ([result (account (read-file path))])
      (display (string-append path ": " (number->string (car result)) " tokens accounted, "
                 (number->string (gap-count (cadr result) 'after-open)) " after-open and "
                 (number->string (gap-count (cadr result) 'other)) " other unaccounted, "
                 (number->string (caddr result)) " with two events\n"))))
  sample)

(test-end "analysis coverage")
