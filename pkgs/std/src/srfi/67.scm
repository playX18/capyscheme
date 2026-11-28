;;; SRFI 67: Compare Procedures.
;;;
;;; Three-valued compare procedures (-1, 0, 1), the type compares, list and vector compares,
;;; the default total order, and the if3 and select-compare conditionals. Compare procedures
;;; are plain closures, and the conditionals are macros over the result.
;;; Objects with no natural order (procedures, records, ...) are ordered by the first time
;;; default-compare sees them, which keeps the default order total and deterministic.
;;;
;;; Deviations from the specification:
;;; - Error conditions are raised as (cons (quote srfi-67-error) irritants), not as
;;;   SRFI 34 conditions.

(define-library (srfi 67)
  (export boolean-compare char-compare char-compare-ci
          string-compare string-compare-ci symbol-compare
          integer-compare rational-compare real-compare
          complex-compare number-compare
          vector-compare vector-compare-as-list
          list-compare list-compare-as-vector
          pair-compare pair-compare-car pair-compare-cdr
          default-compare
          compare-by-< compare-by-> compare-by-<= compare-by->=
          compare-by-=/< compare-by-=/>
          =? <? <=? >? >=? not=?
          chain-<? chain-<=? chain->? chain->=? chain-=?
          </<? </<=? <=/<? <=/<=? >/>? >/>=? >=/>? >=/>=?
          pairwise-not=?
          min-compare max-compare kth-largest
          debug-compare
          if3 if=? if<? if>? if<=? if>=? if-not=?
          refine-compare select-compare cond-compare)
  (import (scheme base)
          (scheme case-lambda)
          (scheme cxr))
  (begin

    (define (%fail . args) (raise (cons 'srfi-67-error args)))

    ;; ---- conditionals (macros come first: procedures use them) ----

    (define-syntax if3
      (syntax-rules ()
        ((if3 c less equal greater)
         (let ((t c))
           (cond ((= t -1) less)
                 ((= t 0) equal)
                 ((= t 1) greater)
                 (else (%fail 'if3 'bad-compare-value t)))))))

    (define-syntax if=?
      (syntax-rules ()
        ((if=? c cons) (if=? c cons (if #f #f)))
        ((if=? c cons alt)
         (let ((t c))
           (if (= t 0) cons alt)))))
    (define-syntax if<?
      (syntax-rules ()
        ((if<? c cons) (if<? c cons (if #f #f)))
        ((if<? c cons alt)
         (let ((t c))
           (if (= t -1) cons alt)))))
    (define-syntax if>?
      (syntax-rules ()
        ((if>? c cons) (if>? c cons (if #f #f)))
        ((if>? c cons alt)
         (let ((t c))
           (if (= t 1) cons alt)))))
    (define-syntax if<=?
      (syntax-rules ()
        ((if<=? c cons) (if<=? c cons (if #f #f)))
        ((if<=? c cons alt)
         (let ((t c))
           (if (<= t 0) cons alt)))))
    (define-syntax if>=?
      (syntax-rules ()
        ((if>=? c cons) (if>=? c cons (if #f #f)))
        ((if>=? c cons alt)
         (let ((t c))
           (if (>= t 0) cons alt)))))
    (define-syntax if-not=?
      (syntax-rules ()
        ((if-not=? c cons) (if-not=? c cons (if #f #f)))
        ((if-not=? c cons alt)
         (let ((t c))
           (if (= t 0) alt cons)))))

    (define-syntax refine-compare
      (syntax-rules ()
        ((refine-compare) 0)
        ((refine-compare c1 c2 ...)
         (let ((t c1))
           (if (= t 0) (refine-compare c2 ...) t)))))

    (define-syntax select-compare
      (syntax-rules (else)
        ((select-compare x1 x2) 0)
        ((select-compare x1 x2 (else c1 ...))
         (refine-compare c1 ...))
        ((select-compare x1 x2 (type? c1 ...) clause ...)
         (let ((v1 x1) (v2 x2) (pred type?))
           (let ((t1 (pred v1)) (t2 (pred v2)))
             (cond ((and t1 t2) (refine-compare c1 ...))
                   (t1 -1)
                   (t2 1)
                   (else (select-compare v1 v2 clause ...))))))))

    (define-syntax cond-compare
      (syntax-rules (else)
        ((cond-compare) 0)
        ((cond-compare (else c1 ...)) (refine-compare c1 ...))
        ((cond-compare ((t1 t2) c1 ...) clause ...)
         (let ((b1 t1) (b2 t2))
           (cond ((and b1 b2) (refine-compare c1 ...))
                 (b1 -1)
                 (b2 1)
                 (else (cond-compare clause ...)))))))

    (define (%check-compare who c)
      (if (procedure? c) c (%fail who 'not-a-compare-procedure c)))

    ;; ---- elementary type compares ----

    (define (boolean-compare a b)
      (cond ((eq? a b) 0) (a 1) (else -1)))

    (define (char-compare a b)
      (cond ((char=? a b) 0) ((char<? a b) -1) (else 1)))

    (define (char-compare-ci a b)
      (char-compare (char-foldcase a) (char-foldcase b)))

    (define (%string-compare fold? a b)
      (let ((la (string-length a)) (lb (string-length b)))
        (let loop ((i 0))
          (cond ((and (= i la) (= i lb)) 0)
                ((= i la) -1)
                ((= i lb) 1)
                (else (let ((ca (if fold?
                                    (char-foldcase (string-ref a i))
                                    (string-ref a i)))
                            (cb (if fold?
                                    (char-foldcase (string-ref b i))
                                    (string-ref b i))))
                        (cond ((char=? ca cb) (loop (+ i 1)))
                              ((char<? ca cb) -1)
                              (else 1))))))))

    (define (string-compare a b) (%string-compare #f a b))
    (define (string-compare-ci a b) (%string-compare #t a b))

    (define (symbol-compare a b)
      (string-compare (symbol->string a) (symbol->string b)))

    (define (real-compare a b)
      (cond ((< a b) -1) ((> a b) 1) (else 0)))

    (define (integer-compare a b) (real-compare a b))
    (define (rational-compare a b) (real-compare a b))

    (define (complex-compare a b)
      (refine-compare (real-compare (real-part a) (real-part b))
                      (real-compare (imag-part a) (imag-part b))))

    (define (number-compare a b) (complex-compare a b))

    ;; ---- sequence compares ----

    (define (list-compare . args)
      (apply %seq-compare %list-empty? %list-head %list-tail #f args))

    (define (list-compare-as-vector . args)
      (apply %seq-compare %list-empty? %list-head %list-tail #t args))

    (define (vector-compare . args)
      (apply %seq-compare %vector-empty? %vector-head %vector-tail #t args))

    (define (vector-compare-as-list . args)
      (apply %seq-compare %vector-empty? %vector-head %vector-tail #f args))

    (define (%list-empty? x) (null? x))
    (define (%list-head x) (car x))
    (define (%list-tail x) (cdr x))

    (define (%vector-empty? x) (= (vector-length x) 0))
    (define (%vector-head x) (vector-ref x 0))
    (define (%vector-tail x)
      (let ((len (vector-length x)))
        (if (= len 0)
            (%fail 'vector-compare 'empty-vector x)
            (let ((v (make-vector (- len 1))))
              (do ((i 1 (+ i 1)))
                  ((= i len) v)
                (vector-set! v (- i 1) (vector-ref x i)))))))

    ;; size-first? selects vector-style order (shorter is smaller)
    ;; over list-style order (element-wise, prefix rule).
    (define (%seq-compare empty? head tail size-first? . args)
      (let* ((cmp (if (and (pair? args) (procedure? (car args)))
                      (car args)
                      default-compare))
             (rest (if (and (pair? args) (procedure? (car args)))
                           (cdr args)
                           args)))
        (if (not (or (= (length rest) 2) (= (length rest) 5)))
            (%fail 'sequence-compare 'bad-arity args))
        (let ((x (car rest))
              (y (cadr rest))
              (empty? (if (= (length rest) 5) (caddr rest) empty?))
              (head (if (= (length rest) 5) (cadddr rest) head))
              (tail (if (= (length rest) 5)
                        (car (cddddr rest))
                        tail)))
          (if size-first?
              (let ((lx (%seq-length empty? tail x))
                    (ly (%seq-length empty? tail y)))
                (cond ((< lx ly) -1)
                      ((> lx ly) 1)
                      (else (%seq-elements cmp empty? head tail x y))))
              (%seq-elements cmp empty? head tail x y)))))

    (define (%seq-length empty? tail x)
      (let loop ((x x) (n 0))
        (if (empty? x) n (loop (tail x) (+ n 1)))))

    (define (%seq-elements cmp empty? head tail x y)
      (cond ((empty? x) (if (empty? y) 0 -1))
            ((empty? y) 1)
            (else (let ((c (cmp (head x) (head y))))
                    (if (= c 0)
                        (%seq-elements cmp empty? head tail
                                       (tail x) (tail y))
                        c)))))

    ;; ---- pairs ----

    (define (pair-compare-car compare)
      (%check-compare 'pair-compare-car compare)
      (lambda (x y) (compare (car x) (car y))))

    (define (pair-compare-cdr compare)
      (%check-compare 'pair-compare-cdr compare)
      (lambda (x y) (compare (cdr x) (cdr y))))

    (define pair-compare
      (case-lambda
       ((compare-car compare-cdr p1 p2)
        (refine-compare (compare-car (car p1) (car p2))
                        (compare-cdr (cdr p1) (cdr p2))))
       ((compare x y)
        (%check-compare 'pair-compare compare)
        (cond ((null? x) (if (null? y) 0 -1))
              ((null? y) 1)
              ((and (pair? x) (pair? y))
               (refine-compare (compare (car x) (car y))
                               (compare (cdr x) (cdr y))))
              ((pair? x) -1)
              ((pair? y) 1)
              (else (compare x y))))
       ((x y) (pair-compare default-compare x y))))

    ;; ---- the default total order ----
    ;; null < pair < boolean < char < string < symbol < number
    ;; < vector < other.  Other objects are ordered by first-seen
    ;; serial number (a deterministic total order).
    (define %other-serials '())

    (define (%other-rank obj)
      (let ((found (assq obj %other-serials)))
        (if found
            (cdr found)
            (let ((n (length %other-serials)))
              (set! %other-serials (cons (cons obj n) %other-serials))
              n))))

    (define (%type-rank obj)
      (cond ((null? obj) 0)
            ((pair? obj) 1)
            ((boolean? obj) 2)
            ((char? obj) 3)
            ((string? obj) 4)
            ((symbol? obj) 5)
            ((number? obj) 6)
            ((vector? obj) 7)
            (else 8)))

    (define (default-compare x y)
      (let ((rx (%type-rank x)) (ry (%type-rank y)))
        (cond ((< rx ry) -1)
              ((> rx ry) 1)
              ((= rx 0) 0)
              ((= rx 1) (pair-compare default-compare x y))
              ((= rx 2) (boolean-compare x y))
              ((= rx 3) (char-compare x y))
              ((= rx 4) (string-compare x y))
              ((= rx 5) (symbol-compare x y))
              ((= rx 6) (number-compare x y))
              ((= rx 7) (vector-compare default-compare x y))
              (else (let ((nx (%other-rank x)) (ny (%other-rank y)))
                      (cond ((= nx ny) 0)
                            ((< nx ny) -1)
                            (else 1)))))))

    ;; ---- constructing compare procedures ----

    (define (compare-by-< lt)
      (%check-compare 'compare-by-< lt)
      (lambda (x y)
        (cond ((lt x y) -1) ((lt y x) 1) (else 0))))

    (define (compare-by-> gt)
      (%check-compare 'compare-by-> gt)
      (lambda (x y)
        (cond ((gt x y) -1) ((gt y x) 1) (else 0))))

    (define (compare-by-<= le)
      (%check-compare 'compare-by-<= le)
      (lambda (x y)
        (cond ((le x y) (if (le y x) 0 -1)) (else 1))))

    (define (compare-by->= ge)
      (%check-compare 'compare-by->= ge)
      (lambda (x y)
        (cond ((ge x y) (if (ge y x) 0 -1)) (else 1))))

    (define (compare-by-=/< eq lt)
      (%check-compare 'compare-by-=/< eq)
      (%check-compare 'compare-by-=/< lt)
      (lambda (x y)
        (cond ((eq x y) 0) ((lt x y) -1) (else 1))))

    (define (compare-by-=/> eq gt)
      (%check-compare 'compare-by-=/> eq)
      (%check-compare 'compare-by-=/> gt)
      (lambda (x y)
        (cond ((eq x y) 0) ((gt x y) -1) (else 1))))

    ;; ---- using compare procedures ----

    (define (%opt-compare who args)
      (if (and (pair? args) (procedure? (car args)))
          (car args)
          default-compare))

    (define (%opt-rest who args)
      (if (and (pair? args) (procedure? (car args)))
          (cdr args)
          args))

    (define (=? . args)
      (let ((cmp (%opt-compare '=? args))
            (rest (%opt-rest '=? args)))
        (if (not (= (length rest) 2))
            (%fail '=? 'bad-arity args))
        (= (cmp (car rest) (cadr rest)) 0)))

    (define (not=? . args)
      (let ((cmp (%opt-compare 'not=? args))
            (rest (%opt-rest 'not=? args)))
        (if (not (= (length rest) 2))
            (%fail 'not=? 'bad-arity args))
        (not (= (cmp (car rest) (cadr rest)) 0))))

    (define (<? . args)
      (let ((cmp (%opt-compare '<? args))
            (rest (%opt-rest '<? args)))
        (if (not (= (length rest) 2))
            (%fail '<? 'bad-arity args))
        (= (cmp (car rest) (cadr rest)) -1)))

    (define (<=? . args)
      (let ((cmp (%opt-compare '<=? args))
            (rest (%opt-rest '<=? args)))
        (if (not (= (length rest) 2))
            (%fail '<=? 'bad-arity args))
        (<= (cmp (car rest) (cadr rest)) 0)))

    (define (>? . args)
      (let ((cmp (%opt-compare '>? args))
            (rest (%opt-rest '>? args)))
        (if (not (= (length rest) 2))
            (%fail '>? 'bad-arity args))
        (= (cmp (car rest) (cadr rest)) 1)))

    (define (>=? . args)
      (let ((cmp (%opt-compare '>=? args))
            (rest (%opt-rest '>=? args)))
        (if (not (= (length rest) 2))
            (%fail '>=? 'bad-arity args))
        (>= (cmp (car rest) (cadr rest)) 0)))

    (define (pairwise-not=? compare . xs)
      (%check-compare 'pairwise-not=? compare)
      (let loop ((xs xs))
        (or (null? xs)
            (and (let inner ((y (car xs)) (rest (cdr xs)))
                   (or (null? rest)
                       (and (not (= (compare y (car rest)) 0))
                            (inner y (cdr rest)))))
                 (loop (cdr xs))))))

    (define (chain-<? compare . xs)
      (%check-compare 'chain-<? compare)
      (%chain compare (lambda (c) (= c -1)) xs))

    (define (chain-<=? compare . xs)
      (%check-compare 'chain-<=? compare)
      (%chain compare (lambda (c) (<= c 0)) xs))

    (define (chain->? compare . xs)
      (%check-compare 'chain->? compare)
      (%chain compare (lambda (c) (= c 1)) xs))

    (define (chain->=? compare . xs)
      (%check-compare 'chain->=? compare)
      (%chain compare (lambda (c) (>= c 0)) xs))

    (define (chain-=? compare . xs)
      (%check-compare 'chain-=? compare)
      (%chain compare (lambda (c) (= c 0)) xs))

    (define (%chain compare ok? xs)
      (or (null? xs)
          (null? (cdr xs))
          (and (ok? (compare (car xs) (cadr xs)))
               (%chain compare ok? (cdr xs)))))

    ;; Mixed chains: (</<=? [compare] x y z) etc.
    (define (%ok want) (lambda (c) (= c want)))
    (define (%ok-le) (lambda (c) (<= c 0)))
    (define (%ok-ge) (lambda (c) (>= c 0)))
    (define (</<? . args) (%mixed-chain (%ok -1) (%ok -1) args))
    (define (</<=? . args) (%mixed-chain (%ok -1) (%ok-le) args))
    (define (<=/<? . args) (%mixed-chain (%ok-le) (%ok -1) args))
    (define (<=/<=? . args) (%mixed-chain (%ok-le) (%ok-le) args))
    (define (>/>? . args) (%mixed-chain (%ok 1) (%ok 1) args))
    (define (>/>=? . args) (%mixed-chain (%ok 1) (%ok-ge) args))
    (define (>=/>? . args) (%mixed-chain (%ok-ge) (%ok 1) args))
    (define (>=/>=? . args) (%mixed-chain (%ok-ge) (%ok-ge) args))

    (define (%mixed-chain ok1? ok2? args)
      (let ((cmp (%opt-compare (quote chain) args))
            (rest (%opt-rest (quote chain) args)))
        (if (not (= (length rest) 3))
            (%fail (quote mixed-chain) (quote bad-arity) args))
        (let ((x (car rest)) (y (cadr rest)) (z (caddr rest)))
          (and (ok1? (cmp x y)) (ok2? (cmp y z))))))

    (define (min-compare compare . xs)
      (%check-compare 'min-compare compare)
      (if (null? xs) (%fail 'min-compare 'no-arguments))
      (let loop ((best (car xs)) (rest (cdr xs)))
        (if (null? rest)
            best
            (loop (if (= (compare (car rest) best) -1)
                      (car rest)
                      best)
                  (cdr rest)))))

    (define (max-compare compare . xs)
      (%check-compare 'max-compare compare)
      (if (null? xs) (%fail 'max-compare 'no-arguments))
      (let loop ((best (car xs)) (rest (cdr xs)))
        (if (null? rest)
            best
            (loop (if (= (compare (car rest) best) 1)
                      (car rest)
                      best)
                  (cdr rest)))))

    (define (kth-largest compare k . xs)
      (%check-compare 'kth-largest compare)
      (if (not (and (integer? k) (exact? k) (>= k 0)))
          (%fail 'kth-largest 'bad-k k))
      (let ((sorted (%sort-desc compare xs)))
        (if (>= k (length sorted))
            (%fail 'kth-largest 'out-of-range k xs))
        (list-ref sorted k)))

    (define (%sort-desc compare xs)
      (let loop ((in xs) (out '()))
        (if (null? in)
            out
            (loop (cdr in) (%insert-desc compare (car in) out)))))

    (define (%insert-desc compare x ys)
      (cond ((null? ys) (list x))
            ((= (compare x (car ys)) 1)
             (cons x ys))
            (else (cons (car ys) (%insert-desc compare x (cdr ys))))))

    (define (debug-compare compare x y)
      (%check-compare 'debug-compare compare)
      (let ((c (compare x y)))
        (if (not (and (integer? c) (exact? c) (<= -1 c 1)))
            (%fail 'debug-compare 'bad-compare-value c))
        c))))
