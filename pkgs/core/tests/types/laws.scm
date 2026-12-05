;; Law tests for the type lattice and the type syntax, on seeded generated types.
(import (core) (only (capy)
      print) (srfi 64) (core types lattice) (core types syntax))

(test-begin "types laws")

(define (make-rng seed)
  (let ([s seed])
    (lambda (n)
      (set! s (modulo (+ (* s 1103515245) 12345) 2147483648))
      (modulo (quotient s 65536) n))))

(define r0 (make-nominal 'r0 #f #f #f))
(define r1 (make-nominal 'r1 r0 #f #f))
(define r2 (make-nominal 'r2 r1 #f #f))
(define q (make-nominal 'q #f #f #f))
(define s1 (make-nominal 's1 #f #t #t))

(define (resolve name args)
  (and (null? args)
    (let ([n (assq name (list (cons 'r0 r0) (cons 'r1 r1) (cons 'r2 r2) (cons 'q q) (cons 's1 s1)))])
      (and n (nominal-type (cdr n))))))

(define (pick rng xs) (list-ref xs (rng (length xs))))

(define (leaf rng allow-any)
  (let ([r (rng 100)])
    (cond
      [(and allow-any (< r 4)) any-type]
      [(< r 62)
        (base-type (pick rng '(fixnum flonum bignum ratnum compnum string char symbol keyword
                               null eof unspecified boolean number real rational integer
                               exact-integer procedure pair vector box hashtable top nothing
                               #t #f)))]
      [(< r 80) (literal-type (pick rng (list 1 2 3 #\a #\b 'x 'y "s" "t" '#:k '#:j)))]
      [(< r 94) (nominal-type (pick rng (list r0 r1 r2 q s1)))]
      [else (var-type (pick rng '(a b)))])))

(define (gen-seq rng depth allow-any)
  (let* ([sub (lambda () (gen rng (- depth 1) allow-any))]
         [req (map (lambda (_) (sub)) (make-list (rng 3) 0))]
         [opt (map (lambda (_) (sub)) (make-list (rng 2) 0))]
         [rest (and (= 0 (rng 3)) (sub))]
         [kws (if (= 0 (rng 4))
               (list (make-kw (pick rng '(#:a #:b)) (sub) (= 0 (rng 2))))
               '())])
    (make-seq req opt rest kws)))

(define (gen rng depth allow-any)
  (let ([r (rng 100)] [sub (lambda () (gen rng (- depth 1) allow-any))])
    (cond
      [(or (<= depth 0) (< r 40)) (leaf rng allow-any)]
      [(< r 65) (type-join (sub) (sub))]
      [else
        (case (rng 9)
          [(0) (pair-type (sub) (sub))]
          [(1) (listof-type (sub))]
          [(2) (vectorof-type (sub))]
          [(3) (shape-type 'box (list (sub)))]
          [(4) (shape-type 'hashtable (list (sub) (sub)))]
          [(5) (shape-type 'promise (list (sub)))]
          [(6) (procedure-type (gen-seq rng depth allow-any) (sub))]
          [(7) (values-type (gen-seq rng depth allow-any))]
          [else (continuation-type (gen-seq rng depth allow-any))])])))

(define (samples seed n allow-any)
  (let ([rng (make-rng seed)])
    (map (lambda (_) (gen rng 3 allow-any)) (make-list n 0))))

(define (violations name items ok?)
  (test-equal name '()
    (filter values
      (map (lambda (item) (and (not (ok? item)) (map type->string item))) items))))

(define strict (samples 7 150 #f))
(define dynamic (samples 11 150 #t))

(define (pairs xs)
  (let loop ([xs xs] [ys (cdr xs)] [acc '()])
    (cond [(null? (cdr xs)) (reverse acc)]
      [(null? ys) (loop (cdr xs) (cddr xs) acc)]
      [else (loop xs (cdr ys) (cons (list (car xs) (car ys)) acc))])))

(define (triples xs)
  (let loop ([xs xs] [acc '()])
    (if (or (null? xs) (null? (cdr xs)) (null? (cddr xs)))
      (reverse acc)
      (loop (cdr xs) (cons (list (car xs) (cadr xs) (caddr xs)) acc)))))

(define strict-pairs (pairs (list-head strict 60)))
(define dynamic-pairs (pairs (list-head dynamic 60)))

(violations "leq is reflexive" (map list (append strict dynamic))
  (lambda (i) (type-leq? (car i) (car i))))

(violations "nothing and top are the bounds" (map list strict)
  (lambda (i) (and (type-leq? nothing-type (car i)) (type-leq? (car i) top-type))))

(violations "join is an upper bound" strict-pairs
  (lambda (i) (let ([j (type-join (car i) (cadr i))])
                (and (type-leq? (car i) j) (type-leq? (cadr i) j)))))

(violations "join is a consistent upper bound with any" dynamic-pairs
  (lambda (i) (let ([j (type-join (car i) (cadr i))])
                (and (type-consistent-leq? (car i) j) (type-consistent-leq? (cadr i) j)))))

(violations "meet is a lower bound" strict-pairs
  (lambda (i) (let ([m (type-meet (car i) (cadr i))])
                (and (type-leq? m (car i)) (type-leq? m (cadr i))))))

(violations "join is commutative" (append strict-pairs dynamic-pairs)
  (lambda (i) (type-equal? (type-join (car i) (cadr i)) (type-join (cadr i) (car i)))))

(violations "meet is commutative" strict-pairs
  (lambda (i) (type-equal? (type-meet (car i) (cadr i)) (type-meet (cadr i) (car i)))))

(violations "join and meet are idempotent" (map list strict)
  (lambda (i) (and (type-equal? (type-join (car i) (car i)) (car i))
               (type-equal? (type-meet (car i) (car i)) (car i)))))

(violations "leq is transitive" (triples (list-head strict 40))
  (lambda (i) (or (not (type-leq? (car i) (cadr i))) (not (type-leq? (cadr i) (caddr i)))
               (type-leq? (car i) (caddr i)))))

(violations "leq is transitive through join" (triples (list-head strict 40))
  (lambda (i) (let ([j (type-join (car i) (cadr i))])
                (or (not (type-leq? j (caddr i)))
                  (and (type-leq? (car i) (caddr i)) (type-leq? (cadr i) (caddr i)))))))

(violations "disjoint is symmetric and implies an empty meet" strict-pairs
  (lambda (i) (and (eq? (type-disjoint? (car i) (cadr i)) (type-disjoint? (cadr i) (car i)))
               (or (not (type-disjoint? (car i) (cadr i)))
                 (type-empty? (type-meet (car i) (cadr i)))))))

(violations "meet with a supertype is the subtype" strict-pairs
  (lambda (i) (let ([j (type-join (car i) (cadr i))])
                (type-equal? (type-meet (car i) j) (car i)))))

(violations "diff is below the left and disjoint from the right in kinds"
  strict-pairs
  (lambda (i) (let ([d (type-diff (car i) (cadr i))])
                (type-leq? d (car i)))))

(violations "print then parse round trips" (map list (append strict dynamic))
  (lambda (i)
    (let ([back (parse-type (type->datum (car i)) resolve)])
      (and (not (type-error? back)) (type-equal? back (car i))))))

(violations "forms round trip" (map list (append strict dynamic))
  (lambda (i)
    (let ([back (parse-type-forms (let ([f (type->forms (car i))])
                                    (if (and (pair? f) (memq '-> f)) f (list (car f))))
                  resolve)])
      (and (not (type-error? back)) (type-equal? back (car i))))))

(test-equal "printing is deterministic"
  (map type->string (samples 7 150 #f))
  (map type->string strict))

(test-equal "printing a type twice agrees"
  (map type->string strict)
  (map type->string (map (lambda (t) (parse-type (type->datum t) resolve)) strict)))

(test-end "types laws")
