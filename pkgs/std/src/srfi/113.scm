;;; SRFI 113: Sets and bags.
;;;
;;; A set is a record holding a SRFI 128 comparator and a list of its distinct elements. A bag
;;; holds an alist of (element . count) pairs with positive counts. Membership is a linear scan
;;; with the comparator's equality predicate, so every operation is O(n*m) in the sizes of its
;;; arguments. Procedures that take a comparator, and the set and bag constructors, use the
;;; comparator given to them.
;;;
;;; The linear-update variants (`set-adjoin!`, `set-union!`, `bag-sum!`, ...) compute the
;;; functional result and then store its contents in their first argument.
;;;
;;; Deviations from the specification:
;;; - `set-comparator` and `bag-comparator` are not provided: the document names them without
;;;   giving an argument list.
;;; - `bag-unfold` and `bag-search!` are provided by analogy with the set procedures.
;;; - `bag-count` counts occurrences, including repeats, of the elements that satisfy the
;;;   predicate, and `bag-for-each` and `bag-fold` visit each occurrence once.
;;; - `set-search!` passes `ignore` no arguments and returns the searched element with the set.
(library (srfi 113)
  (export set set-unfold set? set-contains? set-empty? set-disjoint?
          set-member set-element-comparator
          set-adjoin set-adjoin! set-replace set-replace!
          set-delete set-delete! set-delete-all set-delete-all!
          set-search! set-size set-find set-count set-any? set-every?
          set-map set-for-each set-fold
          set-filter set-filter! set-remove set-remove!
          set-partition set-partition! set-copy set->list list->set list->set!
          set=? set<? set>? set<=? set>=?
          set-union set-intersection set-difference set-xor
          set-union! set-intersection! set-difference! set-xor!
          set->bag set->bag!
          bag bag-unfold bag? bag-contains? bag-empty? bag-disjoint?
          bag-member bag-element-comparator
          bag-adjoin bag-adjoin! bag-replace bag-replace!
          bag-delete bag-delete! bag-delete-all bag-delete-all!
          bag-search! bag-size bag-find bag-count bag-any? bag-every?
          bag-map bag-for-each bag-fold
          bag-filter bag-filter! bag-remove bag-remove!
          bag-partition bag-partition! bag-copy bag->list list->bag list->bag!
          bag=? bag<=? bag>=? bag<? bag>?
          bag-union bag-intersection bag-difference bag-xor
          bag-union! bag-intersection! bag-difference! bag-xor!
          bag-sum bag-sum! bag-product bag-product!
          bag-unique-size bag-element-count bag-for-each-unique bag-fold-unique
          bag-increment! bag-decrement!
          bag->set bag->alist alist->bag)
  (import (rnrs) (srfi 128))

  (define-record-type (%set make-set* set?)
    (fields (immutable cmp %set-cmp)
            (mutable elems %set-elems %set-elems-set!)))

  (define-record-type (%bag make-bag* bag?)
    (fields (immutable cmp %bag-cmp)
            (mutable alist %bag-alist %bag-alist-set!)))

  ;; The first pair of LST whose car is equal to X, or #f.
  (define (find-cell =? x lst)
    (let loop ([l lst])
      (cond [(null? l) #f]
            [(=? x (car l)) l]
            [else (loop (cdr l))])))

  (define (lst-remove-first =? x lst)
    (let loop ([l lst])
      (cond [(null? l) '()]
            [(=? x (car l)) (cdr l)]
            [else (cons (car l) (loop (cdr l)))])))

  (define (lst-remove-all =? x lst)
    (let loop ([l lst])
      (cond [(null? l) '()]
            [(=? x (car l)) (loop (cdr l))]
            [else (cons (car l) (loop (cdr l)))])))

  ;; The elements of LST, keeping the first of each equal group.
  (define (unique =? lst)
    (let loop ([l lst] [acc '()])
      (cond [(null? l) (reverse acc)]
            [(find-cell =? (car l) acc) (loop (cdr l) acc)]
            [else (loop (cdr l) (cons (car l) acc))])))

  (define (check-set who s)
    (unless (set? s) (assertion-violation who "not a set" s)))
  (define (check-bag who b)
    (unless (bag? b) (assertion-violation who "not a bag" b)))

  (define (eq-of s) (comparator-equality-predicate (%set-cmp s)))
  (define (beq-of b) (comparator-equality-predicate (%bag-cmp b)))

  (define (make-set cmp elems) (make-set* cmp elems))

  ;;; Sets

  (define (set comparator . elements) (make-set comparator (unique (comparator-equality-predicate comparator) elements)))

  (define (list->set comparator lst) (make-set comparator (unique (comparator-equality-predicate comparator) lst)))

  (define (list->set! s lst)
    (check-set 'list->set! s)
    (%set-elems-set! s (unique (eq-of s) (append lst (%set-elems s))))
    s)

  (define (set-unfold comparator stop? mapper successor seed)
    (let loop ([s seed] [acc '()])
      (if (stop? s)
          (list->set comparator (reverse acc))
          (loop (successor s) (cons (mapper s) acc)))))

  (define (set-element-comparator s) (check-set 'set-element-comparator s) (%set-cmp s))

  (define (set-contains? s x)
    (check-set 'set-contains? s)
    (and (find-cell (eq-of s) x (%set-elems s)) #t))

  (define (set-member s x default)
    (check-set 'set-member s)
    (let ([c (find-cell (eq-of s) x (%set-elems s))])
      (if c (car c) default)))

  (define (set-empty? s) (check-set 'set-empty? s) (null? (%set-elems s)))

  (define (set-disjoint? s1 s2)
    (check-set 'set-disjoint? s1)
    (check-set 'set-disjoint? s2)
    (let ([=? (eq-of s1)])
      (let loop ([l (%set-elems s1)])
        (or (null? l)
            (and (not (find-cell =? (car l) (%set-elems s2)))
                 (loop (cdr l)))))))

  (define (adjoin-list =? elems xs)
    (let loop ([xs xs] [elems elems])
      (cond [(null? xs) elems]
            [(find-cell =? (car xs) elems) (loop (cdr xs) elems)]
            [else (loop (cdr xs) (cons (car xs) elems))])))

  (define (set-adjoin s . xs)
    (check-set 'set-adjoin s)
    (make-set (%set-cmp s) (adjoin-list (eq-of s) (%set-elems s) xs)))

  (define (set-adjoin! s . xs)
    (check-set 'set-adjoin! s)
    (%set-elems-set! s (adjoin-list (eq-of s) (%set-elems s) xs))
    s)

  (define (replace-list =? x elems)
    (let ([c (find-cell =? x elems)])
      (if c
          (let loop ([l elems])
            (cond [(eq? l c) (cons x (cdr l))]
                  [else (cons (car l) (loop (cdr l)))]))
          elems)))

  (define (set-replace s x)
    (check-set 'set-replace s)
    (make-set (%set-cmp s) (replace-list (eq-of s) x (%set-elems s))))

  (define (set-replace! s x)
    (check-set 'set-replace! s)
    (%set-elems-set! s (replace-list (eq-of s) x (%set-elems s)))
    s)

  (define (delete-list =? xs elems)
    (let loop ([xs xs] [elems elems])
      (if (null? xs) elems (loop (cdr xs) (lst-remove-first =? (car xs) elems)))))

  (define (set-delete s . xs)
    (check-set 'set-delete s)
    (make-set (%set-cmp s) (delete-list (eq-of s) xs (%set-elems s))))

  (define (set-delete! s . xs)
    (check-set 'set-delete! s)
    (%set-elems-set! s (delete-list (eq-of s) xs (%set-elems s)))
    s)

  (define (set-delete-all s xs)
    (check-set 'set-delete-all s)
    (make-set (%set-cmp s) (delete-list (eq-of s) xs (%set-elems s))))

  (define (set-delete-all! s xs)
    (check-set 'set-delete-all! s)
    (%set-elems-set! s (delete-list (eq-of s) xs (%set-elems s)))
    s)

  ;; SUCCESS gets the matching element and two procedures, UPDATE and REMOVE. FAILURE gets
  ;; INSERT and IGNORE. All four return the new set and an object, as the specification requires.
  (define (set-search! s x failure success)
    (check-set 'set-search! s)
    (let* ([=? (eq-of s)]
           [c (find-cell =? x (%set-elems s))])
      (define (update-with new-elem)
        (%set-elems-set! s (replace-list =? new-elem (%set-elems s)))
        (values s new-elem))
      (if c
          (success (car c)
                   (lambda (new) (update-with new))
                   (lambda ()
                     (%set-elems-set! s (lst-remove-first =? x (%set-elems s)))
                     (values s (car c))))
          (failure (lambda (obj)
                     (%set-elems-set! s (cons obj (%set-elems s)))
                     (values s obj))
                   (lambda () (values s x))))))

  (define (set-size s) (check-set 'set-size s) (length (%set-elems s)))

  (define set-find
    (case-lambda
      [(pred s failure)
       (check-set 'set-find s)
       (let loop ([l (%set-elems s)])
         (cond [(null? l) (failure)]
               [(pred (car l)) (car l)]
               [else (loop (cdr l))]))]))

  (define (set-count pred s)
    (check-set 'set-count s)
    (let loop ([l (%set-elems s)] [n 0])
      (if (null? l) n (loop (cdr l) (if (pred (car l)) (+ n 1) n)))))

  (define (set-any? pred s)
    (check-set 'set-any? s)
    (let loop ([l (%set-elems s)])
      (and (pair? l) (or (pred (car l)) (loop (cdr l))))))

  (define (set-every? pred s)
    (check-set 'set-every? s)
    (let loop ([l (%set-elems s)])
      (or (null? l) (and (pred (car l)) (loop (cdr l))))))

  (define (set-map comparator proc s)
    (check-set 'set-map s)
    (list->set comparator (map proc (%set-elems s))))

  (define (set-for-each proc s)
    (check-set 'set-for-each s)
    (for-each proc (%set-elems s)))

  (define (set-fold proc nil s)
    (check-set 'set-fold s)
    (let loop ([l (%set-elems s)] [acc nil])
      (if (null? l) acc (loop (cdr l) (proc (car l) acc)))))

  (define (filter-elems pred elems)
    (let loop ([l elems] [acc '()])
      (cond [(null? l) (reverse acc)]
            [(pred (car l)) (loop (cdr l) (cons (car l) acc))]
            [else (loop (cdr l) acc)])))

  (define (set-filter pred s)
    (check-set 'set-filter s)
    (make-set (%set-cmp s) (filter-elems pred (%set-elems s))))

  (define (set-filter! pred s)
    (check-set 'set-filter! s)
    (%set-elems-set! s (filter-elems pred (%set-elems s)))
    s)

  (define (set-remove pred s)
    (check-set 'set-remove s)
    (make-set (%set-cmp s) (filter-elems (lambda (x) (not (pred x))) (%set-elems s))))

  (define (set-remove! pred s)
    (check-set 'set-remove! s)
    (%set-elems-set! s (filter-elems (lambda (x) (not (pred x))) (%set-elems s)))
    s)

  (define (set-partition pred s)
    (check-set 'set-partition s)
    (values (set-filter pred s) (set-remove pred s)))

  (define (set-partition! pred s)
    (check-set 'set-partition! s)
    (let ([in (filter-elems pred (%set-elems s))]
          [out (filter-elems (lambda (x) (not (pred x))) (%set-elems s))])
      (%set-elems-set! s in)
      (values s (make-set (%set-cmp s) out))))

  (define (set-copy s) (check-set 'set-copy s) (make-set (%set-cmp s) (list-copy (%set-elems s))))

  (define (set->list s) (check-set 'set->list s) (list-copy (%set-elems s)))

  ;; True when every element of A is in B.
  (define (subset? =? a b)
    (let loop ([l (%set-elems a)])
      (or (null? l)
          (and (find-cell =? (car l) (%set-elems b)) (loop (cdr l))))))

  (define (set-compare who s1 s2 ok?)
    (check-set who s1)
    (check-set who s2)
    (ok? (length (%set-elems s1)) (length (%set-elems s2))
         (subset? (eq-of s1) s1 s2)
         (subset? (eq-of s1) s2 s1)))

  (define (set=? . ss)
    (let loop ([ss ss])
      (or (null? ss) (null? (cdr ss))
          (and (set-compare 'set=? (car ss) (cadr ss)
                            (lambda (n1 n2 a b) (and (= n1 n2) a)))
               (loop (cdr ss))))))

  (define (set<=? . ss)
    (let loop ([ss ss])
      (or (null? ss) (null? (cdr ss))
          (and (set-compare 'set<=? (car ss) (cadr ss) (lambda (n1 n2 a b) a))
               (loop (cdr ss))))))

  (define (set>=? . ss) (apply set<=? (reverse ss)))

  (define (set<? . ss)
    (let loop ([ss ss])
      (or (null? ss) (null? (cdr ss))
          (and (set-compare 'set<? (car ss) (cadr ss)
                            (lambda (n1 n2 a b) (and (< n1 n2) a)))
               (loop (cdr ss))))))

  (define (set>? . ss) (apply set<? (reverse ss)))

  (define (set-union . ss)
    (let ([first (car ss)])
      (check-set 'set-union first)
      (make-set (%set-cmp first)
                (fold-adjoin (eq-of first) (apply append (map %set-elems-copy ss))))))

  (define (%set-elems-copy s) (check-set 'set-union s) (%set-elems s))

  (define (fold-adjoin =? xs) (unique =? xs))

  (define (set-intersection s1 . rest)
    (check-set 'set-intersection s1)
    (let ([=? (eq-of s1)])
      (make-set (%set-cmp s1)
                (filter-elems
                  (lambda (x) (every-set? (lambda (s) (find-cell =? x (%set-elems s))) rest))
                  (%set-elems s1)))))

  (define (every-set? pred ss)
    (or (null? ss) (and (pred (car ss)) (every-set? pred (cdr ss)))))

  (define (set-difference s1 . rest)
    (check-set 'set-difference s1)
    (let ([=? (eq-of s1)])
      (make-set (%set-cmp s1)
                (filter-elems
                  (lambda (x) (not (any-set? (lambda (s) (find-cell =? x (%set-elems s))) rest)))
                  (%set-elems s1)))))

  (define (any-set? pred ss)
    (and (pair? ss) (or (pred (car ss)) (any-set? pred (cdr ss)))))

  (define (set-xor s1 s2)
    (check-set 'set-xor s1)
    (check-set 'set-xor s2)
    (let ([=? (eq-of s1)])
      (make-set (%set-cmp s1)
                (append (filter-elems (lambda (x) (not (find-cell =? x (%set-elems s2)))) (%set-elems s1))
                        (filter-elems (lambda (x) (not (find-cell =? x (%set-elems s1)))) (%set-elems s2))))))

  (define (store-into! s result)
    (%set-elems-set! s (%set-elems result))
    s)

  (define (set-union! s1 . rest) (store-into! s1 (apply set-union s1 rest)))
  (define (set-intersection! s1 . rest) (store-into! s1 (apply set-intersection s1 rest)))
  (define (set-difference! s1 . rest) (store-into! s1 (apply set-difference s1 rest)))
  (define (set-xor! s1 s2) (store-into! s1 (set-xor s1 s2)))

  (define (set->bag s)
    (check-set 'set->bag s)
    (make-bag* (%set-cmp s) (map (lambda (x) (cons x 1)) (%set-elems s))))

  (define (set->bag! b s)
    (check-bag 'set->bag! b)
    (check-set 'set->bag! s)
    (for-each (lambda (x) (bag-increment! b x 1)) (%set-elems s))
    b)

  ;;; Bags

  (define (bag-cell b x)
    (let ([=? (beq-of b)])
      (let loop ([l (%bag-alist b)])
        (cond [(null? l) #f]
              [(=? x (caar l)) (car l)]
              [else (loop (cdr l))]))))

  ;; A new alist with X's count changed by DELTA. A count that drops to zero or below is removed.
  (define (alist-add =? alist x delta)
    (let loop ([l alist] [found #f] [acc '()])
      (cond [(null? l)
             (let ([acc (if found acc (if (> delta 0) (cons (cons x delta) acc) acc))])
               (reverse acc))]
            [(=? x (caar l))
             (let ([n (+ (cdar l) delta)])
               (loop (cdr l) #t (if (> n 0) (cons (cons (caar l) n) acc) acc)))]
            [else (loop (cdr l) found (cons (car l) acc))])))

  (define (bag cmp . elements) (list->bag cmp elements))

  (define (list->bag cmp lst)
    (let ([b (make-bag* cmp '())])
      (for-each (lambda (x) (bag-increment! b x 1)) lst)
      b))

  (define (list->bag! b lst)
    (check-bag 'list->bag! b)
    (for-each (lambda (x) (bag-increment! b x 1)) lst)
    b)

  ;; N copies of X.
  (define (repeat-elem x n)
    (let loop ([n n] [acc '()]) (if (<= n 0) acc (loop (- n 1) (cons x acc)))))

  (define (bag->list b)
    (check-bag 'bag->list b)
    (apply append (map (lambda (c) (repeat-elem (car c) (cdr c))) (%bag-alist b))))

  (define (bag-unfold cmp stop? mapper successor seed)
    (let loop ([s seed] [acc '()])
      (if (stop? s)
          (list->bag cmp (reverse acc))
          (loop (successor s) (cons (mapper s) acc)))))

  (define (bag-element-comparator b) (check-bag 'bag-element-comparator b) (%bag-cmp b))

  (define (bag-contains? b x) (check-bag 'bag-contains? b) (and (bag-cell b x) #t))

  (define (bag-member b x default)
    (check-bag 'bag-member b)
    (let ([c (bag-cell b x)])
      (if c (car c) default)))

  (define (bag-empty? b) (check-bag 'bag-empty? b) (null? (%bag-alist b)))

  (define (bag-disjoint? b1 b2)
    (check-bag 'bag-disjoint? b1)
    (check-bag 'bag-disjoint? b2)
    (every-set? (lambda (c) (not (bag-cell b2 (car c)))) (%bag-alist b1)))

  (define (bag-adjoin b . xs)
    (check-bag 'bag-adjoin b)
    (let loop ([xs xs] [alist (%bag-alist b)] [=? (beq-of b)])
      (if (null? xs)
          (make-bag* (%bag-cmp b) alist)
          (loop (cdr xs) (alist-add =? alist (car xs) 1) =?))))

  (define (bag-adjoin! b . xs)
    (check-bag 'bag-adjoin! b)
    (%bag-alist-set! b (%bag-alist (apply bag-adjoin b xs)))
    b)

  (define (bag-replace b x)
    (check-bag 'bag-replace b)
    (let ([c (bag-cell b x)])
      (if c
          (make-bag* (%bag-cmp b)
                     (map (lambda (cell) (if (eq? cell c) (cons x (cdr cell)) cell))
                          (%bag-alist b)))
          b)))

  (define (bag-replace! b x)
    (check-bag 'bag-replace! b)
    (%bag-alist-set! b (%bag-alist (bag-replace b x)))
    b)

  (define (bag-delete b . xs)
    (check-bag 'bag-delete b)
    (make-bag* (%bag-cmp b)
               (let loop ([xs xs] [alist (%bag-alist b)])
                 (if (null? xs) alist (loop (cdr xs) (alist-add (beq-of b) alist (car xs) -1))))))

  (define (bag-delete! b . xs)
    (check-bag 'bag-delete! b)
    (%bag-alist-set! b (%bag-alist (apply bag-delete b xs)))
    b)

  (define (bag-delete-all b xs)
    (check-bag 'bag-delete-all b)
    (make-bag* (%bag-cmp b)
               (let loop ([xs xs] [alist (%bag-alist b)])
                 (if (null? xs)
                     alist
                     (let ([c (let scan ([l alist])
                                (cond [(null? l) #f]
                                      [((beq-of b) (car xs) (caar l)) (car l)]
                                      [else (scan (cdr l))]))])
                       (loop (cdr xs)
                             (if c (alist-add (beq-of b) alist (car c) (- (cdr c))) alist)))))))

  (define (bag-delete-all! b xs)
    (check-bag 'bag-delete-all! b)
    (%bag-alist-set! b (%bag-alist (bag-delete-all b xs)))
    b)

  (define (bag-search! b x failure success)
    (check-bag 'bag-search! b)
    (let ([c (bag-cell b x)])
      (if c
          (success (car c)
                   (lambda (new obj)
                     (%bag-alist-set! b (alist-add (beq-of b) (alist-add (beq-of b) (%bag-alist b) (car c) (- (cdr c))) new (cdr c)))
                     (values b new))
                   (lambda ()
                     (%bag-alist-set! b (alist-add (beq-of b) (%bag-alist b) (car c) (- (cdr c))))
                     (values b (car c))))
          (failure (lambda (obj)
                     (%bag-alist-set! b (alist-add (beq-of b) (%bag-alist b) obj 1))
                     (values b obj))
                   (lambda () (values b x))))))

  (define (bag-size b)
    (check-bag 'bag-size b)
    (fold-left (lambda (n c) (+ n (cdr c))) 0 (%bag-alist b)))

  (define (bag-unique-size b)
    (check-bag 'bag-unique-size b)
    (length (%bag-alist b)))

  (define bag-find
    (case-lambda
      [(pred b failure)
       (check-bag 'bag-find b)
       (let loop ([l (%bag-alist b)])
         (cond [(null? l) (failure)]
               [(pred (caar l)) (caar l)]
               [else (loop (cdr l))]))]))

  (define (bag-count pred b)
    (check-bag 'bag-count b)
    (fold-left (lambda (n c) (if (pred (car c)) (+ n (cdr c)) n)) 0 (%bag-alist b)))

  (define (bag-any? pred b)
    (check-bag 'bag-any? b)
    (let loop ([l (%bag-alist b)])
      (and (pair? l) (or (pred (caar l)) (loop (cdr l))))))

  (define (bag-every? pred b)
    (check-bag 'bag-every? b)
    (let loop ([l (%bag-alist b)])
      (or (null? l) (and (pred (caar l)) (loop (cdr l))))))

  (define (bag-map cmp proc b)
    (check-bag 'bag-map b)
    (let loop ([l (%bag-alist b)] [out (make-bag* cmp '())])
      (if (null? l)
          out
          (loop (cdr l) (let add ([k (cdar l)] [o out])
                          (if (= k 0) o (add (- k 1) (bag-adjoin o (proc (caar l))))))))))

  (define (bag-for-each proc b)
    (check-bag 'bag-for-each b)
    (for-each (lambda (c) (let loop ([k (cdr c)]) (when (> k 0) (proc (car c)) (loop (- k 1)))))
              (%bag-alist b)))

  (define (bag-fold proc nil b)
    (check-bag 'bag-fold b)
    (let loop ([l (%bag-alist b)] [acc nil])
      (if (null? l)
          acc
          (loop (cdr l)
                (let inner ([k (cdar l)] [acc acc])
                  (if (= k 0) acc (inner (- k 1) (proc (caar l) acc))))))))

  (define (bag-filter-cells pred alist)
    (filter (lambda (c) (pred (car c))) alist))

  (define (bag-filter pred b)
    (check-bag 'bag-filter b)
    (make-bag* (%bag-cmp b) (bag-filter-cells pred (%bag-alist b))))

  (define (bag-filter! pred b)
    (check-bag 'bag-filter! b)
    (%bag-alist-set! b (bag-filter-cells pred (%bag-alist b)))
    b)

  (define (bag-remove pred b)
    (bag-filter (lambda (x) (not (pred x))) b))

  (define (bag-remove! pred b)
    (bag-filter! (lambda (x) (not (pred x))) b))

  (define (bag-partition pred b)
    (values (bag-filter pred b) (bag-remove pred b)))

  (define (bag-partition! pred b)
    (let-values ([(in out) (bag-partition pred b)])
      (%bag-alist-set! b (%bag-alist in))
      (values b out)))

  (define (bag-copy b) (check-bag 'bag-copy b) (make-bag* (%bag-cmp b) (map (lambda (c) (cons (car c) (cdr c))) (%bag-alist b))))

  (define (bag-counts-compare who b1 b2 ok?)
    (check-bag who b1)
    (check-bag who b2)
    (ok? (bag-sub b1 b2) (bag-sub b2 b1)))

  ;; True when every element of B1 occurs at most as often as in B2.
  (define (bag-sub b1 b2)
    (every-set? (lambda (c) (let ([d (bag-cell b2 (car c))]) (and d (<= (cdr c) (cdr d)))))
                (%bag-alist b1)))

  (define (bag=? . bs)
    (let loop ([bs bs])
      (or (null? bs) (null? (cdr bs))
          (and (= (bag-size (car bs)) (bag-size (cadr bs)))
               (bag-sub (car bs) (cadr bs))
               (loop (cdr bs))))))

  (define (bag<=? . bs)
    (let loop ([bs bs])
      (or (null? bs) (null? (cdr bs))
          (and (bag-sub (car bs) (cadr bs)) (loop (cdr bs))))))

  (define (bag>=? . bs) (apply bag<=? (reverse bs)))

  (define (bag<? . bs)
    (let loop ([bs bs])
      (or (null? bs) (null? (cdr bs))
          (and (< (bag-size (car bs)) (bag-size (cadr bs)))
               (bag-sub (car bs) (cadr bs))
               (loop (cdr bs))))))

  (define (bag>? . bs) (apply bag<? (reverse bs)))

  ;; The bag whose element counts are COMBINE applied to the list of each element's counts in
  ;; B1 and REST. Elements whose combined count is not positive are dropped.
  (define (bag-combine who b1 rest combine)
    (check-bag who b1)
    (let* ([bags (cons b1 rest)]
           [all (unique (beq-of b1) (apply append (map (lambda (b) (map car (%bag-alist b))) bags)))]
           [cells (map (lambda (x)
                         (cons x (combine (map (lambda (b) (let ([c (bag-cell b x)]) (if c (cdr c) 0)))
                                               bags))))
                       all)])
      (make-bag* (%bag-cmp b1) (filter (lambda (c) (> (cdr c) 0)) cells))))

  (define (bag-union b1 . rest)
    (bag-combine 'bag-union b1 rest (lambda (ns) (apply max ns))))

  (define (bag-intersection b1 . rest)
    (check-bag 'bag-intersection b1)
    (let ([all (%bag-alist b1)])
      (make-bag* (%bag-cmp b1)
                 (filter-cells-by (lambda (c) (every-set? (lambda (b) (bag-cell b (car c))) rest))
                                  (map (lambda (c) (cons (car c) (fold-left min (cdr c) (map (lambda (b) (let ([d (bag-cell b (car c))]) (if d (cdr d) 0))) rest)))) all)))))

  (define (filter-cells-by pred cells) (filter pred cells))

  (define (bag-difference b1 . rest)
    (check-bag 'bag-difference b1)
    (make-bag* (%bag-cmp b1)
               (filter-cells-by (lambda (c) (> (cdr c) 0))
                                (map (lambda (c)
                                       (cons (car c)
                                             (fold-left (lambda (n b) (let ([d (bag-cell b (car c))]) (- n (if d (cdr d) 0))))
                                                        (cdr c) rest)))
                                     (%bag-alist b1)))))

  (define (bag-xor b1 b2)
    (check-bag 'bag-xor b1)
    (check-bag 'bag-xor b2)
    (let ([all (unique (beq-of b1) (append (map car (%bag-alist b1)) (map car (%bag-alist b2))))])
      (make-bag* (%bag-cmp b1)
                 (filter-cells-by (lambda (c) (> (cdr c) 0))
                                  (map (lambda (x)
                                         (let ([a (bag-cell b1 x)] [b (bag-cell b2 x)])
                                           (cons x (abs (- (if a (cdr a) 0) (if b (cdr b) 0))))))
                                       all)))))

  (define (bag-store! b result) (%bag-alist-set! b (%bag-alist result)) b)
  (define (bag-union! b1 . rest) (bag-store! b1 (apply bag-union b1 rest)))
  (define (bag-intersection! b1 . rest) (bag-store! b1 (apply bag-intersection b1 rest)))
  (define (bag-difference! b1 . rest) (bag-store! b1 (apply bag-difference b1 rest)))
  (define (bag-xor! b1 b2) (bag-store! b1 (bag-xor b1 b2)))

  (define (bag-sum . bs)
    (fold-left (lambda (acc b) (bag-sum-2 acc b)) (make-bag* (%bag-cmp (car bs)) '()) bs))

  (define (bag-sum-2 a b)
    (let loop ([l (%bag-alist b)] [alist (%bag-alist a)])
      (if (null? l) (make-bag* (%bag-cmp a) alist)
          (loop (cdr l) (alist-add (beq-of a) alist (caar l) (cdar l))))))

  (define (bag-sum! b . rest) (bag-store! b (apply bag-sum b rest)))

  (define (bag-product n b)
    (check-bag 'bag-product b)
    (make-bag* (%bag-cmp b)
               (filter-cells-by (lambda (c) (> (cdr c) 0))
                                (map (lambda (c) (cons (car c) (* n (cdr c)))) (%bag-alist b)))))

  (define (bag-product! n b) (bag-store! b (bag-product n b)))

  (define (bag-element-count b x)
    (check-bag 'bag-element-count b)
    (let ([c (bag-cell b x)]) (if c (cdr c) 0)))

  (define (bag-for-each-unique proc b)
    (check-bag 'bag-for-each-unique b)
    (for-each (lambda (c) (proc (car c) (cdr c))) (%bag-alist b)))

  (define (bag-fold-unique proc nil b)
    (check-bag 'bag-fold-unique b)
    (fold-left (lambda (acc c) (proc (car c) (cdr c) acc)) nil (%bag-alist b)))

  (define (bag-increment! b x count)
    (check-bag 'bag-increment! b)
    (%bag-alist-set! b (alist-add (beq-of b) (%bag-alist b) x count))
    b)

  (define (bag-decrement! b x count)
    (check-bag 'bag-decrement! b)
    (let ([c (bag-cell b x)])
      (when c
        (%bag-alist-set! b (alist-add (beq-of b) (%bag-alist b) x (- (min count (cdr c))))))
      b))

  (define (bag->set b)
    (check-bag 'bag->set b)
    (make-set (%bag-cmp b) (map car (%bag-alist b))))

  (define (bag->alist b)
    (check-bag 'bag->alist b)
    (map (lambda (c) (cons (car c) (cdr c))) (%bag-alist b)))

  (define (alist->bag cmp alist)
    (let ([b (make-bag* cmp '())])
      (for-each (lambda (p) (bag-increment! b (car p) (cdr p))) alist)
      b)))
