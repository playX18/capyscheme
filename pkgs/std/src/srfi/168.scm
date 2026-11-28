;;; SRFI 168: Generic Tuple Store.
;;;
;;; A tuple store keeps every permutation of a tuple's items in an ordered key-value store
;;; (SRFI 167), so a query with any pattern of ground items and variables reads one key range.
;;; The index plan (the smallest set of permutations that serves every pattern) is computed when
;;; the store is created. Hooks (SRFI 173) run before each add and delete.
;;;
;;; Deviations from the specification:
;;; - The binding maps returned by nstore-from and nstore-where are association lists, not SRFI
;;;   146 hash maps. hashmap-ref and hashmap-ref/default read them, as SRFI 146 would.
;;; - gmap, any, every and iota are local helpers (no SRFI 158 or SRFI 1 here).
;;; - Fixed a reference bug: `(define true (engine-pack ...) #t)` in nstore-add! was malformed;
;;;   the value stored per key is #t.
;;; - Fixed a reference bug: pattern->prefix ran past the end of the index for a fully ground
;;;   pattern; it now returns the whole tuple, an exact-key lookup.
(define-library (srfi 168)
  (export nstore-engine nstore nstore-ask? nstore-add! nstore-delete!
          nstore-var nstore-var? nstore-var-name
          nstore-from nstore-where nstore-query
          nstore-hook-on-add nstore-hook-on-delete
                    ;; Readers for the bindings returned by nstore-from / nstore-where, of the
          ;; SRFI 146 hash-map shape.
          hashmap-ref hashmap-ref/default)
  (import (scheme base)
          (scheme case-lambda)
          (scheme cxr)
          (scheme inexact)
          (scheme sort)
          (srfi 128)
          (srfi 145)
          (srfi 167)
          (srfi 173))
  (begin
    ;; gmap over a generator (SRFI 158 is not available): applies F to each value of GEN.
    (define (gmap f gen)
      (lambda ()
        (let ((x (gen)))
          (if (eof-object? x) x (f x)))))

    ;; ---- private shims replacing (srfi 1) ----
    (define (168:any pred ls)
      (if (null? ls) #f
          (or (pred (car ls)) (168:any pred (cdr ls)))))
    (define (168:every pred ls)
      (if (null? ls) #t
          (and (pred (car ls)) (168:every pred (cdr ls)))))
    (define (168:iota n)
      (let loop ((k 0)) (if (>= k n) '() (cons k (loop (+ k 1))))))
    (define (168:drop ls k)
      (if (zero? k) ls (168:drop (cdr ls) (- k 1))))
    ;; ---- private shims replacing (srfi 146 hash) ----
    ;; hashmaps as alists keyed by name with an eq comparator
    (define (168:hashmap comparator) (list comparator '()))
    (define (168:hashmap-set hm key value)
      (list (car hm)
            (cons (cons key value)
                  (let loop ((al (cadr hm)))
                    (cond ((null? al) '())
                          ((eq? (caar al) key) (cdr al))
                          (else (cons (car al) (loop (cdr al)))))))))
    (define (168:hashmap-ref/default hm key default)
      (let loop ((al (cadr hm)))
        (cond ((null? al) default)
              ((eq? (caar al) key) (cdar al))
              (else (loop (cdr al))))))
    ;; Public readers for bindings returned by nstore-from/nstore-where.
    ;; Same shape as the SRFI-146-hash accessors used in the reference.
    (define (hashmap-ref hm key)
      (let loop ((al (cadr hm)))
        (cond ((null? al) (assertion-violation 'hashmap-ref "unbound variable" key))
              ((eq? (caar al) key) (cdar al))
              (else (loop (cdr al))))))
    (define (hashmap-ref/default hm key default)
      (168:hashmap-ref/default hm key default))
    ;; (scheme base) provides unless; any/every/iota/drop below
    ;; stand in for (srfi 1).


    ;; combinatorics helpers

    (define (permutations s)
      ;; http://rosettacode.org/wiki/Permutations#Scheme
      (cond
       ((null? s) '(()))
       ((null? (cdr s)) (list s))
       (else ;; extract each item in list in turn and permutations the rest
        (let splice ((l '()) (m (car s)) (r (cdr s)))
          (append
           (map (lambda (x) (cons m x)) (permutations (append l r)))
           (if (null? r) '()
               (splice (cons m l) (car r) (cdr r))))))))

    (define (combination k lst)
      (cond
       ((= k 0) '(()))
       ((null? lst) '())
       (else
        (let ((head (car lst))
              (tail (cdr lst)))
          (append (map (lambda (y) (cons head y)) (combination (- k 1) tail))
                  (combination k tail))))))

    (define (combinations lst)
      (if (null? lst) '(())
          (let* ((head (car lst))
                 (tail (cdr lst))
                 (s (combinations tail))
                 (v (map (lambda (x) (cons head x)) s)))
            (append s v))))

    ;; make-indices will compute smallest set of
    ;; indices/tables/subspaces required to bind any pattern in one
    ;; hop. The math behind this computation is explained at:
    ;;
    ;;   https://math.stackexchange.com/q/3146568/23663
    ;;
    ;; make-indices will return the smallest set of permutations in
    ;; lexicographic order of the base index ie. the output of (iota
    ;; n) where n is the length of ITEMS ie. the n in nstore.

    (define (prefix? lst other)
      "Return #t if LST is prefix of OTHER"
      (let loop ((lst lst)
                 (other other))
        (if (null? lst)
            #t
            (if (= (car lst) (car other))
                (loop (cdr lst) (cdr other))
                #f))))

    (define (permutation-prefix? c o)
      (168:any (lambda (p) (prefix? p o)) (permutations c)))

    (define (ok? combinations candidate)
      (168:every (lambda (c) (168:any (lambda (p) (permutation-prefix? c p)) candidate)) combinations))

    (define (findij L)
      (let loop3 ((x L)
                  (y '()))
        (if (or (null? x) (null? (cdr x)))
            (values #f (append (reverse y) x) #f #f)
            (if (and (not (cdr (list-ref x 0))) (cdr (list-ref x 1)))
                (values #t
                        (append (cddr x) (reverse y))
                        (car (list-ref x 0))
                        (car (list-ref x 1)))
                (loop3 (cdr x) (cons (car x) y))))))

    (define (lex< a b)
      (let loop ((a a)
                 (b b))
        (if (null? a)
            #t
            (if (not (= (car a) (car b)))
                (< (car a) (car b))
                (loop (cdr a) (cdr b))))))

    (define (make-indices n)
      ;; This is based on:
      ;;
      ;;   https://math.stackexchange.com/a/3146793/23663
      ;;
      (let* ((tab (168:iota n))
             (cx (combination (floor (/ n 2)) tab)))
        (let loop1 ((cx cx)
                    (out '()))
          (if (null? cx)
              (begin (assume (ok? (combinations tab) out))
                     (list-sort lex< out))
              (let loop2 ((L (map (lambda (i) (cons i (not (not (memv i (car cx)))))) tab))
                          (a '())
                          (b '()))
                (call-with-values (lambda () (findij L))
                  (lambda (continue? L i j)
                    (if continue?
                        (loop2 L (cons j a) (cons i b))
                        (loop1 (cdr cx)
                               (cons (append (reverse a) (map car L) (reverse b))
                                     out))))))))))

    (define-record-type <nstore>
      (make-nstore engine prefix prefix-length indices n hook-on-add hook-on-delete)
      nstore?
      (engine nstore-engine)
      (prefix nstore-prefix)
      (prefix-length nstore-prefix-length)
      (indices nstore-indices)
      (n nstore-n)
      (hook-on-add nstore-hook-on-add)
      (hook-on-delete nstore-hook-on-delete))

    (define (nstore engine prefix items)
      (make-nstore engine
                   prefix
                   (length prefix)
                   (make-indices (length items))
                   (length items)
                   (make-hook 2)
                   (make-hook 2)))

    (define nstore-ask?
      (lambda (transaction nstore items)
        (assume (= (length items) (nstore-n nstore)))
        ;; indices are sorted in lexicographic order, that is the
        ;; first index is always (168:iota n) (also known as the base
        ;; index). So that there is no need to permute ITEMS.  zero in
        ;; the following `list` is the index of the base subspace in
        ;; nstore-indices
        (let ((key (apply engine-pack (nstore-engine nstore)
                          (append (nstore-prefix nstore) (list 0) items))))
          (not (not (engine-ref (nstore-engine nstore) transaction key))))))

    (define (make-tuple list permutation)
      ;; Construct a permutation of LIST based on PERMUTATION
      (let ((tuple (make-vector (length permutation))))
        (for-each (lambda (index value) (vector-set! tuple index value)) permutation list)
        (vector->list tuple)))

    (define (permute items index)
      ;; inverse of `make-tuple`
      (let ((items (list->vector items)))
        (let loop ((index index)
                   (out '()))
          (if (null? index)
              (reverse out)
              (loop (cdr index)
                    (cons (vector-ref items (car index)) out))))))

    (define nstore-add!
      (lambda (transaction nstore items)
        (define true #t)
        (assume (= (length items) (nstore-n nstore)))
        (hook-run (nstore-hook-on-add nstore) nstore items)
        (let ((engine (nstore-engine nstore))
              (nstore-prefix (nstore-prefix nstore)))
          ;; add ITEMS into the okvs and prefix each of the permutation
          ;; of ITEMS with the nstore-prefix and the index of the
          ;; permutation inside the list INDICES called SUBSPACE.
          (let loop ((indices (nstore-indices nstore))
                     (subspace 0))
            (unless (null? indices)
              (let ((key (apply engine-pack (nstore-engine nstore)
                                (append nstore-prefix
                                        (list subspace)
                                        (permute items (car indices))))))
                (engine-set! engine transaction key true)
                (loop (cdr indices) (+ 1 subspace))))))))

    (define nstore-delete!
      (lambda (transaction nstore items)
        (assume (= (length items) (nstore-n nstore)))
        (hook-run (nstore-hook-on-delete nstore) nstore items)
        (let ((engine (nstore-engine nstore))
              (nstore-prefix (nstore-prefix nstore)))
          ;; Similar to the above but remove ITEMS
          (let loop ((indices (nstore-indices nstore))
                     (subspace 0))
            (unless (null? indices)
              (let ((key (apply engine-pack (nstore-engine nstore)
                                (append nstore-prefix
                                        (list subspace)
                                        (permute items (car indices))))))
                (engine-delete! engine transaction key)
                (loop (cdr indices) (+ subspace 1))))))))

    (define-record-type <nstore-var>
      (nstore-var name)
      nstore-var?
      (name nstore-var-name))

    (define (bind* pattern tuple seed)
      ;; Associate variables of PATTERN to value of TUPLE with SEED.
      (let loop ((tuple tuple)
                 (pattern pattern)
                 (out seed))
        (if (null? tuple)
            out
            (if (nstore-var? (car pattern)) ;; only bind variables
                (loop (cdr tuple)
                      (cdr pattern)
                      (168:hashmap-set out
                                   (nstore-var-name (car pattern))
                                   (car tuple)))
                (loop (cdr tuple) (cdr pattern) out)))))

    (define (pattern->combination pattern)
      (let loop ((pattern pattern)
                 (index 0)
                 (out '()))
        (if (null? pattern)
            (reverse out)
            (loop (cdr pattern)
                  (+ 1 index)
                  (if (nstore-var? (car pattern))
                      out
                      (cons index out))))))

    (define (pattern->index pattern indices)
      ;; Retrieve the index and subspace that will allow to bind
      ;; PATTERN in one hop. This is done by getting all non-variable
      ;; items of PATTERN and looking up the first index that is
      ;; permutation-prefix...
      (let ((combination (pattern->combination pattern)))
        (let loop ((indices indices)
                   (subspace 0))
          (if (null? indices)
              (assertion-violation 'nstore "oops!")
              (if (permutation-prefix? combination (car indices))
                  (values (car indices) subspace)
                  (loop (cdr indices) (+ subspace 1)))))))

    (define (pattern->prefix pattern index)
      ;; Return the list that correspond to INDEX, that is the items
      ;; of PATTERN that are not variables. This is used as the prefix
      ;; for the range query done later.
      ;; Portability fix: a fully-ground PATTERN has no variable, so
      ;; the walk would run past the end of INDEX. Guard the end and
      ;; return the whole tuple as the prefix (an exact-key lookup).
      (let loop ((index index)
                 (out '()))
        (if (null? index)
            (reverse out)
            (let ((v (list-ref pattern (car index))))
              (if (nstore-var? v)
                  (reverse out)
                  (loop (cdr index) (cons v out)))))))

    (define (%from transaction nstore pattern seed config)
      (call-with-values (lambda () (pattern->index pattern (nstore-indices nstore)))
        (lambda (index subspace)
          (let ((prefix (append (nstore-prefix nstore)
                                (list subspace)
                                (pattern->prefix pattern index)))
                (engine (nstore-engine nstore)))
            (gmap (lambda (pair)
                    (bind* pattern
                           (make-tuple (168:drop (engine-unpack (nstore-engine nstore) (car pair))
                                             (+ (nstore-prefix-length nstore) 1))
                                       index)
                           seed))
                  (engine-prefix-range
                   engine transaction
                   (apply engine-pack (nstore-engine nstore) prefix) config))))))

    (define comparator (make-eq-comparator))

    (define nstore-from
      (case-lambda
        ((transaction nstore pattern)
         (assume (= (length pattern) (nstore-n nstore)))
         (%from transaction nstore pattern (168:hashmap comparator) '()))
        ((transaction nstore pattern config)
         (assume (= (length pattern) (nstore-n nstore)))
         (%from transaction nstore pattern (168:hashmap comparator) config))))

    (define (pattern-bind pattern seed)
      ;; Return a pattern where variables that have a binding in SEED
      ;; are replaced with the associated value. In practice, most of
      ;; the time, it is the same pattern with less variables.
      (map (lambda (item) (or (and (nstore-var? item)
                                   (168:hashmap-ref/default seed
                                                        (nstore-var-name item)
                                                        #f))
                              item))
           pattern))

    (define (gconcatenate generator)
      ;; Return a generator that yields the elements of the generators
      ;; produced by the given GENERATOR. Similar to gflatten but
      ;; GENERATOR contains other generators instead of lists.
      (let ((state eof-object))
        (lambda ()
          (let ((value (state)))
            (if (eof-object? value)
                (let loop ((new (generator)))
                  (if (eof-object? new)
                      new
                      (let ((value (new)))
                        (if (eof-object? value)
                            (loop (generator))
                            (begin (set! state new)
                                   value)))))
                value)))))

    (define nstore-where
      (lambda (transaction nstore pattern)
        (assume (= (length pattern) (nstore-n nstore)))
        (lambda (from)
          (gconcatenate
           (gmap (lambda (bindings) (%from transaction
                                           nstore
                                           (pattern-bind pattern bindings)
                                           bindings
                                           '()))
                 from)))))

    (define-syntax nstore-query
      (syntax-rules ()
        ((_ value) value)
        ((_ value f rest ...)
         (nstore-query (f value) rest ...))))
))
