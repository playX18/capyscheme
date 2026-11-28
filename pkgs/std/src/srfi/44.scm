;;; SRFI 44: Collections (partial).
;;;
;;; Lists, vectors and strings are the collection types here. Constructors and predicates are
;;; the R6RS builtins under their SRFI names. The generic fold protocol is implemented as the
;;; SRFI describes it: a fold function receives an element and the seeds and returns a proceed
;;; flag followed by the new seeds. Operations that the SRFI makes optional for mutable
;;; collections, and the bag, set, map and sequence families, are not provided.
;;;
;;; Deviations from the specification:
;;; - Only the collection types list, vector and string are provided. Bags, sets, maps,
;;;   alist-maps, flexible sequences, insert-at and delete-at are not provided.
;;; - Only the operations listed in the exports are provided; `*-delete`, `*-union` and the
;;;   other set operations of the SRFI are absent.
;;; - The equivalence functions are eqv?; the SRFI's element-equivalence arguments to
;;;   list=, vector= and string= are honoured, but the *-count and *-contains? procedures
;;;   use eqv?.
;;; - The functional update procedures (list-set, vector-set, string-set) copy the collection.
;;;   The bang forms mutate it in place.
(library (srfi 44)
  (export
    ;; generic
    collection? collection-name collection-fold-left collection-fold-right
    ;; builtins re-exported under their SRFI names
    list vector string list? vector? string? make-vector make-string
    ;; lists
    list-size list-empty? list-contains? list-count list-ref list-get-any list-get-left
    list-get-right list-add list-insert-left list-insert-right list-delete-left
    list-delete-right list-set list-set! list-copy list-clear list-fold-left list-fold-right
    list-equivalence-function list=
    ;; vectors
    vector-size vector-empty? vector-contains? vector-count vector-ref vector-get-any
    vector-get-left vector-get-right vector-set vector-set! vector-copy vector-fold-left
    vector-fold-right vector-equivalence-function vector=
    ;; strings
    string-size string-empty? string-contains? string-count string-ref string-get-any
    string-get-left string-get-right string-set string-set! string-copy string-fold-left
    string-fold-right string-equivalence-function string=)
  (import
    (except (rnrs) vector-ref vector-set! string-ref string-copy list-ref)
    (prefix (only (rnrs) vector-ref vector-set! string-ref) r6:)
    (prefix (only (rnrs mutable-strings) string-set!) r6:))

  ;; Shared helpers.

  (define (%absent thunk) (if thunk (thunk) #f))

  (define (%range-error who obj i)
    (assertion-violation who "index out of range" obj i))

  ;; Fold over the elements of a sequence given by a step procedure. step takes the state and
  ;; returns the next element and state, or #f when there are none. The proceed flag of F
  ;; stops the enumeration.
  (define (%fold-with items f seeds)
    (let loop ((items items) (seeds seeds))
      (if (null? items)
          (apply values seeds)
          (call-with-values
            (lambda () (apply f (car items) seeds))
            (lambda (proceed . new-seeds)
              (if proceed
                  (loop (cdr items) new-seeds)
                  (apply values new-seeds)))))))

  (define (%vector-fold-left v f seeds)
    (let ((n (vector-length v)))
      (let loop ((i 0) (seeds seeds))
        (if (fx=? i n)
            (apply values seeds)
            (call-with-values
              (lambda () (apply f (vector-ref v i) seeds))
              (lambda (proceed . new-seeds)
                (if proceed
                    (loop (fx+ i 1) new-seeds)
                    (apply values new-seeds))))))))

  (define (%vector-fold-right v f seeds)
    (let loop ((i (fx- (vector-length v) 1)) (seeds seeds))
      (if (fx<? i 0)
          (apply values seeds)
          (call-with-values
            (lambda () (apply f (vector-ref v i) seeds))
            (lambda (proceed . new-seeds)
              (if proceed
                  (loop (fx- i 1) new-seeds)
                  (apply values new-seeds)))))))

  (define (string->vector s)
    (let* ((n (string-length s)) (v (make-vector n)))
      (let loop ((i 0))
        (if (fx=? i n) v
            (begin (r6:vector-set! v i (r6:string-ref s i)) (loop (fx+ i 1)))))))

  (define (%string-fold-left s f seeds)
    (%vector-fold-left (string->vector s) f seeds))

  (define (%string-fold-right s f seeds)
    (%vector-fold-right (string->vector s) f seeds))

  ;; Generic collections.

  (define (collection? obj) (or (list? obj) (vector? obj) (string? obj)))

  (define (collection-name obj)
    (cond ((list? obj) 'list)
          ((vector? obj) 'vector)
          ((string? obj) 'string)
          (else (assertion-violation 'collection-name "not a collection" obj))))

  (define (collection-fold-left c f . seeds)
    (cond ((list? c) (%fold-with c f seeds))
          ((vector? c) (%vector-fold-left c f seeds))
          ((string? c) (%string-fold-left c f seeds))
          (else (assertion-violation 'collection-fold-left "not a collection" c))))

  (define (collection-fold-right c f . seeds)
    (cond ((list? c) (%fold-with (reverse c) f seeds))
          ((vector? c) (%vector-fold-right c f seeds))
          ((string? c) (%string-fold-right c f seeds))
          (else (assertion-violation 'collection-fold-right "not a collection" c))))

  ;; Lists.

  (define (list-size l) (length l))
  (define (list-empty? l) (null? l))
  (define (list-contains? l v) (and (memv v l) #t))
  (define (list-count l v)
    (let loop ((l l) (n 0))
      (cond ((null? l) n)
            ((eqv? (car l) v) (loop (cdr l) (+ n 1)))
            (else (loop (cdr l) n)))))

  (define (list-ref l i . thunk)
    (cond ((and (integer? i) (exact? i) (>= i 0) (< i (length l)))
           (car (list-tail l i)))
          ((pair? thunk) ((car thunk)))
          (else (%range-error 'list-ref l i))))

  (define (list-get-any l . thunk)
    (if (null? l) (%absent (and (pair? thunk) (car thunk))) (car l)))
  (define (list-get-left l . thunk)
    (if (null? l) (%absent (and (pair? thunk) (car thunk))) (car l)))
  (define (list-get-right l . thunk)
    (if (null? l) (%absent (and (pair? thunk) (car thunk))) (car (last-pair* l))))

  (define (last-pair* l)
    (if (null? (cdr l)) l (last-pair* (cdr l))))

  (define (list-add l v) (append l (list v)))
  (define (list-insert-left l v) (cons v l))
  (define (list-insert-right l v) (append l (list v)))

  (define (list-delete-left l)
    (if (null? l)
        (assertion-violation 'list-delete-left "empty list" l)
        (values (cdr l) (car l))))
  (define (list-delete-right l)
    (if (null? l)
        (assertion-violation 'list-delete-right "empty list" l)
        (let ((v (car (last-pair* l))))
          (values (reverse (cdr (reverse l))) v))))

  (define (list-set l i v)
    (if (and (integer? i) (exact? i) (>= i 0) (< i (length l)))
        (let loop ((l l) (i i))
          (if (eqv? i 0)
              (cons v (cdr l))
              (cons (car l) (loop (cdr l) (- i 1)))))
        (%range-error 'list-set l i)))

  (define (list-set! l i v)
    (if (and (integer? i) (exact? i) (>= i 0) (< i (length l)))
        (set-car! (list-tail l i) v)
        (%range-error 'list-set! l i))
    l)

  (define (list-copy l . range)
    (if (null? range)
        (list-copy-plain l)
        (let* ((start (car range))
               (end (if (pair? (cdr range)) (cadr range) (length l))))
          (list-copy-plain (list-head (list-tail l start) (- end start))))))

  (define (list-copy-plain l) (append l '()))

  ;; The first n elements of l, as a fresh list.
  (define (list-head l n)
    (if (fx=? n 0) '() (cons (car l) (list-head (cdr l) (fx- n 1)))))

  (define (list-clear l) '())

  (define (list-fold-left l f . seeds) (%fold-with l f seeds))
  (define (list-fold-right l f . seeds) (%fold-with (reverse l) f seeds))

  (define (list-equivalence-function l) eqv?)

  (define (list= elt= . lists)
    (or (null? lists)
        (let loop ((ls lists))
          (or (null? (cdr ls))
              (and (lists-equal2? elt= (car ls) (cadr ls))
                   (loop (cdr ls)))))))

  (define (lists-equal2? elt= a b)
    (cond ((null? a) (null? b))
          ((null? b) #f)
          ((elt= (car a) (car b)) (lists-equal2? elt= (cdr a) (cdr b)))
          (else #f)))

  ;; Vectors.

  (define (vector-size v) (vector-length v))
  (define (vector-empty? v) (fx=? (vector-length v) 0))
  (define (vector-contains? v x)
    (let ((n (vector-length v)))
      (let loop ((i 0))
        (and (fx<? i n)
             (or (eqv? (vector-ref v i) x) (loop (fx+ i 1)))))))
  (define (vector-count v x)
    (let ((n (vector-length v)))
      (let loop ((i 0) (c 0))
        (if (fx=? i n)
            c
            (loop (fx+ i 1) (if (eqv? (vector-ref v i) x) (+ c 1) c))))))

  (define (vector-ref v i . thunk)
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (vector-length v)))
        (r6:vector-ref v i)
        (if (pair? thunk) ((car thunk)) (%range-error 'vector-ref v i))))

  (define (vector-get-any v . thunk)
    (if (fx=? (vector-length v) 0) (%absent (and (pair? thunk) (car thunk))) (r6:vector-ref v 0)))
  (define (vector-get-left v . thunk)
    (if (fx=? (vector-length v) 0) (%absent (and (pair? thunk) (car thunk))) (r6:vector-ref v 0)))
  (define (vector-get-right v . thunk)
    (let ((n (vector-length v)))
      (if (fx=? n 0)
          (%absent (and (pair? thunk) (car thunk)))
          (r6:vector-ref v (fx- n 1)))))

  (define (vector-set! v i x)
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (vector-length v)))
        (r6:vector-set! v i x)
        (%range-error 'vector-set! v i))
    v)

  (define (vector-set v i x)
    (vector-set! (vector-copy v) i x))

  (define (vector-copy v . range)
    (let* ((start (if (pair? range) (car range) 0))
           (end (if (and (pair? range) (pair? (cdr range))) (cadr range) (vector-length v)))
           (out (make-vector (- end start))))
      (let loop ((i start))
        (if (fx<? i end)
            (begin (r6:vector-set! out (fx- i start) (r6:vector-ref v i))
                   (loop (fx+ i 1)))
            out))))

  (define (vector-fold-left v f . seeds) (%vector-fold-left v f seeds))
  (define (vector-fold-right v f . seeds) (%vector-fold-right v f seeds))

  (define (vector-equivalence-function v) eqv?)

  (define (vector= elt= . vs)
    (or (null? vs)
        (let loop ((vs vs))
          (or (null? (cdr vs))
              (and (vectors-equal2? elt= (car vs) (cadr vs))
                   (loop (cdr vs)))))))

  (define (vectors-equal2? elt= a b)
    (and (fx=? (vector-length a) (vector-length b))
         (let ((n (vector-length a)))
           (let loop ((i 0))
             (or (fx=? i n)
                 (and (elt= (r6:vector-ref a i) (r6:vector-ref b i))
                      (loop (fx+ i 1))))))))

  ;; Strings.

  (define (string-size s) (string-length s))
  (define (string-empty? s) (fx=? (string-length s) 0))
  (define (string-contains? s c) (and (memv c (string->list s)) #t))
  (define (string-count s c)
    (let ((n (string-length s)))
      (let loop ((i 0) (k 0))
        (if (fx=? i n)
            k
            (loop (fx+ i 1) (if (char=? (string-ref s i) c) (+ k 1) k))))))

  (define (string-ref s i . thunk)
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s)))
        (r6:string-ref s i)
        (if (pair? thunk) ((car thunk)) (%range-error 'string-ref s i))))

  (define (string-get-any s . thunk)
    (if (fx=? (string-length s) 0)
        (%absent (and (pair? thunk) (car thunk)))
        (r6:string-ref s 0)))
  (define (string-get-left s . thunk)
    (if (fx=? (string-length s) 0)
        (%absent (and (pair? thunk) (car thunk)))
        (r6:string-ref s 0)))
  (define (string-get-right s . thunk)
    (let ((n (string-length s)))
      (if (fx=? n 0)
          (%absent (and (pair? thunk) (car thunk)))
          (r6:string-ref s (fx- n 1)))))

  (define (string-set! s i c)
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s)))
        (r6:string-set! s i c)
        (%range-error 'string-set! s i))
    s)

  (define (string-set s i c)
    (string-set! (string-copy s) i c))

  (define (string-copy s . range)
    (let* ((start (if (pair? range) (car range) 0))
           (end (if (and (pair? range) (pair? (cdr range))) (cadr range) (string-length s)))
           (out (make-string (- end start))))
      (let loop ((i start))
        (if (fx<? i end)
            (begin (r6:string-set! out (fx- i start) (r6:string-ref s i))
                   (loop (fx+ i 1)))
            out))))

  (define (string-fold-left s f . seeds) (%string-fold-left s f seeds))
  (define (string-fold-right s f . seeds) (%string-fold-right s f seeds))

  (define (string-equivalence-function s) char=?)

  (define (string= elt= . ss)
    (or (null? ss)
        (let loop ((ss ss))
          (or (null? (cdr ss))
              (and (vectors-equal2? elt= (string->vector (car ss)) (string->vector (cadr ss)))
                   (loop (cdr ss)))))))
)
