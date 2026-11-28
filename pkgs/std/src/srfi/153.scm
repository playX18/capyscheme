;;; SRFI 153: Ordered sets.
;;;
;;; Purely functional sorted sets layered on SRFI 128 comparators. The elements are kept as a
;;; sorted list without duplicates, so the operations are linear in the set size.
;;;
;;; Deviations from the specification: none known.
(library (srfi 153)
  (export oset oset/ordered oset-unfold oset-unfold/ordered oset-accumulate oset? oset-contains? oset-empty?
          oset-disjoint? oset-member oset-element-comparator oset-adjoin oset-adjoin/replace oset-delete oset-delete-all oset-pop
          oset-pop/reverse oset-size oset-find oset-count oset-any? oset-every? oset-map oset-map/monotone
          oset-for-each oset-fold oset-fold/reverse oset-filter oset-remove oset-partition oset->list list->oset
          list->oset/ordered oset=? oset<? oset>? oset<=? oset>=? oset-union oset-intersection
          oset-difference oset-xor oset-min-element oset-max-element oset-element-predecessor oset-element-successor oset-range= oset-range<
          oset-range> oset-range<= oset-range>= oset-split oset-catenate)
  (import (scheme base) (srfi 128))

    (define-record-type %oset
      (%raw-oset comparator elements)
      oset?
      (comparator %oset-comparator)
      (elements %oset-elements))

    (define (%check-oset o who)
      (unless (oset? o) (error who "not an oset" o)))

    (define (%ordering comp)
      (let ((lt (comparator-ordering-predicate comp)))
        (unless (procedure? lt)
          (error "srfi-153: comparator provides no ordering predicate" comp))
        lt))

    (define (%check-type comp x)
      (comparator-check-type comp x))

    (define (%insert-sorted comp lt elts x replace?)
      ;; Insert x into sorted deduped elts; existing prevails unless replace?.
      (let loop ((es elts) (acc '()))
        (cond ((null? es)
               (reverse (cons x acc)))
              ((=? comp x (car es))
               (append (reverse acc) (if replace? (cons x (cdr es)) es)))
              ((lt x (car es))
               (append (reverse acc) (cons x es)))
              (else
               (loop (cdr es) (cons (car es) acc))))))

    (define (%sort-dedup comp elts)
      ;; Stable: first occurrence prevails.
      (let ((lt (%ordering comp)))
        (let loop ((es elts) (acc '()))
          (if (null? es)
              acc
              (begin (%check-type comp (car es))
                     (loop (cdr es)
                           (%insert-sorted comp lt acc (car es) #f)))))))

    (define (%ensure-ordered comp elts)
      ;; Signal an error unless elts are strictly increasing; dedups nothing.
      (let ((lt (%ordering comp))
            (eq (lambda (a b) (=? comp a b))))
        (for-each (lambda (x) (%check-type comp x)) elts)
        (let loop ((es elts))
          (when (and (pair? es) (pair? (cdr es)))
            (cond ((eq (car es) (car (cdr es)))
                   (error "srfi-153: duplicate element in ordered construction"
                          (car es)))
                  ((lt (car (cdr es)) (car es))
                   (error "srfi-153: elements not in order" es))
                  (else (loop (cdr es))))))
        elts))

    (define (%same-comparator who . osets)
      (for-each (lambda (o) (%check-oset o who)) osets)
      (let ((c (%oset-comparator (car osets))))
        (for-each (lambda (o)
                    (unless (eq? (%oset-comparator o) c)
                      (error who "osets have distinct comparators" o)))
                  (cdr osets))
        c))

    ;; Constructors
    (define (oset comparator . elements)
      (%raw-oset comparator (%sort-dedup comparator elements)))

    (define (oset/ordered comparator . elements)
      (%raw-oset comparator (%ensure-ordered comparator elements)))

    (define (list->oset comparator lst)
      (%raw-oset comparator (%sort-dedup comparator lst)))

    (define (list->oset/ordered comparator lst)
      (%raw-oset comparator (%ensure-ordered comparator lst)))

    (define (oset-unfold stop? mapper successor seed comparator)
      (let loop ((s seed) (acc '()))
        (if (stop? s)
            (%raw-oset comparator
                       (%sort-dedup comparator (reverse acc)))
            (loop (successor s) (cons (mapper s) acc)))))

    (define (oset-unfold/ordered stop? mapper successor seed comparator)
      (let loop ((s seed) (acc '()))
        (if (stop? s)
            (%raw-oset comparator
                       (%ensure-ordered comparator (reverse acc)))
            (loop (successor s) (cons (mapper s) acc)))))

    (define (oset-accumulate proc comparator . seeds)
      (let ((n (length seeds)))
        (define (finish acc)
          (%raw-oset comparator (%sort-dedup comparator (reverse acc))))
        (call/cc
         (lambda (return)
           (let loop ((ss seeds) (acc '()))
             (call-with-values
                 (lambda ()
                   (apply proc
                          (lambda vals (apply return (finish acc) vals))
                          ss))
               (lambda (elt . new-seeds)
                 (unless (= (length new-seeds) n)
                   (error "oset-accumulate: seed count changed" new-seeds))
                 (loop new-seeds (cons elt acc)))))))))

    ;; Predicates
    (define (oset-contains? o x)
      (%check-oset o 'oset-contains?)
      (let ((c (%oset-comparator o)))
        (let loop ((es (%oset-elements o)))
          (cond ((null? es) #f)
                ((=? c x (car es)) #t)
                (else (loop (cdr es)))))))

    (define (oset-empty? o)
      (%check-oset o 'oset-empty?)
      (null? (%oset-elements o)))

    (define (oset-disjoint? o1 o2)
      (let ((c (%same-comparator 'oset-disjoint? o1 o2)))
        (let loop ((es (%oset-elements o1)))
          (cond ((null? es) #t)
                ((oset-contains? o2 (car es)) #f)
                (else (loop (cdr es)))))))

    ;; Accessors
    (define (oset-member o x default)
      (%check-oset o 'oset-member)
      (let ((c (%oset-comparator o)))
        (let loop ((es (%oset-elements o)))
          (cond ((null? es) default)
                ((=? c x (car es)) (car es))
                (else (loop (cdr es)))))))

    (define (oset-element-comparator o)
      (%check-oset o 'oset-element-comparator)
      (%oset-comparator o))

    ;; Updaters
    (define (oset-adjoin o . elements)
      (%check-oset o 'oset-adjoin)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (for-each (lambda (x) (%check-type comp x)) elements)
          (%raw-oset comp
                     (fold-adjoin comp ord (%oset-elements o) elements #f)))))

    (define (oset-adjoin/replace o . elements)
      (%check-oset o 'oset-adjoin/replace)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (for-each (lambda (x) (%check-type comp x)) elements)
          (%raw-oset comp
                     (fold-adjoin comp ord (%oset-elements o) elements #t)))))

    (define (fold-adjoin c lt elts xs replace?)
      (if (null? xs)
          elts
          (fold-adjoin c lt
                       (%insert-sorted c lt elts (car xs) replace?)
                       (cdr xs) replace?)))

    (define (oset-delete o . elements)
      (%check-oset o 'oset-delete)
      (oset-delete-all o elements))

    (define (oset-delete-all o element-list)
      (%check-oset o 'oset-delete-all)
      (let ((c (%oset-comparator o)))
        (%raw-oset c (let loop ((es (%oset-elements o)))
                       (cond ((null? es) '())
                             ((member-of? c (car es) element-list)
                              (loop (cdr es)))
                             (else (cons (car es) (loop (cdr es)))))))))

    (define (member-of? c x lst)
      (cond ((null? lst) #f)
            ((=? c x (car lst)) #t)
            (else (member-of? c x (cdr lst)))))

    (define (oset-pop o . rest)
      (%check-oset o 'oset-pop)
      (let ((es (%oset-elements o)))
        (if (null? es)
            (if (pair? rest)
                ((car rest))
                (error "oset-pop: empty oset" o))
            (values (%raw-oset (%oset-comparator o) (cdr es)) (car es)))))

    (define (oset-pop/reverse o . rest)
      (%check-oset o 'oset-pop/reverse)
      (let ((es (%oset-elements o)))
        (if (null? es)
            (if (pair? rest)
                ((car rest))
                (error "oset-pop/reverse: empty oset" o))
            (let ((r (reverse es)))
              (values (%raw-oset (%oset-comparator o) (reverse (cdr r)))
                     (car r))))))

    ;; Whole oset
    (define (oset-size o)
      (%check-oset o 'oset-size)
      (length (%oset-elements o)))

    (define (oset-find pred o failure)
      (%check-oset o 'oset-find)
      (let loop ((es (%oset-elements o)))
        (cond ((null? es) (failure))
              ((pred (car es)) (car es))
              (else (loop (cdr es))))))

    (define (oset-count pred o)
      (%check-oset o 'oset-count)
      (let loop ((es (%oset-elements o)) (n 0))
        (cond ((null? es) n)
              ((pred (car es)) (loop (cdr es) (+ n 1)))
              (else (loop (cdr es) n)))))

    (define (oset-any? pred o)
      (%check-oset o 'oset-any?)
      (let loop ((es (%oset-elements o)))
        (cond ((null? es) #f)
              ((pred (car es)) #t)
              (else (loop (cdr es))))))

    (define (oset-every? pred o)
      (%check-oset o 'oset-every?)
      (let loop ((es (%oset-elements o)))
        (cond ((null? es) #t)
              ((pred (car es)) (loop (cdr es)))
              (else #f))))

    ;; Mapping and folding
    (define (oset-map proc comp o)
      (%check-oset o 'oset-map)
      (apply oset comp (map proc (%oset-elements o))))

    (define (oset-map/monotone proc comp o)
      (%check-oset o 'oset-map/monotone)
      (apply oset/ordered comp (map proc (%oset-elements o))))

    (define (oset-for-each proc o)
      (%check-oset o 'oset-for-each)
      (for-each proc (%oset-elements o)))

    (define (oset-fold proc nil o)
      (%check-oset o 'oset-fold)
      (let loop ((es (%oset-elements o)) (acc nil))
        (if (null? es) acc (loop (cdr es) (proc (car es) acc)))))

    (define (oset-fold/reverse proc nil o)
      (%check-oset o 'oset-fold/reverse)
      (let loop ((es (reverse (%oset-elements o))) (acc nil))
        (if (null? es) acc (loop (cdr es) (proc (car es) acc)))))

    (define (oset-filter pred o)
      (%check-oset o 'oset-filter)
      (%raw-oset (%oset-comparator o)
                 (let loop ((es (%oset-elements o)))
                   (cond ((null? es) '())
                         ((pred (car es)) (cons (car es) (loop (cdr es))))
                         (else (loop (cdr es)))))))

    (define (oset-remove pred o)
      (%check-oset o 'oset-remove)
      (oset-filter (lambda (x) (not (pred x))) o))

    (define (oset-partition pred o)
      (%check-oset o 'oset-partition)
      (let ((c (%oset-comparator o)))
        (let loop ((es (%oset-elements o)) (yes '()) (no '()))
          (cond ((null? es)
                 (values (%raw-oset c (reverse yes))
                         (%raw-oset c (reverse no))))
                ((pred (car es))
                 (loop (cdr es) (cons (car es) yes) no))
                (else
                 (loop (cdr es) yes (cons (car es) no)))))))

    ;; Conversion
    (define (oset->list o)
      (%check-oset o 'oset->list)
      (append (%oset-elements o) '()))

    ;; Subsets
    (define (oset=? . osets)
      (if (null? osets)
          #t
          (begin (%check-oset (car osets) 'oset=?)
                 (let ((e1 (%oset-elements (car osets))))
                   (let loop ((os (cdr osets)))
                     (cond ((null? os) #t)
                           ((not (oset? (car os)))
                            (error "oset=?: not an oset" (car os)))
                           ((not (eq? (%oset-comparator (car os))
                                      (%oset-comparator (car osets))))
                            #f)
                           ((not (same-elements? (car osets) (car os)))
                            #f)
                           (else (loop (cdr os)))))))))

    (define (same-elements? o1 o2)
      (let ((c (%oset-comparator o1)))
        (let loop ((a (%oset-elements o1)) (b (%oset-elements o2)))
          (cond ((and (null? a) (null? b)) #t)
                ((or (null? a) (null? b)) #f)
                ((=? c (car a) (car b)) (loop (cdr a) (cdr b)))
                (else #f)))))

    (define (oset-subset? o1 o2 proper?)
      (let ((c (%same-comparator 'oset-subset? o1 o2)))
        (let ((e1 (%oset-elements o1))
              (e2 (%oset-elements o2)))
          (and (let loop ((es e1))
                 (cond ((null? es) #t)
                       ((oset-contains? o2 (car es)) (loop (cdr es)))
                       (else #f)))
               (or (not proper?) (< (length e1) (length e2)))))))

    (define (oset<? . osets)
      (pairwise osets (lambda (a b) (oset-subset? a b #t))))
    (define (oset>? . osets)
      (pairwise osets (lambda (a b) (oset-subset? b a #t))))
    (define (oset<=? . osets)
      (pairwise osets (lambda (a b) (oset-subset? a b #f))))
    (define (oset>=? . osets)
      (pairwise osets (lambda (a b) (oset-subset? b a #f))))

    (define (pairwise osets rel)
      (or (null? osets)
          (null? (cdr osets))
          (and (rel (car osets) (car (cdr osets)))
               (pairwise (cdr osets) rel))))

    ;; Set theoretic operations
    (define (oset-union . osets)
      (if (null? osets)
          (error "oset-union: at least one oset required")
          (let ((c (apply %same-comparator 'oset-union osets)))
            (%raw-oset c (%sort-dedup c (append-map osets))))))

    (define (append-map osets)
      (if (null? osets)
          '()
          (append (%oset-elements (car osets))
                  (append-map (cdr osets)))))

    (define (oset-intersection . osets)
      (if (null? osets)
          (error "oset-intersection: at least one oset required")
          (let ((c (apply %same-comparator 'oset-intersection osets)))
            (%raw-oset c (let loop ((es (%oset-elements (car osets))))
                           (cond ((null? es) '())
                                 ((every-contains? (cdr osets) (car es))
                                  (cons (car es) (loop (cdr es))))
                                 (else (loop (cdr es)))))))))

    (define (every-contains? osets x)
      (or (null? osets)
          (and (oset-contains? (car osets) x)
               (every-contains? (cdr osets) x))))

    (define (oset-difference . osets)
      (if (null? osets)
          (error "oset-difference: at least one oset required")
          (let ((c (apply %same-comparator 'oset-difference osets)))
            (let ((rest (if (null? (cdr osets))
                            (%raw-oset c '())
                            (apply oset-union (cdr osets)))))
              (%raw-oset c (let loop ((es (%oset-elements (car osets))))
                             (cond ((null? es) '())
                                   ((oset-contains? rest (car es))
                                    (loop (cdr es)))
                                   (else (cons (car es) (loop (cdr es)))))))))))

    (define (oset-xor o1 o2)
      (let ((c (%same-comparator 'oset-xor o1 o2)))
        (oset-difference (oset-union o1 o2) (oset-intersection o1 o2))))

    ;; Single elements
    (define (oset-min-element o)
      (%check-oset o 'oset-min-element)
      (let ((es (%oset-elements o)))
        (if (null? es) (error "oset-min-element: empty oset" o) (car es))))

    (define (oset-max-element o)
      (%check-oset o 'oset-max-element)
      (let ((es (%oset-elements o)))
        (if (null? es)
            (error "oset-max-element: empty oset" o)
            (car (reverse es)))))

    (define (oset-element-predecessor o obj failure)
      (%check-oset o 'oset-element-predecessor)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (let loop ((es (%oset-elements o)) (best #f))
            (cond ((null? es)
                   (if best best (failure)))
                  ((=? comp (car es) obj)
                   (if best best (failure)))
                  ((ord (car es) obj)
                   (loop (cdr es) (car es)))
                  (else
                   (if best best (failure))))))))

    (define (oset-element-successor o obj failure)
      (%check-oset o 'oset-element-successor)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (let loop ((es (%oset-elements o)))
            (cond ((null? es) (failure))
                  ((=? comp (car es) obj)
                   (if (null? (cdr es)) (failure) (car (cdr es))))
                  ((ord obj (car es))
                   (car es))
                  (else (loop (cdr es))))))))

    ;; Dividing osets
    (define (%oset-range c es pred)
      (%raw-oset c (let loop ((xs es))
                     (cond ((null? xs) '())
                           ((pred (car xs)) (cons (car xs) (loop (cdr xs))))
                           (else (loop (cdr xs)))))))

    (define (oset-range= o obj)
      (%check-oset o 'oset-range=)
      (let ((c (%oset-comparator o)))
        (%oset-range c (%oset-elements o) (lambda (x) (=? c x obj)))))

    (define (oset-range< o obj)
      (%check-oset o 'oset-range<)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (%oset-range comp (%oset-elements o) (lambda (x) (ord x obj))))))

    (define (oset-range> o obj)
      (%check-oset o 'oset-range>)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (%oset-range comp (%oset-elements o) (lambda (x) (ord obj x))))))

    (define (oset-range<= o obj)
      (%check-oset o 'oset-range<=)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (%oset-range comp (%oset-elements o)
                       (lambda (x) (or (=? comp x obj) (ord x obj)))))))

    (define (oset-range>= o obj)
      (%check-oset o 'oset-range>=)
      (let ((comp (%oset-comparator o)))
        (let ((ord (%ordering comp)))
          (%oset-range comp (%oset-elements o)
                       (lambda (x) (or (=? comp x obj) (ord obj x)))))))

    (define (oset-split o obj)
      (%check-oset o 'oset-split)
      (values (oset-range< o obj)
              (oset-range<= o obj)
              (oset-range= o obj)
              (oset-range>= o obj)
              (oset-range> o obj)))

    (define (oset-catenate comp o1 element o2)
      (%check-oset o1 'oset-catenate)
      (%check-oset o2 'oset-catenate)
      (let ((all (append (%oset-elements o1) (list element)
                         (%oset-elements o2))))
        (%raw-oset comp (%ensure-ordered comp all)))))
