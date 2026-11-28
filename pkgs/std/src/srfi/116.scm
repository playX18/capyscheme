;;; SRFI 116: Immutable list library.
;;;
;;; An ipair is a record with an immutable car and cdr, and an ilist is '() or a chain of ipairs.
;;; The record type is disjoint from pairs, so `ipair?` is false for ordinary pairs. Procedures
;;; that build lists allocate fresh ipairs and share the tail where the SRFI allows it. The
;;; traversals use fixnum counters, and the procedures with one ilist argument call no
;;; procedures other than the one they are given.
;;;
;;; Deviations from the specification:
;;; - `ilist-tabulate` and `iiota` are built from the usual loops; the element order of the
;;;   calls to `init-proc` is the reverse of the list order.
;;; - `gtree->itree`, `gtree->tree`, `ipair-comparator`, `ilist-comparator` and the comparator
;;;   constructors are not provided: they need SRFI 128 comparator objects built around ilists.
;;; - The `iq` reader syntax is not provided (Capy's reader cannot be extended).
;;; - `ilist?` is true for proper and dotted ilists.
(library (srfi 116)
  (export ipair xipair ipair* ilist make-ilist ilist-tabulate ilist-copy iiota
          proper-ilist? ilist? dotted-ilist? ipair? null-ilist? not-ipair? ilist=
          icar icdr icaar icadr icdar icddr icaaar icaadr icadar icaddr icdaar icdadr icddar icdddr icaaaar icaaadr icaadar icaaddr icadaar icadadr icaddar icadddr icdaaar icdaadr icdadar icdaddr icddaar icddadr icdddar icddddr
          ifirst isecond ithird ifourth ififth isixth iseventh ieighth ininth itenth
          icar+icdr ilist-ref itake idrop ilist-tail itake-right idrop-right isplit-at
          ilast last-ipair ilength iappend iconcatenate ireverse iappend-reverse izip
          iunzip1 iunzip2 iunzip3 iunzip4 iunzip5 icount
          ifold ifold-right ipair-fold ipair-fold-right ireduce ireduce-right
          iunfold iunfold-right imap ifor-each iappend-map ipair-for-each
          ifilter-map imap-in-order ifilter ipartition iremove
          imember imemq imemv ifind ifind-tail iany ievery ilist-index
          itake-while idrop-while ispan ibreak
          idelete idelete-duplicates iassoc iassq iassv ialist-cons ialist-delete
          replace-icar replace-icdr pair->ipair ipair->pair
          list->ilist ilist->list tree->itree itree->tree iapply)
  (import (rnrs))

  (define-record-type (ipair-rec %make-ipair ipair?)
    (fields (immutable kar icar) (immutable kdr icdr)))

  (define (ipair a d) (%make-ipair a d))
  (define (xipair d a) (%make-ipair a d))
  (define (null-ilist? x) (null? x))
  (define (not-ipair? x) (not (ipair? x)))

  (define (ipair* first . rest)
    (if (null? rest)
        first
        (%make-ipair first (apply ipair* rest))))

  (define (ilist . elts) (list->ilist elts))

  (define (make-ilist n . maybe-fill)
    (let ([fill (if (null? maybe-fill) #f (car maybe-fill))])
      (let loop ([i 0] [acc '()])
        (if (fx>=? i n) acc (loop (fx+ i 1) (%make-ipair fill acc))))))

  (define (ilist-tabulate n init-proc)
    (let loop ([i (fx- n 1)] [acc '()])
      (if (fx<? i 0) acc (loop (fx- i 1) (%make-ipair (init-proc i) acc)))))

  (define iiota
    (case-lambda
      [(count) (iiota count 0 1)]
      [(count start) (iiota count start 1)]
      [(count start step)
       (let loop ([i (fx- count 1)] [acc '()])
         (if (fx<? i 0)
             acc
             (loop (fx- i 1) (%make-ipair (+ start (* i step)) acc))))]))

  (define (ilist-copy dilist)
    (let loop ([x dilist])
      (if (ipair? x) (%make-ipair (icar x) (loop (icdr x))) x)))

  (define (proper-ilist? x)
    (let loop ([x x])
      (cond [(null? x) #t]
            [(ipair? x) (loop (icdr x))]
            [else #f])))

  (define (dotted-ilist? x)
    (let loop ([x x])
      (cond [(null? x) #f]
            [(ipair? x) (loop (icdr x))]
            [else #t])))

  (define (ilist? x) (or (null? x) (ipair? x)))

  (define (ilist= elt= . ilists)
    (or (null? ilists)
        (let loop ([ls ilists])
          (or (null? (cdr ls))
              (and (ilist2= elt= (car ls) (cadr ls))
                   (loop (cdr ls)))))))

  (define (ilist2= elt= a b)
    (cond [(and (null? a) (null? b)) #t]
          [(and (ipair? a) (ipair? b))
           (and (elt= (icar a) (icar b)) (ilist2= elt= (icdr a) (icdr b)))]
          [else #f]))

  (define (icaar p) (icar (icar p)))
  (define (icadr p) (icar (icdr p)))
  (define (icdar p) (icdr (icar p)))
  (define (icddr p) (icdr (icdr p)))
  (define (icaaar p) (icar (icar (icar p))))
  (define (icaadr p) (icar (icar (icdr p))))
  (define (icadar p) (icar (icdr (icar p))))
  (define (icaddr p) (icar (icdr (icdr p))))
  (define (icdaar p) (icdr (icar (icar p))))
  (define (icdadr p) (icdr (icar (icdr p))))
  (define (icddar p) (icdr (icdr (icar p))))
  (define (icdddr p) (icdr (icdr (icdr p))))
  (define (icaaaar p) (icar (icar (icar (icar p)))))
  (define (icaaadr p) (icar (icar (icar (icdr p)))))
  (define (icaadar p) (icar (icar (icdr (icar p)))))
  (define (icaaddr p) (icar (icar (icdr (icdr p)))))
  (define (icadaar p) (icar (icdr (icar (icar p)))))
  (define (icadadr p) (icar (icdr (icar (icdr p)))))
  (define (icaddar p) (icar (icdr (icdr (icar p)))))
  (define (icadddr p) (icar (icdr (icdr (icdr p)))))
  (define (icdaaar p) (icdr (icar (icar (icar p)))))
  (define (icdaadr p) (icdr (icar (icar (icdr p)))))
  (define (icdadar p) (icdr (icar (icdr (icar p)))))
  (define (icdaddr p) (icdr (icar (icdr (icdr p)))))
  (define (icddaar p) (icdr (icdr (icar (icar p)))))
  (define (icddadr p) (icdr (icdr (icar (icdr p)))))
  (define (icdddar p) (icdr (icdr (icdr (icar p)))))
  (define (icddddr p) (icdr (icdr (icdr (icdr p)))))

  (define (ifirst p) (icar p))
  (define (isecond p) (icadr p))
  (define (ithird p) (icaddr p))
  (define (ifourth p) (icar (icdddr p)))
  (define (ififth p) (icar (icdr (icdddr p))))
  (define (isixth p) (icar (icddr (icdddr p))))
  (define (iseventh p) (icar (idrop p 6)))
  (define (ieighth p) (icar (idrop p 7)))
  (define (ininth p) (icar (idrop p 8)))
  (define (itenth p) (icar (idrop p 9)))

  (define (icar+icdr p) (values (icar p) (icdr p)))

  (define (ilist-ref ilist i) (icar (idrop ilist i)))

  (define (itake x i)
    (if (fx=? i 0)
        '()
        (%make-ipair (icar x) (itake (icdr x) (fx- i 1)))))

  (define (idrop x i)
    (let loop ([x x] [i i])
      (if (fx=? i 0) x (loop (icdr x) (fx- i 1)))))

  (define (ilist-tail x i) (idrop x i))

  (define (itake-right dilist i)
    (let loop ([lead (idrop dilist i)] [lag dilist])
      (if (ipair? lead) (loop (icdr lead) (icdr lag)) lag)))

  (define (idrop-right dilist i)
    (let ([n (ilength-of-prefix dilist i)])
      (itake dilist n)))

  ;; The number of ipairs of DILIST left after dropping I of them from the end.
  (define (ilength-of-prefix dilist i)
    (fx- (ilength-dotted dilist) i))

  (define (ilength-dotted x)
    (let loop ([x x] [n 0])
      (if (ipair? x) (loop (icdr x) (fx+ n 1)) n)))

  (define (isplit-at x i) (values (itake x i) (idrop x i)))

  (define (last-ipair ipair)
    (let loop ([p ipair])
      (if (ipair? (icdr p)) (loop (icdr p)) p)))

  (define (ilast ipair) (icar (last-ipair ipair)))

  (define (ilength ilist)
    (let loop ([x ilist] [n 0])
      (if (ipair? x) (loop (icdr x) (fx+ n 1)) n)))

  (define (iappend . ilists)
    (cond [(null? ilists) '()]
          [(null? (cdr ilists)) (car ilists)]
          [else
           (let loop ([x (car ilists)])
             (if (ipair? x)
                 (%make-ipair (icar x) (loop (icdr x)))
                 (apply iappend (cdr ilists))))]))

  (define (iconcatenate ilists) (apply iappend (ilist->list ilists)))

  (define (ireverse ilist) (iappend-reverse ilist '()))

  (define (iappend-reverse rev-head tail)
    (let loop ([x rev-head] [acc tail])
      (if (ipair? x) (loop (icdr x) (%make-ipair (icar x) acc)) acc)))

  (define (izip . ilists) (apply imap ilist ilists))

  (define (iunzip1 ilist) (imap icar ilist))
  (define (iunzip2 ilist) (values (imap icar ilist) (imap cadr-of ilist)))
  (define (iunzip3 ilist) (values (imap icar ilist) (imap cadr-of ilist) (imap caddr-of ilist)))
  (define (iunzip4 ilist)
    (values (imap icar ilist) (imap cadr-of ilist) (imap caddr-of ilist) (imap cadddr-of ilist)))
  (define (iunzip5 ilist)
    (values (imap icar ilist) (imap cadr-of ilist) (imap caddr-of ilist) (imap cadddr-of ilist)
            (imap (lambda (x) (icar (idrop x 4))) ilist)))

  (define (cadr-of x) (icar (icdr x)))
  (define (caddr-of x) (icar (icdr (icdr x))))
  (define (cadddr-of x) (icar (icdr (icdr (icdr x)))))

  (define (icount pred . ilists)
    (apply ifold (lambda args (if (apply pred (drop-last args)) (+ (last args) 1) (last args)))
           0 ilists))

  (define (drop-last args)
    (if (null? (cdr args)) '() (cons (car args) (drop-last (cdr args)))))

  (define (last args) (if (null? (cdr args)) (car args) (last (cdr args))))

  ;; The heads of ILISTS, one from each, or #f when any is '().
  (define (heads ilists)
    (let loop ([ls ilists] [acc '()])
      (cond [(null? ls) (reverse acc)]
            [(ipair? (car ls)) (loop (cdr ls) (cons (icar (car ls)) acc))]
            [else #f])))

  (define (tails ilists) (map icdr ilists))

  (define (any-null? ilists)
    (let loop ([ls ilists])
      (and (pair? ls) (or (not (ipair? (car ls))) (loop (cdr ls))))))

  (define ifold
    (case-lambda
      [(kons knil ilist)
       (let loop ([x ilist] [acc knil])
         (if (ipair? x) (loop (icdr x) (kons (icar x) acc)) acc))]
      [(kons knil . ilists)
       (let loop ([ls ilists] [acc knil])
         (if (any-null? ls)
             acc
             (loop (tails ls) (apply kons (append (heads ls) (list acc))))))]))

  (define (ifold-right kons knil . ilists)
    (let rec ([ls ilists])
      (if (any-null? ls)
          knil
          (apply kons (append (heads ls) (list (rec (tails ls))))))))

  (define (ipair-fold kons knil . ilists)
    (let loop ([ls ilists] [acc knil])
      (if (any-null? ls)
          acc
          (loop (tails ls) (apply kons (append ls (list acc)))))))

  (define (ipair-fold-right kons knil . ilists)
    (let rec ([ls ilists])
      (if (any-null? ls)
          knil
          (apply kons (append ls (list (rec (tails ls))))))))

  (define (ireduce f ridentity ilist)
    (if (ipair? ilist) (ifold f (icar ilist) (icdr ilist)) ridentity))

  (define (ireduce-right f ridentity ilist)
    (if (ipair? ilist)
        (let rec ([x ilist])
          (if (ipair? (icdr x))
              (f (icar x) (rec (icdr x)))
              (icar x)))
        ridentity))

  (define iunfold
    (case-lambda
      [(p f g seed) (iunfold p f g seed (lambda (x) '()))]
      [(p f g seed tail-gen)
       (let rec ([seed seed])
         (if (p seed)
             (tail-gen seed)
             (%make-ipair (f seed) (rec (g seed)))))]))

  (define iunfold-right
    (case-lambda
      [(p f g seed) (iunfold-right p f g seed '())]
      [(p f g seed tail)
       (let loop ([seed seed] [acc tail])
         (if (p seed)
             acc
             (loop (g seed) (%make-ipair (f seed) acc))))]))

  (define imap
    (case-lambda
      [(proc ilist)
       (let rec ([x ilist])
         (if (ipair? x) (%make-ipair (proc (icar x)) (rec (icdr x))) '()))]
      [(proc . ilists)
       (let rec ([ls ilists])
         (if (any-null? ls)
             '()
             (%make-ipair (apply proc (heads ls)) (rec (tails ls)))))]))

  (define (imap-in-order proc . ilists) (apply imap proc ilists))

  (define ifor-each
    (case-lambda
      [(proc ilist)
       (let loop ([x ilist])
         (when (ipair? x) (proc (icar x)) (loop (icdr x))))]
      [(proc . ilists)
       (let loop ([ls ilists])
         (unless (any-null? ls)
           (apply proc (heads ls))
           (loop (tails ls))))]))

  (define (iappend-map f . ilists)
    (let rec ([ls ilists])
      (if (any-null? ls)
          '()
          (iappend (apply f (heads ls)) (rec (tails ls))))))

  (define (ipair-for-each proc . ilists)
    (let loop ([ls ilists])
      (unless (any-null? ls)
        (apply proc ls)
        (loop (tails ls)))))

  (define (ifilter-map f . ilists)
    (let rec ([ls ilists])
      (if (any-null? ls)
          '()
          (let ([v (apply f (heads ls))])
            (if v (%make-ipair v (rec (tails ls))) (rec (tails ls)))))))

  (define (ifilter pred ilist)
    (let rec ([x ilist])
      (cond [(not (ipair? x)) '()]
            [(pred (icar x)) (%make-ipair (icar x) (rec (icdr x)))]
            [else (rec (icdr x))])))

  (define (iremove pred ilist) (ifilter (lambda (x) (not (pred x))) ilist))

  (define (ipartition pred ilist)
    (values (ifilter pred ilist) (iremove pred ilist)))

  (define imember
    (case-lambda
      [(x ilist) (imember x ilist equal?)]
      [(x ilist =)
       (let loop ([l ilist])
         (cond [(not (ipair? l)) #f]
               [(= x (icar l)) l]
               [else (loop (icdr l))]))]))

  (define (imemq x ilist) (imember x ilist eq?))
  (define (imemv x ilist) (imember x ilist eqv?))

  (define (ifind pred ilist)
    (let loop ([l ilist])
      (cond [(not (ipair? l)) #f]
            [(pred (icar l)) (icar l)]
            [else (loop (icdr l))])))

  (define (ifind-tail pred ilist)
    (let loop ([l ilist])
      (cond [(not (ipair? l)) #f]
            [(pred (icar l)) l]
            [else (loop (icdr l))])))

  (define (iany pred . ilists)
    (let loop ([ls ilists])
      (and (not (any-null? ls))
           (or (apply pred (heads ls)) (loop (tails ls))))))

  (define (ievery pred . ilists)
    (let loop ([ls ilists] [last #t])
      (if (any-null? ls)
          last
          (let ([v (apply pred (heads ls))])
            (and v (loop (tails ls) v))))))

  (define (ilist-index pred . ilists)
    (let loop ([ls ilists] [i 0])
      (cond [(any-null? ls) #f]
            [(apply pred (heads ls)) i]
            [else (loop (tails ls) (fx+ i 1))])))

  (define (itake-while pred ilist)
    (let rec ([x ilist])
      (if (and (ipair? x) (pred (icar x)))
          (%make-ipair (icar x) (rec (icdr x)))
          '())))

  (define (idrop-while pred ilist)
    (let loop ([x ilist])
      (if (and (ipair? x) (pred (icar x))) (loop (icdr x)) x)))

  (define (ispan pred ilist) (values (itake-while pred ilist) (idrop-while pred ilist)))

  (define (ibreak pred ilist) (ispan (lambda (x) (not (pred x))) ilist))

  (define idelete
    (case-lambda
      [(x ilist) (idelete x ilist equal?)]
      [(x ilist =) (ifilter (lambda (y) (not (= x y))) ilist)]))

  (define idelete-duplicates
    (case-lambda
      [(ilist) (idelete-duplicates ilist equal?)]
      [(ilist =)
       (let rec ([x ilist])
         (if (ipair? x)
             (%make-ipair (icar x) (rec (idelete (icar x) (icdr x) =)))
             '()))]))

  (define iassoc
    (case-lambda
      [(key ialist) (iassoc key ialist equal?)]
      [(key ialist =) (ifind (lambda (entry) (= key (icar entry))) ialist)]))

  (define (iassq key ialist) (iassoc key ialist eq?))
  (define (iassv key ialist) (iassoc key ialist eqv?))

  (define (ialist-cons key datum ialist) (%make-ipair (%make-ipair key datum) ialist))

  (define ialist-delete
    (case-lambda
      [(key ialist) (ialist-delete key ialist equal?)]
      [(key ialist =) (ifilter (lambda (entry) (not (= key (icar entry)))) ialist)]))

  (define (replace-icar p obj) (%make-ipair obj (icdr p)))
  (define (replace-icdr p obj) (%make-ipair (icar p) obj))

  (define (pair->ipair p) (if (pair? p) (%make-ipair (car p) (cdr p)) p))
  (define (ipair->pair p) (if (ipair? p) (cons (icar p) (icdr p)) p))

  (define (list->ilist flist)
    (let loop ([l flist])
      (if (pair? l) (%make-ipair (car l) (loop (cdr l))) l)))

  (define (ilist->list dilist)
    (let loop ([x dilist])
      (if (ipair? x) (cons (icar x) (loop (icdr x))) x)))

  (define (tree->itree object)
    (cond [(pair? object) (%make-ipair (tree->itree (car object)) (tree->itree (cdr object)))]
          [else object]))

  (define (itree->tree object)
    (cond [(ipair? object) (cons (itree->tree (icar object)) (itree->tree (icdr object)))]
          [else object]))

  (define (iapply procedure . args)
    (apply procedure
           (let loop ([a args])
             (if (null? (cdr a))
                 (ilist->list (car a))
                 (cons (car a) (loop (cdr a)))))))
  )
