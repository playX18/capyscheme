;; The type lattice of the gradual type system. A type is a normal form with one slot per runtime
;; kind (a bitset of whole kinds, sorted literal and shape lists, a nominal set, a variable set).
;; Types are immutable; operations return an operand when it is already the answer.

(library (core types lattice)
  (export
    type? type-any? type-kinds type-lits type-shapes type-nominals type-vars
    any-type top-type nothing-type
    base-type kind-printing-order
    literal-type var-type nominal-type
    make-nominal nominal? nominal-name nominal-parent nominal-sealed? nominal-class?
    shape? shape-head shape-args shape-seq
    shape-type pair-type listof-type vectorof-type procedure-type values-type continuation-type
    make-seq seq? seq-req seq-opt seq-rest seq-kws
    make-kw kw? kw-name kw-type kw-required?
    type-join type-meet type-diff join-all meet-all
    type-leq? type-consistent-leq? type-disjoint? type-equal? type-compare
    type-empty? type-top?)
  (import (core) (only (capy)
      exact-integer? keyword->symbol keyword?))

  (define-syntax compare-chain
    (syntax-rules ()
      [(_ e) e]
      [(_ e rest ...) (let ([c e]) (if (eqv? c 0) (compare-chain rest ...) c))]))

  ;; Kinds. Index order is the printing order.

  (define (bit i) (bitwise-arithmetic-shift-left 1 i))
  (define k-fixnum (bit 0))
  (define k-bignum (bit 1))
  (define k-ratnum (bit 2))
  (define k-flonum (bit 3))
  (define k-compnum (bit 4))
  (define k-string (bit 5))
  (define k-char (bit 6))
  (define k-symbol (bit 7))
  (define k-keyword (bit 8))
  (define k-true (bit 9))
  (define k-false (bit 10))
  (define k-null (bit 11))
  (define k-eof (bit 12))
  (define k-unspecified (bit 13))
  (define k-bytevector (bit 14))
  (define k-port (bit 15))
  (define k-pair (bit 16))
  (define k-vector (bit 17))
  (define k-box (bit 18))
  (define k-hashtable (bit 19))
  (define k-promise (bit 20))
  (define k-stream (bit 21))
  (define k-parameter (bit 22))
  (define k-thread (bit 23))
  (define k-continuation (bit 24))
  (define k-prompt-tag (bit 25))
  (define k-procedure (bit 26))
  (define k-values (bit 27))
  (define k-object (bit 28))
  (define all-kinds (- (bit 29) 1))

  (define (bit-in? mask b) (not (eqv? 0 (bitwise-and mask b))))
  (define (bits-subset? a b) (eqv? 0 (bitwise-and a (bitwise-not b))))

  (define kind-printing-order
    (list
      (cons 'number (bitwise-ior k-fixnum k-bignum k-ratnum k-flonum k-compnum))
      (cons 'real (bitwise-ior k-fixnum k-bignum k-ratnum k-flonum))
      (cons 'rational (bitwise-ior k-fixnum k-bignum k-ratnum))
      (cons 'integer (bitwise-ior k-fixnum k-bignum))
      (cons 'exact-integer (bitwise-ior k-fixnum k-bignum))
      (cons 'boolean (bitwise-ior k-true k-false))
      (cons 'fixnum k-fixnum) (cons 'bignum k-bignum) (cons 'ratnum k-ratnum)
      (cons 'flonum k-flonum) (cons 'compnum k-compnum) (cons 'string k-string)
      (cons 'char k-char) (cons 'symbol k-symbol) (cons 'keyword k-keyword)
      (cons #t k-true) (cons #f k-false) (cons 'null k-null) (cons 'eof k-eof)
      (cons 'unspecified k-unspecified) (cons 'bytevector k-bytevector) (cons 'port k-port)
      (cons 'pair k-pair) (cons 'vector k-vector) (cons 'box k-box)
      (cons 'hashtable k-hashtable) (cons 'promise k-promise) (cons 'stream k-stream)
      (cons 'parameter k-parameter) (cons 'thread k-thread)
      (cons 'continuation k-continuation) (cons 'prompt-tag k-prompt-tag)
      (cons 'procedure k-procedure) (cons 'values k-values) (cons 'object k-object)))


  (define-record-type (ty make-ty type?)
    (fields dyn kinds lits shapes nominals vars))

  (define-record-type (shape new-shape shape?)
    (fields head args seq))

  (define-record-type (seq new-seq seq?)
    (fields req opt rest kws))

  (define-record-type (kw make-kw kw?)
    (fields name type required?))

  (define-record-type (nominal make-nominal nominal?)
    (fields name parent sealed? class?))

  (define type-any? ty-dyn)
  (define type-kinds ty-kinds)
  (define type-lits ty-lits)
  (define type-shapes ty-shapes)
  (define type-nominals ty-nominals)
  (define type-vars ty-vars)

  ;; Heads: kind bit, argument variances, and the variance of the parameter sequence.
  (define head-table
    (list
      (list 'pair k-pair '(co co) #f)
      (list 'nelist k-pair '(co) #f)
      (list 'vector k-vector '(inv) #f)
      (list 'box k-box '(inv) #f)
      (list 'hashtable k-hashtable '(inv inv) #f)
      (list 'promise k-promise '(co) #f)
      (list 'stream k-stream '(co) #f)
      (list 'parameter k-parameter '(inv) #f)
      (list 'thread k-thread '(co) #f)
      (list 'prompt-tag k-prompt-tag '(inv inv) #f)
      (list 'continuation k-continuation '() 'contra)
      (list 'procedure k-procedure '(co) 'contra)
      (list 'values k-values '() 'co)))

  (define (head-entry head) (assq head head-table))
  (define (head-bit head) (cadr (head-entry head)))
  (define (head-variances head) (caddr (head-entry head)))
  (define (head-seq-variance head) (cadddr (head-entry head)))
  (define (head-index head)
    (let loop ([es head-table] [i 0])
      (if (eq? (caar es) head) i (loop (cdr es) (+ i 1)))))
  (define (shape-bit s) (head-bit (shape-head s)))

  (define nothing-type (make-ty #f 0 '() '() '() '()))
  (define any-type (make-ty #t 0 '() '() '() '()))
  (define top-type (make-ty #f all-kinds '() '() '() '()))

  (define interned-kinds
    (map (lambda (e) (cons (cdr e) (make-ty #f (cdr e) '() '() '() '())))
      kind-printing-order))

  (define (base-type name)
    (case name
      [(any) any-type]
      [(top) top-type]
      [(nothing) nothing-type]
      [else
        (let ([e (assoc name kind-printing-order)])
          (and e (cdr (assv (cdr e) interned-kinds))))]))

  (define (type-empty? t)
    (and (not (ty-dyn t)) (eqv? 0 (ty-kinds t)) (null? (ty-lits t)) (null? (ty-shapes t))
      (null? (ty-nominals t)) (null? (ty-vars t))))

  (define (type-top? t) (eqv? (ty-kinds t) all-kinds))

  ;; Total order, used for equality and for canonical sorting.

  (define (compare-num a b) (cond [(< a b) -1] [(> a b) 1] [else 0]))
  (define (compare-str a b) (cond [(string<? a b) -1] [(string<? b a) 1] [else 0]))
  (define (compare-sym a b)
    (if (eq? a b) 0 (compare-str (symbol->string a) (symbol->string b))))
  (define (compare-bool a b) (compare-num (if a 1 0) (if b 1 0)))
  (define (compare-lists cmp xs ys)
    (cond
      [(null? xs) (if (null? ys) 0 -1)]
      [(null? ys) 1]
      [else (compare-chain (cmp (car xs) (car ys)) (compare-lists cmp (cdr xs) (cdr ys)))]))

  (define (lit-bit v)
    (cond
      [(fixnum? v) k-fixnum]
      [(exact-integer? v) k-bignum]
      [(char? v) k-char]
      [(string? v) k-string]
      [(keyword? v) k-keyword]
      [(symbol? v) k-symbol]
      [else #f]))

  (define (compare-lit a b)
    (compare-chain
      (compare-num (lit-bit a) (lit-bit b))
      (cond
        [(string? a) (compare-str a b)]
        [(char? a) (compare-num (char->integer a) (char->integer b))]
        [(keyword? a) (compare-sym (keyword->symbol a) (keyword->symbol b))]
        [(symbol? a) (compare-sym a b)]
        [else (compare-num a b)])))

  (define (compare-nominal a b) (compare-sym (nominal-name a) (nominal-name b)))

  (define (compare-kw a b)
    (compare-chain
      (compare-sym (keyword->symbol (kw-name a)) (keyword->symbol (kw-name b)))
      (compare-ty (kw-type a) (kw-type b))
      (compare-bool (kw-required? a) (kw-required? b))))

  (define (compare-opt-ty a b)
    (cond [(not a) (if b -1 0)] [(not b) 1] [else (compare-ty a b)]))

  (define (compare-seq a b)
    (cond
      [(not a) (if b -1 0)]
      [(not b) 1]
      [else
        (compare-chain
          (compare-lists compare-ty (seq-req a) (seq-req b))
          (compare-lists compare-ty (seq-opt a) (seq-opt b))
          (compare-opt-ty (seq-rest a) (seq-rest b))
          (compare-lists compare-kw (seq-kws a) (seq-kws b)))]))

  (define (compare-shape a b)
    (compare-chain
      (compare-num (head-index (shape-head a)) (head-index (shape-head b)))
      (compare-lists compare-ty (shape-args a) (shape-args b))
      (compare-seq (shape-seq a) (shape-seq b))))

  (define (compare-ty a b)
    (if (eq? a b)
      0
      (compare-chain
        (compare-bool (ty-dyn a) (ty-dyn b))
        (compare-num (ty-kinds a) (ty-kinds b))
        (compare-lists compare-lit (ty-lits a) (ty-lits b))
        (compare-lists compare-shape (ty-shapes a) (ty-shapes b))
        (compare-lists compare-nominal (ty-nominals a) (ty-nominals b))
        (compare-lists compare-sym (ty-vars a) (ty-vars b)))))

  (define type-compare compare-ty)
  (define (type-equal? a b) (eqv? 0 (compare-ty a b)))

  (define (sort-unique xs cmp)
    (if (or (null? xs) (null? (cdr xs)))
      xs
      (let loop ([xs (list-sort (lambda (a b) (< (cmp a b) 0)) xs)] [acc '()])
        (cond
          [(null? xs) (reverse acc)]
          [(and (pair? acc) (eqv? 0 (cmp (car acc) (car xs)))) (loop (cdr xs) acc)]
          [else (loop (cdr xs) (cons (car xs) acc))]))))


  (define (nominal-leq? x y)
    (let loop ([x x])
      (cond [(not x) #f]
        [(eq? (nominal-name x) (nominal-name y)) #t]
        [else (loop (nominal-parent x))])))

  ;; Subtyping. `note` is #f for the strict relation; otherwise it is called with the two
  ;; types at each place where `any` was matched.

  (define (leq? s t note)
    (cond
      [(eq? s t) #t]
      [(ty-dyn t) (cond [(ty-dyn s) #t] [note (note s t) #t] [else (type-empty? s)])]
      [(type-top? t) #t]
      [(ty-dyn s) (cond [note (note s t) #t] [else (type-top? t)])]
      [else
        (and (bits-subset? (ty-kinds s) (ty-kinds t))
          (lits-leq? (ty-lits s) t)
          (shapes-leq? (ty-shapes s) t note)
          (nominals-leq? (ty-nominals s) t)
          (vars-leq? (ty-vars s) (ty-vars t)))]))

  (define (equiv? a b note) (and (leq? a b note) (leq? b a note)))

  (define (lits-leq? ls t)
    (let ([tk (ty-kinds t)] [tl (ty-lits t)])
      (let loop ([ls ls])
        (or (null? ls)
          (and (or (bit-in? tk (lit-bit (car ls))) (and (member (car ls) tl) #t))
            (loop (cdr ls)))))))

  (define (shapes-leq? ss t note)
    (let ([tk (ty-kinds t)] [ts (ty-shapes t)])
      (let loop ([ss ss])
        (or (null? ss)
          (and (or (bit-in? tk (shape-bit (car ss)))
                (let find ([ts ts])
                  (and (pair? ts) (or (shape-leq? (car ss) (car ts) note) (find (cdr ts))))))
            (loop (cdr ss)))))))

  (define (nominals-leq? ns t)
    (or (null? ns)
      (and (or (bit-in? (ty-kinds t) k-object)
            (let find ([ts (ty-nominals t)])
              (and (pair? ts) (or (nominal-leq? (car ns) (car ts)) (find (cdr ts))))))
        (nominals-leq? (cdr ns) t))))

  (define (vars-leq? vs ws)
    (or (null? vs) (and (memq (car vs) ws) (vars-leq? (cdr vs) ws))))

  (define (args-leq? variances xs ys note)
    (or (null? xs)
      (and (case (car variances)
            [(co) (leq? (car xs) (car ys) note)]
            [(inv) (equiv? (car xs) (car ys) note)])
        (args-leq? (cdr variances) (cdr xs) (cdr ys) note))))

  (define (shape-leq? x y note)
    (let ([hx (shape-head x)] [hy (shape-head y)])
      (cond
        [(eq? hx hy)
          (and (args-leq? (head-variances hx) (shape-args x) (shape-args y) note)
            (let ([sx (shape-seq x)])
              (or (not sx)
                (case (head-seq-variance hx)
                  [(co) (seq-covered? sx (shape-seq y) note)]
                  [else (seq-covered? (shape-seq y) sx note)]))))]
        [(and (eq? hx 'pair) (eq? hy 'nelist))
          (let ([elem (car (shape-args y))] [args (shape-args x)])
            (and (leq? (car args) elem note) (list-of-leq? (cadr args) elem note)))]
        [(and (eq? hx 'nelist) (eq? hy 'pair))
          (let ([elem (car (shape-args x))] [args (shape-args y)])
            (and (leq? elem (car args) note) (leq? (listof-type elem) (cadr args) note)))]
        [else #f])))

  ;; d <= (listof elem), without building the list type.
  (define (list-of-leq? d elem note)
    (cond
      [(ty-dyn d) (and note #t)]
      [else
        (and (bits-subset? (ty-kinds d) k-null)
          (null? (ty-lits d)) (null? (ty-nominals d)) (null? (ty-vars d))
          (let loop ([ss (ty-shapes d)])
            (or (null? ss)
              (and (let* ([s (car ss)] [args (shape-args s)])
                    (case (shape-head s)
                      [(nelist) (leq? (car args) elem note)]
                      [(pair) (and (leq? (car args) elem note)
                               (list-of-leq? (cadr args) elem note))]
                      [else #f]))
                (loop (cdr ss))))))]))

  (define (seq-at seq i)
    (let ([nreq (length (seq-req seq))])
      (cond
        [(< i nreq) (list-ref (seq-req seq) i)]
        [(< (- i nreq) (length (seq-opt seq))) (list-ref (seq-opt seq) (- i nreq))]
        [else (seq-rest seq)])))

  (define (seq-fixed seq) (+ (length (seq-req seq)) (length (seq-opt seq))))

  ;; Every argument list described by `small` is described by `big`, position by position.
  (define (seq-covered? small big note)
    (let ([fs (seq-fixed small)] [fb (seq-fixed big)] [rest-s (seq-rest small)])
      (and (>= (length (seq-req small)) (length (seq-req big)))
        (or (seq-rest big) (and (not rest-s) (<= fs fb)))
        (let loop ([i 0])
          (cond
            [(< i fs) (let ([b (seq-at big i)])
                        (and b (leq? (seq-at small i) b note) (loop (+ i 1))))]
            [rest-s (let tail ([j i])
                      (let ([b (seq-at big j)])
                        (and b (leq? rest-s b note) (or (>= j fb) (tail (+ j 1))))))]
            [else #t]))
        (kws-covered? (seq-kws small) (seq-kws big) note))))

  (define (find-kw name kws)
    (let loop ([kws kws])
      (cond [(null? kws) #f] [(eq? (kw-name (car kws)) name) (car kws)] [else (loop (cdr kws))])))

  (define (kws-covered? small big note)
    (and (let loop ([ks small])
          (or (null? ks)
            (let ([b (find-kw (kw-name (car ks)) big)])
              (and b (leq? (kw-type (car ks)) (kw-type b) note) (loop (cdr ks))))))
      (let loop ([ks big])
        (or (null? ks)
          (and (or (not (kw-required? (car ks)))
                (let ([s (find-kw (kw-name (car ks)) small)]) (and s (kw-required? s))))
            (loop (cdr ks)))))))

  (define (type-leq? s t) (leq? s t #f))
  (define type-consistent-leq?
    (case-lambda
      [(s t) (leq? s t (lambda (a b) #f))]
      [(s t note) (leq? s t note)]))


  (define max-shapes 4)
  (define max-literals 16)

  (define (shape-empty? s)
    (case (shape-head s)
      [(pair) (or (type-empty? (car (shape-args s))) (type-empty? (cadr (shape-args s))))]
      [(nelist) (type-empty? (car (shape-args s)))]
      [else #f]))

  (define (exactly-null? t)
    (and (eqv? (ty-kinds t) k-null) (null? (ty-lits t)) (null? (ty-shapes t))
      (null? (ty-nominals t)) (null? (ty-vars t)) (not (ty-dyn t))))

  ;; (pair A (listof A)) is the shape nelist A.
  (define (canonical-shape s)
    (if (eq? (shape-head s) 'pair)
      (let* ([a (car (shape-args s))] [d (cadr (shape-args s))] [ds (ty-shapes d)])
        (if (and (eqv? (ty-kinds d) k-null) (pair? ds) (null? (cdr ds))
              (null? (ty-lits d)) (null? (ty-nominals d)) (null? (ty-vars d))
              (eq? (shape-head (car ds)) 'nelist)
              (type-equal? a (car (shape-args (car ds)))))
          (new-shape 'nelist (list a) #f)
          s))
      s))

  (define (collapse-group group)
    (let ([head (shape-head (car group))])
      (and (for-all (lambda (s) (eq? (shape-head s) head)) group)
        (case head
          [(pair) (new-shape 'pair
                   (list (join-all (map (lambda (s) (car (shape-args s))) group))
                     (join-all (map (lambda (s) (cadr (shape-args s))) group)))
                   #f)]
          [(nelist promise stream thread)
            (new-shape head (list (join-all (map (lambda (s) (car (shape-args s))) group))) #f)]
          [else #f]))))

  (define (normalize-shapes kinds shapes)
    (if (null? shapes)
      (values kinds shapes)
      (let* ([shapes (map canonical-shape shapes)]
             [kinds (fold-left
                      (lambda (k s)
                        (if (and (eq? (shape-head s) 'pair)
                              (type-top? (car (shape-args s))) (type-top? (cadr (shape-args s))))
                          (bitwise-ior k k-pair)
                          k))
                      kinds shapes)]
             [shapes (sort-unique
                       (filter (lambda (s) (and (not (bit-in? kinds (shape-bit s)))
                                             (not (shape-empty? s))))
                         shapes)
                       compare-shape)]
             [shapes (drop-subsumed shapes)])
        (let ([over (find (lambda (s)
                           (> (length (filter (lambda (o) (eqv? (shape-bit o) (shape-bit s)))
                                       shapes))
                             max-shapes))
                     shapes)])
          (if over
            (let* ([bit (shape-bit over)]
                   [group (filter (lambda (o) (eqv? (shape-bit o) bit)) shapes)]
                   [others (filter (lambda (o) (not (eqv? (shape-bit o) bit))) shapes)]
                   [merged (collapse-group group)])
              (if merged
                (normalize-shapes kinds (cons merged others))
                (normalize-shapes (bitwise-ior kinds bit) others)))
            (values kinds shapes))))))

  (define (drop-subsumed shapes)
    (let loop ([rest shapes] [before '()] [acc '()])
      (if (null? rest)
        (reverse acc)
        (let* ([s (car rest)]
               [others (append before (cdr rest))]
               [dominated (exists (lambda (o)
                                   (and (shape-leq? s o #f)
                                     (or (not (shape-leq? o s #f)) (memq o before))))
                           others)])
          (loop (cdr rest) (cons s before) (if dominated acc (cons s acc)))))))

  (define (normalize-lits kinds lits)
    (let ([lits (filter (lambda (l) (not (bit-in? kinds (lit-bit l)))) lits)])
      (if (> (length lits) max-literals)
        (values (fold-left (lambda (k l) (bitwise-ior k (lit-bit l))) kinds lits) '())
        (values kinds lits))))

  (define (normalize-nominals kinds nominals)
    (if (bit-in? kinds k-object)
      '()
      (filter (lambda (n)
                (not (exists (lambda (o) (and (not (eq? o n)) (nominal-leq? n o))) nominals)))
        nominals)))

  (define (make-norm kinds lits shapes nominals vars)
    (let*-values ([(kinds shapes) (normalize-shapes kinds (sort-unique shapes compare-shape))]
                  [(kinds lits) (normalize-lits kinds (sort-unique lits compare-lit))])
      (cond
        [(eqv? kinds all-kinds) top-type]
        [else
          (let ([nominals (normalize-nominals kinds (sort-unique nominals compare-nominal))]
                [vars (sort-unique vars compare-sym)])
            (if (and (null? lits) (null? shapes) (null? nominals) (null? vars))
              (if (eqv? kinds 0)
                nothing-type
                (let ([e (assv kinds interned-kinds)])
                  (if e (cdr e) (make-ty #f kinds '() '() '() '()))))
              (make-ty #f kinds lits shapes nominals vars)))])))

  (define (type-join a b)
    (cond
      [(eq? a b) a]
      [(ty-dyn a) a]
      [(ty-dyn b) b]
      [(leq? b a #f) a]
      [(leq? a b #f) b]
      [else
        (make-norm (bitwise-ior (ty-kinds a) (ty-kinds b))
          (append (ty-lits a) (ty-lits b))
          (append (ty-shapes a) (ty-shapes b))
          (append (ty-nominals a) (ty-nominals b))
          (append (ty-vars a) (ty-vars b)))]))

  (define (join-all ts) (fold-left type-join nothing-type ts))
  (define (meet-all ts) (fold-left type-meet top-type ts))

  (define (expand-nelist s)
    (new-shape 'pair (list (car (shape-args s)) (listof-type (car (shape-args s)))) #f))

  (define (meet-shape x y)
    (cond
      [(shape-leq? x y #f) x]
      [(shape-leq? y x #f) y]
      [else
        (let ([hx (shape-head x)] [hy (shape-head y)])
          (cond
            [(and (memq hx '(pair nelist)) (memq hy '(pair nelist)) (not (eq? hx hy)))
              (meet-shape (if (eq? hx 'nelist) (expand-nelist x) x)
                (if (eq? hy 'nelist) (expand-nelist y) y))]
            [(and (eq? hx hy) (memq hx '(pair nelist promise stream thread)))
              (new-shape hx (map type-meet (shape-args x) (shape-args y)) #f)]
            [else #f]))]))

  (define (meet-nominal x y)
    (cond
      [(nominal-leq? x y) x]
      [(nominal-leq? y x) y]
      [(and (nominal-class? x) (nominal-class? y) (not (nominal-sealed? x))
          (not (nominal-sealed? y)))
        x]
      [else #f]))

  (define (type-meet a b)
    (cond
      [(eq? a b) a]
      [(ty-dyn a) b]
      [(ty-dyn b) a]
      [(leq? a b #f) a]
      [(leq? b a #f) b]
      [else
        (let ([ka (ty-kinds a)] [kb (ty-kinds b)])
          (make-norm (bitwise-and ka kb)
            (append (filter (lambda (l) (or (bit-in? kb (lit-bit l)) (member l (ty-lits b))))
                     (ty-lits a))
              (filter (lambda (l) (bit-in? ka (lit-bit l))) (ty-lits b)))
            (append
              (filter (lambda (s) (bit-in? kb (shape-bit s))) (ty-shapes a))
              (filter (lambda (s) (bit-in? ka (shape-bit s))) (ty-shapes b))
              (filter values (map (lambda (p) (meet-shape (car p) (cdr p)))
                (cross (ty-shapes a) (ty-shapes b)))))
            (append
              (if (bit-in? kb k-object) (ty-nominals a) '())
              (if (bit-in? ka k-object) (ty-nominals b) '())
              (filter values (map (lambda (p) (meet-nominal (car p) (cdr p)))
                (cross (ty-nominals a) (ty-nominals b)))))
            (filter (lambda (v) (memq v (ty-vars b))) (ty-vars a))))]))

  (define (cross xs ys)
    (apply append (map (lambda (x) (map (lambda (y) (cons x y)) ys)) xs)))

  ;; Exact for kinds, literals and nominals taken whole; otherwise the left side.
  (define (type-diff a b)
    (cond
      [(or (ty-dyn a) (ty-dyn b)) a]
      [(leq? a b #f) nothing-type]
      [else
        (let ([kb (ty-kinds b)])
          (make-norm (bitwise-and (ty-kinds a) (bitwise-not kb))
            (filter (lambda (l) (not (or (bit-in? kb (lit-bit l)) (member l (ty-lits b)))))
              (ty-lits a))
            (filter (lambda (s)
                     (not (or (bit-in? kb (shape-bit s))
                            (exists (lambda (o) (shape-leq? s o #f)) (ty-shapes b)))))
              (ty-shapes a))
            (filter (lambda (n)
                     (not (or (bit-in? kb k-object)
                            (exists (lambda (o) (nominal-leq? n o)) (ty-nominals b)))))
              (ty-nominals a))
            (filter (lambda (v) (not (memq v (ty-vars b)))) (ty-vars a))))]))

  (define (type-disjoint? a b)
    (and (not (ty-dyn a)) (not (ty-dyn b)) (null? (ty-vars a)) (null? (ty-vars b))
      (type-empty? (type-meet a b))))


  (define (literal-type v)
    (cond
      [(eq? v #t) (base-type #t)]
      [(eq? v #f) (base-type #f)]
      [(lit-bit v) (make-norm 0 (list v) '() '() '())]
      [else #f]))

  (define (var-type name) (make-ty #f 0 '() '() '() (list name)))
  (define (nominal-type n) (make-norm 0 '() '() (list n) '()))

  (define (shape-type head args) (make-norm 0 '() (list (new-shape head args #f)) '() '()))
  (define (pair-type a d) (shape-type 'pair (list a d)))
  (define (vectorof-type t) (shape-type 'vector (list t)))

  (define (listof-type t)
    (make-norm k-null '() (list (new-shape 'nelist (list t) #f)) '() '()))

  (define (make-seq req opt rest kws)
    (new-seq req opt rest (sort-unique kws compare-kw)))

  (define (procedure-type dom result)
    (make-norm 0 '() (list (new-shape 'procedure (list result) dom)) '() '()))

  (define (continuation-type dom)
    (make-norm 0 '() (list (new-shape 'continuation '() dom)) '() '()))

  (define (values-type seq)
    (if (and (null? (seq-opt seq)) (not (seq-rest seq)) (null? (seq-kws seq))
          (pair? (seq-req seq)) (null? (cdr (seq-req seq))))
      (car (seq-req seq))
      (make-norm 0 '() (list (new-shape 'values '() seq)) '() '()))))
