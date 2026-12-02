;; The type checker: declared definitions are checked against their bodies, and calls of declared
;; or runtime procedures against their signatures. It reads the unit's Tree-IL and type table.
;; It is monomorphic with no flow typing, so type variables and union-typed references are `any`.

(library (core types check)
  (export check-unit)
  (import (core) (core types lattice) (core types syntax) (core types signatures)
    (core diagnostics)
    (only (capy) keyword? flonum?)
    (only (core compiler tree-il terms)
      term-src
      constant? constant-value
      lref? lref-name lref-sym
      lset? lset-name lset-sym lset-value
      if? if-test if-then if-else
      let? let-lhs let-rhs let-body
      fix? fix-lhs fix-rhs fix-body
      receive? receive-producer receive-consumer
      application? application-operator application-operands
      primcall? primcall-args
      primref?
      proc? proc-args proc-body proc-meta proc-ids split-formals
      values? values-values
      sequence? sequence-head sequence-tail
      wcm? wcm-key wcm-mark wcm-result
      global-ref? global-ref-key global-ref-name
      global-set? global-set-key global-set-name global-set-value)
    (rename (only (core compiler tree-il terms) void?) (void? void-term?)))

  ;; What a flow into a declared type is checked against: the TYPE, WHERE it is expected (words),
  ;; the declaration's table ENTRY, and the NAME of the runtime procedure whose signature gave it.
  (define (make-expect type where entry name) (vector type where entry name))
  (define (expect-type e) (vector-ref e 0))
  (define (expect-where e) (vector-ref e 1))
  (define (expect-entry e) (vector-ref e 2))
  (define (expect-name e) (vector-ref e 3))

  (define (entry-type entry) (vector-ref entry 2))
  (define (entry-span entry) (vector-ref entry 4))


  (define (mentions-vars? t)
    (or (pair? (type-vars t))
      (let loop ([shapes (type-shapes t)])
        (and (pair? shapes)
          (or (exists mentions-vars? (shape-args (car shapes)))
            (let ([seq (shape-seq (car shapes))])
              (and seq
                (or (exists mentions-vars? (seq-req seq))
                  (exists mentions-vars? (seq-opt seq))
                  (and (seq-rest seq) (mentions-vars? (seq-rest seq)))
                  (exists (lambda (k) (mentions-vars? (kw-type k))) (seq-kws seq)))))
            (loop (cdr shapes)))))))

  ;; The type a declaration gives where the checker takes it whole: monomorphic, so a type that
  ;; mentions a variable is `any`.
  (define (erase t)
    (if (mentions-vars? t) any-type t))

  (define (kind-count kinds)
    (let loop ([k kinds] [n 0])
      (if (eqv? k 0) n (loop (bitwise-arithmetic-shift-right k 1) (+ n (bitwise-and k 1))))))

  ;; Whether no test can narrow T: it has one member.
  (define (one-member? t)
    (<= (+ (if (type-any? t) 1 0) (kind-count (type-kinds t)) (length (type-lits t))
          (length (type-shapes t)) (length (type-nominals t)) (length (type-vars t)))
      1))

  ;; The shape of T when T is exactly one procedure type.
  (define (procedure-shape t)
    (and (not (type-any? t)) (eqv? 0 (type-kinds t)) (null? (type-lits t))
      (null? (type-nominals t)) (null? (type-vars t))
      (pair? (type-shapes t)) (null? (cdr (type-shapes t)))
      (eq? (shape-head (car (type-shapes t))) 'procedure)
      (car (type-shapes t))))

  (define (shape-result shape) (erase (car (shape-args shape))))

  ;; The type of the I-th argument of a procedure that takes SEQ, or #f when it takes no more.
  (define (parameter-type seq i)
    (let ([req (seq-req seq)] [opt (seq-opt seq)])
      (cond
        [(< i (length req)) (list-ref req i)]
        [(< (- i (length req)) (length opt)) (list-ref opt (- i (length req)))]
        [else (seq-rest seq)])))

  (define (accepts-count? seq n)
    (and (>= n (length (seq-req seq)))
      (or (seq-rest seq) (<= n (+ (length (seq-req seq)) (length (seq-opt seq)))))
      #t))

  (define (arguments n) (string-append (number->string n) (if (= n 1) " argument" " arguments")))

  (define (arity-text seq)
    (let ([req (length (seq-req seq))] [opt (length (seq-opt seq))])
      (cond
        [(seq-rest seq) (string-append "at least " (arguments req))]
        [(> opt 0) (string-append (number->string req) " to " (arguments (+ req opt)))]
        [else (arguments req)])))

  (define (constant-type v)
    (cond
      [(boolean? v) (base-type v)]
      [(fixnum? v) (literal-type v)]
      [(exact-integer? v) (literal-type v)]
      [(flonum? v) (base-type 'flonum)]
      [(and (number? v) (exact? v) (rational? v)) (base-type 'ratnum)]
      [(and (number? v) (not (real? v))) (base-type 'compnum)]
      [(or (string? v) (char? v) (symbol? v) (keyword? v)) (literal-type v)]
      [(null? v) (base-type 'null)]
      [(eof-object? v) (base-type 'eof)]
      [(bytevector? v) (base-type 'bytevector)]
      [(pair? v) (pair-type any-type any-type)]
      [(vector? v) (vectorof-type any-type)]
      [else any-type]))

  ;; The result type of calling NAME on arguments of TYPES, for results a signature cannot give:
  ;; arithmetic on the numeric tower, and the shapes `cons` and `list` build.
  (define (rule-result rule types)
    (case rule
      [(arith divide)
        (cond
          [(null? types) (base-type 'fixnum)]
          [(exists (lambda (t) (not (type-leq? t (base-type 'number)))) types) any-type]
          [(for-all (lambda (t) (type-leq? t (base-type 'flonum))) types) (base-type 'flonum)]
          [(and (eq? rule 'arith) (for-all (lambda (t) (type-leq? t (base-type 'integer))) types))
            (base-type 'integer)]
          [(for-all (lambda (t) (type-leq? t (base-type 'rational))) types) (base-type 'rational)]
          [(for-all (lambda (t) (type-leq? t (base-type 'real))) types) (base-type 'real)]
          [else (base-type 'number)])]
      [(closed)
        (cond
          [(exists (lambda (t) (not (type-leq? t (base-type 'real)))) types) any-type]
          [(for-all (lambda (t) (type-leq? t (base-type 'flonum))) types) (base-type 'flonum)]
          [(for-all (lambda (t) (type-leq? t (base-type 'integer))) types) (base-type 'integer)]
          [(for-all (lambda (t) (type-leq? t (base-type 'rational))) types) (base-type 'rational)]
          [else (base-type 'real)])]
      [(cons) (pair-type (car types) (cadr types))]
      [(list)
        (let loop ([ts types])
          (if (null? ts) (base-type 'null) (pair-type (car ts) (loop (cdr ts)))))]
      [else any-type]))

  (define constant-tests
    (list (cons 'pair? pair?) (cons 'null? null?) (cons 'symbol? symbol?) (cons 'string? string?)
      (cons 'char? char?) (cons 'vector? vector?) (cons 'boolean? boolean?) (cons 'number? number?)
      (cons 'integer? integer?) (cons 'fixnum? fixnum?) (cons 'flonum? flonum?)))

  ;; The terms that are the children of T.
  (define (children t)
    (cond
      [(lset? t) (list (lset-value t))]
      [(global-set? t) (list (global-set-value t))]
      [(if? t) (list (if-test t) (if-then t) (if-else t))]
      [(let? t) (append (let-rhs t) (list (let-body t)))]
      [(fix? t) (append (fix-rhs t) (list (fix-body t)))]
      [(receive? t) (list (receive-producer t) (receive-consumer t))]
      [(application? t) (cons (application-operator t) (application-operands t))]
      [(primcall? t) (primcall-args t)]
      [(proc? t) (list (proc-body t))]
      [(values? t) (values-values t)]
      [(sequence? t) (list (sequence-head t) (sequence-tail t))]
      [(wcm? t) (list (wcm-key t) (wcm-mark t) (wcm-result t))]
      [else '()]))

  (define (top-level-terms t)
    (cond
      [(sequence? t) (append (top-level-terms (sequence-head t)) (top-level-terms (sequence-tail t)))]
      [(void-term? t) '()]
      [else (list t)]))

  ;; The variables that a `set!` assigns.
  (define (assigned-variables body)
    (let loop ([ts (list body)] [out '()])
      (cond
        [(null? ts) out]
        [else
          (let ([t (car ts)])
            (loop (append (children t) (cdr ts))
              (if (lset? t) (cons (lset-sym t) out) out)))])))

  (define (source-slot sv i)
    (and (vector? sv) (< i (vector-length sv)) (vector-ref sv i)))

  ;; The source vector of the macro use that produced the code at SV, or SV itself.
  (define (written sv)
    (let ([related (source-slot sv 8)])
      (if (and (eq? (source-slot sv 7) 'macro) (pair? related) (vector? (car related)))
        (written (car related))
        sv)))

  ;; Whether the source text of INNER lies within that of OUTER. OUTER must be a source vector
  ;; of written text, not of macro output.
  (define (within? inner outer)
    (let ([inner (written inner)])
      (and (vector? inner) (vector? outer)
        (equal? (source-slot inner 0) (source-slot outer 0))
        (exact-integer? (source-slot inner 5)) (exact-integer? (source-slot outer 5))
        (exact-integer? (source-slot inner 6)) (exact-integer? (source-slot outer 6))
        (>= (source-slot inner 5) (source-slot outer 5))
        (<= (source-slot inner 6) (source-slot outer 6)))))

  ;; Like `within?`, but INNER must start after OUTER starts.
  (define (inside? inner outer)
    (let ([inner (written inner)] [outer (written outer)])
      (and (within? inner outer)
        (> (source-slot inner 5) (source-slot outer 5)))))

  ;; The declarations in DECLS as (name . entry), where NAME is NAMER applied to the entry id.
  ;; Entries for which NAMER returns #f are skipped.
  (define (declaration-table decls namer)
    (let loop ([ds decls] [out '()])
      (cond
        [(null? ds) out]
        [(namer (vector-ref (car ds) 0)) => (lambda (name) (loop (cdr ds) (cons (cons name (car ds)) out)))]
        [else (loop (cdr ds) out)])))

  ;; How many times each global the terms TOPS define is defined, as (name . count).
  (define (definition-counts key tops)
    (let loop ([ts tops] [out '()])
      (cond
        [(null? ts) out]
        [(and (global-set? (car ts)) (equal? (global-set-key (car ts)) key))
          (let ([c (assq (global-set-name (car ts)) out)])
            (if c
              (begin (set-cdr! c (+ (cdr c) 1)) (loop (cdr ts) out))
              (loop (cdr ts) (cons (cons (global-set-name (car ts)) 1) out))))]
        [else (loop (cdr ts) out)])))

  ;; The diagnostics of unit KEY (Tree-IL BODY, type table ENTRIES), in the order found.
  ;; SPAN-OF turns a source vector into a span; code made by a macro gets the macro use site.
  (define (check-unit key entries body span-of)
    (let ([decls (filter (lambda (e) (eq? (vector-ref e 1) 'declaration)) entries)]
          [notes (filter (lambda (e) (memq (vector-ref e 1) '(ann cast))) entries)])
      (if (and (null? decls) (null? notes))
        '()
        (run key decls notes body span-of))))

  (define (run key decls notes body span-of)
    (let* ([reports '()]
           [pending notes]
           [globals (declaration-table decls (lambda (id) (and (pair? id) (equal? (car id) key) (cdr id))))]
           [locals (declaration-table decls (lambda (id) (and id (not (pair? id)) id)))]
           [tops (top-level-terms body)]
           [assigned (assigned-variables body)]
           [counts (definition-counts key tops)])

      (define (report! d) (set! reports (cons d reports)))

      (define (span-text t) (type->string t))

      (define (spans at) (and at (span-of at)))

      (define (declared-label entry what)
        (if entry
          (let ([s (spans (entry-span entry))])
            (if s (list (make-label s 'secondary what)) '()))
          '()))

      (define (signature-notes name)
        (if name
          (list (string-append "the signature of `" (symbol->string name) "` is "
                  (type->string (signature-lookup name))))
          '()))

      (define (mismatch! expect actual at)
        (let ([primary (spans at)] [entry (expect-entry expect)])
          (report!
            (make-diagnostic 'error 'type/mismatch
              (string-append "expected " (type->string (expect-type expect)) ", got "
                (type->string actual) " " (expect-where expect))
              primary
              (append
                (if primary
                  (list (make-label primary 'primary
                          (string-append "this has type " (type->string actual))))
                  '())
                (declared-label entry "declared here"))
              (signature-notes (expect-name expect))))))

      (define (arity! name seq n at entry sig-name)
        (let ([primary (spans at)])
          (report!
            (make-diagnostic 'error 'type/arity
              (string-append "`" name "` takes " (arity-text seq) ", but this call has "
                (number->string n))
              primary
              (append
                (if primary
                  (list (make-label primary 'primary
                          (string-append "this call has " (arguments n))))
                  '())
                (declared-label entry (string-append "`" name "` is declared here")))
              (signature-notes sig-name)))))

      (define (definition-arity! name seq nf rest? at entry)
        (let ([primary (spans at)])
          (report!
            (make-diagnostic 'error 'type/arity
              (string-append "`" name "` is declared to take " (arity-text seq)
                ", but the definition takes " (if rest? "at least " "") (arguments nf))
              primary
              (append
                (if primary
                  (list (make-label primary 'primary "this definition does not take them"))
                  '())
                (declared-label entry "declared here"))
              '()))))

      ;; Checks that the type ACTUAL fits what is expected, if anything is.
      (define (conclude actual at expect)
        (when (and expect (not (type-consistent-leq? actual (expect-type expect))))
          (mismatch! expect actual at))
        actual)

      (define (extend env var t)
        (if (and (not (memq var assigned)) (one-member? t))
          (cons (cons var t) env)
          env))

      (define (lookup env var)
        (let ([p (assq var env)]) (if p (cdr p) any-type)))

      (define (declared-local var)
        (let ([p (assq var locals)]) (and p (cdr p))))

      (define (expect-of type where entry)
        (and (not (type-any? type)) (make-expect type where entry #f)))

      ;; Where diagnostics about a term with source vector SV are placed, AT being the enclosing
      ;; term's. Text from a macro template is placed at the macro use.
      (define (refine at sv)
        (cond
          [(not sv) at]
          [(eq? (source-slot sv 7) 'macro) sv]
          [(and at (eq? (source-slot at 7) 'macro) (not (within? sv (written at)))) at]
          [else sv]))

      (define (walk t env at strict? expect)
        (let ([at (refine at (term-src t))])
          (cond
            [(and (pair? pending) (annotation-for t))
              => (lambda (note) (walk-annotation note t env at strict? expect))]
            [else (walk* t env at strict? expect)])))

      ;; The pending annotation whose form contains T. The first term met inside it is the
      ;; expression it annotates.
      (define (annotation-for t)
        (let ([sv (term-src t)])
          (and sv
            (let loop ([ns pending])
              (cond
                [(null? ns) #f]
                [(inside? sv (entry-span (car ns)))
                  (let ([note (car ns)])
                    (set! pending (remq note pending))
                    note)]
                [else (loop (cdr ns))])))))

      (define (walk-annotation note t env at strict? expect)
        (let ([type (erase (entry-type note))])
          (if (eq? (vector-ref note 1) 'ann)
            (walk* t env at strict? (expect-of type "in this assertion" #f))
            (walk* t env at strict? #f))
          (conclude type at expect)))

      (define (walk* t env at strict? expect)
        (cond
          [(constant? t) (conclude (constant-type (constant-value t)) at expect)]
          [(lref? t) (conclude (lookup env (lref-sym t)) at expect)]
          [(global-ref? t) (conclude (global-type t) at expect)]
          [(primref? t) (conclude any-type at expect)]
          [(void-term? t) (conclude (base-type 'unspecified) at expect)]
          [(if? t) (walk-if t env at strict? expect)]
          [(sequence? t)
            (walk (sequence-head t) env at strict? #f)
            (walk (sequence-tail t) env at strict? expect)]
          [(let? t) (walk-let t env at strict? expect)]
          [(fix? t) (walk-fix t env at strict? expect)]
          [(receive? t)
            (walk (receive-producer t) env at strict? #f)
            (walk (receive-consumer t) env at strict? expect)]
          [(wcm? t)
            (walk (wcm-key t) env at strict? #f)
            (walk (wcm-mark t) env at strict? #f)
            (walk (wcm-result t) env at strict? expect)]
          [(values? t)
            (let ([types (map (lambda (v) (walk v env at strict? #f)) (values-values t))])
              (conclude
                (if (and (pair? types) (null? (cdr types)))
                  (car types)
                  (values-type (make-seq types '() #f '())))
                at expect))]
          [(application? t) (walk-call t env at strict? expect)]
          [(primcall? t)
            (for-each (lambda (a) (walk a env at strict? #f)) (primcall-args t))
            any-type]
          [(lset? t)
            (let ([entry (declared-local (lset-sym t))])
              (walk (lset-value t) env at (or strict? (and entry #t))
                (and entry (expect-of (erase (entry-type entry))
                             (string-append "in the value of `" (symbol->string (lset-name t)) "`")
                             entry)))
              (conclude (base-type 'unspecified) at expect))]
          [(global-set? t)
            (let ([entry (and (equal? (global-set-key t) key) (assq (global-set-name t) globals))])
              (walk (global-set-value t) env at strict?
                (and entry (expect-of (erase (entry-type (cdr entry)))
                             (string-append "in the value of `"
                               (symbol->string (global-set-name t)) "`")
                             (cdr entry))))
              (conclude (base-type 'unspecified) at expect))]
          [(proc? t)
            (let ([expected (and expect (expect-type expect))])
              (walk-proc t env at strict? expected #f #f)
              (when (and expected (type-disjoint? (base-type 'procedure) expected))
                (mismatch! expect (base-type 'procedure) at))
              (if (and expected (procedure-shape expected)) expected any-type))]
          [else any-type]))

      (define (global-type t)
        (let ([p (and (equal? (global-ref-key t) key) (assq (global-ref-name t) globals))])
          (if p
            (let ([type (erase (entry-type (cdr p)))])
              (if (one-member? type) type any-type))
            any-type)))

      ;; The known value of the test T of a conditional: a constant, or a type test of a constant
      ;; (as a macro makes from a literal). `unknown` otherwise.
      (define (known-test t)
        (cond
          [(constant? t) (if (constant-value t) 'true 'false)]
          [(and (application? t) (global-ref? (application-operator t))
              (signature-library-key? (global-ref-key (application-operator t)))
              (pair? (application-operands t)) (null? (cdr (application-operands t)))
              (constant? (car (application-operands t)))
              (assq (global-ref-name (application-operator t)) constant-tests))
            => (lambda (p) (if ((cdr p) (constant-value (car (application-operands t)))) 'true 'false))]
          [else 'unknown]))

      (define (walk-if t env at strict? expect)
        (let ([test (if-test t)])
          (walk test env at strict? #f)
          (case (known-test test)
            [(false) (walk (if-else t) env at strict? expect)]
            [(true) (walk (if-then t) env at strict? expect)]
            [else
              (type-join (walk (if-then t) env at strict? expect)
                (walk (if-else t) env at strict? expect))])))

      (define (walk-let t env at strict? expect)
        (let loop ([vars (let-lhs t)] [rhs (let-rhs t)] [env env])
          (if (null? vars)
            (walk (let-body t) env at strict? expect)
            (let* ([entry (declared-local (car vars))]
                   [declared (and entry (erase (entry-type entry)))]
                   [type (walk (car rhs) env at (or strict? (and entry #t))
                           (and declared
                             (expect-of declared
                               "in the value of this definition"
                               entry)))])
              (loop (cdr vars) (cdr rhs) (extend env (car vars) (or declared type)))))))

      ;; The name the definition of the procedure P gave it, or #f.
      (define (procedure-name p)
        (let ([m (assq 'name (or (proc-meta p) '()))])
          (and m (symbol? (cdr m)) (symbol->string (cdr m)))))

      (define (walk-fix t env at strict? expect)
        (let ([env (let loop ([vars (fix-lhs t)] [env env])
                     (if (null? vars)
                       env
                       (let ([entry (declared-local (car vars))])
                         (loop (cdr vars)
                           (if entry (extend env (car vars) (erase (entry-type entry))) env)))))])
          (let loop ([vars (fix-lhs t)] [rhs (fix-rhs t)])
            (when (pair? vars)
              (let ([entry (declared-local (car vars))])
                (if (and entry (proc? (car rhs)) (procedure-shape (entry-type entry)))
                  (walk-proc (car rhs) env at #t (entry-type entry)
                    (procedure-name (car rhs)) entry)
                  (walk (car rhs) env at strict? #f)))
              (loop (cdr vars) (cdr rhs))))
          (walk (fix-body t) env at strict? expect)))

      ;; Checks a procedure term against the type EXPECTED, if any: parameters take the types it
      ;; gives and the body is checked against its result. NAME and ENTRY are the declaration's
      ;; when the procedure is a declared definition.
      (define (walk-proc t env at strict? expected name entry)
        (let-values ([(fixed rest ids rest-id) (split-formals (proc-args t) (proc-ids t))])
          (let* ([shape (and expected (procedure-shape expected))]
                 [seq (and shape (shape-seq shape))])
            (when (and seq entry (null? (seq-kws seq)))
              (let ([nf (length fixed)] [req (length (seq-req seq))] [opt (length (seq-opt seq))])
                (unless (for-all
                          (lambda (n) (and (>= n nf) (or rest (= n nf))))
                          (append (list req (+ req opt)) (if (seq-rest seq) (list (+ req opt 1)) '())))
                  (definition-arity! name seq nf (and rest #t) (term-src t) entry))))
            (let* ([env (let loop ([vars fixed] [i 0] [env env])
                          (if (null? vars)
                            env
                            (let* ([local (declared-local (car vars))]
                                   [type (cond
                                           [local (erase (entry-type local))]
                                           [seq (let ([p (parameter-type seq i)]) (and p (erase p)))]
                                           [else #f])])
                              (loop (cdr vars) (+ i 1) (if type (extend env (car vars) type) env)))))]
                   [result (and shape (shape-result shape))])
              (walk (proc-body t) env at strict?
                (and result
                  (expect-of result
                    (if name
                      (string-append "in the result of `" name "`")
                      "in the result of this procedure")
                    entry)))))))

      (define (keyword-argument? a)
        (and (constant? a) (keyword? (constant-value a))))

      (define (callee-info op)
        (cond
          [(global-ref? op)
            (let ([name (global-ref-name op)] [k (global-ref-key op)])
              (cond
                [(equal? k key)
                  (let* ([p (assq name globals)]
                         [shape (and p (eqv? 1 (cdr (or (assq name counts) '(#f . 0))))
                                  (procedure-shape (entry-type (cdr p))))])
                    (and shape (vector shape (symbol->string name) (cdr p) #f)))]
                [(and (signature-library-key? k) (signature-lookup name))
                  => (lambda (t) (vector (procedure-shape t) (symbol->string name) #f name))]
                [else #f]))]
          [(lref? op)
            (let* ([entry (declared-local (lref-sym op))]
                   [shape (and entry (not (memq (lref-sym op) assigned))
                            (procedure-shape (entry-type entry)))])
              (and shape (vector shape (symbol->string (lref-name op)) entry #f)))]
          [else #f]))

      (define (walk-call t env at strict? expect)
        (let* ([op (application-operator t)]
               [args (application-operands t)]
               [n (length args)]
               [info (callee-info op)]
               [info (and info (or strict? (not (vector-ref info 3))) info)]
               [seq (and info (shape-seq (vector-ref info 0)))]
               [plain (lambda ()
                        (unless (or (global-ref? op) (lref? op)) (walk op env at strict? #f))
                        (for-each (lambda (a) (walk a env at strict? #f)) args)
                        (conclude any-type at expect))])
          (cond
            [(not (and info (null? (seq-kws seq)) (not (exists keyword-argument? args)))) (plain)]
            [(not (accepts-count? seq n))
              (arity! (vector-ref info 1) seq n at (vector-ref info 2) (vector-ref info 3))
              (plain)]
            [else
              (let* ([name (vector-ref info 1)]
                     [types (let loop ([args args] [i 0])
                              (if (null? args)
                                '()
                                (let* ([p (parameter-type seq i)]
                                       [declared (and p (erase p))]
                                       [type (walk (car args) env at strict?
                                               (and declared (not (type-any? declared))
                                                 (make-expect declared
                                                   (string-append "in argument " (number->string (+ i 1))
                                                     " of `" name "`")
                                                   (vector-ref info 2) (vector-ref info 3))))])
                                  (cons type (loop (cdr args) (+ i 1))))))]
                     [rule (and (vector-ref info 3) (signature-rule (vector-ref info 3)))])
                (conclude
                  (if rule
                    (rule-result rule types)
                    (shape-result (vector-ref info 0)))
                  at expect))])))

      (for-each
        (lambda (t)
          (let ([entry (and (global-set? t) (equal? (global-set-key t) key)
                         (eqv? 1 (cdr (assq (global-set-name t) counts)))
                         (assq (global-set-name t) globals))])
            (if entry
              (let ([name (symbol->string (global-set-name t))]
                    [type (entry-type (cdr entry))]
                    [value (global-set-value t)]
                    [at (term-src t)])
                (if (and (proc? value) (procedure-shape type))
                  (walk-proc value '() at #t type name (cdr entry))
                  (walk value '() at #t
                    (expect-of (erase type) (string-append "in the value of `" name "`") (cdr entry)))))
              (walk t '() (term-src t) #f #f))))
        tops)
      (reverse reports)))
)
