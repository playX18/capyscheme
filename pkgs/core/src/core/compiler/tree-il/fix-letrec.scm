;; Rewrites recursive bindings (letrec, letrec*) into non-recursive `let', `fix' and `set!'
;; forms, one strongly connected component of the binding dependency graph at a time.

(library (core compiler tree-il fix-letrec)
  (export fix-letrec)
  (import
    (core)
    (only (capy)
      make-constant make-fix make-let make-lset make-sequence make-void proc-args proc-body
      proc-ids proc? receive term-src)
    (core pattern-match)
    (core persistent-set)
    (core compiler tree-il fold)
    (core compiler tree-il terms))

  ;; A term with no observable effect (no calls, no assignments, no
  ;; control flow) can be dropped instead of hoisted into a binding.
  (define (transparent? x)
    (match x
      [(~or (~constant _ _) (~void _) (~lref _ _ _) (~proc _ _ _ _ _)) #t]
      [(~if _ test then else)
        (and (transparent? test) (transparent? then) (transparent? else))]
      [(~sequence _ head tail)
        (and (transparent? head) (transparent? tail))]
      [_ #f]))

  (define (any-proc? lst)
    (cond
      [(null? lst) #f]
      [(proc? (car lst)) #t]
      [else (any-proc? (cdr lst))]))

  ;; Numbers every bound lexical with a fixnum id, keyed by its sym, in pre-order of the
  ;; binding forms.
  (define (compute-ids t)
    (define sym-id (make-eq-hashtable))
    (define counter 0)
    (define (number! sym)
      (hashtable-set! sym-id sym counter)
      (set! counter (+ counter 1)))
    ((make-tree-il-folder)
      t
      (lambda (node)
        (match node
          [(~let _ _ _ lhs _ _)
            (for-each number! lhs)
            (values)]
          [(~fix _ _ lhs _ _)
            (for-each number! lhs)
            (values)]
          [(~proc _ args _ _ ids)
            (receive (fixed variadic fids vid) (split-formals args ids)
              (for-each number! fixed)
              (when variadic (number! variadic)))
            (values)]
          [(~linklet _ _ _ _ slots _ _)
            (for-each number! slots)
            (values)]
          [(~receive _ ids vars _ _)
            (receive (fixed variadic fids vid) (split-formals vars ids)
              (for-each number! fixed)
              (when variadic (number! variadic)))
            (values)]
          [_ (values)]))
      (lambda (node) (values)))
    sym-id)

  (define (compute-referenced-and-assigned t)
    (define referenced (make-eq-hashtable))
    (define assigned (make-eq-hashtable))
    ((make-tree-il-folder)
      t
      (lambda (node)
        (match node
          [(~lref _ _ sym)
            (hashtable-set! referenced sym #t)
            (values)]
          [(~global-ref _ _ _ slot)
            (when (symbol? slot)
              (hashtable-set! referenced slot #t))
            (values)]
          [(~global-set _ _ _ slot _)
            (when (symbol? slot)
              (hashtable-set! referenced slot #t))
            (values)]
          [(~lset _ _ sym _)
            (hashtable-set! assigned sym #t)
            (values)]
          [_ (values)]))
      (lambda (node) (values)))
    (values referenced assigned))

  ;; Complex bindings (assigned, or with an effectful RHS) must be initialized to undefined
  ;; before use. Keyed by sym id.
  (define (compute-complex t assigned sym-id)
    (define complex (make-eq-hashtable))
    (define (complex-id sym)
      (or (hashtable-ref sym-id sym #f)
        (assertion-violation 'fix-letrec "lexical without an id" sym)))
    ((make-tree-il-folder)
      t
      (lambda (node) (values))
      (lambda (node)
        (match node
          [(~let _ _ _ lhs rhs _)
            (for-each
              (lambda (l r)
                (when (or (hashtable-ref assigned l #f) (not (transparent? r)))
                  (hashtable-set! complex (complex-id l) #t)))
              lhs
              rhs)
            (values)]
          [_ (values)])))
    complex)

  ;; Memoized free-variable sets for sub-terms: the ids of every lexical referenced by the
  ;; term and not bound within it.
  (define (make-compute-free-variables sym-id)
    (define memo (make-eq-hashtable))

    (define (empty) (make-persistent-set-eqv))
    (define (id sym)
      (or (hashtable-ref sym-id sym #f)
        (assertion-violation 'fix-letrec "lexical without an id" sym)))
    (define (ids->set syms)
      (list->persistent-set (map id syms) 'eqv))
    (define (union2 a b) (persistent-set-union a b))
    (define (diff a b) (persistent-set-difference a b))
    (define (adjoin s elt) (persistent-set-add s elt))
    (define (union-all sets)
      (fold-left (lambda (acc s) (persistent-set-union acc s)) (empty) sets))
    (define (formals-set args ids)
      (receive (fixed variadic fids vid) (split-formals args ids)
        (ids->set (if variadic (append fixed (list variadic)) fixed))))

    (define (visit-proc p)
      (diff (visit (proc-body p)) (formals-set (proc-args p) (proc-ids p))))

    (define (visit t)
      (match t
        [(~or (~constant _ _) (~void _) (~primref _ _))
          (empty)]
        [(~lref _ _ sym)
          (adjoin (empty) (id sym))]
        [(~global-ref _ _ _ slot)
          (if (symbol? slot) (adjoin (empty) (id slot)) (empty))]
        [(~lset _ _ sym val)
          (adjoin (visit val) (id sym))]
        [(~global-set _ _ _ slot val)
          (if (symbol? slot) (adjoin (visit val) (id slot)) (visit val))]
        [(~application _ func args)
          (union-all (cons (visit func) (map visit args)))]
        [(~primcall _ _ args)
          (union-all (map visit args))]
        [(~sequence _ head tail)
          (union2 (visit head) (visit tail))]
        [(~if _ test then else)
          (union2 (union2 (visit test) (visit then)) (visit else))]
        [(~let _ style _ lhs rhs body)
          (if (memq style '(letrec letrec*))
            (diff (union2 (union-all (map visit rhs)) (visit body))
              (ids->set lhs))
            (union2 (union-all (map visit rhs))
              (diff (visit body) (ids->set lhs))))]
        [(~proc _ args body _ ids)
          (diff (visit body) (formals-set args ids))]
        [(~linklet _ _ _ _ slots body _)
          (diff (visit body) (formals-set slots slots))]
        [(~fix _ _ lhs rhs body)
          (diff (union2 (union-all (map visit-proc rhs)) (visit body))
            (ids->set lhs))]
        [(~receive _ ids vars producer consumer)
          (union2 (visit producer)
            (diff (visit consumer) (formals-set vars ids)))]
        [(~values _ vals)
          (union-all (map visit vals))]
        [(~wcm _ key mark result)
          (union2 (union2 (visit key) (visit mark)) (visit result))]
        [_ (empty)]))

    (define (get t)
      (or (hashtable-ref memo t #f)
        (let ([fv (visit t)])
          (hashtable-set! memo t fv)
          fv)))
    get)

  ;; The binding-dependency graph of one letrec: a binding has an edge to every binding it
  ;; references. For letrec* consecutive complex bindings are also chained, to keep
  ;; initialization order.
  (define (compute-sccs ids lhs rhs in-order? sym-id complex fv-computer)
    (define n (length lhs))
    ;; vertex i is binding i: its (name lhs rhs) and its successors, newest first
    (define payloads (list->vector (map list ids lhs rhs)))
    (define successors (make-vector n '()))
    (define id->vertex (make-eqv-hashtable))
    (define (id-of sym) (hashtable-ref sym-id sym #f))
    (define (add-edge! from to)
      (vector-set! successors from (cons to (vector-ref successors from))))

    (let loop ([i 0] [lhs lhs])
      (when (< i n)
        (hashtable-set! id->vertex (id-of (car lhs)) i)
        (loop (+ i 1) (cdr lhs))))

    (let loop ([i 0])
      (when (< i n)
        (let ([init (caddr (vector-ref payloads i))])
          (for-each
            (lambda (fv-id)
              (let ([target (hashtable-ref id->vertex fv-id #f)])
                (when target (add-edge! i target))))
            (merge-sort-fixnums (persistent-set->list (fv-computer init))))
          (loop (+ i 1)))))

    (when in-order?
      (let loop ([i 0] [prev #f])
        (when (< i n)
          (when prev (add-edge! i prev))
          (if (hashtable-ref complex
                (id-of (cadr (vector-ref payloads i)))
                #f)
            (loop (+ i 1) i)
            (loop (+ i 1) prev)))))

    (map
      (lambda (scc) (map (lambda (i) (vector-ref payloads i)) scc))
      (strongly-connected-components n successors)))

  ;; Tarjan's algorithm over the vertices 0 .. N-1, SUCCESSORS holding the successors of
  ;; each vertex, newest edge first. Returns the components, each sorted by vertex, in the
  ;; order they complete (a component after the ones it reaches).
  (define (strongly-connected-components n successors)
    (define index (make-vector n #f))
    (define lowlink (make-vector n #f))
    (define onstack (make-vector n #f))
    (define stack '())
    (define sccs '())
    (define counter 0)
    (define (visit v)
      (vector-set! index v counter)
      (vector-set! lowlink v counter)
      (set! counter (+ counter 1))
      (set! stack (cons v stack))
      (vector-set! onstack v #t)
      (for-each
        (lambda (w)
          (cond
            [(not (vector-ref index w))
              (visit w)
              (vector-set! lowlink v (min (vector-ref lowlink v) (vector-ref lowlink w)))]
            [(vector-ref onstack w)
              (vector-set! lowlink v (min (vector-ref lowlink v) (vector-ref index w)))]))
        (reverse (vector-ref successors v)))
      (when (= (vector-ref lowlink v) (vector-ref index v))
        (let loop ([scc '()])
          (let ([w (car stack)])
            (set! stack (cdr stack))
            (vector-set! onstack w #f)
            (let ([scc (cons w scc)])
              (if (= w v)
                (set! sccs (cons scc sccs))
                (loop scc)))))))
    (let loop ([v 0])
      (when (< v n)
        (unless (vector-ref index v) (visit v))
        (loop (+ v 1))))
    (map merge-sort-fixnums (reverse sccs)))

  ;; Sorting helper for fixnum lists (kept local to avoid depending on
  ;; the R6RS list-sort binding in a library-compile context).
  (define (merge-sort-fixnums lst)
    (define (merge a b)
      (cond
        [(null? a) b]
        [(null? b) a]
        [(< (car a) (car b))
          (cons (car a) (merge (cdr a) b))]
        [else (cons (car b) (merge a (cdr b)))]))
    (define (split lst)
      (let loop ([fast lst] [slow lst] [acc '()])
        (if (or (null? fast) (null? (cdr fast)))
          (values (reverse acc) slow)
          (loop (cddr fast) (cdr slow) (cons (car slow) acc)))))
    (if (or (null? lst) (null? (cdr lst)))
      lst
      (receive (left right) (split lst)
        (merge (merge-sort-fixnums left) (merge-sort-fixnums right)))))

  ;; The source of the binding with init INIT, or SRC, that of the whole form.
  (define (init-src init src)
    (or (term-src init) src))

  ;; Rewrite one SCC of bindings.  Binds is a list of
  ;; (display-name . (sym . init)) pairs, sorted by binding index.
  (define (fix-scc src binds body referenced assigned sym-id fv-computer)
    (match binds
      [(~list (~list name sym init))
        (cond
          ;; unreferenced: evaluate the init for its side effects
          [(not (hashtable-ref referenced sym #f))
            (make-sequence (init-src init src) init body)]
          [(and (proc? init) (not (hashtable-ref assigned sym #f)))
            (make-fix src (list name) (list sym) (list init) body)]
          [(persistent-set-contains?
             (fv-computer init)
             (hashtable-ref sym-id sym #f))
            (make-let src
              'let
              (list name)
              (list sym)
              (list (make-void src))
              (make-sequence (init-src init src)
                (make-lset (init-src init src) name sym init)
                body))]
          [else
            (make-let src 'let (list name) (list sym) (list init) body)])]
      [_
        (let-values ([(lambdas complex)
                      (partition-binds
                        (lambda (b)
                          (and (proc? (caddr b))
                            (not (hashtable-ref assigned (cadr b) #f))))
                        binds)])
          (let ([body
                  (fold-right
                    (lambda (b body)
                      (let ([own (init-src (caddr b) src)])
                        (make-sequence own
                          (make-lset own (car b) (cadr b) (caddr b))
                          body)))
                    body
                    complex)])
            (let ([body
                    (if (null? lambdas)
                      body
                      (make-fix src
                        (map car lambdas)
                        (map cadr lambdas)
                        (map caddr lambdas)
                        body))])
              (if (null? complex)
                body
                (make-let src
                  'let
                  (map car complex)
                  (map cadr complex)
                  (map (lambda (_) (make-void src)) complex)
                  body)))))]))

  (define (partition-binds pred lst)
    (let loop ([lst lst] [yes '()] [no '()])
      (if (null? lst)
        (values (reverse yes) (reverse no))
        (if (pred (car lst))
          (loop (cdr lst) (cons (car lst) yes) no)
          (loop (cdr lst) yes (cons (car lst) no))))))

  (define (fix-term src in-order? ids lhs rhs body sym-id referenced assigned
      complex fv-computer)
    (define sccs
      (compute-sccs ids lhs rhs in-order? sym-id complex fv-computer))
    (fold-right
      (lambda (scc body)
        (fix-scc src scc body referenced assigned sym-id fv-computer))
      body
      sccs))

  (define (remove-letstar t)
    (post-order
      (lambda (x)
        (match x
          [(~let src 'let* ids lhs rhs body)
            (let loop ([ids (reverse ids)]
                       [lhs (reverse lhs)]
                       [rhs (reverse rhs)]
                       [body body])
              (if (null? ids)
                body
                (loop (cdr ids)
                  (cdr lhs)
                  (cdr rhs)
                  (make-let src
                    'let
                    (list (car ids))
                    (list (car lhs))
                    (list (car rhs))
                    body))))]
          [_ x]))
      t))

  (define (fix-letrec exp)
    (define t (remove-letstar exp))
    (define sym-id (compute-ids t))
    (define-values (referenced assigned) (compute-referenced-and-assigned t))
    (define complex (compute-complex t assigned sym-id))
    (define fv-computer (make-compute-free-variables sym-id))
    (post-order
      (lambda (x)
        (match x
          [(~lset src name sym val)
            (if (not (hashtable-ref referenced sym #f))
              (make-sequence src val (make-constant src #f))
              x)]
          [(~let src style ids lhs rhs body)
            (cond
              [(or (eq? style 'letrec) (eq? style 'letrec*))
                (fix-term src
                  (eq? style 'letrec*)
                  ids
                  lhs
                  rhs
                  body
                  sym-id
                  referenced
                  assigned
                  complex
                  fv-computer)]
              [(and (eq? style 'let) (any-proc? rhs))
                (fix-term src
                  #f
                  ids
                  lhs
                  rhs
                  body
                  sym-id
                  referenced
                  assigned
                  complex
                  fv-computer)]
              [else x])]
          [_ x]))
      t)))
