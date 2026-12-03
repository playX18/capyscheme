;; Rendering graph CPS as text
(library (core compiler cps pretty)
  (export render-graph render-graph-sections render-value)
  (import (core) (core compiler cps graph) (core compiler listing))

  (define (display->string x)
    (call-with-string-output-port (lambda (p) (display x p))))

  (define (render-value value)
    (cond
      [(eq? value #f) "#f"]
      [(eq? value #t) "#t"]
      [(symbol? value) (symbol->string value)]
      [(number? value) (number->string value)]
      [(string? value) value]
      [else (format #f "~a" value)]))

  (define (join strs sep)
    (cond
      [(null? strs) ""]
      [else
        (let loop ([rest (cdr strs)] [acc (car strs)])
          (if (null? rest)
            acc
            (loop (cdr rest) (string-append acc sep (car rest)))))]))

  (define (nstr n) (number->string n))

  ;; Every maximal run of ASCII digits in S as a number, in order.
  (define (successor-blocks s)
    (let ([n (string-length s)])
      (let loop ([i 0] [acc '()])
        (cond
          [(>= i n) (reverse acc)]
          [(char<=? #\0 (string-ref s i) #\9)
            (let scan ([j i])
              (if (and (< j n) (char<=? #\0 (string-ref s j) #\9))
                (scan (+ j 1))
                (loop j
                  (if (> (- j i) 19)
                    acc
                    (cons (string->number (substring s i j)) acc)))))]
          [else (loop (+ i 1) acc)]))))

  ;; LINES are rows; SUCCESSORS is the row of the terminator.
  (define-record-type (render-block make-render-block render-block?)
    (fields id params lines successors))

  (define-record-type (renderer make-renderer renderer?)
    (fields
      graph
      values                       ; eqv-hashtable BoundVar -> value number
      (mutable next-value renderer-next-value renderer-next-value-set!)
      (mutable blocks renderer-blocks renderer-blocks-set!)   ; reversed push order
      local-blocks                 ; eqv-hashtable BoundVar -> block id
      (mutable next-block renderer-next-block renderer-next-block-set!)
      (mutable is-toplevel renderer-is-toplevel renderer-is-toplevel-set!)))

  (define (new-renderer g)
    (make-renderer g (make-eqv-hashtable) 0 '() (make-eqv-hashtable) 0 #f))

  (define (value-id r var)
    (let ([id (hashtable-ref (renderer-values r) var #f)])
      (or id
        (let ([id (renderer-next-value r)])
          (renderer-next-value-set! r (+ id 1))
          (hashtable-set! (renderer-values r) var id)
          id))))

  (define (value r var) (string-append "v@" (nstr (value-id r var))))

  (define (values* r vars)
    (let loop ([vars vars] [acc '()])
      (if (null? vars)
        (reverse acc)
        (loop (cdr vars) (cons (value r (car vars)) acc)))))

  (define (param-ids r vars variadic)
    (let ([params (values* r vars)])
      (if variadic
        (append params (list (string-append "..." (value r variadic))))
        params)))

  (define (free-var r occ) (value r (free-binder (renderer-graph r) occ)))

  (define (free-vars r vars)
    (let loop ([vars vars] [acc '()])
      (if (null? vars)
        (reverse acc)
        (loop (cdr vars) (cons (free-var r (car vars)) acc)))))

  (define (alloc-block r)
    (let ([id (renderer-next-block r)])
      (renderer-next-block-set! r (+ id 1))
      id))

  (define (push-block! r block)
    (renderer-blocks-set! r (cons block (renderer-blocks r))))

  ;; LINES is a box holding the reversed list of rows.
  (define (lines-push! lines text source)
    (set-box! lines (cons (make-row text source) (unbox lines))))

  (define (convert-block r id params variadic link)
    (let* ([g (renderer-graph r)]
           [term (read-term-link g link)])
      (when term
        (let* ([lines (box '())]
               [successors (convert-term r term lines)]
               [block-params
                 (if variadic
                   (append params (list (string-append "...v@" (nstr variadic))))
                   params)])
          (push-block! r (make-render-block id block-params (reverse (unbox lines)) successors))))))

  (define dead-successors "Successors: <dead>")

  (define (dead-row) (make-row dead-successors #f))

  (define (terminator r term text)
    (make-row text (term-source (graph-term (renderer-graph r) term))))

  (define (convert-term-link r link lines)
    (let ([term (read-term-link (renderer-graph r) link)])
      (if term (convert-term r term lines) (dead-row))))

  (define (convert-term r term lines)
    (let* ([g (renderer-graph r)]
           [kind (term-kind (graph-term g term))])
      (cond
        [(k-let-val? kind)
          (let ([expr (read-expr-link g (k-let-val-expr kind))])
            (if (not expr)
              (dead-row)
              (let* ([rendered-expr (render-expr r expr)]
                     [line (string-append (value r (k-let-val-binder kind)) " = " rendered-expr)])
                (lines-push! lines line
                  (or (expr-source (graph-expr g expr)) (term-source (graph-term g term))))
                (convert-term-link r (k-let-val-body kind) lines))))]
        [(k-fix? kind)
          (when (renderer-is-toplevel r)
            (for-each
              (lambda (function)
                (let ([binder (function-var (graph-function g function))])
                  (lines-push! lines
                    (string-append (value r binder) " = Fix f" (nstr function))
                    (function-source (graph-function g function)))))
              (live-functions g (k-fix-functions kind))))
          (convert-term-link r (k-fix-body kind) lines)]
        [(k-letk? kind)
          (let* ([continuations (live-functions g (k-letk-functions kind))]
                 [reified (filter (lambda (c) (function-is-reified (graph-function g c))) continuations)]
                 [local (filter (lambda (c) (not (function-is-reified (graph-function g c)))) continuations)])
            (when (renderer-is-toplevel r)
              (for-each
                (lambda (continuation)
                  (let ([binder (function-var (graph-function g continuation))])
                    (lines-push! lines
                      (string-append (value r binder) " = Letk k" (nstr continuation))
                      (function-source (graph-function g continuation)))))
                reified))
            (for-each
              (lambda (continuation)
                (let ([id (alloc-block r)])
                  (hashtable-set! (renderer-local-blocks r)
                    (function-var (graph-function g continuation)) id)))
              local)
            (for-each
              (lambda (continuation)
                (let* ([data (graph-function g continuation)]
                       [id (hashtable-ref (renderer-local-blocks r) (function-var data) #f)]
                       [params (values* r (bound-vars-slice g (function-vars data)))]
                       [variadic (and (function-variadic data)
                                   (value-id r (function-variadic data)))])
                  (convert-block r id params variadic (function-body data))))
              local)
            (convert-term-link r (k-letk-body kind) lines))]
        [(k-continue? kind)
          (let* ([target (free-binder g (k-continue-cont kind))]
                 [args (join (free-vars r (k-continue-vars kind)) ", ")]
                 [block (hashtable-ref (renderer-local-blocks r) target #f)])
            (terminator r term
              (if block
                (string-append "Successors: BB" (nstr block) "(" args ")")
                (string-append "Successors: TailCall v@" (nstr (value-id r target)) "(" args ")"))))]
        [(k-app? kind)
          (let* ([callee (free-var r (k-app-func kind))]
                 [retk (free-var r (k-app-cont kind))]
                 [args (join (free-vars r (k-app-vars kind)) ", ")])
            (terminator r term (string-append "Successors: Call " callee " " retk "(" args ")")))]
        [(k-raise? kind)
          (let ([args (join (free-vars r (k-raise-vars kind)) ", ")])
            (terminator r term
              (string-append "Successors: Raise " (symbol->string (k-raise-kind kind)) "(" args ")")))]
        [(k-branch-prim? kind)
          (let ([op (k-branch-prim-op kind)])
            (let-values ([(args true-args false-args)
                          (branch-operands g op (k-branch-prim-vars kind))])
              (let* ([args (join (free-vars r args) ", ")]
                     [true-args (join (free-vars r true-args) ", ")]
                     [false-args (join (free-vars r false-args) ", ")]
                     [consequent (free-var r (k-branch-prim-consequent kind))]
                     [alternative (free-var r (k-branch-prim-alternative kind))]
                     [hints (branch-op-hints op)])
                (terminator r term
                  (string-append "Successors: BranchPrim " (symbol->string (branch-op-prim op))
                    "(" args ") Then: " consequent "(" true-args "), Else: "
                    alternative "(" false-args ") ["
                    (symbol->string (car hints)) ", " (symbol->string (cadr hints)) "]")))))]
        [(k-if? kind)
          (let* ([test (free-var r (k-if-test kind))]
                 [then-target (branch-target r (k-if-then kind))]
                 [else-target (branch-target r (k-if-else kind))]
                 [hints (k-if-hints kind)])
            (terminator r term
              (string-append "Successors: If " test " Then: " then-target ", Else: "
                else-target " [" (symbol->string (car hints)) ", "
                (symbol->string (cadr hints)) "]")))]
        [else (assertion-violation 'convert-term "bad term kind" kind)])))

  (define (branch-target r link)
    (let ([dc (direct-continue (renderer-graph r) link)])
      (if dc
        (continuation-target r (car dc) (cdr dc))
        (let ([block (alloc-block r)])
          (convert-block r block '() #f link)
          (string-append "BB" (nstr block) "()")))))

  (define (continuation-target r continuation args)
    (let* ([g (renderer-graph r)]
           [continuation (free-binder g continuation)]
           [args (join (free-vars r args) ", ")]
           [block (hashtable-ref (renderer-local-blocks r) continuation #f)])
      (if block
        (string-append "BB" (nstr block) "(" args ")")
        (string-append "Reified v@" (nstr (value-id r continuation)) "(" args ")"))))

  (define (render-expr r expr)
    (let* ([g (renderer-graph r)]
           [kind (expr-kind (graph-expr g expr))])
      (cond
        [(k-literal? kind) (render-value (k-literal-value kind))]
        [else
          (let* ([prim (display->string (k-prim-call-prim kind))]
                 [args (join (free-vars r (k-prim-call-vars kind)) ", ")])
            (string-append prim "(" args ")"))])))

  (define (sort-unique ids)
    (let loop ([sorted (list-sort < ids)] [acc '()])
      (cond
        [(null? sorted) (reverse acc)]
        [(and (pair? acc) (= (car acc) (car sorted))) (loop (cdr sorted) acc)]
        [else (loop (cdr sorted) (cons (car sorted) acc))])))

  ;; The rows of the blocks of R: each block has a header, its predecessors when it has any, its
  ;; lines, its terminator and a blank row.
  (define (finish r)
    (let ([blocks (reverse (renderer-blocks r))]
          [predecessors (make-eqv-hashtable)])
      (for-each
        (lambda (block)
          (for-each
            (lambda (pred)
              (hashtable-set! predecessors pred
                (cons (render-block-id block) (hashtable-ref predecessors pred '()))))
            (successor-blocks (row-text (render-block-successors block)))))
        blocks)
      (apply append
        (map
          (lambda (block)
            (let ([preds (hashtable-ref predecessors (render-block-id block) #f)])
              (append
                (list (make-row (string-append "BB" (nstr (render-block-id block)) ": ("
                                  (join (render-block-params block) ", ") ")")
                        #f))
                (if preds
                  (list (make-row (string-append "  Predecessors: "
                                    (join (map (lambda (id) (string-append "BB" (nstr id)))
                                            (sort-unique preds))
                                      ", "))
                          #f))
                  '())
                (map (lambda (line) (make-row (string-append "  " (row-text line)) (row-source line)))
                  (render-block-lines block))
                (let ([successors (render-block-successors block)])
                  (list (make-row (string-append "  " (row-text successors)) (row-source successors))))
                (list (make-row "" #f)))))
          (list-sort (lambda (a b) (< (render-block-id a) (render-block-id b))) blocks)))))

  (define (collect-functions g term seen order)
    ;; SEEN: eqv-hashtable; ORDER: box holding the reversed list.
    (let ([kind (term-kind (graph-term g term))])
      (cond
        [(k-let-val? kind)
          (let ([body (read-term-link g (k-let-val-body kind))])
            (when body (collect-functions g body seen order)))]
        [(or (k-fix? kind) (k-letk? kind))
          (let ([functions (if (k-fix? kind) (k-fix-functions kind) (k-letk-functions kind))]
                [body (if (k-fix? kind) (k-fix-body kind) (k-letk-body kind))])
            (for-each
              (lambda (function)
                (unless (hashtable-ref seen function #f)
                  (hashtable-set! seen function #t)
                  (set-box! order (cons function (unbox order)))
                  (let ([fbody (read-term-link g (function-body (graph-function g function)))])
                    (when fbody (collect-functions g fbody seen order)))))
              (live-functions g functions))
            (let ([b (read-term-link g body)])
              (when b (collect-functions g b seen order))))]
        [else (if #f #f)])))

  (define (render-function g function)
    (let* ([data (graph-function g function)]
           [kind (if (function-cont data) "function" "continuation")]
           [code-id (string-append (if (function-cont data) "f" "k") (nstr function))]
           [r (new-renderer g)]
           [params (values* r (bound-vars-slice g (function-vars data)))]
           [retk (if (function-cont data) (value r (function-cont data)) "#f")]
           [name (render-value (function-name data))]
           [header (make-row (string-append "procedure " kind " " code-id " " name " ("
                               (join params ", ") ") retk " retk ":")
                     (function-source data))])
      (let* ([entry (alloc-block r)]
             [params (param-ids r (bound-vars-slice g (function-vars data)) (function-variadic data))]
             [variadic (and (function-variadic data) (value-id r (function-variadic data)))])
        (convert-block r entry params variadic (function-body data))
        (make-section (function-source data)
          (append (list header) (finish r) (list (make-row "" #f)))))))

  (define (render-toplevel g root)
    (let* ([r (new-renderer g)])
      (renderer-is-toplevel-set! r #t)
      (let* ([entry (alloc-block r)]
             [lines (box '())]
             [successors (convert-term r root lines)])
        (if (and (string=? (row-text successors) dead-successors) (null? (unbox lines)))
          '()
          (begin
            (push-block! r (make-render-block entry '() (reverse (unbox lines)) successors))
            (list (make-section #f (cons (make-row "toplevel:" #f) (finish r)))))))))

  ;; The sections of the graph G with the term ROOT: the top level, then each procedure and
  ;; continuation, each row with the source of the term it renders.
  (define (render-graph-sections g root)
    (let ([seen (make-eqv-hashtable)] [order (box '())])
      (collect-functions g root seen order)
      (append (render-toplevel g root)
        (map (lambda (function) (render-function g function)) (reverse (unbox order))))))

  (define (render-graph g root)
    (sections->string (render-graph-sections g root))))
